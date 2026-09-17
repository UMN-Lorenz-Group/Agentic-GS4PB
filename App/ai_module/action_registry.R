# action_registry.R — pipeline step contracts and dispatcher
#
# One declaration per pipeline step, consumed four ways:
#   1. runtime validation of parameters (here)
#   2. machine-readable precondition failures (here)
#   3. UI prefill — every param knows its real Shiny input id
#   4. ellmer tool schemas (Phase 3; p_* specs map onto type_string/type_integer/...)
#
# Deliberately free of any Shiny dependency: everything the steps need from the
# running app arrives through a `ctx` of accessor functions, so the whole file is
# unit-testable without a session. See tests/testthat/test_action_registry.R.
#
# Why this exists at all: the app's guards were silent. A false checkMEData()
# caused `sink(); cat("Current data is not suitable..."); sink()` into a temp
# file — no notification, no ps field, and from any caller's point of view
# indistinguishable from a successful run that produced nothing. Preconditions
# here always yield {code, reason, fix}.

# ── Action classes ───────────────────────────────────────────────────────────
# Governs autonomy (Phase 3). Ordered least to most consequential.
GS4PB_ACTION_CLASSES <- c(
  "read",           # inspect state only
  "navigate",       # move the UI
  "prefill",        # set parameter widgets, run nothing
  "compute_cheap",  # seconds, synchronous (filters, merge)
  "compute_heavy",  # minutes, backgrounded (CV, GP)
  "external",       # leaves the machine (NASA POWER)
  "destructive"     # overwrites or deletes
)

# ── Parameter specs ──────────────────────────────────────────────────────────
# `input_id` is the *real* Shiny input id, which is not always the name used in
# the pipeline call or the reactive that wraps it (e.g. the masking replicate
# count is param `nSampleReps`, reactive `mskNsampleReps`, input `nMskSampReps`).
# It may also be a function(params) -> id, for inputs that depend on another
# parameter: ME CV swaps to *_lofo widgets when CVMet == "CV_LOFO".
p_spec <- function(name, type, description,
                   default = NULL, input_id = NULL, choices = NULL,
                   min = NULL, max = NULL, required = FALSE) {
  stopifnot(is.character(name), length(name) == 1L, nzchar(name))
  stopifnot(type %in% c("integer", "number", "boolean", "string", "enum"))
  if (identical(type, "enum") && !length(choices))
    stop("enum param '", name, "' needs choices", call. = FALSE)
  structure(list(
    name = name, type = type, description = description, default = default,
    input_id = input_id, choices = choices, min = min, max = max,
    required = required
  ), class = "gs4pb_param")
}

p_int  <- function(name, description, ...) p_spec(name, "integer", description, ...)
p_num  <- function(name, description, ...) p_spec(name, "number",  description, ...)
p_bool <- function(name, description, ...) p_spec(name, "boolean", description, ...)
p_str  <- function(name, description, ...) p_spec(name, "string",  description, ...)
p_enum <- function(name, description, choices, ...)
  p_spec(name, "enum", description, choices = choices, ...)

# Resolve a possibly-dynamic input id against the parameters resolved so far.
param_input_id <- function(spec, params = list()) {
  if (is.function(spec$input_id)) spec$input_id(params) else spec$input_id
}

# ── Preconditions ────────────────────────────────────────────────────────────
# check(params, ctx) -> TRUE (pass) | FALSE (fail with `reason`) | character
# (fail with that string, so the message can name the offending numbers).
# `fix` may be a string or function(params, ctx) -> string.
precond <- function(code, check, reason, fix = NULL) {
  stopifnot(is.character(code), length(code) == 1L, is.function(check))
  structure(list(code = code, check = check, reason = reason, fix = fix),
            class = "gs4pb_precond")
}

# ── Step contract ────────────────────────────────────────────────────────────
gs4pb_step <- function(id, title, class, tab = NULL,
                       params = list(), preconditions = list(),
                       cost_minutes = 0, reversible = TRUE,
                       agent_runnable = TRUE, notes = NULL,
                       run = NULL, on_result = NULL) {
  stopifnot(is.character(id), length(id) == 1L, nzchar(id))
  if (!class %in% GS4PB_ACTION_CLASSES)
    stop("step '", id, "': unknown class '", class, "'", call. = FALSE)
  nms <- vapply(params, function(p) p$name, character(1))
  if (anyDuplicated(nms))
    stop("step '", id, "': duplicate param names", call. = FALSE)
  structure(list(
    id = id, title = title, class = class, tab = tab,
    params = setNames(params, nms), preconditions = preconditions,
    cost_minutes = cost_minutes, reversible = reversible,
    agent_runnable = agent_runnable, notes = notes,
    run = run, on_result = on_result
  ), class = "gs4pb_step")
}

# ── Execution context ────────────────────────────────────────────────────────
# The only channel between the registry and the running app. Tests pass fakes.
#   input(id)  -> current value of a Shiny input, or NULL
#   get(name)  -> a named, already-resolved app fact (see ctx_facts below)
#   notify(msg, type) -> user-facing message
#   log(entry) -> append to the run log
step_ctx <- function(input = function(id) NULL,
                     get   = function(name) NULL,
                     notify = function(msg, type = "message") invisible(NULL),
                     log    = function(entry) invisible(NULL),
                     ps = NULL) {
  list(input = input, get = get, notify = notify, log = log, ps = ps)
}

# Facts a precondition may ask ctx$get() for. Named here so app.R and the tests
# agree, and so a typo in a precondition fails loudly rather than reading NULL.
GS4PB_CTX_FACTS <- c(
  "vcf_loaded",        # logical — a genotype table has been read
  "filt1_done",        # logical
  "filt2_done",        # logical
  "impute_done",       # logical
  "pheno_me_loaded",   # logical
  "traits_me_selected",# integer  — how many ME traits are selected
  "me_data_ready",     # logical  — checkMEData(): merged and ME-shaped
  "me_n_ids",          # integer  — unique genotypes available to CV
  "me_n_envs",         # integer  — unique environments available to CV
  "env_kernel_ready"   # logical  — an enviromics KE matrix exists
)

ctx_get <- function(ctx, name) {
  if (!name %in% GS4PB_CTX_FACTS)
    stop("unknown ctx fact '", name, "'", call. = FALSE)
  ctx$get(name)
}

# ── Structured results ───────────────────────────────────────────────────────
step_ok <- function(step_id, params = list(), kind = "check",
                    value = NULL, ticket = NULL, message = NULL) {
  structure(list(ok = TRUE, step = step_id, kind = kind, params = params,
                 value = value, ticket = ticket, message = message),
            class = "gs4pb_step_result")
}

step_fail <- function(step_id, code, reason, fix = NULL, params = list()) {
  structure(list(ok = FALSE, step = step_id, code = code, reason = reason,
                 fix = fix, params = params),
            class = "gs4pb_step_result")
}

# Human-readable one-liner, for notifications and the status box.
format.gs4pb_step_result <- function(x, ...) {
  if (isTRUE(x$ok)) {
    if (!is.null(x$message)) x$message else paste0(x$step, ": ok")
  } else {
    paste0("Cannot run ", x$step, ": ", x$reason,
           if (!is.null(x$fix)) paste0(" ", x$fix) else "")
  }
}

print.gs4pb_step_result <- function(x, ...) {
  cat(format(x), "\n"); invisible(x)
}

# ── Parameter resolution ─────────────────────────────────────────────────────
# Precedence: explicit override > current UI value > declared default.
# Shiny hands back NULL for an absent input and "" for an untouched selectInput;
# both mean "not supplied" and fall through to the default.
absent <- function(v) {
  is.null(v) || length(v) == 0L ||
    (length(v) == 1L && is.character(v) && !nzchar(v)) ||
    (length(v) == 1L && is.na(v))
}

resolve_step_params <- function(step, ctx, overrides = list()) {
  out <- list()
  for (nm in names(step$params)) {
    spec <- step$params[[nm]]
    if (nm %in% names(overrides) && !absent(overrides[[nm]])) {
      out[[nm]] <- overrides[[nm]]
      next
    }
    iid <- param_input_id(spec, out)
    live <- if (!is.null(iid)) ctx$input(iid) else NULL
    out[[nm]] <- if (!absent(live)) live else spec$default
  }
  out
}

# ── Parameter validation ─────────────────────────────────────────────────────
validate_step_params <- function(step, params, overrides = list()) {
  unknown <- setdiff(names(overrides), names(step$params))
  if (length(unknown))
    return(step_fail(step$id, "UNKNOWN_PARAM",
                     paste0("Unknown parameter(s): ", paste(unknown, collapse = ", "), "."),
                     paste0("Valid parameters: ",
                            paste(names(step$params), collapse = ", "), "."),
                     params))

  for (nm in names(step$params)) {
    spec <- step$params[[nm]]
    v    <- params[[nm]]

    if (absent(v)) {
      if (isTRUE(spec$required))
        return(step_fail(step$id, "MISSING_PARAM",
                         paste0("Parameter '", nm, "' is required but not set."),
                         spec$description, params))
      next   # optional and unset: the pipeline default applies
    }

    if (length(v) != 1L && !identical(spec$type, "string"))
      return(step_fail(step$id, "BAD_PARAM",
                       paste0("Parameter '", nm, "' must be a single value."),
                       NULL, params))

    if (identical(spec$type, "enum")) {
      if (!all(v %in% spec$choices))
        return(step_fail(step$id, "BAD_PARAM",
                         paste0("Parameter '", nm, "' must be one of: ",
                                paste(spec$choices, collapse = ", "),
                                " (got '", paste(v, collapse = ", "), "')."),
                         NULL, params))
      next
    }

    if (identical(spec$type, "boolean")) {
      if (!is.logical(v))
        return(step_fail(step$id, "BAD_PARAM",
                         paste0("Parameter '", nm, "' must be TRUE or FALSE."),
                         NULL, params))
      next
    }

    if (spec$type %in% c("integer", "number")) {
      if (!is.numeric(v))
        return(step_fail(step$id, "BAD_PARAM",
                         paste0("Parameter '", nm, "' must be numeric (got '",
                                paste(v, collapse = ", "), "')."),
                         NULL, params))
      if (identical(spec$type, "integer") && !isTRUE(all.equal(v, round(v))))
        return(step_fail(step$id, "BAD_PARAM",
                         paste0("Parameter '", nm, "' must be a whole number (got ", v, ")."),
                         NULL, params))
      if (!is.null(spec$min) && v < spec$min)
        return(step_fail(step$id, "PARAM_OUT_OF_RANGE",
                         paste0("Parameter '", nm, "' is ", v,
                                ", below the minimum of ", spec$min, "."),
                         paste0("Use a value >= ", spec$min, "."), params))
      if (!is.null(spec$max) && v > spec$max)
        return(step_fail(step$id, "PARAM_OUT_OF_RANGE",
                         paste0("Parameter '", nm, "' is ", v,
                                ", above the maximum of ", spec$max, "."),
                         paste0("Use a value <= ", spec$max, "."), params))
    }
  }
  step_ok(step$id, params, kind = "validate")
}

# ── Precondition evaluation ──────────────────────────────────────────────────
check_step_preconditions <- function(step, params, ctx) {
  for (pc in step$preconditions) {
    res <- tryCatch(pc$check(params, ctx),
                    error = function(e)
                      paste0("precondition '", pc$code, "' could not be evaluated: ",
                             conditionMessage(e)))
    if (isTRUE(res)) next
    reason <- if (is.character(res) && nzchar(res[1])) res[1] else pc$reason
    fix    <- if (is.function(pc$fix)) tryCatch(pc$fix(params, ctx),
                                                error = function(e) NULL) else pc$fix
    return(step_fail(step$id, pc$code, reason, fix, params))
  }
  step_ok(step$id, params, kind = "precondition")
}

# ── Dispatcher ───────────────────────────────────────────────────────────────
# check_step(): resolve -> validate -> preconditions. No side effects, so both
# the UI and (later) the agent can ask "could this run right now?" cheaply.
check_step <- function(step_id, ctx, overrides = list(),
                       registry = gs4pb_registry()) {
  step <- registry[[step_id]]
  if (is.null(step))
    return(step_fail(step_id, "UNKNOWN_STEP",
                     paste0("No pipeline step with id '", step_id, "'."),
                     paste0("Known steps: ", paste(names(registry), collapse = ", "), ".")))

  params <- resolve_step_params(step, ctx, overrides)
  v <- validate_step_params(step, params, overrides)
  if (!isTRUE(v$ok)) return(v)
  p <- check_step_preconditions(step, params, ctx)
  if (!isTRUE(p$ok)) return(p)
  step_ok(step$id, params, kind = "check",
          message = paste0(step$title, ": ready to run"))
}

# run_step(): check, then execute. Every outcome is handed to ctx$log() exactly
# once, AFTER the executor has had its say — a step that passed its checks but
# whose launcher failed is a refusal, not a start. The entry carries `kind`
# ("step_start" | "step_refused") so a run log can file it without re-deriving
# the verdict, plus everything needed to reconstruct the attempt: who asked
# (source = ui | agent), the resolved parameters, and the job ticket if any.
#
# A step with no executor gets NOT_WIRED rather than a silent no-op.
run_step <- function(step_id, ctx, overrides = list(),
                     source = c("ui", "agent", "plan"), registry = gs4pb_registry()) {
  source <- match.arg(source)
  record <- function(res) {
    ctx$log(list(kind = if (isTRUE(res$ok)) "step_start" else "step_refused",
                 step = step_id, source = source, ok = isTRUE(res$ok),
                 code = res$code, reason = res$reason, params = res$params,
                 ticket = res$ticket, message = res$message))
    res
  }

  chk <- check_step(step_id, ctx, overrides, registry)
  if (!isTRUE(chk$ok)) return(record(chk))

  step <- registry[[step_id]]
  if (is.null(step$run))
    return(record(step_fail(step_id, "NOT_WIRED",
                            paste0("Step '", step_id, "' has no executor yet."),
                            "Ask the user to run it from its tab.",
                            chk$params)))
  res <- tryCatch(step$run(chk$params, ctx),
                  error = function(e)
                    step_fail(step_id, "RUN_ERROR",
                              paste0("The step could not be started: ",
                                     conditionMessage(e)),
                              NULL, chk$params))
  record(res)
}

# ── Shared precondition builders ─────────────────────────────────────────────
need_fact <- function(code, fact, reason, fix) {
  precond(code, function(params, ctx) isTRUE(ctx_get(ctx, fact)), reason, fix)
}

# Genotype data must exist in some form before any filter/impute/merge step.
pc_vcf_loaded <- need_fact(
  "NO_GENOTYPES", "vcf_loaded",
  "No genotype data has been loaded.",
  "Upload a VCF on the 'Load Genotypic Data' tab first."
)

# ── The registry ─────────────────────────────────────────────────────────────
# v1 covers the ME workflow end to end. SE:ST, SE:MT, enviromics and the
# G-matrix chain slot in later using the same constructors.
gs4pb_registry <- function() {
  steps <- list(

    # -- Genotype processing ---------------------------------------------------

    gs4pb_step(
      id = "load_vcf", title = "Load genotype VCF",
      class = "compute_cheap", tab = "loadGeno", cost_minutes = 2,
      agent_runnable = FALSE,
      notes = paste("Requires a browser file upload, so an agent cannot supply",
                    "the file; it can only report whether this has been done."),
      preconditions = list(
        precond("NO_FILE",
                function(params, ctx) !absent(ctx$input("infileVCF")),
                "No VCF file has been chosen.",
                "Choose a .vcf file on the 'Load Genotypic Data' tab.")
      )
    ),

    gs4pb_step(
      id = "filter_sites", title = "Filter markers (site count + MAF)",
      class = "compute_cheap", tab = "filterGeno", cost_minutes = 1,
      params = list(
        p_num("siteMinCnt", "Minimum proportion of taxa scored at a site.",
              default = 0.80, min = 0, max = 1, input_id = "siteMinCnt"),
        p_num("MAF", "Minimum minor allele frequency.",
              default = 0.02, min = 0, max = 0.5, input_id = "MAF")
      ),
      preconditions = list(pc_vcf_loaded)
    ),

    gs4pb_step(
      id = "filter_taxa", title = "Filter taxa (minimum not missing)",
      class = "compute_cheap", tab = "filterGeno", cost_minutes = 1,
      params = list(
        p_num("minNotMissing", "Minimum proportion of sites scored for a taxon.",
              default = 0.9, min = 0.5, max = 1, input_id = "minNotMissing"),
        p_bool("useFilt1", "Filter the site-filtered table rather than the raw one.",
               default = FALSE, input_id = "setGenoFilt1Tas")
      ),
      preconditions = list(pc_vcf_loaded)
    ),

    gs4pb_step(
      id = "impute", title = "Impute genotypes",
      class = "compute_cheap", tab = "imputeGeno", cost_minutes = 5,
      params = list(
        p_enum("method", "Imputation method.",
               choices = c("LDKNNI", "AlphaPlantImpute"),
               default = "LDKNNI", input_id = "imputeMet"),
        p_int("l", "LD-kNNi: number of high-LD sites.",
              default = 30, min = 30, max = 1000, input_id = "l"),
        p_int("k", "LD-kNNi: number of neighbouring samples.",
              default = 10, min = 10, max = 100, input_id = "kImpute")
      ),
      notes = paste("The UI offers only LDKNNI and AlphaPlantImpute, but the",
                    "observer also branches on a 'Numeric' method",
                    "(getImputedData_Num) that no widget can select."),
      preconditions = list(pc_vcf_loaded)
    ),

    # -- ME workflow ----------------------------------------------------------

    gs4pb_step(
      id = "me_merge", title = "Merge genotypes with ME phenotypes",
      class = "compute_cheap", tab = "geno_pheno_merge_me", cost_minutes = 2,
      preconditions = list(
        pc_vcf_loaded,
        need_fact("NO_ME_PHENO", "pheno_me_loaded",
                  "No multi-environment phenotype file has been loaded.",
                  "Upload ME phenotypes on the 'Phenotypic Data (ME)' tab."),
        precond("NO_ME_TRAITS",
                function(params, ctx) {
                  n <- ctx_get(ctx, "traits_me_selected")
                  !absent(n) && n >= 1
                },
                "No traits are selected for the ME workflow.",
                "Select at least one trait on the ME phenotype tab.")
      )
    ),

    gs4pb_step(
      id = "me_cv", title = "ME cross-validation",
      class = "compute_heavy", tab = "MECV", cost_minutes = 12,
      reversible = TRUE,
      params = list(
        p_enum("CVMet", "Cross-validation scheme.",
               choices = c("CV1", "CV2", "CV0", "CV00", "CV_LOFO"),
               default = "CV1", input_id = "CVMet"),
        p_int("k", "Number of folds.",
              default = 2, min = 2, max = 10, input_id = "kME"),
        p_int("nIter", "Repetitions of the whole CV cycle.",
              default = 2, min = 2, max = 10, input_id = "nIterME"),
        p_enum("KMethod", "Genomic kinship kernel.",
               choices = c("Linear", "Gaussian"),
               default = "Linear", input_id = "GKernelMet_MECV"),
        # CV_LOFO has its own copies of these two widgets.
        p_bool("fitEnvModels", "Include the enviromics kernel.",
               default = FALSE,
               input_id = function(p)
                 if (identical(p$CVMet, "CV_LOFO")) "fitEnvCovs_MECV_lofo" else "fitEnvCovs_MECV"),
        p_bool("reaction", "Include reaction-norm plus enviromics kernel.",
               default = FALSE,
               input_id = function(p)
                 if (identical(p$CVMet, "CV_LOFO")) "reaction_MECV_lofo" else "reaction_MECV"),
        p_enum("dimension_KE", "Environmental kernel dimension.",
               choices = c("q", "n"), default = NULL, input_id = "dimn_KE_MECV"),
        p_num("bandwidth", "Gaussian kernel bandwidth.",
              default = 1, min = 0, max = 1, input_id = "bandWidth_MECV"),
        p_num("quantil", "Gaussian kernel quantile.",
              default = 0.5, min = 0, max = 1, input_id = "quantile_MECV"),
        p_str("factVar", "Factor for leave-one-factor-level-out CV.",
              default = NULL, input_id = "MECVFactor"),
        p_str("LocME", "Location filter; 'All' means no subsetting.",
              default = "All", input_id = "LocationMECV"),
        p_str("YrME", "Year filter; 'All' means no subsetting.",
              default = "All", input_id = "YearMECV"),
        p_int("b_iter", "MCMC iterations.",
              default = 10000, min = 1000, max = 100000, input_id = "b_Iter_MECV"),
        p_int("b_burnin", "MCMC burn-in iterations.",
              default = 2000, min = 100, max = 50000, input_id = "b_Burnin_MECV"),
        p_int("b_thin", "MCMC thinning length.",
              default = 10, min = 1, max = 100, input_id = "b_Thin_MECV"),
        p_num("b_tol", "Eigenvalue filtering tolerance.",
              default = 1e-10, min = 1e-20, max = 1, input_id = "b_Tol_MECV"),
        p_num("b_R2", "Proportion of variance (R2).",
              default = 0.5, min = 0, max = 1, input_id = "b_R2_MECV"),
        p_int("b_digits", "Digits to report.",
              default = 4, min = 0, max = 10, input_id = "b_Digits_MECV")
      ),
      preconditions = list(
        need_fact("ME_NOT_MERGED", "me_data_ready",
                  "Genotype and ME phenotype data have not been merged.",
                  "Run the 'me_merge' step first."),
        # Mirror getME_CV's own hard stops so a 12-minute job is not started
        # only to abort inside a fold. GS_Pipeline_Jan_2026_FnsApp.R validates
        # k >= 2, k <= n genotypes (CV1) and k <= n environments (CV0/CV00).
        precond("K_TOO_LARGE_IDS",
                function(params, ctx) {
                  if (!identical(params$CVMet, "CV1")) return(TRUE)
                  n <- ctx_get(ctx, "me_n_ids")
                  if (absent(n)) return(TRUE)
                  if (params$k <= n) return(TRUE)
                  paste0("k is ", params$k, " but only ", n,
                         " unique genotypes are available for CV1.")
                },
                "k exceeds the number of unique genotypes.",
                function(params, ctx)
                  paste0("Reduce k to at most ", ctx_get(ctx, "me_n_ids"), ".")),
        precond("K_TOO_LARGE_ENVS",
                function(params, ctx) {
                  if (!params$CVMet %in% c("CV0", "CV00")) return(TRUE)
                  n <- ctx_get(ctx, "me_n_envs")
                  if (absent(n)) return(TRUE)
                  if (params$k <= n) return(TRUE)
                  paste0("k is ", params$k, " but only ", n,
                         " environments are available for ", params$CVMet, ".")
                },
                "k exceeds the number of environments.",
                function(params, ctx)
                  paste0("Reduce k to at most ", ctx_get(ctx, "me_n_envs"), ".")),
        precond("NO_LOFO_FACTOR",
                function(params, ctx)
                  !identical(params$CVMet, "CV_LOFO") || !absent(params$factVar),
                "CV_LOFO needs a factor to leave out.",
                "Choose a factor in 'Select Factor for LOFO CV'."),
        precond("NO_ENV_KERNEL",
                function(params, ctx) {
                  wants <- isTRUE(params$fitEnvModels) || isTRUE(params$reaction)
                  !wants || isTRUE(ctx_get(ctx, "env_kernel_ready"))
                },
                "An enviromics kernel was requested but none has been computed.",
                "Build the environmental kernel on the 'Env. Kinship' tab, or clear those options.")
      )
    ),

    gs4pb_step(
      id = "me_gebv", title = "ME genomic prediction (GEBVs)",
      class = "compute_heavy", tab = "MEGP", cost_minutes = 15,
      params = list(
        p_enum("MEModel", "ME model.",
               choices = c("Main Effect (G+E)",
                           "Homogeneous Variance (G+E+GxE)",
                           "Heterogeneous Variance (G+E+GxEi)"),
               default = "Main Effect (G+E)", input_id = "MEModelEnvR"),
        p_enum("KMethod", "Genomic kinship kernel.",
               choices = c("Linear", "Gaussian"),
               default = "Linear", input_id = "GKernelMet_MEGP"),
        p_bool("fitEnvModels", "Include the enviromics kernel.",
               default = FALSE, input_id = "fitEnvCov_MEGP"),
        p_bool("reaction", "Include reaction-norm plus enviromics kernel.",
               default = FALSE, input_id = "reaction_MEGP"),
        p_str("factrVar", "Factor to mask when forming the prediction set.",
              default = NULL, input_id = "mskFactrVar"),
        p_str("maskFactrLev", "Level of that factor to mask.",
              default = NULL, input_id = "mskFactrLev"),
        p_num("maskProp", "Proportion of the level to mask.",
              default = 1, min = 0, max = 1, input_id = "mskProp"),
        p_int("nSampleReps", "Sampling replicates.",
              default = 1, min = 1, max = 100, input_id = "nMskSampReps"),
        p_enum("dimension_KE", "Environmental kernel dimension.",
               choices = c("q", "n"), default = NULL, input_id = "dimn_KE_MEGP"),
        p_num("bandwidth", "Gaussian kernel bandwidth.",
              default = 1, min = 0, max = 1, input_id = "bandWidth_MEGP"),
        p_num("quantil", "Gaussian kernel quantile.",
              default = 0.5, min = 0, max = 1, input_id = "quantile_MEGP"),
        p_str("LocME", "Location filter; 'All' means no subsetting.",
              default = "All", input_id = "LocationMEGP"),
        p_str("YrME", "Year filter; 'All' means no subsetting.",
              default = "All", input_id = "YearMEGP"),
        p_int("b_iter", "MCMC iterations.",
              default = 10000, min = 1000, max = 100000, input_id = "b_Iter_MEGP"),
        p_int("b_burnin", "MCMC burn-in iterations.",
              default = 2000, min = 100, max = 50000, input_id = "b_Burnin_MEGP"),
        p_int("b_thin", "MCMC thinning length.",
              default = 10, min = 1, max = 100, input_id = "b_Thin_MEGP"),
        p_num("b_tol", "Eigenvalue filtering tolerance.",
              default = 1e-10, min = 1e-20, max = 1, input_id = "b_Tol_MEGP"),
        p_num("b_R2", "Proportion of variance (R2).",
              default = 0.5, min = 0, max = 1, input_id = "b_R2_MEGP"),
        p_int("b_digits", "Digits to report.",
              default = 4, min = 0, max = 10, input_id = "b_Digits_MEGP")
      ),
      preconditions = list(
        need_fact("ME_NOT_MERGED", "me_data_ready",
                  "Genotype and ME phenotype data have not been merged.",
                  "Run the 'me_merge' step first."),
        precond("NO_MASK_FACTOR",
                function(params, ctx) !absent(params$factrVar),
                "No factor has been chosen to mask.",
                "Choose 'Factor to Mask' on the ME prediction tab."),
        precond("NO_MASK_LEVEL",
                function(params, ctx) !absent(params$maskFactrLev),
                "No level of the masking factor has been chosen.",
                "Choose 'Masked Factor Level' on the ME prediction tab."),
        precond("NO_ENV_KERNEL",
                function(params, ctx) {
                  wants <- isTRUE(params$fitEnvModels) || isTRUE(params$reaction)
                  !wants || isTRUE(ctx_get(ctx, "env_kernel_ready"))
                },
                "An enviromics kernel was requested but none has been computed.",
                "Build the environmental kernel on the 'Env. Kinship' tab, or clear those options.")
      )
    )
  )
  setNames(steps, vapply(steps, function(s) s$id, character(1)))
}

# ── Introspection helpers (used by the UI now, by tool schemas in Phase 3) ───

# Every step, with whether it could run right now and why not.
steps_status <- function(ctx, registry = gs4pb_registry()) {
  lapply(registry, function(s) {
    chk <- check_step(s$id, ctx, registry = registry)
    list(id = s$id, title = s$title, class = s$class, tab = s$tab,
         cost_minutes = s$cost_minutes, agent_runnable = s$agent_runnable,
         runnable = isTRUE(chk$ok),
         code = chk$code, reason = chk$reason, fix = chk$fix)
  })
}

# Parameter table for a step: declared default, current UI value, effective value.
step_param_table <- function(step_id, ctx, registry = gs4pb_registry()) {
  step <- registry[[step_id]]
  if (is.null(step)) return(NULL)
  eff <- resolve_step_params(step, ctx)
  do.call(rbind, lapply(names(step$params), function(nm) {
    spec <- step$params[[nm]]
    iid  <- param_input_id(spec, eff)
    data.frame(
      param    = nm,
      type     = spec$type,
      input_id = if (is.null(iid)) NA_character_ else iid,
      default  = if (is.null(spec$default)) NA_character_ else as.character(spec$default)[1],
      current  = {
        v <- if (is.null(iid)) NULL else ctx$input(iid)
        if (absent(v)) NA_character_ else as.character(v)[1]
      },
      effective = {
        v <- eff[[nm]]
        if (absent(v)) NA_character_ else as.character(v)[1]
      },
      stringsAsFactors = FALSE
    )
  }))
}
