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
  "env_kernel_ready",  # logical  — an enviromics KE matrix exists
  "pheno_se_loaded",   # logical  — a single-environment phenotype file is loaded
  "traits_se_selected",# integer  — how many SE traits are selected
  "se_data_ready",     # logical  — checkSTData(): merged and SE-shaped
  "mt_data_ready",     # logical  — checkMTData(): merged with >1 trait
  "ec_data_ready",     # logical  — enviromics covariates have been fetched
  "loc_coords_loaded", # logical  — a location-coordinates file is loaded
  "kin_qc_done",       # logical  — the Kinship tab's QC filter has been run
  "kin_table_ready",   # logical  — the genotype table the Kinship tab will filter exists
  "pc_table_ready"     # logical  — the genotype table PCA is set to analyse exists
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
  # A step whose executor reads a reactive that is not ready yet signals
  # shiny.silent.error, whose message is the empty string. Caught by a bare
  # `error =` handler that reported "could not be started: " with nothing after
  # the colon, which told nobody anything and halted the plan. The silent case
  # is "not ready", not a failure, so it gets its own handler and its own code.
  # It is listed first because shiny.silent.error inherits from error and
  # tryCatch takes the first matching handler.
  res <- tryCatch(step$run(chk$params, ctx),
                  shiny.silent.error = function(e)
                    step_fail(step_id, "NOT_READY",
                              paste0("The step's tab is still waiting on data: ",
                                     "a required input or an upstream result is ",
                                     "not available yet."),
                              "Open the step's tab, check its inputs, then run it again.",
                              chk$params),
                  error = function(e) {
                    msg <- conditionMessage(e)
                    step_fail(step_id, "RUN_ERROR",
                              if (nzchar(msg))
                                paste0("The step could not be started: ", msg)
                              else
                                paste0("The step could not be started and gave no ",
                                       "reason, which usually means a missing input ",
                                       "or an upstream result the tab needs."),
                              NULL, chk$params)
                  })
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

# Steps whose computation is a Shiny reactive over the tab's widgets cannot be
# given other values from outside: the filter / impute / merge chain reads
# input$MAF, input$imputeMet, ... directly, and the widgets are updated by the
# browser asynchronously. So such a step runs with what is on screen, and an
# override that differs from the screen is refused up front — with the fix
# (set_parameters first, then run) rather than silently ignored.
pc_params_on_screen <- function(param_specs) {
  precond("PARAMS_ON_SCREEN_ONLY",
          function(params, ctx) {
            for (spec in param_specs) {
              nm  <- spec$name
              iid <- param_input_id(spec, params)
              if (is.null(iid)) next
              cur <- ctx$input(iid)
              # Untouched widget vs declared default: both mean "the screen".
              if (absent(cur)) cur <- spec$default
              if (absent(cur) && absent(params[[nm]])) next
              if (!isTRUE(all.equal(as.character(cur), as.character(params[[nm]]))))
                return(paste0("Parameter '", nm, "' is ", params[[nm]],
                              " here but ", if (absent(cur)) "unset" else cur,
                              " on the tab; this step runs with the tab's values."))
            }
            TRUE
          },
          "This step reads its parameters from the tab, not from the request.",
          "Call set_parameters to put the values on the tab first, then run the step without overrides.")
}

pc_pheno_se <- need_fact(
  "NO_SE_PHENO", "pheno_se_loaded",
  "No single-environment phenotype file has been loaded.",
  "Upload phenotypes on the 'Phenotypic Data' tab."
)

# ── The registry ─────────────────────────────────────────────────────────────
# Genotype processing, the SE:ST / SE:MT / ME workflows, training-set
# optimisation, PCA, the G matrix and enviromics. Every step here is now
# executable except load_vcf, which needs the browser's own file chooser: it
# keeps its contract so the assistant can describe it, check it and send the
# user to the right tab, and is declared agent_runnable = FALSE so a plan that
# names it is turned down with that reason rather than "no executor".
gs4pb_registry <- function() {
  # Declared once and used both as kin_qc's parameters and as its
  # params-on-screen contract, so the two cannot drift apart. Seven widgets is
  # enough for a copy to go stale unnoticed.
  kin_qc_params <- list(
    p_enum("kinGenoSel", "Genotype table to QC-filter.",
           choices = c("Raw", "Filtered 1", "Filtered 2", "Imputed"),
           default = "Imputed", input_id = "kinGenoSel"),
    p_num("maf", "Minimum minor allele frequency.",
          default = 0.02, min = 0, max = 0.5, input_id = "kinMAF"),
    p_num("markerCallRate", "Maximum missing proportion for a marker.",
          default = 0.2, min = 0, max = 1, input_id = "kinMarkerCR"),
    p_num("indCallRate", "Maximum missing proportion for an individual.",
          default = 0.20, min = 0, max = 1, input_id = "kinIndCR"),
    p_num("heterozygosity", "Maximum observed heterozygosity.",
          default = 0.7, min = 0, max = 1, input_id = "kinHetero"),
    p_num("Fis", "Maximum absolute inbreeding coefficient.",
          default = 1, min = 0, max = 1, input_id = "kinFis"),
    p_bool("impute", "Impute the genotypes still missing after filtering.",
           default = TRUE, input_id = "kinImpute")
  )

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
      notes = "Runs with the values on the Filter tab; set them with set_parameters first.",
      preconditions = list(pc_vcf_loaded, pc_params_on_screen(list(
        p_num("siteMinCnt", "", input_id = "siteMinCnt", default = 0.80),
        p_num("MAF", "", input_id = "MAF", default = 0.02))))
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
      notes = "Runs with the values on the Filter tab; set them with set_parameters first.",
      preconditions = list(pc_vcf_loaded, pc_params_on_screen(list(
        p_num("minNotMissing", "", input_id = "minNotMissing", default = 0.9),
        p_bool("useFilt1", "", input_id = "setGenoFilt1Tas", default = FALSE))))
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
      notes = paste("Runs with the values on the Impute tab; set them with set_parameters",
                    "first. AlphaPlantImpute has its own panel (library build, run options)",
                    "and must be started by the user there."),
      preconditions = list(
        pc_vcf_loaded,
        precond("API_MANUAL",
                function(params, ctx) !identical(params$method, "AlphaPlantImpute"),
                "AlphaPlantImpute is run from its own panel, not by the assistant.",
                "Ask the user to run it on the 'Impute Genotypic Data' tab, or choose LDKNNI."),
        pc_params_on_screen(list(
          p_enum("method", "", choices = c("LDKNNI", "AlphaPlantImpute"), input_id = "imputeMet", default = "LDKNNI"),
          p_int("l", "", input_id = "l", default = 30),
          p_int("k", "", input_id = "kImpute", default = 10))))
    ),

    # -- SE workflow ----------------------------------------------------------

    gs4pb_step(
      id = "se_merge", title = "Merge genotypes with SE phenotypes",
      class = "compute_cheap", tab = "geno_pheno_merge_se", cost_minutes = 1,
      preconditions = list(
        pc_vcf_loaded, pc_pheno_se,
        precond("NO_SE_TRAITS",
                function(params, ctx) {
                  n <- ctx_get(ctx, "traits_se_selected")
                  !absent(n) && n >= 1
                },
                "No traits are selected for the SE workflow.",
                "Select at least one trait on the phenotype tab.")
      )
    ),

    gs4pb_step(
      id = "se_cv", title = "SE single-trait cross-validation (rrBLUP / BayesB / Bayes LASSO)",
      class = "compute_heavy", tab = "STCV", cost_minutes = 6,
      params = list(
        p_int("k", "Number of folds.", default = 2, min = 2, max = 10, input_id = "k"),
        p_int("nIter", "Repetitions of the k-fold cycle.", default = 2, min = 2, max = 10,
              input_id = "nIter")
      ),
      notes = "Runs one model set per selected trait; several traits means several fits.",
      preconditions = list(
        need_fact("SE_NOT_MERGED", "se_data_ready",
                  "Genotype and SE phenotype data have not been merged.",
                  "Run the 'se_merge' step first.")
      )
    ),

    gs4pb_step(
      id = "se_gebv", title = "SE single-trait genomic prediction (GEBVs)",
      class = "compute_heavy", tab = "STGP", cost_minutes = 6,
      params = list(
        p_enum("GPModelST", "Prediction model.",
               choices = c("rrBLUP (rrBLUP)", "rrBLUP (bWGR)", "BayesB (bWGR)", "BayesLASSO (bWGR)"),
               default = "rrBLUP (rrBLUP)", input_id = "GPModelST"),
        p_str("fixed", "Fixed-effect column, or 'NULL' for none.",
              default = "NULL", input_id = "fixed"),
        p_enum("TrainSet", "Training set to fit on.",
               choices = c("Complete Input Genotype Set", "Optimal Train Set from Step 3",
                           "Random Train Set from Step 3"),
               default = "Complete Input Genotype Set", input_id = "TrainSet")
      ),
      preconditions = list(
        need_fact("SE_NOT_MERGED", "se_data_ready",
                  "Genotype and SE phenotype data have not been merged.",
                  "Run the 'se_merge' step first."),
        # The training-set choice is read through reactives on the tab.
        pc_params_on_screen(list(
          p_enum("TrainSet", "", choices = c("Complete Input Genotype Set", "Optimal Train Set from Step 3",
                                              "Random Train Set from Step 3"),
                 input_id = "TrainSet", default = "Complete Input Genotype Set"),
          p_str("fixed", "", input_id = "fixed", default = "NULL")))
      )
    ),

    gs4pb_step(
      id = "mt_cv", title = "SE multi-trait cross-validation",
      class = "compute_heavy", tab = "MTCV", cost_minutes = 10,
      params = list(
        p_enum("mtCVMet", "CV scheme.", choices = c("CV1", "CV2"), default = "CV1",
               input_id = "mtCVMet"),
        p_int("k", "Number of folds.", default = 2, min = 2, max = 10, input_id = "kMT"),
        p_int("nIter", "Repetitions.", default = 2, min = 2, max = 10, input_id = "nIterMT"),
        p_enum("kinSource", "Kinship for kernel models: A.mat via rrBLUP, or the G matrix from the Kinship tab.",
               choices = c("amat", "gmat"), default = "amat", input_id = "mtCVKinSource"),
        p_int("b_iter", "MCMC iterations.", default = 5000, min = 1000, max = 100000, input_id = "b_Iter_MTCV"),
        p_int("b_burnin", "MCMC burn-in.", default = 1000, min = 100, max = 50000, input_id = "b_Burnin_MTCV"),
        p_int("b_thin", "MCMC thinning.", default = 10, min = 1, max = 100, input_id = "b_Thin_MTCV"),
        p_num("b_R2", "Prior proportion of variance due to genetic effects.",
              default = 0.5, min = 0, max = 1, input_id = "b_R2_MTCV"),
        p_int("b_digits", "Digits to report.", default = 4, min = 0, max = 10, input_id = "b_Digits_MTCV")
      ),
      preconditions = list(
        need_fact("MT_NOT_READY", "mt_data_ready",
                  "Multi-trait CV needs merged SE data with more than one trait selected.",
                  "Select two or more traits on the phenotype tab and run 'se_merge'.")
      )
    ),

    gs4pb_step(
      id = "mt_gebv", title = "SE multi-trait genomic prediction (GEBVs)",
      class = "compute_heavy", tab = "MTGP", cost_minutes = 8,
      params = list(
        p_enum("GPModelMT", "Multi-trait model.",
               choices = c("BRR (BGLR)", "RKHS (BGLR)", "Spike-Slab(BGLR)", "Mmer (Sommer)"),
               default = "BRR (BGLR)", input_id = "GPModelMT"),
        p_enum("TrainSet", "Training set to fit on.",
               choices = c("Complete Input Genotype Set", "Optimal Train Set from Step 3",
                           "Random Train Set from Step 3"),
               default = "Complete Input Genotype Set", input_id = "TrainSetMT"),
        p_enum("kinSource", "Kinship for kernel models.",
               choices = c("amat", "gmat"), default = "amat", input_id = "mtGPKinSource"),
        p_int("b_iter", "MCMC iterations.", default = 5000, min = 1000, max = 100000, input_id = "b_Iter_MTGP"),
        p_int("b_burnin", "MCMC burn-in.", default = 1000, min = 100, max = 50000, input_id = "b_Burnin_MTGP"),
        p_int("b_thin", "MCMC thinning.", default = 10, min = 1, max = 100, input_id = "b_Thin_MTGP"),
        p_num("b_R2", "Prior proportion of variance due to genetic effects.",
              default = 0.5, min = 0, max = 1, input_id = "b_R2_MTGP"),
        p_int("b_digits", "Digits to report.", default = 4, min = 0, max = 10, input_id = "b_Digits_MTGP")
      ),
      preconditions = list(
        need_fact("MT_NOT_READY", "mt_data_ready",
                  "Multi-trait prediction needs merged SE data with more than one trait selected.",
                  "Select two or more traits on the phenotype tab and run 'se_merge'."),
        pc_params_on_screen(list(
          p_enum("TrainSet", "", choices = c("Complete Input Genotype Set", "Optimal Train Set from Step 3",
                                              "Random Train Set from Step 3"),
                 input_id = "TrainSetMT", default = "Complete Input Genotype Set")))
      )
    ),

    # -- Training-set optimisation, PCA, kinship, enviromics -------------------

    gs4pb_step(
      id = "ts_optim", title = "Optimise the training population (STPGA)",
      class = "compute_heavy", tab = "optimize_training", cost_minutes = 10,
      params = list(
        p_int("noCandidates", "Candidate population size.", default = NULL, min = 2, input_id = "noCandidates"),
        p_int("noToSelect", "Training population size to select.", default = 100, min = 2, input_id = "noToSelect"),
        p_str("optCriteria", "Optimisation criterion (PEVMEAN2, CDMEAN2, ...).",
              default = "PEVMEAN2", input_id = "optCriteria")
      ),
      notes = paste("The candidate population is drawn by a reactive over the tab's",
                    "own widget, so this step runs with the values on screen; set",
                    "them with set_parameters first."),
      preconditions = list(
        # Either SE shape will do: the single-trait comparison for one trait,
        # the multi-trait one for several. This is what the tab's own
        # checkSEData() guard tested, with a reason attached.
        precond("SE_NOT_MERGED",
                function(params, ctx)
                  isTRUE(ctx_get(ctx, "se_data_ready")) ||
                  isTRUE(ctx_get(ctx, "mt_data_ready")),
                "Training-set optimisation needs merged SE data.",
                "Run the 'se_merge' step first."),
        precond("SELECT_EXCEEDS_CANDIDATES",
                function(params, ctx) {
                  if (absent(params$noCandidates) || absent(params$noToSelect))
                    return(TRUE)
                  if (params$noToSelect < params$noCandidates) return(TRUE)
                  paste0("The training population to select is ", params$noToSelect,
                         " but the candidate population is only ", params$noCandidates,
                         "; there would be nothing left to predict.")
                },
                "The training population must be smaller than the candidate population.",
                "Lower 'Training Population Size', or raise 'Candidate Population Size'."),
        pc_params_on_screen(list(
          p_int("noCandidates", "", input_id = "noCandidates", default = NULL),
          p_int("noToSelect", "", input_id = "noToSelect", default = 100),
          p_str("optCriteria", "", input_id = "optCriteria", default = "PEVMEAN2")))
      )
    ),

    gs4pb_step(
      id = "pc_analysis", title = "Principal component analysis of genotypes",
      class = "compute_cheap", tab = "pcaGeno", cost_minutes = 2,
      params = list(
        p_enum("pcGenoSel", "Genotype table to analyse.",
               choices = c("Raw", "Filtered 1", "Filtered 2", "Imputed"),
               default = "Imputed", input_id = "pcGenoSel"),
        p_int("nPCs", "Number of PCs to compute.", default = 2, min = 2, max = 20, input_id = "nPCsComp")
      ),
      notes = "Runs with the values on the PC Analysis tab; set them with set_parameters first.",
      preconditions = list(
        pc_vcf_loaded,
        # The tab analyses whichever table pcGenoSel names, and defaults to
        # "Imputed" — which does not exist until the impute step has run. Left
        # unchecked the observer's req() stops quietly and the step reports only
        # that something upstream was missing.
        need_fact("NO_PC_TABLE", "pc_table_ready",
                  "The genotype table selected for PC analysis has not been produced yet.",
                  "Pick a table that exists in 'Select Genotype Table', or run the step that makes it."),
        pc_params_on_screen(list(
          p_enum("pcGenoSel", "", choices = c("Raw", "Filtered 1", "Filtered 2", "Imputed"),
                 input_id = "pcGenoSel", default = "Imputed"),
          p_int("nPCs", "", input_id = "nPCsComp", default = 2)))
      )
    ),

    gs4pb_step(
      id = "kin_qc", title = "QC-filter markers for the kinship matrix",
      class = "compute_cheap", tab = "genoKinship", cost_minutes = 2,
      params = kin_qc_params,
      notes = paste("Step 1 of the Genomic Kinship tab. Produces the cleaned marker",
                    "matrix the G matrix is estimated from, so it is not an optional",
                    "extra: run it before 'gmat'. Runs with the values on the tab."),
      preconditions = list(
        pc_vcf_loaded,
        # Same shape as pc_analysis: the tab filters whichever table kinGenoSel
        # names, and defaults to "Imputed", which only exists after imputation.
        need_fact("NO_KIN_TABLE", "kin_table_ready",
                  "The genotype table selected for kinship QC has not been produced yet.",
                  "Pick a table that exists in 'Select Genotype Table', or run the step that makes it."),
        pc_params_on_screen(kin_qc_params)
      )
    ),

    gs4pb_step(
      id = "gmat", title = "Estimate the genomic relationship (G) matrix",
      class = "compute_cheap", tab = "genoKinship", cost_minutes = 2,
      params = list(
        p_enum("method", "G matrix method.",
               choices = c("VanRaden", "Yang", "Legarra", "Price"),
               default = "VanRaden", input_id = "kinGmethod")
      ),
      notes = paste("Runs with the method on the Kinship tab; set it with set_parameters",
                    "first. Re-estimating G discards any deduplicated or fine-tuned G."),
      preconditions = list(
        pc_vcf_loaded,
        # getGmat() is given kinQCResult()$M.clean, so QC filtering is not
        # optional — it is where the marker matrix comes from.
        need_fact("NO_KIN_QC", "kin_qc_done",
                  "The kinship QC filter has not been run, so there is no cleaned marker matrix.",
                  "Run the 'kin_qc' step first."),
        pc_params_on_screen(list(
          p_enum("method", "", choices = c("VanRaden", "Yang", "Legarra", "Price"),
                 input_id = "kinGmethod", default = "VanRaden")))
      )
    ),

    gs4pb_step(
      id = "ec_fetch", title = "Fetch environmental covariates (NASA POWER)",
      class = "external", tab = "EnvrData", cost_minutes = 3,
      notes = paste("Downloads weather data for the uploaded location coordinates.",
                    "It leaves the machine, so it is confirmed with the user at every",
                    "autonomy level and cannot be part of a plan: run it on its own",
                    "first, then plan the steps that follow. The date range comes from",
                    "the two date pickers on the tab, which the assistant cannot set —",
                    "ask the user to choose them."),
      preconditions = list(
        need_fact("NO_LOC_COORDS", "loc_coords_loaded",
                  "No location-coordinates file has been uploaded.",
                  "Upload the coordinates CSV on the 'Enviromics Data' tab."),
        # Both pickers default to today, so an untouched tab would fetch a single
        # day for every location — a request to NASA POWER that costs real time
        # and returns nothing a kernel can use.
        precond("BAD_DATE_RANGE",
                function(params, ctx) {
                  from <- ctx$input("startDate"); to <- ctx$input("endDate")
                  if (absent(from) || absent(to)) return(TRUE)
                  from <- as.Date(from); to <- as.Date(to)
                  if (is.na(from) || is.na(to)) return(TRUE)
                  if (to > from) return(TRUE)
                  paste0("The weather window starts on ", from, " and ends on ", to,
                         ", so there is no growing season to download.")
                },
                "The end date is not after the start date.",
                "Set the start and end dates on the 'Enviromics Data' tab to span the season.")
      )
    ),

    gs4pb_step(
      id = "env_kernel", title = "Build the environmental kinship (KE) matrix",
      class = "compute_cheap", tab = "EnvK", cost_minutes = 1,
      params = list(
        p_enum("processWth", "EC variables to use.", choices = c("raw", "processed", "both"),
               default = "raw", input_id = "processWth"),
        p_bool("GaussKE", "Use a Gaussian kernel.", default = FALSE, input_id = "GaussKE")
      ),
      notes = "Runs with the values on the Env. Kinship tab; set them with set_parameters first.",
      preconditions = list(
        need_fact("NO_EC_DATA", "ec_data_ready",
                  "No environmental covariates have been fetched yet.",
                  "Run 'ec_fetch' first."),
        pc_params_on_screen(list(
          p_enum("processWth", "", choices = c("raw", "processed", "both"),
                 input_id = "processWth", default = "raw"),
          p_bool("GaussKE", "", input_id = "GaussKE", default = FALSE)))
      )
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
      class = "compute_heavy", tab = "MECV", cost_minutes = 45,
      # Calibrated on a real run (2026-09-21, Docker): 1183 genotypes x 494 markers,
      # k=2, 2 reps, three BGGE models at the default 10,000 MCMC iterations took
      # 52 minutes. The earlier 12 was a guess and made plan budgets meaningless.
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
      class = "compute_heavy", tab = "MEGP", cost_minutes = 25,
      # Calibrated 2026-09-21 (Docker, 1183 x 494, main-effect model, one masked
      # location, default MCMC): 26 minutes.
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
        # Demo defaults, matching the ME GP tab. Kept in step with app.R on
        # purpose: describe_step reports this number, so a stale 10000 here
        # would have the assistant telling the user the run is well sampled
        # while the widget it actually reads says 1000.
        p_int("b_iter",
              paste("MCMC iterations. DEMO DEFAULT 1000 — enough to show the",
                    "output, not to trust it. Raise to 10000 (with b_burnin",
                    "2000) for any run whose numbers will be used; expect the",
                    "runtime to rise roughly in proportion."),
              default = 1000, min = 1000, max = 100000, input_id = "b_Iter_MEGP"),
        p_int("b_burnin",
              paste("MCMC burn-in iterations. DEMO DEFAULT 100, which is only",
                    "10% of 1000 iterations and below the 20% rule. Raise to",
                    "2000 alongside b_iter 10000 for a real run."),
              default = 100, min = 100, max = 50000, input_id = "b_Burnin_MEGP"),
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
