# pipeline_state.R — Pipeline state reactiveValues + JSON writer

makePipelineState <- function() {
  reactiveValues(
    current_stage     = "not_started",
    workflow_selected = NULL,   # "SE", "ME", or NULL if not yet selected
    output_dir        = NULL,
    vcf_stats        = NULL,
    filt1_stats      = NULL,
    filt2_stats      = NULL,
    impute_stats     = NULL,
    # AlphaPlantImpute (API) run detail. Without these the assistant knew only
    # that imputation happened, not how — and filled the gap by guessing, e.g.
    # reporting pedigree-based imputation when no founders file was supplied.
    api_build_params  = NULL,  # haplotype-library build settings actually used
    api_build_status  = NULL,  # AlphaPlantImpute2 build log
    api_lib_source    = NULL,  # library built in-app vs uploaded .phase
    api_impute_mode   = NULL,  # population-based vs pedigree-based, and why
    api_impute_params = NULL,  # flags actually passed to -impute, incl. -overwrite
    api_impute_status = NULL,  # AlphaPlantImpute2 imputation log
    # Genetic Data Analysis (optional)
    pc_results       = NULL,   # summary string from PC Analysis
    gmat_results     = NULL,   # summary string from Genomic Kinship G matrix
    gmat_tune_results = NULL,  # summary string from G matrix fine-tuning (blend/bend)
    # Enviromics Analysis (optional / standalone)
    ec_data_summary  = NULL,   # summary string from downloaded NASA POWER EC data table
    envk_results     = NULL,   # summary string from environmental kinship matrix (KE)
    # Training-population optimisation (SE workflow, optional but consequential:
    # it decides which lines are phenotyped). Previously absent from the state
    # entirely, so the assistant could not say whether optimisation had been run,
    # with what settings, or whether it beat a random set.
    ts_opt_params  = NULL,   # candidate/training sizes, criterion, GA settings
    ts_opt_results = NULL,   # predictive ability: optimal vs random set
    ts_opt_status  = NULL,   # optimisation log
    # The uploaded phenotype file. Previously nothing here recorded that one
    # existed: the summaries were held in reactiveVals written from a hidden
    # output, and traits_selected was only filled in after SE:ST CV had run. So
    # the assistant was told about the genotypes and nothing about the
    # phenotypes, and said so.
    pheno_se_stats   = NULL,   # file, size, ID/strain columns, trait columns
    pheno_me_stats   = NULL,
    traits_se_stats  = NULL,   # per-trait summary of the selected traits
    traits_me_stats  = NULL,
    # Single-environment workflow
    se_merge_stats   = NULL,
    se_cv_results    = NULL,
    se_gebv_results  = NULL,
    # Multi-environment workflow
    me_merge_stats   = NULL,
    me_cv_results    = NULL,
    me_cv_var_long   = NULL,   # variance component summary from var_long
    me_gebv_results  = NULL,   # COMPLETE combined prediction table (all models)
    # ME genomic prediction run context. ME CV and ME GP have separate input
    # sets (*_MECV vs *_MEGP), so a GP run is NOT necessarily described by the
    # CV results on screen. These record what actually produced the predictions.
    me_gp_scenario   = NULL,   # the *_MEGP parameters used for this prediction run
    me_gp_models     = NULL,   # model labels for this run, from getMEModelLabels()
    me_gp_table_path = NULL,   # combined prediction table written to the results folder
    me_gp_plot_dir   = NULL,   # per-run subfolder holding this run's plots
    me_gp_plots      = NULL,   # one predictive-ability PNG per model, in model order
    me_gp_current_plot  = NULL, # the PNG for the model currently on screen
    me_gp_current_model = NULL, # label of the model currently on screen
    last_auto_plot      = NULL, # last plot auto-attached to a chat turn
    # Multi-trait workflow (single-environment)
    mt_cv_results      = NULL,
    mt_cv_scheme       = NULL,
    se_mt_gebv_results = NULL,
    # Parameters
    maf_threshold    = NULL,
    min_not_missing  = NULL,
    impute_method    = NULL,
    cv_k             = NULL,
    cv_niter         = NULL,
    gp_model         = NULL,
    se_cv_scheme     = NULL,
    me_cv_scheme     = NULL,
    traits_selected  = NULL,
    # Last refused step, from the action registry: list(step, code, reason, fix, at).
    # Previously a blocked step wrote a sentence into a temp file and nothing else,
    # so neither the assistant nor the MCP state could tell a refusal from a run
    # that simply produced no output.
    last_step_error  = NULL,
    last_updated     = Sys.time()
  )
}

# `steps` is an optional steps_status() list from the action registry (app.R
# supplies it; it needs the live ctx), so an MCP client can see what could run.
writePipelineStateJSON <- function(ps, path, steps = NULL) {
  fmt_vec <- function(x) {
    if (is.null(x)) return(NULL)
    if (is.character(x) && length(x) > 1) paste(x, collapse = "\n") else x
  }
  state <- list(
    agent             = agentStateForJSON(ps, steps),
    current_stage     = ps$current_stage,
    workflow_selected = ps$workflow_selected,
    output_dir        = ps$output_dir,
    last_updated     = format(ps$last_updated, "%Y-%m-%d %H:%M:%S"),
    vcf_stats        = ps$vcf_stats,
    filt1_stats      = ps$filt1_stats,
    filt2_stats      = ps$filt2_stats,
    impute_stats     = ps$impute_stats,
    api_build_params  = fmt_vec(ps$api_build_params),
    api_build_status  = fmt_vec(ps$api_build_status),
    api_lib_source    = ps$api_lib_source,
    api_impute_mode   = ps$api_impute_mode,
    api_impute_params = ps$api_impute_params,
    api_impute_status = fmt_vec(ps$api_impute_status),
    ts_opt_params     = fmt_vec(ps$ts_opt_params),
    ts_opt_results    = fmt_vec(ps$ts_opt_results),
    ts_opt_status     = fmt_vec(ps$ts_opt_status),
    pc_results        = fmt_vec(ps$pc_results),
    gmat_results      = fmt_vec(ps$gmat_results),
    gmat_tune_results = fmt_vec(ps$gmat_tune_results),
    ec_data_summary   = fmt_vec(ps$ec_data_summary),
    envk_results      = fmt_vec(ps$envk_results),
    pheno_se_stats   = fmt_vec(ps$pheno_se_stats),
    pheno_me_stats   = fmt_vec(ps$pheno_me_stats),
    traits_se_stats  = fmt_vec(ps$traits_se_stats),
    traits_me_stats  = fmt_vec(ps$traits_me_stats),
    se_merge_stats   = ps$se_merge_stats,
    me_merge_stats   = ps$me_merge_stats,
    maf_threshold    = ps$maf_threshold,
    min_not_missing  = ps$min_not_missing,
    impute_method    = ps$impute_method,
    cv_k             = ps$cv_k,
    cv_niter         = ps$cv_niter,
    gp_model         = ps$gp_model,
    se_cv_scheme     = ps$se_cv_scheme,
    me_cv_scheme     = ps$me_cv_scheme,
    traits_selected  = ps$traits_selected,
    last_step_error  = ps$last_step_error,
    se_cv_results    = fmt_vec(ps$se_cv_results),
    me_cv_results    = fmt_vec(ps$me_cv_results),
    me_cv_var_long   = fmt_vec(ps$me_cv_var_long),
    mt_cv_results      = fmt_vec(ps$mt_cv_results),
    mt_cv_scheme       = ps$mt_cv_scheme,
    se_gebv_results    = fmt_vec(ps$se_gebv_results),
    se_mt_gebv_results = fmt_vec(ps$se_mt_gebv_results),
    me_gebv_results    = fmt_vec(ps$me_gebv_results)
  )
  jsonlite::write_json(state, path, auto_unbox = TRUE, null = "null")
}

# ── Agentic layer, for the MCP server ────────────────────────────────────────
# Autonomy level, the current plan, pending L2 proposals, the tail of the run
# log and (when given) which steps could run right now. Every reader is
# defensive: the fields exist only once initSharedChat() has run, and the
# helper functions (plans.R, approvals.R, run_log.R) only when sourced.
agentStateForJSON <- function(ps, steps = NULL, log_tail = 40L) {
  rv <- function(x) if (is.function(x)) tryCatch(shiny::isolate(x()), error = function(e) NULL) else x
  has <- function(f) exists(f, mode = "function")

  plan <- rv(ps$plan)
  plan_json <- if (is.null(plan)) NULL else list(
    id = plan$id, status = plan$status, goal = plan$goal, current_step = plan$current,
    steps = lapply(plan$steps, function(s) list(
      index = s$index, step = s$step_id, status = s$status,
      checkpoint_after = isTRUE(s$checkpoint_after), ticket = s$ticket,
      retries = s$retries %||% 0L, message = s$message)),
    code = plan$code, reason = plan$reason)

  props <- rv(ps$proposals)
  pending <- if (is.null(props) || !has("prop_pending")) list() else
    lapply(unname(prop_pending(props)), function(p) list(
      id = p$id, step = p$step_id, class = p$class, cost_minutes = p$cost_minutes,
      overrides = p$overrides, created_at = format(p$created_at, "%Y-%m-%d %H:%M:%S")))

  log <- ps$run_log
  log_json <- if (is.null(log) || !has("rl_entries")) list() else
    lapply(rl_entries(log, log_tail), function(e) list(
      seq = e$seq, at = format(e$at, "%Y-%m-%d %H:%M:%S"), kind = e$kind, what = rl_describe(e)))

  steps_json <- if (is.null(steps)) NULL else
    lapply(unname(steps), function(s) list(
      id = s$id, title = s$title, class = s$class, tab = s$tab,
      estimated_minutes = s$cost_minutes, runnable = isTRUE(s$runnable),
      blocked_because = s$reason, how_to_unblock = s$fix))

  list(
    autonomy_level      = ps$autonomy_level,
    plan                = plan_json,
    pending_proposals   = pending,
    run_log             = log_json,
    steps               = steps_json,
    compute_minutes_used = ps$compute_minutes_used
  )
}

`%||%` <- function(a, b) if (is.null(a)) b else a
