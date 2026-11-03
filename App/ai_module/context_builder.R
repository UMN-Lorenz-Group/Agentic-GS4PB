# context_builder.R — Formats pipeline state as text block for AI context

# ── Table capping ────────────────────────────────────────────────────────────
# This context is prepended to EVERY user turn and ellmer retains the whole
# conversation, so each rendered table is paid for once as a cache write and
# then carried in history for the rest of the session. An uncapped table from a
# large run therefore costs far more than the single copy it looks like, and
# eats the context window that the pipeline results themselves need.
#
# Caps are deliberately generous — they exist to bound a pathological run, not
# to trim normal ones. When a table is truncated the reader is told how much was
# dropped and where the complete file lives, so nothing silently disappears.
cap_table <- function(txt, max_lines, what, full_path = NULL) {
  if (!is.character(txt) || length(txt) <= max_lines) return(txt)
  omitted <- length(txt) - max_lines
  c(
    utils::head(txt, max_lines),
    paste0("... [", omitted, " further line(s) of ", what,
           " omitted to bound context size",
           if (!is.null(full_path) && nzchar(full_path))
             paste0("; the complete table is saved at ", full_path) else "",
           "]")
  )
}

buildPipelineContext <- function(ps) {
  lines <- c(
    "=== GS4PB PIPELINE STATE ===",
    paste0("Current stage: ", ps$current_stage),
    paste0("Workflow selected: ", if (!is.null(ps$workflow_selected)) ps$workflow_selected else "not yet selected"),
    paste0("Last updated:  ", format(ps$last_updated, "%Y-%m-%d %H:%M:%S")),
    if (!is.null(ps$output_dir)) paste0("Output directory: ", ps$output_dir) else "Output directory: not set",
    ""
  )

  # ── Agent state ────────────────────────────────────────────────────────────
  # What the assistant may do, what it has asked for, and what has happened.
  # Cheap (a few lines) and it saves a tool call per turn: the model should
  # not have to call get_autonomy to know whether run_step will be refused,
  # nor re-propose a step whose card is already on screen.
  lvl <- ps$autonomy_level
  if (!is.null(lvl) && exists("GS4PB_AUTONOMY_LABELS") && lvl %in% names(GS4PB_AUTONOMY_LABELS)) {
    lines <- c(lines,
      paste0("Assistant autonomy: ", GS4PB_AUTONOMY_LABELS[[lvl]], ". ",
             GS4PB_AUTONOMY_DESCRIPTIONS[[lvl]]),
      "")
  }
  if (!is.null(ps$proposals) && exists("proposal_context_lines")) {
    pl <- tryCatch(proposal_context_lines(ps$proposals()), error = function(e) character(0))
    if (length(pl))
      lines <- c(lines, "--- Proposals awaiting the user's decision ---",
                 "Do not call run_step again for these; wait for the approval event.",
                 pl, "")
  }
  if (!is.null(ps$plan) && exists("plan_context_lines")) {
    pl <- tryCatch(plan_context_lines(ps$plan()), error = function(e) character(0))
    if (length(pl)) lines <- c(lines, "--- Multi-step plan ---", pl, "")
  }
  if (!is.null(ps$run_log) && exists("rl_context_lines")) {
    rl <- tryCatch(rl_context_lines(ps$run_log, 8L), error = function(e) character(0))
    if (length(rl))
      lines <- c(lines, "--- Recent actions (run log, oldest first) ---", rl, "")
  }

  # Genotype processing (shared by both workflows)
  if (!is.null(ps$vcf_stats) && nchar(ps$vcf_stats) > 0) {
    lines <- c(lines, "--- VCF / Genotype Stats ---", ps$vcf_stats, "")
  }
  if (!is.null(ps$filt1_stats) && nchar(ps$filt1_stats) > 0) {
    lines <- c(lines, "--- Filter 1 Stats (marker-level) ---", ps$filt1_stats, "")
  }
  if (!is.null(ps$filt2_stats) && nchar(ps$filt2_stats) > 0) {
    lines <- c(lines, "--- Filter 2 Stats (individual-level) ---", ps$filt2_stats, "")
  }
  if (!is.null(ps$impute_stats) && nchar(ps$impute_stats) > 0) {
    lines <- c(lines, "--- Imputation Stats ---", ps$impute_stats, "")
  }

  # AlphaPlantImpute run detail. Stated explicitly because these are the facts
  # the assistant previously had to guess at -- most damagingly which imputation
  # mode ran, where it reported pedigree-based imputation on runs that had no
  # founders file.
  if (!is.null(ps$api_lib_source) || !is.null(ps$api_impute_mode) ||
      !is.null(ps$api_build_params) || !is.null(ps$api_impute_params)) {
    lines <- c(lines, "--- AlphaPlantImpute: How This Run Was Configured ---",
      "Describe this run from the facts below. Do NOT infer the imputation mode",
      "or any parameter from general knowledge of AlphaPlantImpute -- if a value",
      "is not stated here, say it is not recorded rather than assuming it.")
    if (!is.null(ps$api_lib_source))
      lines <- c(lines, paste0("Haplotype library: ", ps$api_lib_source))
    if (!is.null(ps$api_build_params))
      lines <- c(lines, "Library build settings:", paste0("  ", ps$api_build_params))
    if (!is.null(ps$api_impute_mode))
      lines <- c(lines, paste0("Imputation mode: ", ps$api_impute_mode))
    # Whether -overwrite was set decides how to read any comparison of imputed
    # against input genotypes, so it is stated rather than left to inference.
    if (!is.null(ps$api_impute_params))
      lines <- c(lines, "Imputation settings:", paste0("  ", ps$api_impute_params))
    lines <- c(lines, "")
  }
  # Logs carry a "RUNNING —" prefix while a step is still going, so the header
  # says so too: a partial log read as a finished one would make the assistant
  # report a completed imputation that is still in progress.
  if (!is.null(ps$api_build_status) && nchar(paste(ps$api_build_status, collapse = "")) > 0) {
    running <- any(grepl("^RUNNING", ps$api_build_status))
    lines <- c(lines,
      paste0("--- AlphaPlantImpute: Library Build Log ",
             if (running) "(STILL RUNNING — not finished) ---" else "(finished) ---"),
      ps$api_build_status, "")
  }
  if (!is.null(ps$api_impute_status) && nchar(paste(ps$api_impute_status, collapse = "")) > 0) {
    running <- any(grepl("^RUNNING", ps$api_impute_status))
    lines <- c(lines,
      paste0("--- AlphaPlantImpute: Imputation Log ",
             if (running) "(STILL RUNNING — not finished) ---" else "(finished) ---"),
      ps$api_impute_status, "")
  }

  # Phenotypes. Stated before anything that consumes them, because "is there a
  # phenotype file?" is the question the assistant has to answer before it can
  # plan a merge, and it previously had nothing here to answer it with.
  if (!is.null(ps$pheno_se_stats)) {
    lines <- c(lines, "--- [SE] Phenotype Data Loaded ---", ps$pheno_se_stats, "")
    if (!is.null(ps$traits_se_stats) && nzchar(paste(ps$traits_se_stats, collapse = "")))
      lines <- c(lines, "Selected trait summaries:", ps$traits_se_stats, "")
  }
  if (!is.null(ps$pheno_me_stats)) {
    lines <- c(lines, "--- [ME] Phenotype Data Loaded ---", ps$pheno_me_stats, "")
    if (!is.null(ps$traits_me_stats) && nzchar(paste(ps$traits_me_stats, collapse = "")))
      lines <- c(lines, "Selected trait summaries:", ps$traits_me_stats, "")
  }
  if (is.null(ps$pheno_se_stats) && is.null(ps$pheno_me_stats)) {
    lines <- c(lines,
      "--- Phenotype Data ---",
      paste("No phenotype file has been uploaded yet. The user uploads it on the",
            "Upload Data tab; the assistant cannot do this, as the file chooser",
            "belongs to the browser."),
      "")
  }

  # Training-population optimisation
  if (!is.null(ps$ts_opt_results) || !is.null(ps$ts_opt_params)) {
    lines <- c(lines, "--- [SE] Training Population Optimisation ---")
    if (!is.null(ps$ts_opt_params))
      lines <- c(lines, "Settings used:", paste0("  ", ps$ts_opt_params), "")
    if (!is.null(ps$ts_opt_results))
      lines <- c(lines, ps$ts_opt_results, "")
  }
  if (!is.null(ps$pc_results) && nchar(ps$pc_results) > 0) {
    lines <- c(lines, "--- [Optional] PC Analysis Results ---", ps$pc_results, "")
  }
  if (!is.null(ps$gmat_results) && nchar(ps$gmat_results) > 0) {
    lines <- c(lines, "--- [Optional] Genomic Kinship (G Matrix) Results ---", ps$gmat_results, "")
  }
  if (!is.null(ps$gmat_tune_results) && nchar(ps$gmat_tune_results) > 0) {
    lines <- c(lines, "--- [Optional] G Matrix Fine-tuning Results ---", ps$gmat_tune_results, "")
  }
  if (!is.null(ps$ec_data_summary) && nchar(ps$ec_data_summary) > 0) {
    lines <- c(lines, "--- [Optional] Enviromics — EC Data Summary (NASA POWER) ---", ps$ec_data_summary, "")
  }
  if (!is.null(ps$envk_results) && nchar(ps$envk_results) > 0) {
    lines <- c(lines, "--- [Optional] Enviromics — Environmental Kinship Matrix (KE) ---", ps$envk_results, "")
  }

  # Single-environment workflow
  if (!is.null(ps$se_merge_stats) && nchar(ps$se_merge_stats) > 0) {
    lines <- c(lines, "--- [SE] Merge Stats (Geno+Pheno) ---", ps$se_merge_stats, "")
  }
  if (!is.null(ps$se_cv_results)) {
    se_scheme_lbl <- if (!is.null(ps$se_cv_scheme)) paste0(" | Model: ", ps$se_cv_scheme) else ""
    lines <- c(lines, paste0("--- [SE: Single-Trait CV] Cross-Validation Results (Predictive Ability", se_scheme_lbl, ") ---"))
    cv_txt <- if (is.character(ps$se_cv_results)) ps$se_cv_results else
      tryCatch(capture.output(print(as.data.frame(ps$se_cv_results))),
               error = function(e) "(could not format SE:ST CV results)")
    lines <- c(lines, cap_table(cv_txt, 60, "SE:ST CV results"), "")
  }
  if (!is.null(ps$mt_cv_results)) {
    mt_scheme_lbl <- if (!is.null(ps$mt_cv_scheme)) paste0(" | Scheme: ", ps$mt_cv_scheme) else ""
    lines <- c(lines, paste0("--- [SE: Multi-Trait CV] Cross-Validation Results", mt_scheme_lbl, " ---"))
    cv_txt <- if (is.character(ps$mt_cv_results)) ps$mt_cv_results else
      tryCatch(capture.output(print(as.data.frame(ps$mt_cv_results))),
               error = function(e) "(could not format SE:MT CV results)")
    lines <- c(lines, cap_table(cv_txt, 60, "SE:MT CV results"), "")
  }
  if (!is.null(ps$se_gebv_results)) {
    lines <- c(lines, "--- [SE:ST] Top GEBV Predictions (Single-Trait GP) ---")
    gv_txt <- if (is.character(ps$se_gebv_results)) ps$se_gebv_results else
      tryCatch(capture.output(print(head(as.data.frame(ps$se_gebv_results), 20))),
               error = function(e) "(could not format SE:ST GEBV results)")
    lines <- c(lines, gv_txt, "")
  }
  if (!is.null(ps$se_mt_gebv_results)) {
    lines <- c(lines, "--- [SE:MT] Top GEBV Predictions (Multi-Trait GP) ---")
    gv_txt <- if (is.character(ps$se_mt_gebv_results)) ps$se_mt_gebv_results else
      tryCatch(capture.output(print(head(as.data.frame(ps$se_mt_gebv_results), 20))),
               error = function(e) "(could not format SE:MT GEBV results)")
    lines <- c(lines, gv_txt, "")
  }

  # Multi-environment workflow
  if (!is.null(ps$me_merge_stats) && nchar(ps$me_merge_stats) > 0) {
    lines <- c(lines, "--- [ME] Merge Stats (Geno+Pheno) ---", ps$me_merge_stats, "")
  }
  if (!is.null(ps$me_cv_results)) {
    me_scheme_lbl <- if (!is.null(ps$me_cv_scheme)) paste0(" | Scheme: ", ps$me_cv_scheme) else ""
    lines <- c(lines, paste0("--- [ME: CV] Cross-Validation Results", me_scheme_lbl, " ---"))
    cv_txt <- if (is.character(ps$me_cv_results)) ps$me_cv_results else
      tryCatch(capture.output(print(as.data.frame(ps$me_cv_results))),
               error = function(e) "(could not format ME CV results)")
    lines <- c(lines, cap_table(cv_txt, 60, "ME CV results"), "")
  }
  if (!is.null(ps$me_cv_var_long) && nchar(paste(ps$me_cv_var_long, collapse="")) > 0) {
    lines <- c(lines,
      "--- [ME: CV] Variance Components (mean across folds/replicates; pct = % of total variance per model) ---",
      cap_table(
        if (is.character(ps$me_cv_var_long)) ps$me_cv_var_long else
          tryCatch(capture.output(print(as.data.frame(ps$me_cv_var_long))),
                   error = function(e) "(could not format ME CV variance components)"),
        120, "ME CV variance components"),
      "")
  }

  # ME genomic prediction. ME CV and ME GP are driven by separate input sets
  # (*_MECV vs *_MEGP), so the CV block above does NOT necessarily describe the
  # run that produced these predictions. The scenario is stated first so that
  # relationship is unambiguous.
  if (!is.null(ps$me_gp_scenario)) {
    lines <- c(lines,
      "--- [ME: GP] Prediction Scenario (settings used for THIS prediction run) ---",
      "NOTE: ME cross-validation is a SEPARATE run with its own settings. Do not",
      "assume the ME CV results above describe this prediction run. Compare the",
      "scenario below with the CV scheme before quoting any CV accuracy for these",
      "predictions, and say so plainly if the two runs are not comparable.",
      ps$me_gp_scenario, "")
  }

  if (!is.null(ps$me_gebv_results)) {
    lines <- c(lines,
      "--- [ME: GP] Complete Prediction Table (all models fitted this run) ---",
      "This is the full table the user sees, with observed and predicted columns",
      "per trait and model, named <Trait>Obs-<Model> / <Trait>Pred-<Model>. The",
      "user's on-screen view shows one model at a time, selected from the model",
      "dropdown; every model is included here.")
    gv_txt <- if (is.character(ps$me_gebv_results)) ps$me_gebv_results else
      tryCatch(capture.output(print(as.data.frame(ps$me_gebv_results))),
               error = function(e) "(could not format ME GEBV results)")
    # Deliberately generous: this table is uncapped by design so the assistant
    # sees every model rather than a 20-row slice. The ceiling only stops a
    # very large run from crowding out the rest of the state, and points at the
    # saved file when it bites.
    lines <- c(lines, cap_table(gv_txt, 300, "the ME prediction table",
                                ps$me_gp_table_path), "")
  }

  if (!is.null(ps$me_gp_table_path) || !is.null(ps$me_gp_plots)) {
    lines <- c(lines, "--- [ME: GP] Saved Output ---")
    if (!is.null(ps$me_gp_table_path)) {
      lines <- c(lines, paste0("Combined prediction table: ", ps$me_gp_table_path))
    }
    if (!is.null(ps$me_gp_plots) && length(ps$me_gp_plots)) {
      lines <- c(lines,
        paste0("Predictive-ability plots for this run (one per model, ",
               length(ps$me_gp_plots), " total):"),
        paste0("  ", ps$me_gp_plots),
        "Each plot is observed vs. predicted per line, averaged across locations,",
        "with percentile grid lines. The model name is in the filename.")
    }
    if (!is.null(ps$me_gp_current_plot)) {
      lines <- c(lines, paste0(
        "The plot currently displayed to the user is the one for model ",
        if (!is.null(ps$me_gp_current_model)) ps$me_gp_current_model else "(unknown)",
        ". If an image is attached to this message, that image IS this plot -- ",
        "read it directly rather than speculating about what it shows."))
    }
    lines <- c(lines, "")
  }

  # Parameters
  params <- c()
  if (!is.null(ps$maf_threshold))   params <- c(params, paste0("MAF threshold: ", ps$maf_threshold))
  if (!is.null(ps$min_not_missing))  params <- c(params, paste0("Min non-missing: ", ps$min_not_missing))
  if (!is.null(ps$impute_method))    params <- c(params, paste0("Imputation method: ", ps$impute_method))
  if (!is.null(ps$cv_k))             params <- c(params, paste0("CV folds: ", ps$cv_k))
  if (!is.null(ps$cv_niter))         params <- c(params, paste0("CV iterations: ", ps$cv_niter))
  if (!is.null(ps$gp_model))         params <- c(params, paste0("GP model: ", ps$gp_model))
  if (!is.null(ps$se_cv_scheme))     params <- c(params, paste0("SE:ST CV model: ", ps$se_cv_scheme))
  if (!is.null(ps$me_cv_scheme))     params <- c(params, paste0("ME CV scheme: ", ps$me_cv_scheme))
  if (!is.null(ps$mt_cv_scheme))     params <- c(params, paste0("SE:MT CV scheme: ", ps$mt_cv_scheme))
  if (!is.null(ps$traits_selected))  params <- c(params, paste0("Traits: ", paste(ps$traits_selected, collapse=", ")))
  if (length(params) > 0) {
    lines <- c(lines, "--- Parameters ---", params, "")
  }

  if (!is.null(ps$output_dir)) {
    lines <- c(lines,
      "--- Output Files ---",
      paste0("All result tables, plots, and the session log file are saved in: ", ps$output_dir),
      paste0("Files include: CV result tables (.csv); SE:ST and SE:MT GP output tables ",
             "(.csv); the ME combined prediction table (.csv) plus its predictive-ability ",
             "plots (.png) in a timestamped ME_GP_Plots_* subfolder; interactive GP plots ",
             "(.html); and the session log (.txt). Only mention a file when the state above ",
             "shows the step that writes it has actually run."),
      ""
    )
  }

  lines <- c(lines, "=== END PIPELINE STATE ===")
  paste(lines, collapse = "\n")
}
