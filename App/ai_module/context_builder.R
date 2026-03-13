# context_builder.R — Formats pipeline state as text block for AI context

buildPipelineContext <- function(ps) {
  lines <- c(
    "=== GS4PB PIPELINE STATE ===",
    paste0("Current stage: ", ps$current_stage),
    paste0("Last updated:  ", format(ps$last_updated, "%Y-%m-%d %H:%M:%S")),
    ""
  )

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

  # Single-environment workflow
  if (!is.null(ps$se_merge_stats) && nchar(ps$se_merge_stats) > 0) {
    lines <- c(lines, "--- [Single-Env] Merge Stats (Geno+Pheno) ---", ps$se_merge_stats, "")
  }
  if (!is.null(ps$se_cv_results)) {
    lines <- c(lines, "--- [Single-Env] Cross-Validation Results (Predictive Ability) ---")
    cv_txt <- if (is.character(ps$se_cv_results)) ps$se_cv_results else
      tryCatch(capture.output(print(as.data.frame(ps$se_cv_results))),
               error = function(e) "(could not format SE CV results)")
    lines <- c(lines, cv_txt, "")
  }
  if (!is.null(ps$se_gebv_results)) {
    lines <- c(lines, "--- [Single-Env] Top GEBV Predictions ---")
    gv_txt <- if (is.character(ps$se_gebv_results)) ps$se_gebv_results else
      tryCatch(capture.output(print(head(as.data.frame(ps$se_gebv_results), 20))),
               error = function(e) "(could not format SE GEBV results)")
    lines <- c(lines, gv_txt, "")
  }

  # Multi-environment workflow
  if (!is.null(ps$me_merge_stats) && nchar(ps$me_merge_stats) > 0) {
    lines <- c(lines, "--- [Multi-Env] Merge Stats (Geno+Pheno) ---", ps$me_merge_stats, "")
  }
  if (!is.null(ps$me_cv_results)) {
    lines <- c(lines, "--- [Multi-Env] Cross-Validation Results ---")
    cv_txt <- if (is.character(ps$me_cv_results)) ps$me_cv_results else
      tryCatch(capture.output(print(as.data.frame(ps$me_cv_results))),
               error = function(e) "(could not format ME CV results)")
    lines <- c(lines, cv_txt, "")
  }
  if (!is.null(ps$me_gebv_results)) {
    lines <- c(lines, "--- [Multi-Env] Top GEBV Predictions ---")
    gv_txt <- if (is.character(ps$me_gebv_results)) ps$me_gebv_results else
      tryCatch(capture.output(print(head(as.data.frame(ps$me_gebv_results), 20))),
               error = function(e) "(could not format ME GEBV results)")
    lines <- c(lines, gv_txt, "")
  }

  # Parameters
  params <- c()
  if (!is.null(ps$maf_threshold))   params <- c(params, paste0("MAF threshold: ", ps$maf_threshold))
  if (!is.null(ps$min_not_missing))  params <- c(params, paste0("Min non-missing: ", ps$min_not_missing))
  if (!is.null(ps$impute_method))    params <- c(params, paste0("Imputation method: ", ps$impute_method))
  if (!is.null(ps$cv_k))             params <- c(params, paste0("CV folds: ", ps$cv_k))
  if (!is.null(ps$cv_niter))         params <- c(params, paste0("CV iterations: ", ps$cv_niter))
  if (!is.null(ps$gp_model))         params <- c(params, paste0("GP model: ", ps$gp_model))
  if (!is.null(ps$traits_selected))  params <- c(params, paste0("Traits: ", paste(ps$traits_selected, collapse=", ")))
  if (length(params) > 0) {
    lines <- c(lines, "--- Parameters ---", params, "")
  }

  lines <- c(lines, "=== END PIPELINE STATE ===")
  paste(lines, collapse = "\n")
}
