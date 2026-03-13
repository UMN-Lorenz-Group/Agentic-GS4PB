# context_builder.R — Formats pipeline state as text block for AI context

buildPipelineContext <- function(ps) {
  lines <- c(
    "=== GS4PB PIPELINE STATE ===",
    paste0("Current stage: ", ps$current_stage),
    paste0("Last updated:  ", format(ps$last_updated, "%Y-%m-%d %H:%M:%S")),
    ""
  )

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
  if (!is.null(ps$pheno_stats) && nchar(ps$pheno_stats) > 0) {
    lines <- c(lines, "--- Phenotype Stats ---", ps$pheno_stats, "")
  }
  if (!is.null(ps$merge_stats) && nchar(ps$merge_stats) > 0) {
    lines <- c(lines, "--- Merge Stats (Geno+Pheno) ---", ps$merge_stats, "")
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

  if (!is.null(ps$cv_results)) {
    lines <- c(lines, "--- Cross-Validation Results (Predictive Ability) ---")
    tryCatch({
      cv_df <- as.data.frame(ps$cv_results)
      lines <- c(lines, capture.output(print(cv_df)), "")
    }, error = function(e) {
      lines <<- c(lines, "(CV results present but could not be formatted)", "")
    })
  }

  if (!is.null(ps$gebv_results)) {
    lines <- c(lines, "--- Top GEBV Predictions ---")
    tryCatch({
      gebv_df <- as.data.frame(ps$gebv_results)
      lines <- c(lines, capture.output(print(head(gebv_df, 20))), "")
    }, error = function(e) {
      lines <<- c(lines, "(GEBV results present but could not be formatted)", "")
    })
  }

  lines <- c(lines, "=== END PIPELINE STATE ===")
  paste(lines, collapse = "\n")
}
