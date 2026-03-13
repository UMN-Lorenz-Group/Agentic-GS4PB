# pipeline_state.R — Pipeline state reactiveValues + JSON writer

makePipelineState <- function() {
  reactiveValues(
    current_stage    = "not_started",
    vcf_stats        = NULL,
    filt1_stats      = NULL,
    filt2_stats      = NULL,
    impute_stats     = NULL,
    pheno_stats      = NULL,
    merge_stats      = NULL,
    cv_results       = NULL,
    gebv_results     = NULL,
    maf_threshold    = NULL,
    min_not_missing  = NULL,
    impute_method    = NULL,
    cv_k             = NULL,
    cv_niter         = NULL,
    gp_model         = NULL,
    traits_selected  = NULL,
    last_updated     = Sys.time()
  )
}

writePipelineStateJSON <- function(ps, path) {
  state <- list(
    current_stage   = ps$current_stage,
    last_updated    = format(ps$last_updated, "%Y-%m-%d %H:%M:%S"),
    vcf_stats       = ps$vcf_stats,
    filt1_stats     = ps$filt1_stats,
    filt2_stats     = ps$filt2_stats,
    impute_stats    = ps$impute_stats,
    pheno_stats     = ps$pheno_stats,
    merge_stats     = ps$merge_stats,
    maf_threshold   = ps$maf_threshold,
    min_not_missing = ps$min_not_missing,
    impute_method   = ps$impute_method,
    cv_k            = ps$cv_k,
    cv_niter        = ps$cv_niter,
    gp_model        = ps$gp_model,
    traits_selected = ps$traits_selected,
    cv_results      = if (!is.null(ps$cv_results))
                        tryCatch(as.list(ps$cv_results), error = function(e) NULL)
                      else NULL,
    gebv_results    = if (!is.null(ps$gebv_results))
                        tryCatch(as.list(ps$gebv_results), error = function(e) NULL)
                      else NULL
  )
  jsonlite::write_json(state, path, auto_unbox = TRUE, null = "null")
}
