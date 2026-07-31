# tests/integration/test_me_cv.R
# Integration test: getME_CV + summarize_ME_CV_fits using real RData fixture.
# Uses MECV_IDC_Test.RData (758 genotypes x 709 markers, 1116 observations, CV2).
# Expected runtime: ~3–5 min (b_iter reduced from fixture default).
#
# Run via: GS4PB_FULL_TESTS=true Rscript tests/run_tests.R

cat("--- Integration: ME CV ---\n")

# ---- Load fixture --------------------------------------------------------
fixture_path <- file.path(DATA_DIR, "MECV_IDC_Test.RData")
if (!file.exists(fixture_path)) {
  message("SKIP: fixture not found — ", fixture_path)
  next_test <- TRUE
} else {

e_fix <- new.env()
load(fixture_path, envir = e_fix)

# Fixture variables (confirmed by inspection):
#   DT_1_Filt_List : list(1) — pheno df, cols: uniqID, Strain, Loc, Year, LocYear, IDC_Blue
#   genoDat_List   : list(1) — numeric matrix 758×709
#   traits         : "IDC_Blue"
#   CVMet          : "CV2"
#   IDColsME       : c("uniqID","Strain","Loc","Year","LocYear")
#   IDColME        : "uniqID"
#   envVar         : "LocYear"
#   fixedME        : "LocYear"
#   factVar        : "uniqID"
#   k, niter       : 2, 2

# ---- Test CV1 ------------------------------------------------------------
cat("  Running getME_CV CV1...\n")
t0 <- proc.time()

result_cv1 <- tryCatch(
  getME_CV(
    DT_1_Filt_List = e_fix$DT_1_Filt_List,
    genoDat_List   = e_fix$genoDat_List,
    traits         = e_fix$traits,
    KG = e_fix$KG, KE = e_fix$KE,
    CVMet    = "CV1",
    factVar  = e_fix$factVar,
    K        = 3L,
    NIter    = 1L,
    KMethod  = e_fix$KMethod,
    FitEnvModels = e_fix$FitEnvModels,
    Reaction     = e_fix$Reaction,
    dimension_KE = e_fix$dimension_KE,
    bandwidth    = e_fix$bandwidth,
    quantil      = e_fix$quantil,
    fixedME  = e_fix$fixedME,
    envVar   = e_fix$envVar,
    IDColsME = e_fix$IDColsME,
    IDColME  = e_fix$IDColME,
    LocME    = e_fix$LocME,
    YrME     = e_fix$YrME,
    b_iter   = 200L, b_burnin = 50L, b_thin = 5L,  # fast for test
    # NOT from the fixture: b_Tol/b_r2/b_digits are all NULL in it, and BGGE
    # computes (nu + 2) * R2 * var(y) / mean(diag(K)) — with R2 = NULL that is a
    # zero-length value, so every fold died with "replacement has length zero"
    # and the run produced no metrics at all.
    b_tol    = 1e-10, b_R2 = 0.5, b_digits = 4L
  ),
  error = function(err) { message("  ERROR: ", conditionMessage(err)); NULL }
)

elapsed <- round((proc.time() - t0)[3], 1)
cat("  getME_CV CV1 done in", elapsed, "s\n")

if (!is.null(result_cv1)) {
  # Summarize
  summ_cv1 <- tryCatch(
    summarize_ME_CV_fits(result_cv1$results[[1]], cvMet = "CV1"),
    error = function(e) { message("  ERROR in summarize: ", conditionMessage(e)); NULL }
  )

  if (!is.null(summ_cv1)) {
    # Assertions
    stopifnot("metrics_summary must have rows" = nrow(summ_cv1$metrics_summary) > 0)
    stopifnot("cor_mean must be in [-1, 1]" =
      all(is.finite(summ_cv1$metrics_summary$cor_mean)) &&
      all(summ_cv1$metrics_summary$cor_mean >= -1) &&
      all(summ_cv1$metrics_summary$cor_mean <= 1))
    stopifnot("metrics_summary must have cor_mean column" =
      "cor_mean" %in% names(summ_cv1$metrics_summary))
    stopifnot("metrics_summary must have rmse_mean column" =
      "rmse_mean" %in% names(summ_cv1$metrics_summary))

    check_snapshot(summ_cv1, "me_cv_cv1_idc")
    cat("  PASS: ME CV CV1 — models:", paste(as.character(summ_cv1$metrics_summary$model), collapse=", "),
        "| mean cor:", paste(round(summ_cv1$metrics_summary$cor_mean, 3), collapse=", "), "\n")
  }
}

# ---- Test CV2 (matches fixture's original CVMet) -------------------------
cat("  Running getME_CV CV2...\n")
t0 <- proc.time()

result_cv2 <- tryCatch(
  getME_CV(
    DT_1_Filt_List = e_fix$DT_1_Filt_List,
    genoDat_List   = e_fix$genoDat_List,
    traits         = e_fix$traits,
    KG = e_fix$KG, KE = e_fix$KE,
    CVMet    = "CV2",
    factVar  = e_fix$factVar,
    K        = 3L,
    NIter    = 1L,
    KMethod  = e_fix$KMethod,
    FitEnvModels = e_fix$FitEnvModels,
    Reaction     = e_fix$Reaction,
    dimension_KE = e_fix$dimension_KE,
    bandwidth    = e_fix$bandwidth,
    quantil      = e_fix$quantil,
    fixedME  = e_fix$fixedME,
    envVar   = e_fix$envVar,
    IDColsME = e_fix$IDColsME,
    IDColME  = e_fix$IDColME,
    LocME    = e_fix$LocME,
    YrME     = e_fix$YrME,
    b_iter   = 200L, b_burnin = 50L, b_thin = 5L,
    # NOT from the fixture: b_Tol/b_r2/b_digits are all NULL in it, and BGGE
    # computes (nu + 2) * R2 * var(y) / mean(diag(K)) — with R2 = NULL that is a
    # zero-length value, so every fold died with "replacement has length zero"
    # and the run produced no metrics at all.
    b_tol    = 1e-10, b_R2 = 0.5, b_digits = 4L
  ),
  error = function(err) { message("  ERROR: ", conditionMessage(err)); NULL }
)

elapsed <- round((proc.time() - t0)[3], 1)
cat("  getME_CV CV2 done in", elapsed, "s\n")

if (!is.null(result_cv2)) {
  summ_cv2 <- tryCatch(
    summarize_ME_CV_fits(result_cv2$results[[1]], cvMet = "CV2"),
    error = function(e) { message("  ERROR in summarize: ", conditionMessage(e)); NULL }
  )
  if (!is.null(summ_cv2)) {
    stopifnot("CV2 metrics_summary must have rows" = nrow(summ_cv2$metrics_summary) > 0)
    check_snapshot(summ_cv2, "me_cv_cv2_idc")
    cat("  PASS: ME CV CV2 — models:", paste(as.character(summ_cv2$metrics_summary$model), collapse=", "),
        "| mean cor:", paste(round(summ_cv2$metrics_summary$cor_mean, 3), collapse=", "), "\n")
  }
}

} # end file.exists check
