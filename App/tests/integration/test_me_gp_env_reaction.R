# tests/integration/test_me_gp_env_reaction.R
# Integration test: ME genomic prediction with the enviromics (E-) and
# reaction-norm (RN-) model variants.
#
# fitMEModels_LOFO_Pred -> getCombinedTab -> getModelPredictiveAbilityPlots,
# with FitEnvModels/Reaction enabled, so the environmental-kernel code paths in
# get_kinship_kernels are actually executed rather than mocked. Asserts that the
# prediction table and the plot files agree on what each model is called.
#
# Uses MECV_IDC_Test.RData (758 genotypes x 709 markers, 1116 obs, 4 envs). The
# fixture has KE = NULL, so an environmental kernel is built here from synthetic
# covariates: this test is about the E-/RN- plumbing and labelling, not about
# the biology of any particular kernel.
#
# Expected runtime: ~5-10 min (BGLR iterations reduced).
#
# Run via: GS4PB_FULL_TESTS=true Rscript tests/run_tests.R

cat("--- Integration: ME GP with enviromics (E-) and reaction-norm (RN-) models ---\n")

fixture_path <- file.path(DATA_DIR, "MECV_IDC_Test.RData")

if (!file.exists(fixture_path)) {
  message("SKIP: fixture not found — ", fixture_path)
} else {

e_fix <- new.env()
load(fixture_path, envir = e_fix)

DT_1_Filt_List <- e_fix$DT_1_Filt_List
genoDat_List   <- e_fix$genoDat_List
traits         <- e_fix$traits
IDColsME       <- e_fix$IDColsME
IDColME        <- e_fix$IDColME
envVar         <- e_fix$envVar          # "LocYear"

# ---- Build an environmental kernel over the fixture's environments ---------
# get_kinship_kernels(dimension_KE = "q") wants an env x env matrix whose
# dimnames cover every level of the env variable.
envs <- levels(factor(DT_1_Filt_List[[1]][[envVar]]))
cat("  Environments:", paste(envs, collapse = ", "), "\n")

set.seed(11)
W  <- matrix(rnorm(length(envs) * 6), nrow = length(envs),
             dimnames = list(envs, paste0("EC", 1:6)))
KW <- cor(t(W))                                   # env x env, symmetric PSD
diag(KW) <- 1
KE <- list(W = KW)

stopifnot("KE must be square over the environments" =
  identical(dim(KW), c(length(envs), length(envs))))
stopifnot("KE must carry environment names" =
  identical(rownames(KW), envs))

# ---- Helper: one ME GP run ------------------------------------------------
run_me_gp <- function(fitEnvCov, reaction, label) {
  cat("  Running fitMEModels_LOFO_Pred (", label, ")...\n", sep = "")
  t0 <- proc.time()
  out <- tryCatch(
    fitMEModels_LOFO_Pred(
      DT_1_Filt_List = DT_1_Filt_List,
      genoDat_List   = genoDat_List,
      traits         = traits,
      KG = NULL, KE = KE,
      # Mask by environment: maskFactrLev must be a level of factrVar, so the
      # masking factor is the env variable, not the fixture's CV factVar
      # (uniqID). maskProp = 1 masks the whole environment in a single fold
      # (k = round(1/maskProp)), i.e. leave-one-environment-out prediction.
      factrVar     = envVar,
      maskFactrLev = envs[1],
      maskProp     = 1,
      nSampleReps  = 1,
      fixedME      = e_fix$fixedME,
      envVar       = envVar,
      IDColsME     = IDColsME,
      IDColME      = IDColME,
      LocME        = e_fix$LocME,
      YrME         = e_fix$YrME,
      KMethod      = e_fix$KMethod,
      FitEnvModels = fitEnvCov,
      Reaction     = reaction,
      dimension_KE = "q",
      bandwidth    = e_fix$bandwidth,
      quantil      = e_fix$quantil,
      b_iter = 200L, b_burnin = 50L, b_thin = 5L,
      b_tol  = 1e-10, b_R2 = 0.5, b_digits = 4L
    ),
    error = function(err) { message("  ERROR (", label, "): ", conditionMessage(err)); NULL }
  )
  cat("  ", label, " done in ", round((proc.time() - t0)[3], 1), " s\n", sep = "")
  out
}

# ---- Helper: assert table + plots agree on the model labels ----------------
check_labels <- function(out, fitEnvCov, reaction, label) {
  if (is.null(out)) { cat("  FAIL:", label, "— fitMEModels_LOFO_Pred returned NULL\n"); return(invisible(FALSE)) }

  expected <- getMEModelLabels(fitEnvCov, reaction)
  ok <- TRUE

  ok <- test_that_simple(paste0(label, ": prediction tables returned for the trait"), {
    stopifnot(!is.null(out$preds), length(out$preds) >= 1)
    stopifnot("one prediction table per model" = length(out$preds[[1]]) == length(expected))
  }) && ok

  tab <- tryCatch(
    getCombinedTab(out, traits, IDColsME, IDColME, envVar, fitEnvCov, reaction),
    error = function(e) { message("  ERROR in getCombinedTab: ", conditionMessage(e)); NULL })

  if (is.null(tab)) return(invisible(FALSE))

  ok <- test_that_simple(paste0(label, ": combined table carries the ", label, " model labels"), {
    want <- paste0(traits[1], "Pred-", expected)
    miss <- setdiff(want, names(tab))
    if (length(miss))
      stop("missing prediction columns: ", paste(miss, collapse = ", "),
           "\n    got: ", paste(names(tab), collapse = ", "))
  }) && ok

  ok <- test_that_simple(paste0(label, ": predictions are finite and not all identical"), {
    pc <- grep(paste0("^", traits[1], "Pred-"), names(tab), value = TRUE)
    for (p in pc) {
      v <- as.numeric(tab[[p]])
      if (!any(is.finite(v))) stop("no finite predictions in ", p)
      if (length(unique(v[is.finite(v)])) < 2) stop("all predictions identical in ", p)
    }
  }) && ok

  # Plots for every model of this run
  pdir <- file.path(tempdir(), paste0("me_gp_", gsub("[^A-Za-z0-9]", "", label)))
  dir.create(pdir, showWarnings = FALSE, recursive = TRUE)
  for (ii in seq_along(expected)) {
    tryCatch(
      getModelPredictiveAbilityPlots(out, traits, IDColsME, IDColME,
                                     fitEnvCov, ii, pdir, reaction = reaction),
      error = function(e) message("  ERROR in plot ", ii, ": ", conditionMessage(e)))
  }

  ok <- test_that_simple(paste0(label, ": one plot per model, named for that model"), {
    want <- paste0(expected, "_Model_PredAbility_PercentileGrid.png")
    got  <- list.files(pdir, pattern = "\\.png$")
    miss <- setdiff(want, got)
    if (length(miss))
      stop("missing plot files: ", paste(miss, collapse = ", "),
           "\n    got: ", paste(got, collapse = ", "))
  }) && ok

  ok <- test_that_simple(paste0(label, ": plot names match the table's prediction columns"), {
    got <- sub("_Model_PredAbility_PercentileGrid\\.png$", "",
               list.files(pdir, pattern = "\\.png$"))
    bad <- setdiff(paste0(traits[1], "Pred-", got), names(tab))
    if (length(bad))
      stop("plots name models the table does not have: ", paste(bad, collapse = ", "))
  }) && ok

  unlink(pdir, recursive = TRUE)
  invisible(ok)
}

# ---- E- models: environmental covariate kernel, no GxW ---------------------
out_e <- run_me_gp(fitEnvCov = TRUE, reaction = FALSE, label = "E-models")
check_labels(out_e, TRUE, FALSE, "E-models")

# ---- RN- models: reaction norm (W plus genotype x covariate) ---------------
out_rn <- run_me_gp(fitEnvCov = TRUE, reaction = TRUE, label = "RN-models")
check_labels(out_rn, TRUE, TRUE, "RN-models")

# ---- The two runs must not be labelled the same ---------------------------
# This is the regression the plot function used to have: an RN run silently
# reported the enviromics model names.
if (!is.null(out_e) && !is.null(out_rn)) {
  test_that_simple("E- and RN- runs produce distinct model labels", {
    if (identical(getMEModelLabels(TRUE, FALSE), getMEModelLabels(TRUE, TRUE)))
      stop("E- and RN- runs share labels — reaction-norm models are indistinguishable")
  })
}

cat("--- ME GP E-/RN- test complete ---\n")

} # end fixture exists check
