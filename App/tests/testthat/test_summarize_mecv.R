# tests/testthat/test_summarize_mecv.R
# Regression tests for summarize_ME_CV_fits — no BGGE/BGLR needed.
# Constructs synthetic fit_obj structures to exercise all code paths,
# including the "last fold fails" bug that was fixed.

library(testthat)

# ---- Helper: build a synthetic fit_obj fold entry -----------------------

make_mock_fold <- function(n_obs = 20, n_envs = 2,
                           model_names = c("MM","MDs","MDe"),
                           status = "ok") {
  if (status != "ok")
    return(list(status = "error", models = NULL, tst_idx = integer(0)))

  # tst_idx: second half of observations
  tst_half <- seq(n_obs %/% 2 + 1L, n_obs)

  models <- setNames(lapply(model_names, function(m) {
    set.seed(which(model_names == m))
    list(
      yHat    = rnorm(n_obs, mean = 10, sd = 2),
      VarComp = c(G = 0.4, E = 0.3, GxE = 0.3),
      dat     = data.frame(
        env   = rep(paste0("Env", seq_len(n_envs)), length.out = n_obs),
        gid   = paste0("G", seq_len(n_obs)),
        value = rnorm(n_obs, 10, 2),
        Obs   = rnorm(n_obs, 10, 2),
        stringsAsFactors = FALSE
      )
    )
  }), model_names)

  list(status = "ok", models = models, tst_idx = as.integer(tst_half))
}

make_fit_obj <- function(n_reps = 1, n_folds = 5,
                         n_obs = 20, n_envs = 2,
                         model_names = c("MM","MDs","MDe"),
                         fail_folds = integer(0),   # fold indices to mark as error
                         cv = "CV1") {
  results <- lapply(seq_len(n_reps), function(irep) {
    folds <- lapply(seq_len(n_folds), function(f) {
      st <- if (f %in% fail_folds) "error" else "ok"
      make_mock_fold(n_obs, n_envs, model_names, status = st)
    })
    list(folds = folds)
  })
  list(results = results, nrow = n_obs, cv = cv)
}

# ---- Expected output structure -------------------------------------------

REQUIRED_KEYS <- c("metrics_long","env_metrics_long","var_long",
                   "fits_long","metrics_summary","cv")

check_summary_structure <- function(res, label = "") {
  expect_true(is.list(res), label = paste(label, "is list"))
  expect_true(all(REQUIRED_KEYS %in% names(res)),
              label = paste(label, "has all required keys"))
  expect_s3_class(res$metrics_summary, "data.frame")
  expect_true(all(c("cor_mean","rmse_mean") %in% names(res$metrics_summary)),
              label = paste(label, "metrics_summary has cor_mean + rmse_mean"))
}

# ---- Test cases ----------------------------------------------------------

test_that("all folds ok — returns 3-model summary", {
  fit <- make_fit_obj(n_reps = 1, n_folds = 5, fail_folds = integer(0))
  res <- summarize_ME_CV_fits(fit, cvMet = "CV1")

  check_summary_structure(res, "all-ok")
  expect_equal(nrow(res$metrics_summary), 3,
               label = "3 models (MM, MDs, MDe)")
  expect_in_range <- function(x, lo, hi) expect_true(all(x >= lo & x <= hi))
  expect_in_range(res$metrics_summary$cor_mean, -1, 1)
  expect_true(all(res$metrics_summary$rmse_mean > 0))
})

test_that("last fold fails — metrics still populated (regression for fixed bug)", {
  # This is the exact scenario of the bug: last fold has status='error',
  # so item$models was NULL → old code: for(m in names(NULL)) → 0 iterations
  # Fixed by deriving model names from met_dat_list_nF instead.
  fit <- make_fit_obj(n_reps = 1, n_folds = 5, fail_folds = 5L)
  res <- summarize_ME_CV_fits(fit, cvMet = "CV1")

  check_summary_structure(res, "last-fold-fails")
  expect_true(nrow(res$metrics_summary) > 0,
              label = "metrics_summary non-empty even when last fold fails")
})

test_that("first fold fails — metrics from remaining folds", {
  fit <- make_fit_obj(n_reps = 1, n_folds = 5, fail_folds = 1L)
  res <- summarize_ME_CV_fits(fit, cvMet = "CV1")

  check_summary_structure(res, "first-fold-fails")
  expect_true(nrow(res$metrics_summary) > 0)
})

test_that("all folds fail — returns empty metrics_summary without error", {
  fit <- make_fit_obj(n_reps = 1, n_folds = 5, fail_folds = 1:5)
  res <- expect_no_error(summarize_ME_CV_fits(fit, cvMet = "CV1"))

  expect_s3_class(res$metrics_summary, "data.frame")
  expect_equal(nrow(res$metrics_summary), 0)
})

test_that("multi-rep: 2 reps all ok — summary averages across reps", {
  fit <- make_fit_obj(n_reps = 2, n_folds = 3, fail_folds = integer(0))
  res <- summarize_ME_CV_fits(fit, cvMet = "CV1")

  check_summary_structure(res, "multi-rep")
  expect_equal(nrow(res$metrics_summary), 3)
  # metrics_long should have 2*3 = 6 rows (2 reps × 3 models)
  expect_equal(nrow(res$metrics_long), 2 * 3)
})

test_that("CV_LOFO: all folds ok — returns non-empty summary", {
  fit <- make_fit_obj(n_reps = 1, n_folds = 4,
                      fail_folds = integer(0), cv = "CV_LOFO")
  res <- summarize_ME_CV_fits(fit, cvMet = "CV_LOFO")

  check_summary_structure(res, "lofo-all-ok")
  expect_true(nrow(res$metrics_summary) > 0)
})

test_that("CV_LOFO: last fold fails — metrics still populated (same bug, LOFO branch)", {
  fit <- make_fit_obj(n_reps = 1, n_folds = 4,
                      fail_folds = 4L, cv = "CV_LOFO")
  res <- summarize_ME_CV_fits(fit, cvMet = "CV_LOFO")

  check_summary_structure(res, "lofo-last-fold-fails")
  expect_true(nrow(res$metrics_summary) > 0,
              label = "LOFO metrics non-empty when last fold fails")
})

test_that("output list has all 6 required keys", {
  fit <- make_fit_obj()
  res <- summarize_ME_CV_fits(fit, cvMet = "CV1")
  expect_true(setequal(names(res), REQUIRED_KEYS))
})
