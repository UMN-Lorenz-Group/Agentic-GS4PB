#!/usr/bin/env Rscript
# tests/run_tests.R — GS4PB test runner
#
# Usage (run from App/ directory):
#
#   Fast unit tests only (~10-30s):
#     Rscript tests/run_tests.R
#
#   Full suite including integration tests (~10-15 min):
#     GS4PB_FULL_TESTS=true Rscript tests/run_tests.R
#     or on Windows:
#     set GS4PB_FULL_TESTS=true && Rscript tests/run_tests.R

setwd(dirname(dirname(normalizePath(commandArgs(trailingOnly=FALSE)[
  grep("--file=", commandArgs(trailingOnly=FALSE))[1]], mustWork=FALSE)
  )))

# fallback: if run interactively or setwd failed, assume we're in App/
if (!file.exists("GS_Pipeline_Jan_2026_FnsApp.R")) {
  stop("run_tests.R must be run from the App/ directory.\n",
       "  Correct usage: Rscript tests/run_tests.R")
}

full_tests <- isTRUE(as.logical(Sys.getenv("GS4PB_FULL_TESTS", "false")))

cat("============================\n")
cat(" GS4PB Test Suite\n")
cat("============================\n")
cat("Mode:", if (full_tests) "FULL (unit + integration)" else "FAST (unit only)", "\n")
cat("Working dir:", getwd(), "\n\n")

# ---- Source shared setup -------------------------------------------------
source("tests/setup.R")

# Anything that must turn the run red. Collected rather than exited on
# immediately so one failing unit test still lets the integration tests report.
problems <- character(0)

# ---- Unit tests (always run) ---------------------------------------------
cat("--- Unit Tests ---\n")
t_unit <- proc.time()

if (!requireNamespace("testthat", quietly = TRUE)) {
  # Not a warning: a run that executed no tests must not report success.
  cat("ERROR: testthat not available — unit tests could not run\n")
  cat("       Install with: install.packages('testthat')\n")
  problems <- c(problems, "testthat unavailable")
} else {
  # stop_on_failure = FALSE: test_dir() otherwise aborts the whole script on the
  # first failing file, so the integration tests never run and the summary below
  # never prints. Failures are collected and turned into the exit status at the
  # end instead.
  results <- testthat::test_dir(
    "tests/testthat",
    reporter = testthat::CompactProgressReporter$new(),
    stop_on_failure = FALSE
  )
  unit_summary <- as.data.frame(results)
  n_pass  <- sum(unit_summary$passed,  na.rm = TRUE)
  n_fail  <- sum(unit_summary$failed,  na.rm = TRUE)
  n_error <- sum(unit_summary$error,   na.rm = TRUE)
  n_skip  <- sum(unit_summary$skipped, na.rm = TRUE)
  cat("\nUnit tests complete:", n_pass, "passed,", n_fail, "failed,",
      n_error, "errored,", n_skip, "skipped")
  cat(" (", round((proc.time() - t_unit)[3], 1), "s )\n")
  if (n_fail > 0)  problems <- c(problems, paste(n_fail, "unit test failure(s)"))
  if (n_error > 0) problems <- c(problems, paste(n_error, "unit test error(s)"))
}

# ---- Integration tests (opt-in) -----------------------------------------
if (!full_tests) {
  cat("\n(Integration tests skipped — set GS4PB_FULL_TESTS=true to run)\n")
} else {
  cat("\n--- Integration Tests ---\n")
  cat("NOTE: these take ~10-15 min with reduced BGLR iterations\n\n")
  t_int <- proc.time()

  # Every file in tests/integration/ runs, so a new test is picked up by
  # dropping it in the folder. The previous hardcoded list silently omitted
  # test_full_pipeline_pyt23.R, which therefore never ran.
  int_files <- sort(list.files("tests/integration", pattern = "\\.R$", full.names = TRUE))
  if (!length(int_files)) cat("WARN: no integration tests found in tests/integration/\n")

  for (f in int_files) {
    tryCatch(source(f), error = function(e) {
      message("ERROR in ", basename(f), ": ", conditionMessage(e))
      # Record it: an integration test that blew up used to be downgraded to a
      # message and the run still reported success.
      problems <<- c(problems, paste0("integration: ", basename(f)))
    })
  }

  cat("\nIntegration tests complete (", round((proc.time() - t_int)[3], 1), "s )\n")
}

cat("\n============================\n")
if (length(problems)) {
  cat(" FAILED\n")
  cat("============================\n")
  for (p in problems) cat(" -", p, "\n")
  # Exit non-zero so this can gate CI. Previously the failure count was printed
  # and the script exited 0 regardless, so a red suite looked green to any
  # caller. Guarded because quit() would kill an interactive session.
  if (!interactive()) quit(status = 1, save = "no")
} else {
  cat(" PASSED\n")
  cat("============================\n")
  if (!interactive()) quit(status = 0, save = "no")
}
