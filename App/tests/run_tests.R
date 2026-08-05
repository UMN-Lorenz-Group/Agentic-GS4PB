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

# ---- Unit tests (always run) ---------------------------------------------
cat("--- Unit Tests ---\n")
t_unit <- proc.time()

if (!requireNamespace("testthat", quietly = TRUE)) {
  cat("WARN: testthat not available — skipping unit tests\n")
  cat("      Install with: install.packages('testthat')\n")
} else {
  results <- testthat::test_dir(
    "tests/testthat",
    reporter = testthat::CompactProgressReporter$new()
  )
  unit_summary <- as.data.frame(results)
  n_pass <- sum(unit_summary$passed, na.rm = TRUE)
  n_fail <- sum(unit_summary$failed, na.rm = TRUE)
  n_skip <- sum(unit_summary$skipped, na.rm = TRUE)
  cat("\nUnit tests complete:", n_pass, "passed,", n_fail, "failed,", n_skip, "skipped")
  cat(" (", round((proc.time() - t_unit)[3], 1), "s )\n")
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
    tryCatch(source(f),
             error = function(e) message("ERROR in ", basename(f), ": ", conditionMessage(e)))
  }

  cat("\nIntegration tests complete (", round((proc.time() - t_int)[3], 1), "s )\n")
}

cat("\n============================\n")
cat(" Done\n")
cat("============================\n")
