# tests/setup.R — Shared setup for all GS4PB tests
# Run from App/ directory: Rscript tests/run_tests.R

# ---- renv ----
if (file.exists("renv/activate.R")) source("renv/activate.R")

# ---- Pipeline functions ----
# Source with suppressed startup messages (Java, rTASSEL banners, etc.)
suppressWarnings(suppressMessages(
  source("GS_Pipeline_Jan_2026_FnsApp.R")
))

# ---- Paths ----
FIXTURES_DIR <- "tests/fixtures"
DATA_DIR     <- "RunData_Files"

dir.create(FIXTURES_DIR, showWarnings = FALSE, recursive = TRUE)

# ---- Assertion helpers ----

# Assert numeric vector values are within [lo, hi]
expect_in_range <- function(x, lo, hi, label = deparse(substitute(x))) {
  finite_x <- x[is.finite(x)]
  if (length(finite_x) == 0) stop(label, ": no finite values")
  if (any(finite_x < lo | finite_x > hi))
    stop(label, " out of range [", lo, ",", hi, "]: got ", paste(round(finite_x, 4), collapse = ", "))
  invisible(TRUE)
}

# Assert object has expected list keys
expect_has_keys <- function(obj, keys, label = deparse(substitute(obj))) {
  missing <- setdiff(keys, names(obj))
  if (length(missing))
    stop(label, " missing keys: ", paste(missing, collapse = ", "))
  invisible(TRUE)
}

# Snapshot: save on first run, compare structure on subsequent runs
check_snapshot <- function(obj, name) {
  path <- file.path(FIXTURES_DIR, paste0(name, ".rds"))
  if (!file.exists(path)) {
    saveRDS(obj, path)
    message("  [snapshot saved] ", name)
    return(invisible(TRUE))
  }
  ref <- readRDS(path)
  if (!is.null(obj$metrics_summary) && !is.null(ref$metrics_summary)) {
    if (!identical(ncol(obj$metrics_summary), ncol(ref$metrics_summary)))
      stop("Snapshot mismatch — metrics_summary column count changed for: ", name)
    if (!identical(sort(as.character(obj$metrics_summary$model)),
                   sort(as.character(ref$metrics_summary$model))))
      stop("Snapshot mismatch — model names changed for: ", name)
  }
  message("  [snapshot OK] ", name)
  invisible(TRUE)
}

# Simple test runner (wraps testthat expectations in plain scripts)
test_that_simple <- function(desc, expr) {
  tryCatch({
    force(expr)
    message("  PASS: ", desc)
    TRUE
  }, error = function(e) {
    message("  FAIL: ", desc, "\n    ", conditionMessage(e))
    FALSE
  })
}
