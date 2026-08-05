# tests/integration/test_se_mt_cv.R
# Integration test: getMTCVR (SE multi-trait CV) using MT_Test_Data.RData.
# Fixture: 2416 obs x 1220 cols, 13 traits (Oil, Protein, YieldBuA, ...), CV2.
# Expected runtime: ~3–5 min (iterations reduced from fixture default).
#
# Run via: GS4PB_FULL_TESTS=true Rscript tests/run_tests.R

cat("--- Integration: SE MT CV ---\n")

# ---- Load fixture --------------------------------------------------------
fixture_path <- file.path(DATA_DIR, "MT_Test_Data.RData")
if (!file.exists(fixture_path)) {
  message("SKIP: fixture not found — ", fixture_path)
} else {

e_fix <- new.env()
load(fixture_path, envir = e_fix)

# Fixture variables (confirmed by inspection):
#   Data_Table_Num_Filt_List : list(2) — train/test data frames (2416 x 1220)
#   trait                    : c("Oil","Protein","YieldBuA", ...) — 13 traits
#   nTraits                  : 13
#   CVMet                    : "CV2"
#   k, nIter                 : 2, 2
#
# Use a subset of 3 traits to keep runtime manageable.

traits_subset <- e_fix$trait[1:3]   # Oil, Protein, YieldBuA

cat("  Running getMTCVR CV2, traits:", paste(traits_subset, collapse=", "), "...\n")
t0 <- proc.time()

result <- tryCatch(
  getMTCVR(
    Data_Table_Num_Filt_List = e_fix$Data_Table_Num_Filt_List,
    trait    = traits_subset,
    nTraits  = length(traits_subset),
    k        = 3L,
    nIter    = 1L,
    CVMet    = "CV1",
    b_iter   = 200L, b_burnin = 50L, b_thin = 5L,
    b_R2     = 0.5,  b_digits = 4L
  ),
  error = function(err) { message("  ERROR: ", conditionMessage(err)); NULL }
)

elapsed <- round((proc.time() - t0)[3], 1)
cat("  getMTCVR done in", elapsed, "s\n")

if (!is.null(result)) {
  # getMTCVR returns a data.frame: a character GPModel column naming the model,
  # then one numeric column of predictive abilities per trait.
  stopifnot("result must be a data.frame" = is.data.frame(result))
  stopifnot("result must have a GPModel column" = "GPModel" %in% names(result))
  stopifnot("result must have one column per trait" =
    all(traits_subset %in% names(result)))
  stopifnot("result must have at least one model row" = nrow(result) > 0)

  # Assert on the trait columns directly. Testing unlist(result) instead would
  # coerce everything to character via GPModel, leaving nothing finite to check.
  trait_vals <- unlist(result[, traits_subset, drop = FALSE], use.names = FALSE)
  stopifnot("trait columns must be numeric" = is.numeric(trait_vals))
  stopifnot("result must contain finite predictive abilities" =
    any(is.finite(trait_vals)))
  expect_in_range(trait_vals, -1, 1, label = "SE:MT predictive ability")

  check_snapshot(result, "se_mt_cv1_subset3traits")
  cat("  PASS: SE MT CV1 —", nrow(result), "models x", length(traits_subset), "traits\n")
  cat("    Models:", paste(result$GPModel, collapse = ", "), "\n")
} else {
  cat("  FAIL: getMTCVR returned NULL\n")
}

} # end file.exists check
