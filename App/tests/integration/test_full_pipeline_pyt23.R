# tests/integration/test_full_pipeline_pyt23.R
# Full end-to-end pipeline test using PYT23 soybean multi-environment data.
#
# Tests: VCF load (rTASSEL JARs) → filter → impute → ME pheno prep → ME CV
#
# Data required (set GS4PB_TEST_DATA env var, or place files in tests/testdata/):
#   CB2019_Lorenz_PYT2023_mergedVCF_SNPs_multiAlleleAny.vcf
#   PYT23_BLUEs_Locwise_4Traits_V3.csv
#
# Run via: GS4PB_FULL_TESTS=true Rscript tests/run_tests.R

cat("--- Integration: Full Pipeline PYT23 (VCF → filter → impute → ME CV) ---\n")

# ---- Locate test data -------------------------------------------------------
data_dir <- Sys.getenv("GS4PB_TEST_DATA",
              unset = file.path(dirname(dirname(getwd())), "Genotyping_Data", "MultiEnv_Trial_Data"))

# Allow override from within the container (mounted at /data)
if (!dir.exists(data_dir)) data_dir <- "/data/MultiEnv_Trial_Data"

vcf_path   <- file.path(data_dir, "CB2019_Lorenz_PYT2023_mergedVCF_SNPs_multiAlleleAny.vcf")
pheno_path <- file.path(data_dir, "PYT23_BLUEs_Locwise_4Traits_V3.csv")

if (!file.exists(vcf_path) || !file.exists(pheno_path)) {
  message("SKIP: PYT23 test data not found at: ", data_dir)
  message("  Set GS4PB_TEST_DATA env var or mount data at /data/MultiEnv_Trial_Data")
} else {

cat("  Data dir:", data_dir, "\n")

# ---- Step 1: Load VCF via rTASSEL (validates JAR fix) -----------------------
cat("  [1/6] Loading VCF via rTASSEL...\n")
t0 <- proc.time()

tasObj <- tryCatch(
  getTasObj(vcf_path),
  error = function(e) { message("  ERROR in getTasObj: ", conditionMessage(e)); NULL }
)

if (is.null(tasObj)) stop("VCF load failed — rTASSEL JAR may be missing (run setupTASSEL())")

elapsed <- round((proc.time() - t0)[3], 1)
tasSum  <- as.data.frame(rTASSEL::summarizeGenotypeTaxa(tasObj))
nTaxa   <- nrow(tasSum)
cat("  [1/6] VCF loaded:", nTaxa, "taxa in", elapsed, "s\n")
stopifnot("VCF must contain > 100 taxa" = nTaxa > 100)

# ---- Step 2: Filter sites (MAF 0.05, no missing-site threshold) -------------
cat("  [2/6] Filtering sites (MAF=0.05)...\n")
filtSites <- tryCatch(
  getFilteredSitesGenoData(tasObj, siteMinCnt = 0, MAF = 0.05),
  error = function(e) { message("  ERROR in filterSites: ", conditionMessage(e)); NULL }
)
if (is.null(filtSites)) stop("Site filter failed")

filtTaxa <- tryCatch(
  getFilteredTaxaGenoData(filtSites, MinNotMissing = 0.6),
  error = function(e) { message("  ERROR in filterTaxa: ", conditionMessage(e)); NULL }
)
if (is.null(filtTaxa)) stop("Taxa filter failed")

genoDF_raw <- tryCatch(
  getGenoTas_to_DF(filtTaxa),
  error = function(e) { message("  ERROR in getGenoTas_to_DF: ", conditionMessage(e)); NULL }
)
if (is.null(genoDF_raw)) stop("getGenoTas_to_DF failed")

nMarkers <- nrow(genoDF_raw)
nSamples <- ncol(genoDF_raw) - 5  # subtract SNPID/Chrom/Position/REF/ALT
cat("  [2/6] After filter:", nMarkers, "markers x", nSamples, "samples\n")
stopifnot("Must retain > 50 markers after filter" = nMarkers > 50)

# ---- Step 3: Impute (Numeric mean imputation) --------------------------------
cat("  [3/6] Imputing (numeric mean)...\n")
t0 <- proc.time()

imputed <- tryCatch(
  getImputedData_Num(filtTaxa, nN = 5, Dist = 0.03),
  error = function(e) { message("  ERROR in impute: ", conditionMessage(e)); NULL }
)
if (is.null(imputed)) stop("Imputation failed")

genoImp <- tryCatch(
  getGenoTas_to_DF(imputed),
  error = function(e) { message("  ERROR in getGenoTas_to_DF (imputed): ", conditionMessage(e)); NULL }
)
if (is.null(genoImp)) stop("getGenoTas_to_DF (imputed) failed")

elapsed <- round((proc.time() - t0)[3], 1)
cat("  [3/6] Imputed:", nrow(genoImp), "markers in", elapsed, "s\n")

# ---- Step 4: Load and standardize phenotype ---------------------------------
cat("  [4/6] Loading phenotype data...\n")

PhenoME_raw <- read.csv(pheno_path, stringsAsFactors = FALSE)
cat("  [4/6] Pheno:", nrow(PhenoME_raw), "rows,", ncol(PhenoME_raw), "cols\n")

IDColsME <- c("StrLocTst", "Strain", "Loc", "Year")
stdOut <- stdizePhVarNames(
  PhenoME    = PhenoME_raw,
  IDColsME   = IDColsME,
  StrainME   = "Strain",
  EnvVarME   = "Loc",
  LocMEColVar = NULL,
  YrMEColVar  = NULL,
  IDColME    = "StrLocTst"
)

PhenoME   <- stdOut[[1]]
IDColsME  <- stdOut[[2]]   # "Loc" → "Env"
envVarME  <- stdOut[[3]]   # "Env"
IDColME   <- stdOut[[4]]   # "StrLocTst"

cat("  [4/6] Pheno standardized. Envs:", paste(levels(factor(PhenoME$Env)), collapse=", "), "\n")

# ---- Step 5: Prepare ME pheno data (wide matrix per trait) ------------------
cat("  [5/6] Preparing ME pheno data (trait: Yield)...\n")

traitsME <- "Yield"
phData <- getPhenoMEData(
  PhenoME    = PhenoME,
  TraitME    = traitsME,
  nSelTraits = 1L,
  IDColsME   = IDColsME,
  StrainME   = "Strain"
)

# Merge geno + pheno
mergeOut <- getMergedDataME(phData, genoImp, TargetIDs = NULL)
DT_1_Filt_List <- mergeOut[[1]]
genoDat_List   <- mergeOut[[2]]

nObs     <- nrow(DT_1_Filt_List[[1]])
nGenoObs <- nrow(genoDat_List[[1]])
cat("  [5/6] Merged:", nObs, "obs (pheno),", nGenoObs, "genotyped lines\n")
stopifnot("Must have > 50 merged observations" = nObs > 50)

# ---- Step 6: ME CV (CV1, 3 folds, 1 rep, minimal BGLR) ---------------------
cat("  [6/6] Running ME CV (CV1, K=3, NIter=1, b_iter=100)...\n")
t0 <- proc.time()

result_cv <- tryCatch(
  getME_CV(
    DT_1_Filt_List = DT_1_Filt_List,
    genoDat_List   = genoDat_List,
    traits         = traitsME,
    KG = NULL, KE = NULL,
    CVMet        = "CV1",
    factVar      = envVarME,
    K            = 3L,
    NIter        = 1L,
    KMethod      = "Linear",
    FitEnvModels = FALSE,
    Reaction     = FALSE,
    dimension_KE = NULL,
    bandwidth    = 1,
    quantil      = 0.5,
    fixedME      = envVarME,
    envVar       = envVarME,
    IDColsME     = IDColsME,
    IDColME      = IDColME,
    LocME        = "Loc",
    YrME         = "Year",
    b_iter   = 100L, b_burnin = 30L, b_thin = 5L,
    b_tol    = 1e-10, b_R2 = 0.5, b_digits = 4L
  ),
  error = function(e) { message("  ERROR in getME_CV: ", conditionMessage(e)); NULL }
)

elapsed <- round((proc.time() - t0)[3], 1)

if (!is.null(result_cv)) {
  summ <- tryCatch(
    summarize_ME_CV_fits(result_cv$results[[1]], cvMet = "CV1"),
    error = function(e) { message("  ERROR in summarize: ", conditionMessage(e)); NULL }
  )
  if (!is.null(summ)) {
    stopifnot("metrics_summary must have rows" = nrow(summ$metrics_summary) > 0)
    stopifnot("cor_mean must be in [-1, 1]" =
      all(is.na(summ$metrics_summary$cor_mean) |
          (summ$metrics_summary$cor_mean >= -1 & summ$metrics_summary$cor_mean <= 1)))

    check_snapshot(summ, "pyt23_me_cv1_yield")
    cat("  [6/6] PASS: ME CV1 complete in", elapsed, "s\n")
    cat("    Models:", paste(as.character(summ$metrics_summary$model), collapse=", "), "\n")
    cat("    cor_mean:", paste(round(summ$metrics_summary$cor_mean, 3), collapse=", "), "\n")
  } else {
    cat("  FAIL: summarize_ME_CV_fits returned NULL\n")
  }
} else {
  cat("  FAIL: getME_CV returned NULL\n")
}

cat("--- PYT23 full pipeline test complete ---\n")

} # end data file exists check
