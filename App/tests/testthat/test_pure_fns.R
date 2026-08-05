# tests/testthat/test_pure_fns.R
# Fast unit tests for pure pipeline functions — no BGGE/BGLR, no Java.
# Run with: testthat::test_file("tests/testthat/test_pure_fns.R")
# or via: Rscript tests/run_tests.R

library(testthat)

# ---- removeDuplicatesFromG -----------------------------------------------

test_that("removeDuplicatesFromG: no duplicates returns G unchanged", {
  G <- matrix(c(1,.2,.1, .2,1,.3, .1,.3,1), 3, 3,
              dimnames = list(c("A","B","C"), c("A","B","C")))
  res <- removeDuplicatesFromG(G, data.frame())
  expect_equal(res$G_clean, G)
  expect_equal(length(res$removed), 0)
  expect_equal(res$n_pairs, 0L)
})

test_that("removeDuplicatesFromG: removes col-2 of each duplicate pair", {
  set.seed(1)
  n <- 4
  base <- matrix(rnorm(n * n), n, n)
  G <- base %*% t(base)
  diag(G) <- 1
  rownames(G) <- colnames(G) <- c("A","B","C","D")

  # declare B and D as duplicates of A and C respectively
  dups <- data.frame(Individual1 = c("A","C"), Individual2 = c("B","D"),
                     stringsAsFactors = FALSE)
  res <- removeDuplicatesFromG(G, dups)

  expect_equal(sort(rownames(res$G_clean)), c("A","C"))
  expect_equal(sort(res$removed), c("B","D"))
  expect_equal(res$n_pairs, 2L)
  expect_equal(dim(res$G_clean), c(2L, 2L))
})

test_that("removeDuplicatesFromG: NULL duplicate list returns G unchanged", {
  G <- diag(3); rownames(G) <- colnames(G) <- c("X","Y","Z")
  res <- removeDuplicatesFromG(G, NULL)
  expect_equal(res$G_clean, G)
  expect_equal(res$n_pairs, 0L)
})

# ---- stdizeCVCovarNames --------------------------------------------------

test_that("stdizeCVCovarNames: renames env variable to 'Env' when it matches EnvVarME", {
  IDCols  <- c("Loc", "Strain", "Year", "LocYear")
  result  <- stdizeCVCovarNames(
    IDColsME     = IDCols,
    StrainME     = "Strain",
    EnvVarME     = "Loc",
    varEnv_MECV  = "Loc",
    fix_MECV     = "Loc",
    factVar_MECV = "Loc"
  )
  # Returns list(varEnv_mod, fix_mod, factVar_mod, IDColsME_mod)
  expect_equal(result[[1]], "Env")   # varEnv_MECV_Mod
  expect_equal(result[[2]], "Env")   # fix_MECV_Mod
  expect_equal(result[[3]], "Env")   # factVar_MECV_Mod
  expect_true("Env" %in% result[[4]])  # IDColsME updated
})

test_that("stdizeCVCovarNames: keeps factVar unchanged when it differs from EnvVarME", {
  IDCols <- c("Loc", "Strain", "Year", "UniqID")
  result <- stdizeCVCovarNames(
    IDColsME     = IDCols,
    StrainME     = "Strain",
    EnvVarME     = "Loc",
    varEnv_MECV  = "Loc",
    fix_MECV     = "Loc",
    factVar_MECV = "UniqID"   # different from EnvVarME
  )
  expect_equal(result[[3]], "UniqID")  # factVar unchanged
})

# ---- getGenoPC -----------------------------------------------------------

test_that("getGenoPC: returns pcDF with Strain column and nPCs PC columns", {
  # Build minimal genotype data frame (5 cols for SNP info + sample cols)
  set.seed(42)
  n_snp <- 30; n_samp <- 12
  meta  <- data.frame(SNPID    = paste0("ss", seq_len(n_snp)),
                      Chrom    = "1",
                      Position = seq_len(n_snp),
                      REF      = "A", ALT = "T",
                      stringsAsFactors = FALSE)
  geno  <- matrix(sample(0:2, n_snp * n_samp, replace = TRUE),
                  nrow = n_snp, ncol = n_samp)
  colnames(geno) <- paste0("Sample", seq_len(n_samp))
  genoDF <- cbind(meta, as.data.frame(geno))

  res <- getGenoPC(genoDF, nPCs = 3)

  expect_true(is.list(res))
  expect_true("pcDF" %in% names(res))
  expect_true("Strain" %in% colnames(res$pcDF))
  expect_true(all(paste0("PC", 1:3) %in% colnames(res$pcDF)))
  expect_equal(nrow(res$pcDF), n_samp)
})
