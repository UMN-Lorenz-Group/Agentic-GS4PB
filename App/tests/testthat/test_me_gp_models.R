# tests/testthat/test_me_gp_models.R
# ME genomic-prediction model labelling, with emphasis on the enviromics (E-)
# and reaction-norm (RN-) variants.
#
# These are fast: they exercise the labelling and table/plot plumbing with
# synthetic prediction output, no BGGE/BGLR fitting and no Java. The heavy
# end-to-end path is tests/integration/test_me_gp_env_reaction.R.
#
# Background: the same three models were previously named three different ways
# (dropdown / CV tables / GP tables) and the labels were defined independently
# in getCombinedTab() and getModelPredictiveAbilityPlots(). Those two had
# drifted -- the plot function had no reaction-norm branch, so an RN run wrote
# plots titled and named E* while the matching table said RN-*. Labels now come
# from getMEModelLabels() in both places; these tests pin that down.
#
# Run with: testthat::test_file("tests/testthat/test_me_gp_models.R")
# or via:   Rscript tests/run_tests.R

library(testthat)

# ---- Fixtures --------------------------------------------------------------

# Synthetic ME GP output in the shape fitMEModels_LOFO_Pred() returns:
#   outputListME$preds[[trait]][[model]] = data.frame(uniqID, Strain, Env, Obs, Pred)
# Three models per trait, matching the three ME model variants.
make_me_preds <- function(traits = "Yield", n_strain = 12, envs = c("MN_2024", "IA_2024"),
                          n_models = 3L, seed = 7) {
  set.seed(seed)
  strains <- sprintf("L%03d", seq_len(n_strain))
  grid    <- expand.grid(Strain = strains, Env = envs, stringsAsFactors = FALSE)
  grid$uniqID <- paste(grid$Strain, grid$Env, sep = "_")

  preds <- lapply(seq_along(traits), function(tr) {
    lapply(seq_len(n_models), function(m) {
      obs <- rnorm(nrow(grid), mean = 50, sd = 5)
      data.frame(
        uniqID = grid$uniqID,
        Strain = grid$Strain,
        Env    = grid$Env,
        Obs    = obs,
        # each model predicts slightly differently so columns are distinguishable
        Pred   = obs + rnorm(nrow(grid), sd = 1) + m,
        stringsAsFactors = FALSE
      )
    })
  })
  list(preds = preds)
}

ME_IDCOLS <- c("uniqID", "Strain", "Loc")
ME_IDCOL  <- "uniqID"
ME_ENVVAR <- "Loc"

# getCombinedTab maps the env column in IDColsME to "Env", so the prediction
# frames carry Env while IDColsME still names the original variable.

# ---- getMEModelLabels ------------------------------------------------------

test_that("getMEModelLabels: base models carry no covariate suffix", {
  expect_equal(getMEModelLabels(FALSE, FALSE), c("G+E", "G+E+GxE", "G+E+GxEi"))
})

test_that("getMEModelLabels: enviromics adds the W kernel to every model", {
  expect_equal(getMEModelLabels(TRUE, FALSE),
               c("G+E+W", "G+E+GxE+W", "G+E+GxEi+W"))
})

test_that("getMEModelLabels: reaction norm adds W and GxW", {
  expect_equal(getMEModelLabels(TRUE, TRUE),
               c("G+E+W+GxW", "G+E+GxE+W+GxW", "G+E+GxEi+W+GxW"))
})

test_that("getMEModelLabels: reaction norm takes precedence over fitEnvCov", {
  # The reaction-norm option fits W as well, so reaction=TRUE wins regardless of
  # the enviromics checkbox. Both must give the same labels.
  expect_equal(getMEModelLabels(FALSE, TRUE), getMEModelLabels(TRUE, TRUE))
})

test_that("getMEModelLabels: always returns exactly 3 labels, one per model", {
  # preds[[trait]] has one entry per model; a mismatch would mislabel columns.
  for (fe in c(FALSE, TRUE)) for (rx in c(FALSE, TRUE)) {
    expect_length(getMEModelLabels(fe, rx), 3L)
  }
})

test_that("getMEModelLabels: labels are unique within every variant", {
  for (fe in c(FALSE, TRUE)) for (rx in c(FALSE, TRUE)) {
    lab <- getMEModelLabels(fe, rx)
    expect_equal(anyDuplicated(lab), 0L)
  }
})

test_that("getMEModelLabels: defaults to the base models", {
  # Called with no arguments by older code paths.
  expect_equal(getMEModelLabels(), c("G+E", "G+E+GxE", "G+E+GxEi"))
})

# ---- getCombinedTab: E- and RN- column labels ------------------------------

test_that("getCombinedTab: base run labels columns with the plain models", {
  out <- make_me_preds()
  tab <- getCombinedTab(out, "Yield", ME_IDCOLS, ME_IDCOL, ME_ENVVAR,
                        fitEnvCov = FALSE, reaction = FALSE)

  expect_true(all(c("YieldObs-G+E", "YieldPred-G+E",
                    "YieldObs-G+E+GxE", "YieldPred-G+E+GxE",
                    "YieldObs-G+E+GxEi", "YieldPred-G+E+GxEi") %in% names(tab)))
  # no enviromics terms leaked into a non-enviromics run
  expect_false(any(grepl("W", names(tab), fixed = TRUE)))
})

test_that("getCombinedTab: enviromics run labels every model with +W", {
  out <- make_me_preds()
  tab <- getCombinedTab(out, "Yield", ME_IDCOLS, ME_IDCOL, ME_ENVVAR,
                        fitEnvCov = TRUE, reaction = FALSE)

  expect_true(all(c("YieldPred-G+E+W", "YieldPred-G+E+GxE+W",
                    "YieldPred-G+E+GxEi+W") %in% names(tab)))
  # W main effect only — no genotype x covariate interaction
  expect_false(any(grepl("GxW", names(tab), fixed = TRUE)))
})

test_that("getCombinedTab: reaction-norm run labels every model with +W+GxW", {
  out <- make_me_preds()
  tab <- getCombinedTab(out, "Yield", ME_IDCOLS, ME_IDCOL, ME_ENVVAR,
                        fitEnvCov = TRUE, reaction = TRUE)

  expect_true(all(c("YieldPred-G+E+W+GxW", "YieldPred-G+E+GxE+W+GxW",
                    "YieldPred-G+E+GxEi+W+GxW") %in% names(tab)))
  pred_cols <- grep("^YieldPred-", names(tab), value = TRUE)
  expect_true(all(grepl("GxW", pred_cols, fixed = TRUE)))
})

test_that("getCombinedTab: reaction norm alone still yields RN labels", {
  # Mirrors getMEModelLabels' precedence rule through the table builder.
  out <- make_me_preds()
  tab_rn_only <- getCombinedTab(out, "Yield", ME_IDCOLS, ME_IDCOL, ME_ENVVAR,
                                fitEnvCov = FALSE, reaction = TRUE)
  tab_both    <- getCombinedTab(out, "Yield", ME_IDCOLS, ME_IDCOL, ME_ENVVAR,
                                fitEnvCov = TRUE,  reaction = TRUE)
  expect_equal(names(tab_rn_only), names(tab_both))
})

test_that("getCombinedTab: column labels match getMEModelLabels for every variant", {
  # The invariant that keeps the table, the plots and the AI context in step.
  out <- make_me_preds()
  for (fe in c(FALSE, TRUE)) for (rx in c(FALSE, TRUE)) {
    tab <- getCombinedTab(out, "Yield", ME_IDCOLS, ME_IDCOL, ME_ENVVAR,
                          fitEnvCov = fe, reaction = rx)
    expected <- paste0("YieldPred-", getMEModelLabels(fe, rx))
    expect_true(all(expected %in% names(tab)),
                info = paste("fitEnvCov =", fe, "reaction =", rx))
  }
})

test_that("getCombinedTab: keeps one row per genotype-environment and the ID columns", {
  out <- make_me_preds(n_strain = 12, envs = c("MN_2024", "IA_2024"))
  tab <- getCombinedTab(out, "Yield", ME_IDCOLS, ME_IDCOL, ME_ENVVAR,
                        fitEnvCov = TRUE, reaction = TRUE)

  expect_equal(nrow(tab), 24L)              # 12 strains x 2 environments
  expect_true(all(c("UniqID", "Strain", "Env") %in% names(tab)))
  expect_equal(anyDuplicated(tab$UniqID), 0L)
})

test_that("getCombinedTab: prediction values survive relabelling intact", {
  # Renaming must not reorder or corrupt the values it renames.
  out <- make_me_preds()
  tab <- getCombinedTab(out, "Yield", ME_IDCOLS, ME_IDCOL, ME_ENVVAR,
                        fitEnvCov = TRUE, reaction = TRUE)

  src <- out$preds[[1]][[2]]                      # second model
  got <- tab[match(src$uniqID, tab$UniqID), "YieldPred-G+E+GxE+W+GxW"]
  expect_equal(as.numeric(got), src$Pred)
})

test_that("getCombinedTab: multi-trait run prefixes each trait separately", {
  out <- make_me_preds(traits = c("Yield", "Protein"))
  tab <- getCombinedTab(out, c("Yield", "Protein"), ME_IDCOLS, ME_IDCOL, ME_ENVVAR,
                        fitEnvCov = TRUE, reaction = TRUE)

  expect_true("YieldPred-G+E+GxE+W+GxW"   %in% names(tab))
  expect_true("ProteinPred-G+E+GxE+W+GxW" %in% names(tab))
  expect_length(grep("^YieldPred-",   names(tab)), 3L)
  expect_length(grep("^ProteinPred-", names(tab)), 3L)
})

# ---- getModelPredictiveAbilityPlots: E- and RN- filenames ------------------

test_that("getModelPredictiveAbilityPlots: enviromics run names plots with +W", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("dplyr")

  out  <- make_me_preds(n_strain = 40)
  pdir <- file.path(tempdir(), "me_gp_plots_e")
  dir.create(pdir, showWarnings = FALSE, recursive = TRUE)
  on.exit(unlink(pdir, recursive = TRUE), add = TRUE)

  for (ii in 1:3) {
    getModelPredictiveAbilityPlots(out, "Yield", ME_IDCOLS, ME_IDCOL,
                                   fitEnvCov = TRUE, nModel = ii,
                                   outDirPath = pdir, reaction = FALSE)
  }

  expect_setequal(
    list.files(pdir, pattern = "\\.png$"),
    paste0(getMEModelLabels(TRUE, FALSE), "_Model_PredAbility_PercentileGrid.png"))
})

test_that("getModelPredictiveAbilityPlots: reaction-norm run names plots with +W+GxW", {
  # Regression test. This function had no reaction-norm branch, so an RN run
  # silently produced plots named for the enviromics models instead -- the same
  # model appearing under two different names in one set of results.
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("dplyr")

  out  <- make_me_preds(n_strain = 40)
  pdir <- file.path(tempdir(), "me_gp_plots_rn")
  dir.create(pdir, showWarnings = FALSE, recursive = TRUE)
  on.exit(unlink(pdir, recursive = TRUE), add = TRUE)

  for (ii in 1:3) {
    getModelPredictiveAbilityPlots(out, "Yield", ME_IDCOLS, ME_IDCOL,
                                   fitEnvCov = TRUE, nModel = ii,
                                   outDirPath = pdir, reaction = TRUE)
  }

  written <- list.files(pdir, pattern = "\\.png$")
  expect_setequal(
    written,
    paste0(getMEModelLabels(TRUE, TRUE), "_Model_PredAbility_PercentileGrid.png"))
  # the specific symptom of the old bug
  expect_false(any(grepl("^EM", written)))
  expect_true(all(grepl("GxW", written, fixed = TRUE)))
})

test_that("getModelPredictiveAbilityPlots: plot files line up with table columns", {
  # Cross-check the two label sites against each other, for every variant.
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("dplyr")

  out <- make_me_preds(n_strain = 40)
  for (fe in c(FALSE, TRUE)) for (rx in c(FALSE, TRUE)) {
    pdir <- file.path(tempdir(), sprintf("me_gp_plots_%s_%s", fe, rx))
    dir.create(pdir, showWarnings = FALSE, recursive = TRUE)
    on.exit(unlink(pdir, recursive = TRUE), add = TRUE)

    getModelPredictiveAbilityPlots(out, "Yield", ME_IDCOLS, ME_IDCOL,
                                   fitEnvCov = fe, nModel = 2L,
                                   outDirPath = pdir, reaction = rx)

    tab      <- getCombinedTab(out, "Yield", ME_IDCOLS, ME_IDCOL, ME_ENVVAR, fe, rx)
    from_png <- sub("_Model_PredAbility_PercentileGrid\\.png$", "",
                    list.files(pdir, pattern = "\\.png$"))
    expect_true(paste0("YieldPred-", from_png) %in% names(tab),
                info = paste("fitEnvCov =", fe, "reaction =", rx))
  }
})

test_that("getModelPredictiveAbilityPlots: reaction defaults to FALSE for older callers", {
  # The parameter was added to an existing pipeline function; positional calls
  # that predate it must keep working and keep their base/E labels.
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("dplyr")

  out  <- make_me_preds(n_strain = 40)
  pdir <- file.path(tempdir(), "me_gp_plots_default")
  dir.create(pdir, showWarnings = FALSE, recursive = TRUE)
  on.exit(unlink(pdir, recursive = TRUE), add = TRUE)

  getModelPredictiveAbilityPlots(out, "Yield", ME_IDCOLS, ME_IDCOL, FALSE, 1L, pdir)

  expect_equal(list.files(pdir, pattern = "\\.png$"),
               "G+E_Model_PredAbility_PercentileGrid.png")
})
