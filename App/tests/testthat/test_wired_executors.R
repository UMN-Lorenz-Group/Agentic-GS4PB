# tests/testthat/test_wired_executors.R
#
# The five steps that used to be refused with NOT_WIRED — training-set
# optimisation, PC analysis, the G matrix, the weather download and the
# environmental kernel — now have executors in app.R, along with kin_qc, which
# is new: the G matrix is estimated from the matrix kinship QC produces, so
# wiring gmat without it would still have needed a human click. The executors
# themselves need a Shiny session, so what is tested here is everything that
# decides
# whether running one is even sensible, which is where the old versions failed:
#
#   * each step reads its parameters from its tab's widgets, so an override
#     that disagrees with the screen has to be refused rather than ignored;
#   * each depends on a result the tab produced earlier (a QC-filtered marker
#     matrix, the selected genotype table, a fetched weather series), not just
#     on a loaded VCF, and an unmet dependency used to surface as an empty
#     Shiny silent error;
#   * optimisation can exit cleanly having produced nothing at all.
#
# load_vcf stays unwired on purpose and is tested as such.
#
# Run with: testthat::test_file("tests/testthat/test_wired_executors.R")

library(testthat)

wx_find_root <- function(start = getwd(), max_up = 4) {
  d <- normalizePath(start, winslash = "/", mustWork = FALSE)
  for (i in seq_len(max_up + 1)) {
    if (file.exists(file.path(d, "ai_module", "action_registry.R"))) return(d)
    parent <- dirname(d)
    if (identical(parent, d)) break
    d <- parent
  }
  NULL
}

WX_ROOT <- wx_find_root()
if (!is.null(WX_ROOT)) {
  source(file.path(WX_ROOT, "ai_module", "action_registry.R"))
  source(file.path(WX_ROOT, "ai_module", "profiler.R"))
  source(file.path(WX_ROOT, "ai_module", "job_manager.R"))
}
wx_skip <- function()
  if (is.null(WX_ROOT)) skip("could not locate App/ai_module")

# Facts default to "everything upstream is done", so each test only has to
# state the one thing it is taking away.
WX_FACTS_OK <- list(
  vcf_loaded = TRUE, filt1_done = TRUE, filt2_done = TRUE, impute_done = TRUE,
  se_data_ready = TRUE, mt_data_ready = TRUE, me_data_ready = TRUE,
  ec_data_ready = TRUE, loc_coords_loaded = TRUE, env_kernel_ready = TRUE,
  kin_qc_done = TRUE, kin_table_ready = TRUE, pc_table_ready = TRUE,
  traits_se_selected = 2L, traits_me_selected = 2L,
  pheno_se_loaded = TRUE, pheno_me_loaded = TRUE
)

wx_ctx <- function(inputs = list(), facts = list()) {
  f <- modifyList(WX_FACTS_OK, facts)
  step_ctx(input = function(id) inputs[[id]],
           get   = function(name) f[[name]])
}

# Widget values that satisfy every step tested here.
WX_INPUTS_OK <- list(
  pcGenoSel = "Imputed", nPCsComp = 3L,
  kinGmethod = "VanRaden",
  kinGenoSel = "Imputed", kinMAF = 0.02, kinMarkerCR = 0.2, kinIndCR = 0.20,
  kinHetero = 0.7, kinFis = 1, kinImpute = TRUE,
  processWth = "raw", GaussKE = FALSE,
  startDate = as.Date("2023-05-01"), endDate = as.Date("2023-09-30"),
  noCandidates = 300L, noToSelect = 100L, optCriteria = "PEVMEAN2"
)

wx_check <- function(step_id, inputs = list(), facts = list(), overrides = list())
  check_step(step_id, wx_ctx(modifyList(WX_INPUTS_OK, inputs), facts),
             overrides = overrides)

# ---- 1. the five steps are reachable at all --------------------------------

test_that("each newly wired step passes its checks when its tab is ready", {
  wx_skip()
  for (id in c("ts_optim", "pc_analysis", "kin_qc", "gmat", "ec_fetch", "env_kernel")) {
    res <- wx_check(id)
    expect_true(isTRUE(res$ok),
                info = paste0(id, " was refused: ", res$code, " - ", res$reason))
  }
})

test_that("every step except load_vcf is something the assistant may start", {
  wx_skip()
  reg <- gs4pb_registry()
  not_runnable <- names(reg)[!vapply(reg, function(s) isTRUE(s$agent_runnable),
                                     logical(1))]
  # load_vcf needs the browser file chooser. Anything else appearing here is a
  # step the assistant will refuse before the governor ever sees it.
  expect_identical(not_runnable, "load_vcf")
})

test_that("the new context facts are declared, so ctx_get does not stop", {
  wx_skip()
  new_facts <- c("kin_qc_done", "kin_table_ready", "pc_table_ready")
  expect_true(all(new_facts %in% GS4PB_CTX_FACTS))
  for (f in new_facts) expect_silent(ctx_get(wx_ctx(), f))
})

test_that("kin_qc declares the same parameters it enforces on screen", {
  wx_skip()
  # The step's params and its params-on-screen contract are the same object in
  # the registry; this is what makes a drifting copy impossible.
  step <- gs4pb_registry()$kin_qc
  expect_setequal(names(step$params),
                  c("kinGenoSel", "maf", "markerCallRate", "indCallRate",
                    "heterozygosity", "Fis", "impute"))
  for (nm in names(step$params)) {
    res <- wx_check("kin_qc", overrides = setNames(
      list(if (is.logical(step$params[[nm]]$default))
             !isTRUE(step$params[[nm]]$default)
           else if (identical(step$params[[nm]]$type, "enum")) "Raw"
           else step$params[[nm]]$default / 2), nm))
    expect_identical(res$code, "PARAMS_ON_SCREEN_ONLY",
                     info = paste("kin_qc accepted an off-screen", nm))
  }
})

test_that("gmat points at the kin_qc step rather than at a button to press", {
  wx_skip()
  # The fix text used to tell the user to press 'Run QC Filtering' themselves,
  # which was the only option while kin_qc had no executor.
  res <- wx_check("gmat", facts = list(kin_qc_done = FALSE))
  expect_identical(res$code, "NO_KIN_QC")
  expect_match(res$fix, "kin_qc", fixed = TRUE)
})

test_that("kin_qc is refused when the table it would filter does not exist", {
  wx_skip()
  res <- wx_check("kin_qc", facts = list(kin_table_ready = FALSE))
  expect_false(isTRUE(res$ok))
  expect_identical(res$code, "NO_KIN_TABLE")
})

# ---- 2. dependencies on earlier results, not just on the VCF ---------------

test_that("gmat is refused when kinship QC has not been run", {
  wx_skip()
  # getGmat() is handed kinQCResult()$M.clean, so without QC there is no marker
  # matrix at all: the observer's req() stopped quietly and the step reported
  # nothing a user could act on.
  res <- wx_check("gmat", facts = list(kin_qc_done = FALSE))
  expect_false(isTRUE(res$ok))
  expect_identical(res$code, "NO_KIN_QC")
  expect_match(res$reason, "cleaned marker matrix")
})

test_that("pc_analysis is refused when the selected genotype table does not exist", {
  wx_skip()
  # The tab defaults to "Imputed", which is absent until imputation has run.
  res <- wx_check("pc_analysis", facts = list(pc_table_ready = FALSE))
  expect_false(isTRUE(res$ok))
  expect_identical(res$code, "NO_PC_TABLE")
  expect_true(nzchar(res$reason))
})

test_that("env_kernel is refused before the covariates have been fetched", {
  wx_skip()
  res <- wx_check("env_kernel", facts = list(ec_data_ready = FALSE))
  expect_false(isTRUE(res$ok))
  expect_identical(res$code, "NO_EC_DATA")
})

test_that("ec_fetch is refused without a coordinates file", {
  wx_skip()
  res <- wx_check("ec_fetch", facts = list(loc_coords_loaded = FALSE))
  expect_false(isTRUE(res$ok))
  expect_identical(res$code, "NO_LOC_COORDS")
})

# ---- 3. the weather window ------------------------------------------------

test_that("ec_fetch is refused when the date range is empty or backwards", {
  wx_skip()
  # Both pickers default to today, so an untouched tab would hit NASA POWER for
  # a single day at every location.
  same <- wx_check("ec_fetch", inputs = list(startDate = as.Date("2023-05-01"),
                                             endDate   = as.Date("2023-05-01")))
  expect_identical(same$code, "BAD_DATE_RANGE")
  expect_match(same$reason, "no growing season")

  back <- wx_check("ec_fetch", inputs = list(startDate = as.Date("2023-09-30"),
                                             endDate   = as.Date("2023-05-01")))
  expect_identical(back$code, "BAD_DATE_RANGE")
})

test_that("ec_fetch does not invent a date problem when the pickers are empty", {
  wx_skip()
  # An absent input is "not supplied", not "wrong"; the step is then blocked (or
  # not) by the coordinates file alone.
  res <- wx_check("ec_fetch", inputs = list(startDate = NULL, endDate = NULL))
  expect_true(isTRUE(res$ok))
})

# ---- 4. parameters come from the tab --------------------------------------

test_that("an override that disagrees with the tab is refused, not ignored", {
  wx_skip()
  # Each of these steps computes over input$<widget> inside its observer, so a
  # request for other values would have run with the screen values and reported
  # the requested ones.
  cases <- list(
    list(id = "gmat",        over = list(method = "Yang")),
    list(id = "pc_analysis", over = list(nPCs = 10L)),
    list(id = "env_kernel",  over = list(GaussKE = TRUE)),
    list(id = "ts_optim",    over = list(noToSelect = 50L))
  )
  for (case in cases) {
    res <- wx_check(case$id, overrides = case$over)
    expect_identical(res$code, "PARAMS_ON_SCREEN_ONLY",
                     info = paste0(case$id, " accepted an off-screen override"))
    expect_match(res$fix, "set_parameters", fixed = TRUE)
  }
})

test_that("an override equal to the tab value is accepted", {
  wx_skip()
  res <- wx_check("gmat", overrides = list(method = "VanRaden"))
  expect_true(isTRUE(res$ok))
  expect_identical(res$params$method, "VanRaden")
})

# ---- 5. training-set optimisation -----------------------------------------

test_that("ts_optim accepts multi-trait-only merged data", {
  wx_skip()
  # The tab own guard was checkSTData() || checkMTData(); a precondition that
  # tested only the single-trait flag would have blocked a legitimate run.
  res <- wx_check("ts_optim", facts = list(se_data_ready = FALSE,
                                           mt_data_ready = TRUE))
  expect_true(isTRUE(res$ok))
})

test_that("ts_optim is refused when neither SE shape is merged", {
  wx_skip()
  res <- wx_check("ts_optim", facts = list(se_data_ready = FALSE,
                                           mt_data_ready = FALSE))
  expect_false(isTRUE(res$ok))
  expect_identical(res$code, "SE_NOT_MERGED")
})

test_that("ts_optim is refused when the training set is not smaller than the candidates", {
  wx_skip()
  res <- wx_check("ts_optim", inputs = list(noCandidates = 100L, noToSelect = 100L))
  expect_identical(res$code, "SELECT_EXCEEDS_CANDIDATES")
  expect_match(res$reason, "nothing left to predict")
  expect_true(nzchar(res$fix))
})

test_that("ts_optim is not blocked on a candidate size the tab has not set yet", {
  wx_skip()
  # noCandidates is filled in by the merge step; before that it is absent and
  # the step is blocked by SE_NOT_MERGED, which is the honest reason.
  res <- wx_check("ts_optim", inputs = list(noCandidates = NULL))
  expect_false(identical(res$code, "SELECT_EXCEEDS_CANDIDATES"))
})

# ---- 6. an optimisation that produced nothing is not a success -------------

test_that("classify_ts_optim_result fails a run that returned nothing", {
  wx_skip()
  # The worker returns NULL when STPGA or the random draw came back empty, and
  # it gets there by exiting cleanly — so the job would settle as "done" and the
  # tab would then subscript NULL.
  v <- classify_ts_optim_result(NULL)
  expect_false(v$ok)
  expect_match(v$reason, "no training sets")

  expect_false(classify_ts_optim_result(list())$ok)
  expect_false(classify_ts_optim_result(list(1, 2))$ok)
  expect_false(classify_ts_optim_result(list(NULL, 1:3, 4:6))$ok)
})

test_that("classify_ts_optim_result passes a complete result", {
  wx_skip()
  tab <- matrix(c(0.5, 0.4, 0.5, 0.4, 0.5, 0.4), nrow = 2)
  v <- classify_ts_optim_result(list(tab, c("A", "B"), c("C", "D")))
  expect_true(v$ok)
  expect_null(v$reason)
})

# ---- 7. the observers that report completion ------------------------------
# PC analysis, the G matrix and the environmental kernel signal with an `ok`
# flag; the weather download instead carries a `fail` reason that it clears on
# success, because every exit from its body is an early return(). Both shapes
# are easy to get backwards, and getting one backwards means a plan either
# stalls for the full deadline or calls a failure a success.

wx_skip_shiny <- function() {
  if (!requireNamespace("shiny", quietly = TRUE)) skip("shiny not installed")
  if (!exists("testServer", where = asNamespace("shiny"), mode = "function"))
    skip("shiny::testServer() not available")
}

# Mirrors observeEvent(input$getEnvData, ...).
wx_fail_sentinel_server <- function(signals) {
  function(input, output, session) {
    shiny::observeEvent(input$go, {
      fail <- "no weather data was returned"
      on.exit({
        signals$n      <- (if (is.null(signals$n)) 0L else signals$n) + 1L
        signals$ok     <- is.null(fail)
        signals$reason <- fail
      }, add = TRUE)
      if (identical(input$mode, "no_file")) {
        fail <- "no location-coordinates CSV has been uploaded"
        return()
      }
      if (identical(input$mode, "download_failed")) return()
      fail <- NULL
    })
  }
}

test_that("the fetch observer clears its failure reason only on success", {
  wx_skip_shiny()
  sig <- new.env(parent = emptyenv())
  shiny::testServer(wx_fail_sentinel_server(sig), {
    session$setInputs(mode = "ok", go = 1)
  })
  expect_identical(sig$n, 1L)
  expect_true(isTRUE(sig$ok))
  expect_null(sig$reason)
})

test_that("the fetch observer names which early return it took", {
  wx_skip_shiny()
  sig <- new.env(parent = emptyenv())
  shiny::testServer(wx_fail_sentinel_server(sig), {
    session$setInputs(mode = "no_file", go = 1)
  })
  expect_false(isTRUE(sig$ok))
  expect_match(sig$reason, "coordinates")

  sig2 <- new.env(parent = emptyenv())
  shiny::testServer(wx_fail_sentinel_server(sig2), {
    session$setInputs(mode = "download_failed", go = 1)
  })
  expect_false(isTRUE(sig2$ok))
  expect_match(sig2$reason, "no weather data")
})
