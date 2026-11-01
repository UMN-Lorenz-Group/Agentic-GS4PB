# tests/testthat/test_ui_gated_steps.R
#
# Two fixes, both found by reading a real L3 run log:
#
#  1. run_step() caught every condition with one `error =` handler. A step whose
#     executor read a Shiny reactive that was not ready signalled
#     shiny.silent.error, whose message is "", so the plan halted with
#     "The step could not be started: " and nothing after the colon. A blank
#     reason is not a diagnosis, and "not ready" is not the same as "failed".
#
#  2. registerGSParallel() replaces the registerDoSEQ() fallback that made
#     Windows run cross-validation on one core.
#
# Run with: testthat::test_file("tests/testthat/test_ui_gated_steps.R")

library(testthat)

# ---- setup -----------------------------------------------------------------

find_app_root <- function(start = getwd(), max_up = 4) {
  d <- normalizePath(start, winslash = "/", mustWork = FALSE)
  for (i in seq_len(max_up + 1)) {
    if (file.exists(file.path(d, "ai_module", "action_registry.R"))) return(d)
    parent <- dirname(d)
    if (identical(parent, d)) break
    d <- parent
  }
  NULL
}

APP_ROOT <- find_app_root()
if (!is.null(APP_ROOT)) source(file.path(APP_ROOT, "ai_module", "action_registry.R"))
skip_unless_registry <- function()
  if (is.null(APP_ROOT)) skip("could not locate App/ai_module/action_registry.R")

# A ctx whose inputs and facts are plain lists, keeping every log entry.
fake_ctx <- function(inputs = list(), facts = list()) {
  logged <- new.env(); logged$entries <- list()
  ctx <- step_ctx(
    input  = function(id) inputs[[id]],
    get    = function(name) facts[[name]],
    notify = function(msg, type = "message") invisible(NULL),
    log    = function(entry) { logged$entries <- c(logged$entries, list(entry)); invisible(NULL) }
  )
  ctx$logged <- logged
  ctx
}

# filter_sites is the step that actually halted the plan, so use it here.
filter_ctx <- function()
  fake_ctx(inputs = list(siteMinCnt = 0.80, MAF = 0.02),
           facts  = list(vcf_loaded = TRUE))

# A registry whose filter_sites executor raises whatever the caller wants.
registry_raising <- function(thrower) {
  reg <- gs4pb_registry()
  reg$filter_sites$run <- function(params, ctx) thrower()
  reg
}

# Exactly what shiny::req(FALSE) signals.
shiny_silent <- function() {
  cond <- structure(
    class = c("shiny.silent.error", "error", "condition"),
    list(message = "", call = NULL))
  stop(cond)
}

# ---- 1. a reactive that is not ready is "not ready", not a failure ---------

test_that("an executor's shiny.silent.error becomes NOT_READY, not a blank RUN_ERROR", {
  skip_unless_registry()
  ctx <- filter_ctx()
  res <- run_step("filter_sites", ctx, source = "plan",
                  registry = registry_raising(shiny_silent))

  expect_false(isTRUE(res$ok))
  expect_identical(res$code, "NOT_READY")
  # The whole point: the reason has to say something.
  expect_true(nzchar(res$reason))
  expect_false(grepl(":\\s*$", res$reason))
  expect_true(nzchar(res$fix))
})

test_that("a NOT_READY step is logged as a refusal carrying its reason", {
  skip_unless_registry()
  ctx <- filter_ctx()
  run_step("filter_sites", ctx, source = "plan",
           registry = registry_raising(shiny_silent))

  entries <- ctx$logged$entries
  expect_length(entries, 1L)
  expect_identical(entries[[1]]$kind, "step_refused")
  expect_identical(entries[[1]]$code, "NOT_READY")
  expect_true(nzchar(entries[[1]]$reason))
})

# ---- 2. an error with no message still explains itself ---------------------

test_that("an empty error message does not produce a reason ending in a colon", {
  skip_unless_registry()
  res <- run_step("filter_sites", filter_ctx(), source = "plan",
                  registry = registry_raising(function() stop("")))

  expect_identical(res$code, "RUN_ERROR")
  expect_true(nzchar(res$reason))
  # The old output was literally "The step could not be started: ".
  expect_false(grepl(":\\s*$", res$reason))
  expect_true(grepl("missing input|upstream", res$reason))
})

test_that("a real error message is still passed through verbatim", {
  skip_unless_registry()
  res <- run_step("filter_sites", filter_ctx(), source = "plan",
                  registry = registry_raising(
                    function() stop("TASSEL refused the site filter")))

  expect_identical(res$code, "RUN_ERROR")
  expect_true(grepl("TASSEL refused the site filter", res$reason, fixed = TRUE))
})

# ---- 3. a step that launches work keeps its ticket -------------------------

test_that("an executor returning a job ticket is reported as started, not refused", {
  skip_unless_registry()
  reg <- gs4pb_registry()
  reg$filter_sites$run <- function(params, ctx)
    step_ok("filter_sites", params, kind = "job", ticket = "job_7",
            message = "Filtering sites.")

  ctx <- filter_ctx()
  res <- run_step("filter_sites", ctx, source = "plan", registry = reg)

  # kind = "job" with a ticket is what makes the plan runner wait for the step
  # instead of advancing past work that has only just been queued.
  expect_true(isTRUE(res$ok))
  expect_identical(res$kind, "job")
  expect_identical(res$ticket, "job_7")
  expect_identical(ctx$logged$entries[[1]]$kind, "step_start")
  expect_identical(ctx$logged$entries[[1]]$ticket, "job_7")
})

# ---- 4. the parallel backend ----------------------------------------------
# registerGSParallel() lives in GS_Pipeline_Jan_2026_FnsApp.R, which the suite's
# setup.R sources. Skip when this file is run on its own.

skip_unless_parallel <- function() {
  if (!exists("registerGSParallel", mode = "function"))
    skip("registerGSParallel() not sourced (run via tests/run_tests.R)")
  if (!requireNamespace("foreach", quietly = TRUE) ||
      !requireNamespace("doParallel", quietly = TRUE))
    skip("foreach/doParallel not installed")
}

test_that("registerGSParallel registers a parallel backend and tears it down", {
  skip_unless_parallel()
  stop_fn <- registerGSParallel(2)
  on.exit(try(stop_fn(), silent = TRUE), add = TRUE)

  expect_true(is.function(stop_fn))
  expect_gte(foreach::getDoParWorkers(), 2L)

  stop_fn()
  # Teardown must leave foreach usable, not merely stop the cluster.
  expect_identical(foreach::getDoParWorkers(), 1L)
})

test_that("a foreach loop returns correct results on the registered backend", {
  skip_unless_parallel()
  library(foreach)
  stop_fn <- registerGSParallel(2)
  on.exit(try(stop_fn(), silent = TRUE), add = TRUE)

  out <- foreach(i = 1:6, .combine = c) %dopar% { i^2 }
  expect_identical(out, c(1, 4, 9, 16, 25, 36))
})

test_that("registerGSParallel stays sequential when asked for one core", {
  skip_unless_parallel()
  stop_fn <- registerGSParallel(1)
  on.exit(try(stop_fn(), silent = TRUE), add = TRUE)
  expect_identical(foreach::getDoParWorkers(), 1L)
})

# ---- 5. the observer always reports, however its body leaves ---------------
# The three button observers register uiStepDone() with on.exit so the agent's
# ticket settles whether the work succeeded, failed, or was abandoned by the
# quiet stop withStepError() re-raises for an unmet req(). This exercises that
# exact shape in a real Shiny server, since getting it wrong would either hang
# a plan for the whole timeout or break the human path through the same button.

skip_unless_shiny_test <- function() {
  if (!requireNamespace("shiny", quietly = TRUE)) skip("shiny not installed")
  if (!exists("testServer", where = asNamespace("shiny"), mode = "function"))
    skip("shiny::testServer() not available")
  if (!exists("withStepError", mode = "function"))
    skip("withStepError() not sourced (run via tests/run_tests.R)")
}

# Mirrors the observer pattern used for FilterSites / FilterTaxa / Impute.
ui_gated_server <- function(signals) {
  function(input, output, session) {
    shiny::observeEvent(input$go, {
      ok <- FALSE
      on.exit({
        signals$n  <- (if (is.null(signals$n)) 0L else signals$n) + 1L
        signals$ok <- ok
      }, add = TRUE)
      ok <- isTRUE(withStepError("test step", {
        if (identical(input$mode, "fail"))   stop("the filter blew up")
        if (identical(input$mode, "silent")) {
          cond <- structure(class = c("shiny.silent.error", "error", "condition"),
                            list(message = "", call = NULL))
          stop(cond)
        }
        TRUE
      }))
    })
  }
}

test_that("the observer signals success when the step completes", {
  skip_unless_shiny_test()
  sig <- new.env(parent = emptyenv())
  shiny::testServer(ui_gated_server(sig), {
    session$setInputs(mode = "ok", go = 1)
  })
  expect_identical(sig$n, 1L)
  expect_true(isTRUE(sig$ok))
})

test_that("the observer still signals when the step raises a real error", {
  skip_unless_shiny_test()
  sig <- new.env(parent = emptyenv())
  shiny::testServer(ui_gated_server(sig), {
    session$setInputs(mode = "fail", go = 1)
  })
  # withStepError() shows a notification and returns NULL; the ticket must still
  # settle, as a failure rather than a timeout.
  expect_identical(sig$n, 1L)
  expect_false(isTRUE(sig$ok))
})

test_that("the observer still signals when an unmet req() stops it quietly", {
  skip_unless_shiny_test()
  sig <- new.env(parent = emptyenv())
  # withStepError() re-raises shiny.silent.error, so the observer body does not
  # return normally. on.exit is what keeps the agent from waiting out the whole
  # deadline here.
  try(shiny::testServer(ui_gated_server(sig), {
    session$setInputs(mode = "silent", go = 1)
  }), silent = TRUE)
  expect_identical(sig$n, 1L)
  expect_false(isTRUE(sig$ok))
})

test_that("Windows gets a real parallel backend rather than registerDoSEQ", {
  skip_unless_parallel()
  # The point of the change: on Windows the backend must not be sequential.
  # On Linux this asserts the FORK path still registers workers.
  stop_fn <- registerGSParallel(2)
  on.exit(try(stop_fn(), silent = TRUE), add = TRUE)
  expect_false(identical(foreach::getDoParName(), "doSEQ"))
})
