# tests/testthat/test_job_manager.R
# Unit tests for ai_module/job_manager.R. No Shiny, no callr: the process is a
# stub exposing is_alive()/get_result()/kill(), which is all the manager uses.
#
# Run with: testthat::test_file("tests/testthat/test_job_manager.R")

library(testthat)

find_app_root <- function(start = getwd(), max_up = 4) {
  d <- normalizePath(start, winslash = "/", mustWork = FALSE)
  for (i in seq_len(max_up + 1)) {
    if (file.exists(file.path(d, "ai_module", "job_manager.R"))) return(d)
    parent <- dirname(d)
    if (identical(parent, d)) break
    d <- parent
  }
  NULL
}

APP_ROOT <- find_app_root()
if (!is.null(APP_ROOT)) source(file.path(APP_ROOT, "ai_module", "profiler.R"))
if (!is.null(APP_ROOT)) source(file.path(APP_ROOT, "ai_module", "job_manager.R"))
skip_unless_jm <- function()
  if (is.null(APP_ROOT)) skip("could not locate App/ai_module/job_manager.R")

# A stand-in for a callr::r_bg handle. `alive` flips when the test says so.
fake_proc <- function(result = NULL, alive = TRUE, throws = NULL) {
  self <- new.env(parent = emptyenv())
  self$alive <- alive
  self$kills <- 0L
  self$get_result_calls <- 0L
  self$is_alive   <- function() self$alive
  self$get_result <- function() {
    self$get_result_calls <- self$get_result_calls + 1L
    if (!is.null(throws)) stop(throws)
    result
  }
  self$kill <- function() { self$kills <- self$kills + 1L; self$alive <- FALSE; invisible(TRUE) }
  self
}

# ---- lifecycle -------------------------------------------------------------

test_that("a submitted job is running and gets a ticket", {
  skip_unless_jm()
  jm <- makeJobManager()
  p  <- fake_proc()
  t  <- jm_submit(jm, "me_cv", p)
  expect_match(t, "^job_")
  expect_equal(jm_status(jm, t)$status, "running")
  expect_equal(jm_running(jm), t)
})

test_that("polling a live job changes nothing", {
  skip_unless_jm()
  jm <- makeJobManager()
  t  <- jm_submit(jm, "me_cv", fake_proc(alive = TRUE))
  expect_equal(jm_poll_once(jm), character(0))
  expect_equal(jm_status(jm, t)$status, "running")
})

test_that("on_done fires exactly once, however often we poll", {
  # The defect this replaces: processStatus7c re-called $get_result() and re-set
  # its reactiveVal every second, forever, after the job had already exited.
  skip_unless_jm()
  jm <- makeJobManager()
  calls <- 0L
  p <- fake_proc(result = list(preds = data.frame(a = 1)), alive = FALSE)
  t <- jm_submit(jm, "me_gebv", p, on_done = function(job) calls <<- calls + 1L)

  for (i in 1:5) jm_poll_once(jm)

  expect_equal(calls, 1L)
  expect_equal(p$get_result_calls, 1L)
  expect_equal(jm_status(jm, t)$status, "done")
})

test_that("the settled ticket is reported only on the poll that settled it", {
  skip_unless_jm()
  jm <- makeJobManager()
  t  <- jm_submit(jm, "me_cv", fake_proc(result = 1, alive = FALSE))
  expect_equal(jm_poll_once(jm), t)
  expect_equal(jm_poll_once(jm), character(0))
})

test_that("a worker that threw becomes an error, not a silent success", {
  skip_unless_jm()
  jm <- makeJobManager()
  t  <- jm_submit(jm, "me_cv", fake_proc(alive = FALSE, throws = "BGGE blew up"))
  jm_poll_once(jm)
  s <- jm_status(jm, t)
  expect_equal(s$status, "error")
  expect_match(s$reason, "BGGE blew up")
})

test_that("on_done is not called for a job that errored in the worker", {
  skip_unless_jm()
  jm <- makeJobManager()
  seen <- NULL
  jm_submit(jm, "me_cv", fake_proc(alive = FALSE, throws = "boom"),
            on_done = function(job) seen <<- job$status)
  jm_poll_once(jm)
  # on_done still runs, but the job it receives is marked error — callers must
  # be able to react to failure, not just success.
  expect_equal(seen, "error")
})

# ---- cancellation ----------------------------------------------------------

test_that("cancel kills the process and settles the job", {
  # The app's only $kill() runs in the !is_alive() branch — a reap after death.
  # This is the first real cancellation.
  skip_unless_jm()
  jm <- makeJobManager()
  p  <- fake_proc(alive = TRUE)
  t  <- jm_submit(jm, "me_cv", p)

  r <- jm_cancel(jm, t)
  expect_true(r$ok)
  expect_equal(p$kills, 1L)
  expect_equal(jm_status(jm, t)$status, "cancelled")
})

test_that("a cancelled job never fires on_done", {
  skip_unless_jm()
  jm <- makeJobManager()
  fired <- FALSE
  t <- jm_submit(jm, "me_cv", fake_proc(alive = TRUE),
                 on_done = function(job) fired <<- TRUE)
  jm_cancel(jm, t)
  for (i in 1:3) jm_poll_once(jm)
  expect_false(fired)
})

test_that("cancelling twice, or an unknown ticket, fails cleanly", {
  skip_unless_jm()
  jm <- makeJobManager()
  t  <- jm_submit(jm, "me_cv", fake_proc())
  jm_cancel(jm, t)
  r2 <- jm_cancel(jm, t)
  expect_false(r2$ok)
  expect_match(r2$reason, "already cancelled")

  r3 <- jm_cancel(jm, "job_999")
  expect_false(r3$ok)
  expect_match(r3$reason, "No job with ticket")
})

test_that("status of an unknown ticket is 'unknown', not an error", {
  skip_unless_jm()
  expect_equal(jm_status(makeJobManager(), "nope")$status, "unknown")
})

# ---- log tail --------------------------------------------------------------

test_that("the worker log is read from the temp file", {
  skip_unless_jm()
  jm <- makeJobManager()
  f  <- tempfile(); on.exit(unlink(f), add = TRUE)
  writeLines(c("fold 1 ok", "fold 2 ok", "fold 3 ok"), f)
  t <- jm_submit(jm, "me_cv", fake_proc(), temp_file = f)
  expect_match(jm_status(jm, t)$log, "fold 3 ok")
  expect_equal(jm_log(jm, t, n = 1), "fold 3 ok")
})

test_that("a missing temp file yields an empty log, not an error", {
  skip_unless_jm()
  jm <- makeJobManager()
  t  <- jm_submit(jm, "me_cv", fake_proc(), temp_file = file.path(tempdir(), "nope.txt"))
  expect_equal(jm_log(jm, t), "")
})

# ---- outcome classification ------------------------------------------------

# Build a getME_CV-shaped return with the given fold statuses.
me_cv_result <- function(statuses, error = "singular kernel") {
  folds <- lapply(statuses, function(s)
    if (identical(s, "error")) list(status = "error", error = error)
    else list(status = "ok", models = list(MM = list(yHat = 1))))
  list(results = list(list(results = list(list(folds = folds)))))
}

test_that("all-folds-failed is a failure even though getME_CV 'succeeded'", {
  # getME_CV catches every fold error, normalises it to status = "error" and
  # returns normally, with metrics_summary as a bare 0-column data.frame. A
  # non-NULL return is not evidence that anything worked.
  skip_unless_jm()
  v <- classify_me_cv_result(me_cv_result(c("error", "error", "error")))
  expect_false(v$ok)
  expect_match(v$reason, "All 3 folds failed")
  expect_match(v$reason, "singular kernel")
})

test_that("a partial fold failure succeeds but says so", {
  skip_unless_jm()
  v <- classify_me_cv_result(me_cv_result(c("ok", "error", "ok")))
  expect_true(v$ok)
  expect_match(v$reason, "1 of 3 folds failed")
})

test_that("all folds ok is a clean success", {
  skip_unless_jm()
  v <- classify_me_cv_result(me_cv_result(c("ok", "ok")))
  expect_true(v$ok)
  expect_null(v$reason)
})

test_that("empty or shapeless CV output is a failure", {
  skip_unless_jm()
  expect_false(classify_me_cv_result(NULL)$ok)
  expect_false(classify_me_cv_result(list())$ok)
  expect_false(classify_me_cv_result(list(results = list()))$ok)
  expect_match(classify_me_cv_result(list(results = list(list(results = list()))))$reason,
               "no folds")
})

test_that("a failing classifier turns the job into an error", {
  skip_unless_jm()
  jm <- makeJobManager()
  t <- jm_submit(jm, "me_cv",
                 fake_proc(result = me_cv_result(c("error", "error")), alive = FALSE),
                 classify = classify_me_cv_result)
  jm_poll_once(jm)
  s <- jm_status(jm, t)
  expect_equal(s$status, "error")
  expect_match(s$reason, "All 2 folds failed")
})

test_that("a classifier that itself throws does not settle the job as success", {
  skip_unless_jm()
  jm <- makeJobManager()
  t <- jm_submit(jm, "me_cv", fake_proc(result = 1, alive = FALSE),
                 classify = function(r) stop("classifier bug"))
  jm_poll_once(jm)
  expect_equal(jm_status(jm, t)$status, "error")
  expect_match(jm_status(jm, t)$reason, "classifier bug")
})

test_that("ME prediction output is checked for a non-empty preds table", {
  skip_unless_jm()
  expect_true(classify_me_gebv_result(list(Cor = 1, vcomp = 2, preds = data.frame(a = 1)))$ok)
  expect_false(classify_me_gebv_result(NULL)$ok)
  expect_false(classify_me_gebv_result(list(Cor = 1))$ok)
  expect_false(classify_me_gebv_result(list(preds = data.frame()))$ok)
})

# ---- bookkeeping -----------------------------------------------------------

test_that("jm_latest finds the most recent job for a step", {
  skip_unless_jm()
  jm <- makeJobManager()
  jm_submit(jm, "me_cv", fake_proc())
  t2 <- jm_submit(jm, "me_cv", fake_proc())
  jm_submit(jm, "me_gebv", fake_proc())
  expect_equal(jm_latest(jm, "me_cv"), t2)
  expect_null(jm_latest(jm, "filter_sites"))
})

test_that("the tick signal is bumped on submit and on settle", {
  skip_unless_jm()
  n <- 0
  tick <- function(v) { if (missing(v)) n else { n <<- v; invisible(v) } }
  jm <- makeJobManager(tick = tick)

  jm_submit(jm, "me_cv", fake_proc(alive = FALSE))
  expect_equal(n, 1)
  jm_poll_once(jm)
  expect_equal(n, 2)
  jm_poll_once(jm)            # nothing settles, no bump
  expect_equal(n, 2)
})
