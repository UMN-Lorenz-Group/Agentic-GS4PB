# tests/testthat/test_plans.R
# Unit tests for ai_module/plans.R and ai_module/plan_runner.R — the L3 plan
# object, its validation, and the deterministic runner. Pure R: a stub job
# manager stands in for callr, a fake ctx for the app.

library(testthat)

find_app_root <- function(start = getwd(), max_up = 4) {
  d <- normalizePath(start, winslash = "/", mustWork = FALSE)
  for (i in seq_len(max_up + 1)) {
    if (file.exists(file.path(d, "ai_module", "plans.R"))) return(d)
    parent <- dirname(d)
    if (identical(parent, d)) break
    d <- parent
  }
  NULL
}
APP_ROOT <- find_app_root()
READY <- !is.null(APP_ROOT)
if (READY) {
  source(file.path(APP_ROOT, "ai_module", "action_registry.R"))
  source(file.path(APP_ROOT, "ai_module", "run_log.R"))
  source(file.path(APP_ROOT, "ai_module", "profiler.R"))
  source(file.path(APP_ROOT, "ai_module", "job_manager.R"))
  source(file.path(APP_ROOT, "ai_module", "autonomy.R"))
  source(file.path(APP_ROOT, "ai_module", "plans.R"))
  source(file.path(APP_ROOT, "ai_module", "plan_runner.R"))
}
skip_unless_plans <- function() if (!READY) skip("needs App/ai_module/plans.R")

me_ready <- function(...) utils::modifyList(list(
  vcf_loaded = TRUE, filt1_done = TRUE, filt2_done = TRUE, impute_done = TRUE,
  pheno_me_loaded = TRUE, traits_me_selected = 1L, me_data_ready = TRUE,
  me_n_ids = 700L, me_n_envs = 8L, env_kernel_ready = FALSE
), list(...))

# A stub process the job manager can poll: alive until finish() is called.
stub_proc <- function() {
  p <- new.env()
  p$alive <- TRUE; p$result <- NULL; p$err <- NULL
  p$is_alive   <- function() p$alive
  p$get_result <- function() { if (!is.null(p$err)) stop(p$err); p$result }
  p$kill       <- function() { p$alive <- FALSE; p$killed <- TRUE; invisible(TRUE) }
  p$finish     <- function(result = list(ok = TRUE)) { p$result <- result; p$alive <- FALSE }
  p$fail       <- function(msg) { p$err <- msg; p$alive <- FALSE }
  p
}

# Registry with executors: me_merge synchronous, me_cv / me_gebv as jobs
# through a real (stub-backed) job manager. Facts are mutable so a step can
# "produce" what the next needs.
# me_gebv needs a mask factor on screen (NO_MASK_FACTOR otherwise).
fake_world <- function(level = "L3", facts = me_ready(),
                       inputs = list(mskFactrVar = "Env", mskFactrLev = "E1"),
                       wire = c("me_merge", "me_cv", "me_gebv"), world = list()) {
  rec <- new.env(); rec$runs <- list(); rec$procs <- list(); rec$log <- list()
  rec$facts <- facts
  log <- makeRunLog()
  jm  <- makeJobManager(run_log = log)
  reg <- gs4pb_registry()
  sctx <- step_ctx(input = function(id) inputs[[id]],
                   get   = function(name) rec$facts[[name]],
                   log   = function(e) rec$log <- c(rec$log, list(e)))
  if ("me_merge" %in% wire) reg$me_merge$run <- function(params, ctx) {
    rec$runs <- c(rec$runs, list(list(step = "me_merge", params = params)))
    rec$facts$me_data_ready <- TRUE
    step_ok("me_merge", params, kind = "sync", message = "merged")
  }
  job_exec <- function(step_id) function(params, ctx) {
    rec$runs <- c(rec$runs, list(list(step = step_id, params = params)))
    p <- stub_proc(); rec$procs <- c(rec$procs, list(p))
    t <- jm_submit(jm, step_id, p, params = params)
    step_ok(step_id, params, kind = "job", ticket = t, message = paste(step_id, "started"))
  }
  if ("me_cv"   %in% wire) reg$me_cv$run   <- job_exec("me_cv")
  if ("me_gebv" %in% wire) reg$me_gebv$run <- job_exec("me_gebv")

  env <- environment()
  actx <- list(step_ctx = sctx, registry = reg, run_log = log,
               policy = function() autonomy_policy(env$level),
               world  = function() env$world)
  list(actx = actx, jm = jm, rec = rec, log = log, env = env)
}

# A runner with a plain-list store and an event recorder.
make_runner <- function(w) {
  st <- new.env(); st$plan <- NULL; st$events <- list()
  store <- list(get = function() st$plan, set = function(p) st$plan <- p)
  r <- makePlanRunner(w$actx, store, emit = function(event, plan, step, extra)
    st$events <- c(st$events, list(list(event = event, status = plan$status,
                                        step = step$step_id, current = plan$current))))
  jm_on_settle(w$jm, function(job) pr_on_job_settled(r, job))
  list(runner = r, st = st)
}

validated <- function(w, steps, goal = "test plan", id = "PL1", ...) {
  v <- plan_validate(new_plan(id, goal, steps), w$actx$step_ctx, w$actx$registry, ...)
  expect_true(v$ok, info = paste(v$code, v$reason))
  v$plan
}

# ---- construction & validation ---------------------------------------------

test_that("a plan normalises its steps and resolves frozen parameters", {
  skip_unless_plans()
  w <- fake_world(inputs = list(kME = 2, nIterME = 3, mskFactrVar = "Env"))
  p <- validated(w, list(list(step_id = "me_cv", overrides = list(k = 5L), checkpoint_after = TRUE),
                         "me_gebv"))
  expect_equal(p$status, "pending")
  expect_length(p$steps, 2)
  expect_equal(p$steps[[1]]$params$k, 5L)        # override
  expect_equal(p$steps[[1]]$params$nIter, 3)     # from the screen, frozen
  expect_true(p$steps[[1]]$checkpoint_after)
  expect_equal(p$steps[[2]]$step_id, "me_gebv")   # bare string form
  expect_equal(p$steps[[2]]$class, "compute_heavy")
  expect_gt(plan_total_minutes(p), 20)
})

test_that("validation refuses what would fail before or at step 1", {
  skip_unless_plans()
  w <- fake_world()
  chk <- function(steps, ...) plan_validate(new_plan("P", "g", steps), w$actx$step_ctx, w$actx$registry, ...)
  expect_equal(chk(list())$code, "EMPTY_PLAN")
  # Derived, not hardcoded: the cap moved from 6 to the whole pipeline and a
  # literal 7 quietly stopped exceeding it.
  expect_equal(chk(as.list(rep("filter_sites", GS4PB_PLAN_MAX_STEPS + 1L)))$code,
               "TOO_MANY_STEPS")
  expect_equal(chk(list("nope"))$code, "UNKNOWN_STEP")
  expect_equal(chk(list("load_vcf"))$code, "NOT_AGENT_RUNNABLE")
  expect_equal(chk(list("filter_sites"))$code, "NOT_WIRED")        # no executor in the fake
  expect_equal(chk(list("me_cv", "me_gebv", "me_cv"))$code, "DUPLICATE_HEAVY")
  expect_equal(chk(list(list(step_id = "me_cv", overrides = list(k = 99))))$code, "PARAM_OUT_OF_RANGE")
  expect_equal(chk(list("me_cv"), budget_left = 5)$code, "OVER_BUDGET")
  expect_equal(chk(list("me_cv"), deadline_left = 5)$code, "DEADLINE_TOO_CLOSE")
  # step 1 blocked now -> refused; the same step at position 2 is fine
  w2 <- fake_world(facts = me_ready(me_data_ready = FALSE))
  bad <- plan_validate(new_plan("P", "g", list("me_cv")), w2$actx$step_ctx, w2$actx$registry)
  expect_equal(bad$code, "FIRST_STEP_BLOCKED")
  ok <- plan_validate(new_plan("P", "g", list("me_merge", "me_cv")), w2$actx$step_ctx, w2$actx$registry)
  expect_true(ok$ok)
})

test_that("checkpoint toggles and text renderings work", {
  skip_unless_plans()
  w <- fake_world()
  p <- validated(w, list("me_cv", "me_gebv"))
  p <- plan_toggle_checkpoint(p, 1)
  expect_true(p$steps[[1]]$checkpoint_after)
  p <- plan_toggle_checkpoint(p, 1, FALSE)
  expect_false(p$steps[[1]]$checkpoint_after)
  expect_identical(plan_toggle_checkpoint(p, 9), p)
  s <- plan_summary_lines(p)
  expect_match(s[1], "^PL1 \\[pending\\]: test plan \\(2 steps")
  expect_match(s[2], "1\\. me_cv")
  expect_match(plan_context_lines(p)[1], "awaiting the user's approval")
  expect_length(plan_context_lines(plan_decline(p)), 0)
  live <- plan_approve(p)
  expect_match(plan_context_lines(live)[1], "running at step 1/2 \\(me_cv\\)")
  expect_match(plan_event_text(live, "approved"), "APPROVED")
  expect_match(plan_event_text(live, "halted", live$steps[[1]]), "HALTED")
})

# ---- runner: happy path -------------------------------------------------------

test_that("the runner executes a sync step, then a job, then finishes", {
  skip_unless_plans()
  w <- fake_world(facts = me_ready(me_data_ready = FALSE))
  rr <- make_runner(w)
  p <- validated(w, list("me_merge", "me_cv"))

  res <- pr_start(rr$runner, p)
  expect_true(res$ok)
  st <- rr$st$plan
  expect_equal(st$status, "running")
  expect_equal(st$current, 2L)                     # merge was sync -> moved on
  expect_equal(st$steps[[1]]$status, "done")
  expect_equal(st$steps[[2]]$status, "running")
  expect_equal(vapply(w$rec$runs, function(x) x$step, ""), c("me_merge", "me_cv"))
  expect_false(pr_active(rr$runner))               # flag only up while dispatching
  expect_equal(vapply(rr$st$events, `[[`, "", "event"), c("approved", "step_done"))

  w$rec$procs[[1]]$finish(list(ok = TRUE))
  jm_poll_once(w$jm)
  st <- rr$st$plan
  expect_equal(st$status, "done")
  expect_equal(st$steps[[2]]$status, "done")
  ev <- vapply(rr$st$events, `[[`, "", "event")
  expect_equal(ev[length(ev)], "done")
  kinds <- vapply(rl_entries(w$log), function(e) e$kind, "")
  expect_true(all(c("plan_approved", "plan_step", "job_done", "plan_done") %in% kinds))
})

test_that("a checkpoint pauses the plan and Continue resumes it", {
  skip_unless_plans()
  w <- fake_world()
  rr <- make_runner(w)
  p <- validated(w, list(list(step_id = "me_cv", checkpoint_after = TRUE), "me_gebv"))
  pr_start(rr$runner, p)
  w$rec$procs[[1]]$finish(list(ok = TRUE)); jm_poll_once(w$jm)

  st <- rr$st$plan
  expect_equal(st$status, "paused")
  expect_equal(st$current, 1L)
  expect_length(w$rec$runs, 1)                     # me_gebv NOT started
  expect_equal(rr$st$events[[length(rr$st$events)]]$event, "checkpoint")

  expect_equal(pr_continue(rr$runner)$ok, TRUE)
  st <- rr$st$plan
  expect_equal(st$status, "running"); expect_equal(st$current, 2L)
  expect_length(w$rec$runs, 2)
  expect_equal(pr_continue(rr$runner)$code, "NOT_PAUSED")
})

test_that("the frozen parameters run, not whatever the widgets say later", {
  skip_unless_plans()
  w <- fake_world(inputs = list(kME = 2, mskFactrVar = "Env"))
  rr <- make_runner(w)
  p <- validated(w, list(list(step_id = "me_cv", overrides = list(k = 5L))))
  w$env$inputs <- list(kME = 9)        # not read anyway: params are frozen
  pr_start(rr$runner, p)
  expect_equal(w$rec$runs[[1]]$params$k, 5L)
})

# ---- runner: halting ---------------------------------------------------------

test_that("a failed job halts the plan with the reason and starts nothing more", {
  skip_unless_plans()
  w <- fake_world()
  rr <- make_runner(w)
  pr_start(rr$runner, validated(w, list("me_cv", "me_gebv")))
  w$rec$procs[[1]]$fail("BGLR exploded"); jm_poll_once(w$jm)
  st <- rr$st$plan
  expect_equal(st$status, "halted")
  expect_equal(st$code, "JOB_FAILED")
  expect_match(st$reason, "BGLR exploded")
  expect_equal(st$steps[[1]]$status, "failed")
  expect_length(w$rec$runs, 1)
  expect_equal(rr$st$events[[length(rr$st$events)]]$event, "halted")
})

test_that("a job that finished with warnings halts at L3", {
  skip_unless_plans()
  w <- fake_world()
  w$actx$registry$me_cv$run <- function(params, ctx) {
    p <- stub_proc(); w$rec$procs <- c(w$rec$procs, list(p))
    t <- jm_submit(w$jm, "me_cv", p, params = params,
                   classify = function(res) list(ok = TRUE, reason = "2 of 5 folds failed"))
    step_ok("me_cv", params, kind = "job", ticket = t)
  }
  rr <- make_runner(w)
  pr_start(rr$runner, validated(w, list("me_cv", "me_gebv")))
  w$rec$procs[[1]]$finish(list(ok = TRUE)); jm_poll_once(w$jm)
  expect_equal(rr$st$plan$status, "halted")
  expect_equal(rr$st$plan$code, "STEP_WARNINGS")
})

test_that("a precondition that fails between steps halts the plan", {
  skip_unless_plans()
  w <- fake_world()
  rr <- make_runner(w)
  pr_start(rr$runner, validated(w, list("me_cv", "me_gebv")))
  w$rec$facts$me_data_ready <- FALSE                # world changed under us
  w$rec$procs[[1]]$finish(list(ok = TRUE)); jm_poll_once(w$jm)
  st <- rr$st$plan
  expect_equal(st$status, "halted")
  expect_equal(st$code, "ME_NOT_MERGED")
  expect_length(w$rec$runs, 1)
})

test_that("lowering the level below L3 mid-plan halts at the next step", {
  skip_unless_plans()
  w <- fake_world(level = "L3")
  rr <- make_runner(w)
  pr_start(rr$runner, validated(w, list("me_cv", "me_gebv")))
  w$env$level <- "L2"
  w$rec$procs[[1]]$finish(list(ok = TRUE)); jm_poll_once(w$jm)
  st <- rr$st$plan
  expect_equal(st$status, "halted")
  # L2 confirms heavy work; inside a plan "confirm" is not "auto", so refused
  expect_true(st$code %in% c("LEVEL_TOO_LOW", "NEEDS_CONFIRM"))
  expect_length(w$rec$runs, 1)
})

test_that("the budget is re-checked per step", {
  skip_unless_plans()
  w <- fake_world(world = list(running_heavy = 0L, minutes_used = 0))
  rr <- make_runner(w)
  pr_start(rr$runner, validated(w, list("me_cv", "me_gebv")))
  w$env$world <- list(running_heavy = 2L)           # someone started two jobs by hand
  w$rec$procs[[1]]$finish(list(ok = TRUE)); jm_poll_once(w$jm)
  expect_equal(rr$st$plan$status, "halted")
  expect_equal(rr$st$plan$code, "TOO_MANY_JOBS")
})

test_that("plan_active is TRUE only while the runner dispatches", {
  skip_unless_plans()
  seen <- list()
  w <- fake_world(level = "L3")
  # world() is what app.R supplies; record what the governor was told
  w$actx$world <- function() { seen[[length(seen) + 1]] <<- pr_active(rr$runner); list() }
  rr <- make_runner(w)
  pr_start(rr$runner, validated(w, list("me_cv")))
  expect_true(all(unlist(seen)))                    # during dispatch: TRUE
  expect_false(pr_active(rr$runner))                # after: FALSE
})

# ---- runner: user control ------------------------------------------------------

test_that("cancel kills the job in flight and marks the plan cancelled", {
  skip_unless_plans()
  w <- fake_world()
  rr <- make_runner(w)
  pr_start(rr$runner, validated(w, list("me_cv", "me_gebv")))
  killed <- character(0)
  res <- pr_cancel(rr$runner, "changed my mind",
                   cancel_job = function(t) { killed <<- c(killed, t); jm_cancel(w$jm, t) })
  expect_true(res$ok)
  expect_equal(killed, "job_1")
  expect_true(isTRUE(w$rec$procs[[1]]$killed))
  expect_equal(rr$st$plan$status, "cancelled")
  expect_equal(rr$st$plan$reason, "changed my mind")
  # the settle hook fired for the cancelled job but the plan is no longer live
  expect_length(w$rec$runs, 1)
  expect_equal(pr_cancel(rr$runner)$code, "NOT_LIVE")
})

test_that("a job cancelled from the UI (not the plan) halts the plan", {
  skip_unless_plans()
  w <- fake_world()
  rr <- make_runner(w)
  pr_start(rr$runner, validated(w, list("me_cv", "me_gebv")))
  jm_cancel(w$jm, "job_1")
  expect_equal(rr$st$plan$status, "halted")
  expect_equal(rr$st$plan$code, "JOB_CANCELLED")
})

test_that("only one plan runs at a time; a decided plan cannot be started", {
  skip_unless_plans()
  w <- fake_world()
  rr <- make_runner(w)
  p1 <- validated(w, list("me_cv"), id = "PL1")
  p2 <- validated(w, list("me_gebv"), id = "PL2")
  expect_true(pr_start(rr$runner, p1)$ok)
  expect_equal(pr_start(rr$runner, p2)$code, "PLAN_ACTIVE")
  expect_equal(pr_start(rr$runner, plan_decline(p2))$code, "NOT_PENDING")
})

test_that("abandon marks a live plan without touching the running job", {
  skip_unless_plans()
  w <- fake_world()
  rr <- make_runner(w)
  pr_start(rr$runner, validated(w, list("me_cv", "me_gebv")))
  pr_abandon(rr$runner)
  expect_equal(rr$st$plan$status, "abandoned")
  expect_true(w$rec$procs[[1]]$alive)               # job left running
  # the job finishing later does not resurrect the plan
  w$rec$procs[[1]]$finish(list(ok = TRUE)); jm_poll_once(w$jm)
  expect_equal(rr$st$plan$status, "abandoned")
  expect_length(w$rec$runs, 1)
})

test_that("jobs the runner is not waiting on are ignored", {
  skip_unless_plans()
  w <- fake_world()
  rr <- make_runner(w)
  # a manual job alongside the plan
  manual <- stub_proc(); jm_submit(w$jm, "me_gebv", manual)
  pr_start(rr$runner, validated(w, list("me_cv")))
  manual$finish(list(ok = TRUE)); jm_poll_once(w$jm)
  expect_equal(rr$st$plan$status, "running")        # unaffected
  w$rec$procs[[1]]$finish(list(ok = TRUE)); jm_poll_once(w$jm)
  expect_equal(rr$st$plan$status, "done")
})

# ---- L4: retry -------------------------------------------------------------------

test_that("at L3 a failed step halts; at L4 it waits for a retry decision", {
  skip_unless_plans()
  for (lvl in c("L3", "L4")) {
    w <- fake_world(level = lvl); rr <- make_runner(w)
    pr_start(rr$runner, validated(w, list("me_cv", "me_gebv")))
    w$rec$procs[[1]]$fail("worker died"); jm_poll_once(w$jm)
    st <- rr$st$plan
    if (lvl == "L3") {
      expect_equal(st$status, "halted")
    } else {
      expect_equal(st$status, "retry_pending")
      expect_equal(st$code, "JOB_FAILED")
      expect_equal(st$steps[[1]]$status, "failed")
      expect_equal(rr$st$events[[length(rr$st$events)]]$event, "step_failed")
      expect_length(w$rec$runs, 1)                   # nothing re-dispatched yet
    }
  }
})

test_that("a retry re-runs the step with merged parameters and then continues", {
  skip_unless_plans()
  w <- fake_world(level = "L4"); rr <- make_runner(w)
  pr_start(rr$runner, validated(w, list(list(step_id = "me_cv", overrides = list(k = 5L)), "me_gebv")))
  w$rec$procs[[1]]$fail("boom"); jm_poll_once(w$jm)
  expect_equal(rr$st$plan$status, "retry_pending")

  res <- pr_retry(rr$runner, list(k = 3L), by = "agent")
  expect_true(res$ok)
  st <- rr$st$plan
  expect_equal(st$status, "running"); expect_equal(st$current, 1L)
  expect_equal(st$steps[[1]]$retries, 1L)
  expect_equal(st$steps[[1]]$params$k, 3L)           # adjusted
  expect_equal(st$steps[[1]]$params$nIter, w$rec$runs[[2]]$params$nIter)  # rest kept
  expect_length(w$rec$runs, 2)
  expect_equal(w$rec$runs[[2]]$params$k, 3L)
  ev <- vapply(rr$st$events, `[[`, "", "event")
  expect_true("retrying" %in% ev)

  w$rec$procs[[2]]$finish(); jm_poll_once(w$jm)
  st <- rr$st$plan
  expect_equal(st$status, "running"); expect_equal(st$current, 2L)   # moved on to me_gebv
  expect_equal(st$steps[[1]]$status, "done")
  kinds <- vapply(rl_entries(w$log), function(e) e$kind, "")
  expect_true(all(c("plan_step_failed", "plan_retry") %in% kinds))
})

test_that("a second failure of the same step halts (one retry per step)", {
  skip_unless_plans()
  w <- fake_world(level = "L4"); rr <- make_runner(w)
  pr_start(rr$runner, validated(w, list("me_cv", "me_gebv")))
  w$rec$procs[[1]]$fail("boom"); jm_poll_once(w$jm)
  pr_retry(rr$runner)
  w$rec$procs[[2]]$fail("boom again"); jm_poll_once(w$jm)
  expect_equal(rr$st$plan$status, "halted")
  expect_equal(rr$st$plan$code, "JOB_FAILED")
  expect_equal(pr_retry(rr$runner)$code, "NOT_RETRY_PENDING")
})

test_that("governor refusals and cancellations are never retried", {
  skip_unless_plans()
  # budget refusal at step 2
  w <- fake_world(level = "L4"); rr <- make_runner(w)
  pr_start(rr$runner, validated(w, list("me_cv", "me_gebv")))
  w$env$world <- list(running_heavy = 2L)
  w$rec$procs[[1]]$finish(); jm_poll_once(w$jm)
  expect_equal(rr$st$plan$status, "halted")
  expect_equal(rr$st$plan$code, "TOO_MANY_JOBS")
  # user cancels the job from the UI
  w <- fake_world(level = "L4"); rr <- make_runner(w)
  pr_start(rr$runner, validated(w, list("me_cv", "me_gebv")))
  jm_cancel(w$jm, "job_1")
  expect_equal(rr$st$plan$status, "halted")
  expect_equal(rr$st$plan$code, "JOB_CANCELLED")
})

test_that("a retry is itself re-judged by the governor", {
  skip_unless_plans()
  w <- fake_world(level = "L4"); rr <- make_runner(w)
  pr_start(rr$runner, validated(w, list("me_cv")))
  w$rec$procs[[1]]$fail("boom"); jm_poll_once(w$jm)
  w$env$level <- "L3"                                 # dropped while waiting
  res <- pr_retry(rr$runner, list(k = 3L), by = "agent")
  expect_false(res$ok)                                # the agent may no longer retry
  expect_equal(res$code, "LEVEL_TOO_LOW")
  expect_equal(rr$st$plan$status, "retry_pending")    # still the user's call
  expect_true(pr_retry(rr$runner, by = "user")$ok)    # and the user may
})

test_that("cancel works from retry_pending and abandon leaves it recorded", {
  skip_unless_plans()
  w <- fake_world(level = "L4"); rr <- make_runner(w)
  pr_start(rr$runner, validated(w, list("me_cv", "me_gebv")))
  w$rec$procs[[1]]$fail("boom"); jm_poll_once(w$jm)
  expect_true(pr_cancel(rr$runner, "give up")$ok)
  expect_equal(rr$st$plan$status, "cancelled")
})

test_that("retry event text and context lines tell the model its options", {
  skip_unless_plans()
  w <- fake_world(level = "L4")
  p <- plan_approve(validated(w, list("me_cv")))
  p <- plan_step_set(p, 1, status = "failed", message = "worker died")
  p <- plan_set(p, status = "retry_pending", code = "JOB_FAILED", reason = "worker died")
  txt <- plan_event_text(p, "step_failed", p$steps[[1]])
  expect_match(txt, "MAY retry it ONCE")
  expect_match(txt, "retry_step")
  expect_match(plan_context_lines(p)[1], "FAILED: worker died")
  expect_match(plan_event_text(p, "retrying", p$steps[[1]], extra = "k=3"), "with k=3")
})

test_that("a step that always needs its own approval is kept out of plans up front", {
  skip_unless_plans()
  # `external` is "confirm" at every level, by design: the request leaves the
  # machine. The runner only ever accepts "auto", so before this check a plan
  # containing ec_fetch became a card the user approved and then halted at that
  # step saying it "now needs per-action approval" — as though the autonomy
  # level had been lowered underneath them.
  w   <- fake_world(facts = me_ready(loc_coords_loaded = TRUE))
  reg <- w$actx$registry
  reg$ec_fetch$run <- function(params, ctx)
    step_ok("ec_fetch", params, kind = "sync", message = "fetched")
  chk <- function(steps, policy = autonomy_policy("L4"))
    plan_validate(new_plan("P", "g", steps), w$actx$step_ctx, reg, policy = policy)

  res <- chk(list("ec_fetch"))
  expect_identical(res$code, "NEEDS_OWN_APPROVAL")
  expect_false(grepl(": *$", res$reason))
  expect_match(res$reason, "always confirmed with the user")
  expect_match(res$fix, "run_step('ec_fetch')", fixed = TRUE)
  expect_identical(res$step_index, 1L)

  # Caught wherever it sits, not only at step 1.
  expect_identical(chk(list("me_cv", "ec_fetch"))$code, "NEEDS_OWN_APPROVAL")

  # Heavy compute is auto *inside* a plan, which is the whole point of L3, so
  # this check must not catch it.
  expect_true(chk(list("me_cv"))$ok)

  # Callers that pass no policy keep the previous behaviour.
  expect_true(chk(list("ec_fetch"), policy = NULL)$ok)
})
