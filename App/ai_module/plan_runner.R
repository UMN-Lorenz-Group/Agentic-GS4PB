# plan_runner.R — executes an approved plan, one step at a time
#
# The runner is deterministic: it advances the plan itself, without a model
# call, and only *informs* the model (through `emit`) as things happen. That
# is what "approve once, then it runs" means — the sequence the user signed off
# on is the sequence that runs, and a slow or unavailable model cannot stall it.
#
# Before every step it asks the governor again, with plan_active = TRUE so a
# heavy step resolves to `auto` (autonomy.R's auto_in_plan). plan_active is
# TRUE only while the runner itself is dispatching: a run_step the model calls
# on its own during a plan is still judged as outside one, and still confirms.
# The level, budget and deadline are re-read each time, so lowering the level
# mid-plan halts it at the next step rather than being ignored.
#
# It halts on anything unexpected: precondition failures, refusals, job errors,
# classifier failures, governor denials. At L4 — and only there — a failed step
# is first offered for ONE retry: the plan waits in `retry_pending`, the model
# may call retry_step() with adjusted parameters, or the user may retry as-is
# or stop. Governor denials (budget, deadline, level) and cancellations are
# never retried; a second failure halts.
#
# Shiny-free. `store` is a pair of closures (get/set) the chat module backs
# with a reactiveVal; `emit(event, plan, step, extra)` is how the UI and the
# model hear about transitions.

makePlanRunner <- function(actx, store, emit = function(event, plan, step = NULL, extra = NULL) NULL) {
  r <- new.env(parent = emptyenv())
  r$actx        <- actx
  r$store       <- store
  r$emit        <- emit
  r$dispatching <- FALSE     # TRUE only inside pr_run_current()
  r$waiting     <- NULL      # ticket of the job the current step is waiting on
  r$max_retries <- 1L        # per step, at L4
  r
}

# May this failure be retried? The governor decides whether the LEVEL allows
# retrying at all (class "retry": auto at L4, denied below); the runner adds
# the per-step count and excludes what a parameter change cannot fix.
pr_can_retry <- function(r, step, code) {
  never <- c("JOB_CANCELLED", "LEVEL_TOO_LOW", "NEEDS_CONFIRM", "TOO_MANY_JOBS",
             "BUDGET_EXCEEDED", "DEADLINE_PASSED", "DEADLINE_TOO_CLOSE")
  if (code %in% never) return(FALSE)
  if ((step$retries %||% 0L) >= r$max_retries) return(FALSE)
  world <- tryCatch(r$actx$world(), error = function(e) list())
  v <- tryCatch(autonomy_check(r$actx$policy(), "retry", 0, world),
                error = function(e) list(allowed = FALSE))
  isTRUE(v$allowed) && identical(v$verdict, "auto")
}

# A step failed. Halt, unless the level permits a retry — then wait.
pr_fail_step <- function(r, code, reason) {
  plan <- pr_plan(r)
  step <- plan_current_step(plan)
  if (!is.null(step) && pr_can_retry(r, step, code)) {
    plan <- plan_step_set(plan, plan$current, status = "failed", message = reason,
                          finished_at = Sys.time())
    plan <- plan_set(plan, status = "retry_pending", code = code, reason = reason)
    pr_save(r, plan)
    pr_log(r, "plan_step_failed", plan_id = plan$id, step_index = plan$current,
           step = step$step_id, code = code, reason = reason, retryable = TRUE)
    pr_emit(r, "step_failed", plan, plan$steps[[plan$current]])
    return(invisible(plan))
  }
  pr_halt(r, code, reason)
}

# Retry the failed step, optionally with adjusted parameters (merged over the
# frozen ones, so a retry can change k without restating everything).
pr_retry <- function(r, overrides = list(), by = "user") {
  plan <- pr_plan(r)
  if (!identical(plan$status, "retry_pending"))
    return(list(ok = FALSE, code = "NOT_RETRY_PENDING",
                message = "No failed step is waiting for a retry."))
  i    <- plan$current
  step <- plan$steps[[i]]
  if ((step$retries %||% 0L) >= r$max_retries)
    return(list(ok = FALSE, code = "RETRIES_EXHAUSTED",
                message = paste0("Step ", i, " has already been retried.")))
  # An agent-initiated retry is re-judged now, not just when the failure was
  # offered: a level lowered while the plan waited withdraws the permission.
  # The user's own Retry button is not gated — it is their decision.
  if (identical(by, "agent")) {
    world <- tryCatch(r$actx$world(), error = function(e) list())
    v <- autonomy_check(r$actx$policy(), "retry", 0, world)
    if (!isTRUE(v$allowed) || !identical(v$verdict, "auto"))
      return(list(ok = FALSE, code = v$code %||% "LEVEL_TOO_LOW", message = format(v)))
  }
  params <- step$params %||% list()
  for (nm in names(overrides)) params[[nm]] <- overrides[[nm]]
  plan <- plan_step_set(plan, i, params = params, retries = (step$retries %||% 0L) + 1L,
                        status = "pending", message = NULL, ticket = NULL,
                        finished_at = NULL)
  plan <- plan_set(plan, status = "running", code = NULL, reason = NULL)
  pr_save(r, plan)
  pr_log(r, "plan_retry", plan_id = plan$id, step_index = i, step = step$step_id,
         params = overrides, source = by)
  pr_emit(r, "retrying", plan, plan$steps[[i]],
          extra = if (length(overrides)) rl_format_params(overrides) else NULL)
  pr_run_current(r)
  list(ok = TRUE, plan = pr_plan(r))
}

pr_plan   <- function(r) r$store$get()
pr_save   <- function(r, plan) { r$store$set(plan); invisible(plan) }
pr_active <- function(r) isTRUE(r$dispatching)
pr_live   <- function(r) plan_is_live(pr_plan(r))

pr_log <- function(r, kind, ...) {
  if (!is.null(r$actx$run_log))
    tryCatch(rl_append(r$actx$run_log, kind, ...), error = function(e) NULL)
  invisible(NULL)
}

pr_emit <- function(r, event, plan, step = NULL, extra = NULL) {
  tryCatch(r$emit(event, plan, step, extra),
           error = function(e) message("plan emit failed: ", conditionMessage(e)))
  invisible(NULL)
}

# ── Start ────────────────────────────────────────────────────────────────────
# The user approved the pending plan. One live plan at a time.
pr_start <- function(r, plan, at = Sys.time()) {
  if (!identical(plan$status, "pending"))
    return(list(ok = FALSE, code = "NOT_PENDING",
                message = paste0("Plan ", plan$id, " is already ", plan$status, ".")))
  cur <- pr_plan(r)
  if (plan_is_live(cur))
    return(list(ok = FALSE, code = "PLAN_ACTIVE",
                message = paste0("Plan ", cur$id, " is still ", cur$status, ".")))

  plan <- plan_approve(plan, at)
  pr_save(r, plan)
  pr_log(r, "plan_approved", plan_id = plan$id, goal = plan$goal,
         n_steps = length(plan$steps), minutes = plan_total_minutes(plan))
  pr_emit(r, "approved", plan)
  pr_run_current(r)
  list(ok = TRUE, plan = pr_plan(r))
}

# ── Run the step at plan$current ─────────────────────────────────────────────
pr_run_current <- function(r) {
  plan <- pr_plan(r)
  if (!identical(plan$status, "running")) return(invisible(plan))
  i    <- plan$current
  step <- plan$steps[[i]]
  actx <- r$actx

  # Governor, with the plan flag raised only for the duration of this dispatch.
  r$dispatching <- TRUE
  on.exit(r$dispatching <- FALSE, add = TRUE)

  world <- tryCatch(actx$world(), error = function(e) list())
  world$plan_active <- TRUE
  v <- autonomy_check(actx$policy(), step$class %||% "compute_heavy",
                      step$cost_minutes %||% 0, world)
  if (!isTRUE(v$allowed))
    return(pr_halt(r, v$code, paste0("Step ", i, " (", step$step_id, ") refused: ", format(v))))
  # Inside a plan only `auto` will do. A `confirm` here means the level was
  # lowered since approval (L2 confirms heavy work) — the approval the user gave
  # at L3 does not carry over to a level that requires per-action consent.
  if (!identical(v$verdict, "auto"))
    return(pr_halt(r, "NEEDS_CONFIRM",
                   paste0("Step ", i, " (", step$step_id, ") now needs per-action ",
                          "approval at autonomy ", v$level, "; the plan cannot continue unattended.")))

  plan <- plan_step_set(plan, i, status = "running", started_at = Sys.time())
  pr_save(r, plan)

  # The frozen, approved parameters are passed as overrides so the run is
  # exactly what the card showed, whatever the widgets say now.
  res <- tryCatch(
    run_step(step$step_id, actx$step_ctx, overrides = step$params %||% list(),
             source = "plan", registry = actx$registry),
    error = function(e) step_fail(step$step_id, "RUN_ERROR",
                                  paste0("Could not start: ", conditionMessage(e))))
  if (!isTRUE(res$ok))
    return(pr_fail_step(r, res$code, paste0("Step ", i, " (", step$step_id, "): ", format(res))))

  pr_log(r, "plan_step", plan_id = plan$id, step_index = i, step = step$step_id,
         ticket = res$ticket, message = res$message, source = "plan")

  if (identical(res$kind, "job") && !is.null(res$ticket)) {
    r$waiting <- res$ticket
    plan <- plan_step_set(pr_plan(r), i, ticket = res$ticket, message = res$message)
    pr_save(r, plan)
    return(invisible(plan))          # pr_on_job_settled() continues from here
  }

  # Synchronous step: it is already done.
  plan <- plan_step_set(pr_plan(r), i, status = "done", message = res$message,
                        finished_at = Sys.time())
  pr_save(r, plan)
  pr_step_done(r, extra = NULL)
}

# ── A job settled ────────────────────────────────────────────────────────────
# Wired to jm_on_settle(). Ignores jobs that are not the one we are waiting on
# (the user may run things by hand alongside a plan).
pr_on_job_settled <- function(r, job) {
  if (is.null(r$waiting) || !identical(job$ticket, r$waiting)) return(invisible(NULL))
  r$waiting <- NULL
  plan <- pr_plan(r)
  if (!plan_is_live(plan)) return(invisible(NULL))
  i <- plan$current

  if (identical(job$status, "done")) {
    plan <- plan_step_set(plan, i, status = "done", finished_at = Sys.time(),
                          message = if (!is.null(job$reason)) paste0("finished with warnings: ", job$reason)
                                    else "finished")
    pr_save(r, plan)
    # A partial failure (some CV folds errored) is "unexpected" at L3: report
    # it and halt rather than build the next step on a shaky result.
    if (!is.null(job$reason) && nzchar(job$reason))
      return(pr_fail_step(r, "STEP_WARNINGS",
                          paste0("Step ", i, " (", job$step, ") finished with warnings: ", job$reason)))
    return(pr_step_done(r, extra = NULL))
  }

  plan <- plan_step_set(plan, i, status = "failed", finished_at = Sys.time(),
                        message = job$reason)
  pr_save(r, plan)
  code <- if (identical(job$status, "cancelled")) "JOB_CANCELLED" else "JOB_FAILED"
  pr_fail_step(r, code, paste0("Step ", i, " (", job$step, ") ",
                               if (identical(job$status, "cancelled")) "was cancelled" else "failed",
                               if (!is.null(job$reason)) paste0(": ", job$reason) else "", "."))
}

# ── After a step completes: checkpoint, next, or finish ──────────────────────
pr_step_done <- function(r, extra = NULL) {
  plan <- pr_plan(r)
  i    <- plan$current
  step <- plan$steps[[i]]
  nxt  <- plan_next_index(plan)

  if (is.na(nxt)) {
    plan <- plan_finish(plan, "done")
    pr_save(r, plan)
    pr_log(r, "plan_done", plan_id = plan$id, goal = plan$goal)
    pr_emit(r, "done", plan, step, extra)
    return(invisible(plan))
  }

  if (isTRUE(step$checkpoint_after)) {
    plan <- plan_set(plan, status = "paused")
    pr_save(r, plan)
    pr_log(r, "plan_checkpoint", plan_id = plan$id, step_index = i, step = step$step_id)
    pr_emit(r, "checkpoint", plan, step, extra)
    return(invisible(plan))
  }

  pr_emit(r, "step_done", plan, step, extra)
  plan <- plan_set(plan, current = nxt)
  pr_save(r, plan)
  pr_run_current(r)
}

# ── Continue from a checkpoint ───────────────────────────────────────────────
pr_continue <- function(r) {
  plan <- pr_plan(r)
  if (!identical(plan$status, "paused"))
    return(list(ok = FALSE, code = "NOT_PAUSED",
                message = paste0("Plan ", plan$id %||% "", " is not paused.")))
  nxt <- plan_next_index(plan)
  if (is.na(nxt)) {                        # paused after the last step
    plan <- plan_finish(plan, "done"); pr_save(r, plan)
    pr_emit(r, "done", plan); return(list(ok = TRUE, plan = plan))
  }
  plan <- plan_set(plan, status = "running", current = nxt)
  pr_save(r, plan)
  pr_log(r, "plan_continued", plan_id = plan$id, step_index = nxt)
  pr_run_current(r)
  list(ok = TRUE, plan = pr_plan(r))
}

# ── Stop ─────────────────────────────────────────────────────────────────────
pr_halt <- function(r, code, reason) {
  plan <- pr_plan(r)
  step <- plan_current_step(plan)
  plan <- plan_finish(plan, "halted", code = code, reason = reason)
  pr_save(r, plan)
  pr_log(r, "plan_halted", plan_id = plan$id, step_index = plan$current,
         step = step$step_id, code = code, reason = reason)
  pr_emit(r, "halted", plan, step)
  invisible(plan)
}

# The user cancels: kill the job in flight, if any (through the job manager
# passed in so the runner does not need to know how jobs are killed).
pr_cancel <- function(r, reason = NULL, cancel_job = function(ticket) NULL) {
  plan <- pr_plan(r)
  if (!plan_is_live(plan))
    return(list(ok = FALSE, code = "NOT_LIVE",
                message = "No plan is running."))
  # Forget the ticket BEFORE killing: the job manager fires its settle hooks
  # from inside the cancel, and a still-armed hook would halt the plan as
  # JOB_CANCELLED a moment before it is marked cancelled here.
  ticket <- r$waiting
  r$waiting <- NULL
  if (!is.null(ticket)) tryCatch(cancel_job(ticket), error = function(e) NULL)
  plan <- plan_finish(plan, "cancelled", reason = reason)
  pr_save(r, plan)
  pr_log(r, "plan_cancelled", plan_id = plan$id, step_index = plan$current, reason = reason)
  pr_emit(r, "cancelled", plan)
  list(ok = TRUE, plan = plan)
}

# The session ended with a plan live. Jobs already running keep going and
# write their results to the output directory as they always did; the plan is
# simply marked so nothing new is started and the record says why it stopped.
pr_abandon <- function(r) {
  plan <- pr_plan(r)
  if (!plan_is_live(plan)) return(invisible(NULL))
  r$waiting <- NULL
  plan <- plan_finish(plan, "abandoned", reason = "the session ended")
  pr_save(r, plan)
  pr_log(r, "plan_abandoned", plan_id = plan$id, step_index = plan$current)
  invisible(plan)
}

`%||%` <- function(a, b) if (is.null(a)) b else a
