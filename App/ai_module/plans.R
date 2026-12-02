# plans.R — multi-step plans (autonomy level L3)
#
# At L3 the assistant drafts an ordered list of pipeline steps with the
# parameters each will run with; the user approves the whole plan once; the
# plan runner (plan_runner.R) then executes it step by step, pausing where the
# plan says to and halting on anything unexpected.
#
# A plan is a plain list. Everything here is pure: validation against the
# registry, status transitions, and the text the cards, the run log and the
# model see. No Shiny, no jobs — the runner owns those.

GS4PB_PLAN_STATUS <- c(
  "pending",    # proposed, awaiting the user's approval
  "declined",   # user said no (or a newer plan replaced it)
  "running",    # a step is executing or about to
  "paused",     # at a checkpoint, waiting for Continue
  "retry_pending", # L4: a step failed; waiting for retry_step or the user
  "done",       # every step finished
  "halted",     # stopped on a refusal / failure; nothing more will run
  "cancelled",  # user stopped it
  "abandoned"   # the session ended while it was live; jobs may still finish
)
GS4PB_PLAN_STEP_STATUS <- c("pending", "running", "done", "failed", "skipped")
# The whole pipeline, not an arbitrary slice of it. 17 of the 18 registry steps
# are agent-runnable (load_vcf is the user's own upload), so a plan can now
# cover every step the assistant is allowed to start. Six was a conservative
# opening limit that stopped a legitimate end-to-end plan from being proposed
# at all; the real brakes are the compute budget, the session deadline and the
# DUPLICATE_HEAVY check, all of which still apply per step.
GS4PB_PLAN_MAX_STEPS   <- 17L

# ── Construction ─────────────────────────────────────────────────────────────
# `steps` is what the model supplies: a list of list(step_id, overrides,
# checkpoint_after). It is normalised here; the resolved parameters are filled
# in by plan_validate(), which is the only route to a proposable plan.
new_plan <- function(id = NULL, goal, steps, created_by = "agent", at = Sys.time()) {
  norm <- lapply(seq_along(steps), function(i) {
    s <- steps[[i]]
    if (is.character(s)) s <- list(step_id = s)
    list(
      index            = i,
      step_id          = as.character(s$step_id %||% "")[1],
      overrides        = as.list(s$overrides %||% list()),
      checkpoint_after = isTRUE(s$checkpoint_after),
      params           = NULL,          # resolved by plan_validate()
      title            = NULL,
      class            = NULL,
      cost_minutes     = 0,
      status           = "pending",
      retries          = 0L,            # L4: how many times this step was retried
      ticket           = NULL,
      message          = NULL,
      started_at       = NULL,
      finished_at      = NULL
    )
  })
  structure(list(
    id           = id,
    goal         = as.character(goal %||% "")[1],
    steps        = norm,
    created_by   = created_by,
    status       = "pending",
    current      = 0L,          # index of the step running / paused after
    created_at   = at,
    decided_at   = NULL,
    finished_at  = NULL,
    reason       = NULL,        # why halted / declined / cancelled
    code         = NULL
  ), class = "gs4pb_plan")
}

plan_fail <- function(code, reason, fix = NULL, step_index = NULL)
  list(ok = FALSE, code = code, reason = reason, fix = fix, step_index = step_index)

# ── Validation ───────────────────────────────────────────────────────────────
# Everything that can be known before the first step runs is checked here, so
# a plan that would stop at step 1 never becomes a card. Later steps' facts
# depend on earlier steps' outputs, so their preconditions are checked by the
# runner when their turn comes — that is what halting is for.
#
# `budget_left` (minutes) and `deadline_left` (minutes) come from the governor's
# world; NULL means unlimited.
#
# `policy` is the governor's current policy. When supplied, each step's action
# class is judged as it will be judged inside a running plan, and a class that
# cannot reach `auto` there is refused now. Without this a plan containing
# ec_fetch became a card the user approved and then halted at that step with
# "now needs per-action approval", which reads as though the level had been
# lowered — `external` is never auto at any level, by design, because the
# request leaves the machine.
plan_validate <- function(plan, ctx, registry, budget_left = NULL, deadline_left = NULL,
                          policy = NULL) {
  n <- length(plan$steps)
  if (n == 0L) return(plan_fail("EMPTY_PLAN", "The plan has no steps."))
  if (n > GS4PB_PLAN_MAX_STEPS)
    return(plan_fail("TOO_MANY_STEPS",
                     paste0("The plan has ", n, " steps; the limit is ",
                            GS4PB_PLAN_MAX_STEPS, "."),
                     "Split it into two plans."))

  total <- 0
  seen_heavy <- character(0)
  for (i in seq_len(n)) {
    s    <- plan$steps[[i]]
    step <- registry[[s$step_id]]
    if (is.null(step))
      return(plan_fail("UNKNOWN_STEP",
                       paste0("Step ", i, ": no pipeline step with id '", s$step_id, "'."),
                       paste0("Known steps: ", paste(names(registry), collapse = ", "), "."), i))
    if (!isTRUE(step$agent_runnable))
      return(plan_fail("NOT_AGENT_RUNNABLE",
                       paste0("Step ", i, " (", step$title, ") must be started by the user."),
                       "Leave it out and ask the user to do it first.", i))
    if (is.null(step$run))
      return(plan_fail("NOT_WIRED",
                       paste0("Step ", i, " (", step$id, ") cannot be started by the assistant in this version."),
                       "Leave it out and ask the user to run it from its tab.", i))
    if (!is.null(policy) && exists("autonomy_check", mode = "function")) {
      cls <- step$class %||% "compute_heavy"
      av  <- autonomy_check(policy, cls, step$cost_minutes %||% 0,
                            list(plan_active = TRUE))
      if (!identical(av$verdict, "auto")) {
        # A `confirm` verdict carries no reason of its own — nothing is wrong,
        # the class simply always asks. Say that rather than ending on a colon.
        why <- if (!is.null(av$reason) && nzchar(av$reason)) av$reason
               else paste0("at autonomy ", av$level %||% "this level", ", ",
                           class_phrase(cls), " is always confirmed with the user.")
        return(plan_fail("NEEDS_OWN_APPROVAL",
                         paste0("Step ", i, " (", step$title,
                                ") cannot run as part of a plan: ", why),
                         paste0("Leave it out of the plan and run it on its own with run_step('",
                                step$id, "'), which asks the user directly."), i))
      }
    }
    if (identical(step$class, "compute_heavy")) {
      if (step$id %in% seen_heavy)
        return(plan_fail("DUPLICATE_HEAVY",
                         paste0("Step ", i, " repeats the long-running step '", step$id, "'."),
                         "Run it once per plan.", i))
      seen_heavy <- c(seen_heavy, step$id)
    }

    # Parameters: resolve now (override > screen > default) and validate. The
    # resolved values are frozen into the plan — what the user approves is what
    # runs, even if they change a widget meanwhile.
    params <- resolve_step_params(step, ctx, s$overrides)
    v <- validate_step_params(step, params, s$overrides)
    if (!isTRUE(v$ok))
      return(plan_fail(v$code, paste0("Step ", i, ": ", v$reason), v$fix, i))

    plan$steps[[i]]$params       <- params
    plan$steps[[i]]$title        <- step$title
    plan$steps[[i]]$class        <- step$class
    plan$steps[[i]]$cost_minutes <- step$cost_minutes %||% 0
    total <- total + (step$cost_minutes %||% 0)
  }

  # The first step must be runnable right now.
  s1 <- plan$steps[[1]]
  pre <- check_step_preconditions(registry[[s1$step_id]], s1$params, ctx)
  if (!isTRUE(pre$ok))
    return(plan_fail("FIRST_STEP_BLOCKED",
                     paste0("Step 1 (", s1$step_id, ") cannot run yet: ", pre$reason),
                     pre$fix, 1L))

  if (!is.null(budget_left) && total > budget_left)
    return(plan_fail("OVER_BUDGET",
                     paste0("The plan needs about ", total, " minutes of compute; ",
                            round(budget_left), " remain in the session budget."),
                     "Drop a step, or raise the budget."))
  if (!is.null(deadline_left) && total > deadline_left)
    return(plan_fail("DEADLINE_TOO_CLOSE",
                     paste0("The plan needs about ", total, " minutes but only ",
                            round(deadline_left), " remain before the session deadline."),
                     "Drop a step, or extend the session."))

  list(ok = TRUE, plan = plan, total_minutes = total)
}

plan_total_minutes <- function(plan)
  sum(vapply(plan$steps, function(s) s$cost_minutes %||% 0, numeric(1)))

# ── Transitions (pure; the caller stores the result) ─────────────────────────
plan_set <- function(plan, ...) {
  ch <- list(...)
  for (nm in names(ch)) plan[[nm]] <- ch[[nm]]
  plan
}

plan_step_set <- function(plan, i, ...) {
  ch <- list(...)
  for (nm in names(ch)) plan$steps[[i]][[nm]] <- ch[[nm]]
  plan
}

plan_approve <- function(plan, at = Sys.time())
  plan_set(plan, status = "running", decided_at = at, current = 1L)

plan_decline <- function(plan, reason = NULL, at = Sys.time())
  plan_set(plan, status = "declined", decided_at = at, reason = reason)

plan_finish <- function(plan, status, code = NULL, reason = NULL, at = Sys.time())
  plan_set(plan, status = status, code = code, reason = reason, finished_at = at)

plan_is_live <- function(plan)
  !is.null(plan) && plan$status %in% c("running", "paused", "retry_pending")

plan_current_step <- function(plan) {
  if (is.null(plan) || plan$current < 1L || plan$current > length(plan$steps)) return(NULL)
  plan$steps[[plan$current]]
}

plan_next_index <- function(plan) {
  i <- plan$current + 1L
  if (i > length(plan$steps)) NA_integer_ else i
}

# Flip the checkpoint flag on one step (the card lets the user toggle these
# before approving).
plan_toggle_checkpoint <- function(plan, i, value = NULL) {
  if (i < 1L || i > length(plan$steps)) return(plan)
  cur <- plan$steps[[i]]$checkpoint_after
  plan$steps[[i]]$checkpoint_after <- if (is.null(value)) !isTRUE(cur) else isTRUE(value)
  plan
}

# ── Text ─────────────────────────────────────────────────────────────────────
plan_step_line <- function(s) {
  glyph <- switch(s$status, done = "✓", running = "▶", failed = "✗",
                  skipped = "–", "·")
  paste0(glyph, " ", s$index, ". ", s$step_id,
         if (length(s$overrides)) paste0(" (", rl_format_params(s$overrides), ")") else "",
         if ((s$cost_minutes %||% 0) > 0) paste0(" ~", s$cost_minutes, " min") else "",
         if (isTRUE(s$checkpoint_after)) " [pause after]" else "",
         if (!is.null(s$ticket)) paste0(" ", s$ticket) else "")
}

plan_summary_lines <- function(plan) {
  c(paste0(plan$id %||% "plan", " [", plan$status, "]: ", plan$goal,
           " (", length(plan$steps), " steps, ~", plan_total_minutes(plan), " min)"),
    vapply(plan$steps, plan_step_line, character(1)))
}

# For the model's context: enough to know whether a plan is live and where.
plan_context_lines <- function(plan) {
  if (is.null(plan)) return(character(0))
  if (identical(plan$status, "pending"))
    return(c(paste0("Plan ", plan$id, " is awaiting the user's approval: ", plan$goal),
             "Do not call propose_plan again for the same goal; wait for the decision."))
  if (identical(plan$status, "retry_pending")) {
    cur <- plan_current_step(plan)
    return(c(paste0("Plan ", plan$id, " is waiting after step ", plan$current, "/",
                    length(plan$steps), " (", cur$step_id, ") FAILED: ", cur$message %||% ""),
             "You may call retry_step(parameters) once with a specific fix, or leave it to the user."))
  }
  if (plan_is_live(plan)) {
    cur <- plan_current_step(plan)
    return(c(paste0("Plan ", plan$id, " is ", plan$status, " at step ", plan$current, "/",
                    length(plan$steps),
                    if (!is.null(cur)) paste0(" (", cur$step_id, ")") else "", ": ", plan$goal),
             "The plan runner starts the remaining steps itself; do not call run_step for them."))
  }
  character(0)
}

# The synthetic turns the model receives as the plan moves (the trampoline).
plan_event_text <- function(plan, event, step = NULL, extra = NULL) {
  hdr <- paste0("[Plan event] ", plan$id, " (", plan$goal, ")")
  nxt <- plan_next_index(plan)
  next_txt <- if (is.na(nxt)) "That was the last step." else
    paste0("Next: step ", nxt, " (", plan$steps[[nxt]]$step_id, ").")
  switch(event,
    approved  = paste0(hdr, " was APPROVED by the user and is running. Step 1 (",
                       plan$steps[[1]]$step_id, ") has started. Acknowledge in one sentence."),
    step_done = paste0(hdr, ": step ", step$index, "/", length(plan$steps), " (",
                       step$step_id, ") finished",
                       if (!is.null(step$message)) paste0(" — ", step$message) else "", ".",
                       if (!is.null(extra) && nzchar(extra)) paste0("\nResult summary:\n", extra) else "",
                       "\n", next_txt, " It starts automatically; do not call run_step. ",
                       "Comment briefly on the result if it matters for what follows."),
    checkpoint = paste0(hdr, " is PAUSED at a checkpoint after step ", step$index, "/",
                        length(plan$steps), " (", step$step_id, ")",
                        if (!is.null(step$message)) paste0(" — ", step$message) else "", ".",
                        if (!is.null(extra) && nzchar(extra)) paste0("\nResult summary:\n", extra) else "",
                        "\n", next_txt, " The user decides whether to continue; you may ",
                        "recommend continuing, stopping, or changing the next step's ",
                        "parameters (they can use the card, or you can set_parameters)."),
    step_failed = paste0(hdr, ": step ", step$index, "/", length(plan$steps), " (",
                         step$step_id, ") FAILED: ", step$message %||% plan$reason %||% "unknown reason",
                         ". At this autonomy level you MAY retry it ONCE with adjusted ",
                         "parameters by calling retry_step(parameters = {...}) — only if you ",
                         "can name a specific change likely to fix the cause (e.g. fewer folds, ",
                         "a different kernel, a smaller masking proportion). If the failure ",
                         "looks environmental (a crashed worker, memory) retry with no changes. ",
                         "If you cannot see a fix, say so and let the user decide: the card ",
                         "offers Retry as-is and Stop. Nothing runs until one of those happens."),
    retrying  = paste0(hdr, ": step ", step$index, " (", step$step_id, ") is being retried",
                       if (!is.null(extra) && nzchar(extra)) paste0(" with ", extra) else " unchanged",
                       ". Acknowledge in one sentence."),
    halted    = paste0(hdr, " HALTED at step ", step$index %||% plan$current, " (",
                       step$step_id %||% "?", "): ", plan$reason %||% "unknown reason",
                       if (!is.null(plan$code)) paste0(" [", plan$code, "]") else "",
                       ". Nothing further will run. Explain what happened and what the ",
                       "user can do; at this level you may propose a fix but not retry."),
    done      = paste0(hdr, " is COMPLETE: all ", length(plan$steps), " steps finished.",
                       if (!is.null(extra) && nzchar(extra)) paste0("\nFinal result summary:\n", extra) else "",
                       " Summarise the outcome for the user."),
    cancelled = paste0(hdr, " was CANCELLED by the user",
                       if (!is.null(plan$reason) && nzchar(plan$reason)) paste0(": ", plan$reason) else "",
                       ". Ask what they would like to do instead."),
    declined  = paste0(hdr, " was DECLINED by the user",
                       if (!is.null(plan$reason) && nzchar(plan$reason)) paste0(": ", plan$reason) else "",
                       ". Do not re-propose it unasked."),
    paste0(hdr, ": ", event)
  )
}

`%||%` <- function(a, b) if (is.null(a)) b else a
