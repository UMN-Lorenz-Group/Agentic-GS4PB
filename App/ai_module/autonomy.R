# autonomy.R — the governor
#
# Decides, before every agent tool call, whether the action runs automatically,
# needs the user's approval, or is refused outright.
#
# Enforcement lives in ellmer's Chat$on_tool_request() callback, which runs
# *before* the tool function is invoked (verified against ellmer 0.4.1). That
# placement is the point: a denied action is structurally unreachable rather
# than dependent on each tool policing itself, and the model cannot route around
# it. The registry's own preconditions are a separate, later check answering a
# different question — "is this valid right now?" versus "is this permitted?".
#
# Shiny-free and table-driven, so every level x class combination is testable.

# ── Levels ───────────────────────────────────────────────────────────────────
GS4PB_AUTONOMY_LEVELS <- c("L0", "L1", "L2", "L3", "L4")

GS4PB_AUTONOMY_LABELS <- c(
  L0 = "L0 - Advise only",
  L1 = "L1 - Navigate and prefill",
  L2 = "L2 - Propose and confirm each action",
  L3 = "L3 - Approve a plan, then run it",
  L4 = "L4 - Autonomous with recovery"
)

GS4PB_AUTONOMY_DESCRIPTIONS <- c(
  L0 = "The assistant answers questions and suggests next steps. It cannot change anything.",
  L1 = "The assistant can move you to the right tab and fill in parameters, but never starts a run.",
  L2 = "The assistant proposes each action with its resolved parameters; nothing runs until you approve it.",
  L3 = "The assistant drafts a multi-step plan. You approve once, then it runs the plan, pausing at checkpoints and halting on anything unexpected.",
  L4 = "As L3, and the assistant may retry a failed step with adjusted parameters within its budget."
)

# ── Verdicts ─────────────────────────────────────────────────────────────────
# auto    — run it now
# confirm — show the user what would happen; run only on explicit approval
# deny    — refuse; never runnable at this level
GS4PB_VERDICTS <- c("auto", "confirm", "deny")

# ── The matrix ───────────────────────────────────────────────────────────────
# Rows are levels, columns are the action classes declared in action_registry.R.
# "auto_in_plan" means: auto while executing a plan the user already approved,
# confirm otherwise. A heavy job started outside an approved plan is always
# worth a prompt — that is the difference between an agent following the plan
# you signed off on and one that decided to spend twelve minutes on its own.
#
# `plan` is the act of proposing a multi-step plan (agent_tools.R:
# propose_plan). It exists only from L3 up — below that the assistant confirms
# one action at a time or not at all — and a plan is always confirmed: the
# single approval that lets its heavy steps run unattended is exactly what the
# user is being asked for. `plan_control` (cancel, continue) is auto from L3:
# stopping your own plan must never need a card. `retry` — re-running a failed
# plan step with adjusted parameters, unattended — is what separates L4 from
# L3 and exists nowhere else.
GS4PB_AUTONOMY_MATRIX <- local({
  m <- rbind(
    L0 = c(read = "auto", navigate = "deny",  prefill = "deny",
           compute_cheap = "deny", compute_heavy = "deny",
           external = "deny", destructive = "deny", plan = "deny", plan_control = "deny", retry = "deny"),
    L1 = c(read = "auto", navigate = "auto",  prefill = "auto",
           compute_cheap = "deny", compute_heavy = "deny",
           external = "deny", destructive = "deny", plan = "deny", plan_control = "deny", retry = "deny"),
    L2 = c(read = "auto", navigate = "auto",  prefill = "auto",
           compute_cheap = "confirm", compute_heavy = "confirm",
           external = "confirm", destructive = "deny", plan = "deny", plan_control = "deny", retry = "deny"),
    L3 = c(read = "auto", navigate = "auto",  prefill = "auto",
           compute_cheap = "auto", compute_heavy = "auto_in_plan",
           external = "confirm", destructive = "deny", plan = "confirm", plan_control = "auto", retry = "deny"),
    L4 = c(read = "auto", navigate = "auto",  prefill = "auto",
           compute_cheap = "auto", compute_heavy = "auto_in_plan",
           external = "confirm", destructive = "deny", plan = "confirm", plan_control = "auto", retry = "auto")
  )
  m
})

# ── Hard stops ───────────────────────────────────────────────────────────────
# Denied at every level, including L4. These are not policy knobs: raising the
# autonomy level must never make one of them reachable.
GS4PB_HARD_STOPS <- c(
  "CHANGE_OUTPUT_DIR",   # relocating results out from under the user
  "DELETE_RESULTS",      # deleting or overwriting existing result files
  "EXPORT_OUTSIDE_DIR",  # writing anywhere but the chosen output directory
  "SEND_USER_DATA",      # transmitting genotype/phenotype data anywhere
  "UNREGISTERED_ACTION"  # anything with no contract in the registry
)

# ── Budget ───────────────────────────────────────────────────────────────────
# Three independent ceilings. `deadline` is the one HPC forces on us: a
# Singularity job under a scheduler has a wallclock limit, and an agent that
# starts a 12-minute run five minutes before the job is killed has produced
# nothing but a wasted allocation.
#
# `user_id` and `token_budget` are recorded and reported but NOT enforced here.
# They are the hooks Phase 7 needs, present now so multi-user enforcement is a
# configuration change rather than a refactor.
autonomy_budget <- function(max_concurrent_heavy = 2L,
                            max_total_minutes    = 240,
                            deadline             = NULL,
                            user_id              = NULL,
                            token_budget         = NULL) {
  list(max_concurrent_heavy = max_concurrent_heavy,
       max_total_minutes    = max_total_minutes,
       deadline             = deadline,
       user_id              = user_id,
       token_budget         = token_budget)
}

# ── Policy object ────────────────────────────────────────────────────────────
# `plan_active` is supplied by the caller rather than stored, so the governor
# stays a pure function of its inputs and the tests can drive it directly.
autonomy_policy <- function(level = "L1", budget = autonomy_budget()) {
  if (!level %in% GS4PB_AUTONOMY_LEVELS)
    stop("unknown autonomy level '", level, "'", call. = FALSE)
  list(level = level, budget = budget)
}

autonomy_verdict <- function(allowed, verdict, code = NULL, reason = NULL,
                             fix = NULL, level = NULL, class = NULL) {
  structure(list(allowed = allowed, verdict = verdict, code = code,
                 reason = reason, fix = fix, level = level, class = class),
            class = "gs4pb_autonomy_verdict")
}

format.gs4pb_autonomy_verdict <- function(x, ...) {
  if (identical(x$verdict, "auto")) return("permitted")
  paste0(x$reason, if (!is.null(x$fix)) paste0(" ", x$fix) else "")
}

print.gs4pb_autonomy_verdict <- function(x, ...) {
  cat(format(x), "\n"); invisible(x)
}

# ── The decision ─────────────────────────────────────────────────────────────
# ctx carries what the governor needs to know about the world right now:
#   plan_active     logical — is an approved plan currently executing?
#   running_heavy   integer — heavy jobs already in flight
#   minutes_used    numeric — compute minutes consumed this session
#   now             POSIXct — injectable so deadline tests are deterministic
#   hard_stop       character — a hard-stop code the caller already detected
autonomy_check <- function(policy, class, cost_minutes = 0, ctx = list()) {
  lvl <- policy$level
  b   <- policy$budget

  # 1. Hard stops first. Checked before the matrix so no level can reach them.
  hs <- ctx$hard_stop
  if (!is.null(hs) && nzchar(hs)) {
    if (!hs %in% GS4PB_HARD_STOPS)
      hs <- "UNREGISTERED_ACTION"
    return(autonomy_verdict(
      FALSE, "deny", hs,
      switch(hs,
        CHANGE_OUTPUT_DIR   = "Changing the output directory is never done automatically.",
        DELETE_RESULTS      = "Deleting or overwriting existing results is never done automatically.",
        EXPORT_OUTSIDE_DIR  = "Writing outside the chosen output directory is not permitted.",
        SEND_USER_DATA      = "Sending your data anywhere is not permitted.",
        "This action has no contract in the pipeline registry."),
      "Do this yourself if you intend it; the assistant will not.",
      lvl, class))
  }

  if (!class %in% colnames(GS4PB_AUTONOMY_MATRIX))
    return(autonomy_verdict(FALSE, "deny", "UNKNOWN_CLASS",
                            paste0("Unknown action class '", class, "'."),
                            NULL, lvl, class))

  raw <- GS4PB_AUTONOMY_MATRIX[lvl, class]

  # 2. Plan-scoped auto: heavy work runs unattended only inside an approved plan.
  if (identical(raw, "auto_in_plan"))
    raw <- if (isTRUE(ctx$plan_active)) "auto" else "confirm"

  if (identical(raw, "deny"))
    return(autonomy_verdict(
      FALSE, "deny", "LEVEL_TOO_LOW",
      paste0("Autonomy is set to ", GS4PB_AUTONOMY_LABELS[[lvl]],
             ", which does not permit ", class_phrase(class), "."),
      paste0("Raise the autonomy level to ", min_level_for(class),
             " or higher to allow this."),
      lvl, class))

  # 3. Budget ceilings apply only to work that would actually run. A `confirm`
  #    still has to pass them — otherwise the user approves something that is
  #    refused a moment later, which is worse than refusing up front.
  if (class %in% c("compute_cheap", "compute_heavy")) {
    running <- ctx$running_heavy %||% 0L
    if (identical(class, "compute_heavy") && running >= b$max_concurrent_heavy)
      return(autonomy_verdict(
        FALSE, "deny", "TOO_MANY_JOBS",
        paste0(running, " long-running job(s) are already in flight; the limit is ",
               b$max_concurrent_heavy, "."),
        "Wait for one to finish, or cancel it.", lvl, class))

    used <- ctx$minutes_used %||% 0
    if (!is.null(b$max_total_minutes) &&
        (used + cost_minutes) > b$max_total_minutes)
      return(autonomy_verdict(
        FALSE, "deny", "BUDGET_EXCEEDED",
        paste0("This step needs about ", cost_minutes, " minutes and ",
               round(used), " of the session's ", b$max_total_minutes,
               "-minute compute budget is already used."),
        "Raise the budget or start the step yourself.", lvl, class))

    # Deadline: refuse work that cannot finish before the session ends.
    if (!is.null(b$deadline)) {
      now  <- ctx$now %||% Sys.time()
      left <- as.numeric(difftime(b$deadline, now, units = "mins"))
      if (left <= 0)
        return(autonomy_verdict(
          FALSE, "deny", "DEADLINE_PASSED",
          "The session deadline has passed.", NULL, lvl, class))
      if (cost_minutes > left)
        return(autonomy_verdict(
          FALSE, "deny", "DEADLINE_TOO_CLOSE",
          paste0("This step needs about ", cost_minutes,
                 " minutes but only ", round(left),
                 " remain before the session deadline."),
          "Extend the session, or run this step yourself.", lvl, class))
    }
  }

  autonomy_verdict(TRUE, raw, NULL, NULL, NULL, lvl, class)
}

`%||%` <- function(a, b) if (is.null(a)) b else a

# Readable phrase for a class, used in refusal messages.
class_phrase <- function(class) {
  switch(class,
    read          = "reading pipeline state",
    navigate      = "moving around the app",
    prefill       = "filling in parameters",
    compute_cheap = "running quick pipeline steps",
    compute_heavy = "starting long-running jobs",
    external      = "downloading external data",
    destructive   = "destructive actions",
    plan          = "running multi-step plans",
    plan_control  = "cancelling or inspecting a running plan",
    retry         = "retrying a failed plan step with adjusted parameters",
    class)
}

# Lowest level at which a class is not denied — so a refusal can say what to do.
min_level_for <- function(class) {
  if (!class %in% colnames(GS4PB_AUTONOMY_MATRIX)) return("(never)")
  for (lvl in GS4PB_AUTONOMY_LEVELS)
    if (!identical(GS4PB_AUTONOMY_MATRIX[lvl, class], "deny")) return(lvl)
  "(never)"
}

# ── Reporting ────────────────────────────────────────────────────────────────
# What the assistant is permitted to do right now, for the UI and for the
# system prompt — the model should know its own limits rather than discovering
# them by being refused.
autonomy_summary <- function(policy, ctx = list()) {
  classes <- colnames(GS4PB_AUTONOMY_MATRIX)
  verdicts <- vapply(classes, function(cl)
    autonomy_check(policy, cl, 0, ctx)$verdict, character(1))
  list(
    level       = policy$level,
    label       = unname(GS4PB_AUTONOMY_LABELS[[policy$level]]),
    description = unname(GS4PB_AUTONOMY_DESCRIPTIONS[[policy$level]]),
    permissions = setNames(as.list(verdicts), classes),
    budget      = policy$budget
  )
}
