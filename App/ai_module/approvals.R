# approvals.R — propose-and-confirm (autonomy level L2)
#
# At L2 the assistant may *ask* to run a pipeline step but may not start it.
# The tool gate turns such a request into a proposal — the step, the fully
# resolved parameters it would run with, and what those change relative to the
# screen — and rejects the tool call so the model stops and explains. The user
# sees a card and decides; only an explicit approval executes anything.
#
# Everything here is Shiny-free and operates on a plain named list of
# proposals, so the whole lifecycle (propose -> approve/decline -> outcome) is
# unit-testable. The chat module owns the reactiveVal that holds the store and
# renders the card; app.R supplies the executor through the agent context.

GS4PB_PROPOSAL_STATUS <- c("pending", "approved", "declined", "refused", "failed")

# ── Construction ─────────────────────────────────────────────────────────────
# `params` are the resolved values the step would actually run with (the
# registry's override > UI > default resolution has already been applied);
# `overrides` are the values the model asked to change, kept separately so the
# card can say which is which.
new_proposal <- function(id = NULL, step, params, overrides = list(), class = step$class,
                         tool = "run_step", verdict = NULL, at = Sys.time()) {
  structure(list(
    id           = id,
    step_id      = step$id,
    step_title   = step$title,
    tab          = step$tab,
    class        = class,
    cost_minutes = step$cost_minutes,
    params       = params,
    overrides    = overrides,
    tool         = tool,
    verdict      = verdict,
    status       = "pending",
    created_at   = at,
    decided_at   = NULL,
    outcome      = NULL,      # list(ok, code, message, ticket) after a decision
    reason       = NULL       # why declined / refused
  ), class = "gs4pb_proposal")
}

# ── Store operations (pure) ──────────────────────────────────────────────────
prop_next_id <- function(store) paste0("P", length(store) + 1L)

prop_add <- function(store, p) {
  store[[p$id]] <- p
  store
}

prop_get <- function(store, id) store[[id]]

prop_pending <- function(store)
  Filter(function(p) identical(p$status, "pending"), store)

prop_set <- function(store, id, ...) {
  p <- store[[id]]
  if (is.null(p)) return(store)
  changes <- list(...)
  for (nm in names(changes)) p[[nm]] <- changes[[nm]]
  store[[id]] <- p
  store
}

# Mark every pending proposal for a step as superseded when a new one arrives
# for the same step: the model re-proposing ME CV with different folds should
# not leave two live "Run ME CV" cards competing for the same button press.
prop_supersede <- function(store, step_id, except_id = NULL, at = Sys.time()) {
  for (id in names(store)) {
    p <- store[[id]]
    if (identical(p$status, "pending") && identical(p$step_id, step_id) &&
        !identical(id, except_id)) {
      store <- prop_set(store, id, status = "declined", decided_at = at,
                        reason = "superseded by a newer proposal for the same step")
    }
  }
  store
}

# ── What would change ────────────────────────────────────────────────────────
# The card should not make the user re-read 18 parameters to find the one the
# assistant altered. Compare the proposal against what the step would run with
# if the user pressed the button themselves right now.
proposal_changes <- function(p, step, ctx) {
  on_screen <- tryCatch(resolve_step_params(step, ctx), error = function(e) list())
  rows <- lapply(names(p$params), function(nm) {
    prop <- p$params[[nm]]
    cur  <- on_screen[[nm]]
    same <- isTRUE(all.equal(as.character(cur), as.character(prop))) ||
            (absent(cur) && absent(prop))
    if (same) return(NULL)
    data.frame(param = nm,
               current  = if (absent(cur))  "(unset)" else paste(format(cur),  collapse = "/"),
               proposed = if (absent(prop)) "(unset)" else paste(format(prop), collapse = "/"),
               stringsAsFactors = FALSE)
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows))
    return(data.frame(param = character(0), current = character(0),
                      proposed = character(0), stringsAsFactors = FALSE))
  do.call(rbind, rows)
}

# ── Text renderings ──────────────────────────────────────────────────────────
# Plain-text summary: used for the transcript note, the run log, and the model
# context. The card itself is HTML built in the chat module from the same facts.
proposal_summary <- function(p, changes = NULL) {
  head <- paste0(p$id, ": run ", p$step_title, " (", p$step_id, ")",
                 if (!is.null(p$cost_minutes) && p$cost_minutes > 0)
                   paste0(", ~", p$cost_minutes, " min") else "")
  if (is.null(changes)) {
    body <- if (length(p$overrides))
      paste0("  sets ", rl_format_params(p$overrides)) else
      "  with the parameters currently on screen"
  } else if (nrow(changes)) {
    body <- paste0("  ", changes$param, ": ", changes$current, " -> ", changes$proposed)
  } else {
    body <- "  with the parameters currently on screen (no changes)"
  }
  c(head, body)
}

# Lines for the model's context, so it knows a card is waiting and does not
# call run_step again for the same thing.
proposal_context_lines <- function(store) {
  pend <- prop_pending(store)
  if (!length(pend)) return(character(0))
  unlist(lapply(pend, function(p) c(
    paste0(p$id, " (pending user approval): run ", p$step_id,
           if (length(p$overrides)) paste0(" with ", rl_format_params(p$overrides)) else "")
  )))
}

# ── Decisions ────────────────────────────────────────────────────────────────
# approve_proposal() is the ONLY path from a proposal to a running step.
#
# It re-asks the governor first. The level, the number of running jobs, and the
# compute budget may all have moved since the card was posted — a user who
# dropped the level to L1 with a card still on screen has withdrawn permission,
# and approving that card must refuse rather than run. A `confirm` verdict is
# satisfied by the approval itself; `auto` is fine too.
#
# Returns list(ok, status, code, message, result) and leaves the store update to
# the caller (it owns the reactiveVal).
approve_proposal <- function(p, actx, at = Sys.time()) {
  if (!identical(p$status, "pending"))
    return(list(ok = FALSE, status = p$status, code = "NOT_PENDING",
                message = paste0(p$id, " is already ", p$status, ".")))

  world <- tryCatch(actx$world(), error = function(e) list())
  v <- autonomy_check(actx$policy(), p$class, p$cost_minutes %||% 0, world)
  if (!isTRUE(v$allowed)) {
    return(list(ok = FALSE, status = "refused", code = v$code,
                message = paste0("Approval of ", p$id, " was refused: ", format(v)),
                verdict = v))
  }

  res <- tryCatch(
    run_step(p$step_id, actx$step_ctx, overrides = p$params,
             source = "agent", registry = actx$registry),
    error = function(e) step_fail(p$step_id, "RUN_ERROR",
                                  paste0("Could not start: ", conditionMessage(e))))
  if (isTRUE(res$ok)) {
    list(ok = TRUE, status = "approved", code = NULL,
         message = format(res), result = res, ticket = res$ticket)
  } else {
    list(ok = FALSE, status = "failed", code = res$code,
         message = format(res), result = res)
  }
}

decline_proposal <- function(p, reason = NULL, at = Sys.time()) {
  if (!identical(p$status, "pending"))
    return(list(ok = FALSE, status = p$status, code = "NOT_PENDING",
                message = paste0(p$id, " is already ", p$status, ".")))
  list(ok = TRUE, status = "declined", reason = reason,
       message = paste0(p$id, " declined", if (!is.null(reason) && nzchar(reason))
         paste0(": ", reason) else "", "."))
}

# Text the model receives after a decision — a synthetic user-side turn that
# lets it continue the conversation knowing what happened.
proposal_event_text <- function(p, decision) {
  base <- paste0("[Approval event] Proposal ", p$id, " (run ", p$step_id, ")")
  switch(decision$status,
    approved = paste0(base, " was APPROVED by the user and dispatched: ",
                      decision$message,
                      if (!is.null(decision$ticket))
                        paste0(" Job ticket: ", decision$ticket, ". The job runs in ",
                               "the background; results appear in the pipeline ",
                               "state when it finishes.") else "",
                      " Acknowledge briefly and say what to expect next."),
    declined = paste0(base, " was DECLINED by the user",
                      if (!is.null(decision$reason) && nzchar(decision$reason))
                        paste0(" with the note: \"", decision$reason, "\"") else "",
                      ". Do not re-propose the same thing unasked; ask what they ",
                      "would prefer, or suggest an alternative."),
    refused  = paste0(base, " was approved by the user but REFUSED by the governor: ",
                      decision$message, " Explain this to the user."),
    failed   = paste0(base, " was approved but the step could not start: ",
                      decision$message, " Explain and suggest how to fix it."),
    paste0(base, ": ", decision$message)
  )
}

# A proposal_sink for agent_ctx(): assigns the id, appends to the reactiveVal
# store held on `ps`, supersedes older pending proposals for the same step and
# returns the stored proposal. shiny::isolate()
# because this is called from inside the ellmer tool loop (a promise callback),
# which is not a reactive consumer.
proposal_sink <- function(ps) {
  function(p) {
    store <- shiny::isolate(ps$proposals())
    if (is.null(p$id)) p$id <- prop_next_id(store)
    store <- prop_supersede(store, p$step_id)
    ps$proposals(prop_add(store, p))
    invisible(p)
  }
}

`%||%` <- function(a, b) if (is.null(a)) b else a
