# run_log.R — the session's record of what was done, by whom, and why
#
# Every consequential event in the agentic layer lands here: a tool call judged
# by the governor, a step proposed / approved / declined, a step started (from
# the UI or by the assistant), a background job finishing or failing. It is the
# one place a user can answer "what did the assistant actually do?" without
# scrolling a transcript, and it is what the exported audit trail is built from.
#
# Shiny-free. State lives in an environment, so the log is a stable reference
# that can be shared between app.R, the chat module and the tool gate without
# being copied. An optional `tick` (a reactiveVal-like function) is bumped on
# every append so UI outputs can depend on "something changed" without the log
# itself being reactive — the same pattern the job manager uses.

GS4PB_RUN_LOG_KINDS <- c(
  "tool_call",      # the governor judged a tool request (verdict inside)
  "proposal",       # a step was proposed to the user for approval
  "approved",       # the user approved a proposal
  "declined",       # the user declined a proposal
  "step_start",     # run_step dispatched a step (source = ui | agent)
  "step_refused",   # run_step refused a step (validation / precondition)
  "job_done",       # a background job finished successfully
  "job_failed",     # a background job exited with an error
  "job_cancelled",  # a background job was cancelled
  "level_change",   # the autonomy level was changed
  "plan_proposed",  # a multi-step plan was proposed for approval
  "plan_approved",  # the user approved a plan; the runner started it
  "plan_step",      # the runner dispatched a plan step
  "plan_checkpoint",# the runner paused at a checkpoint
  "plan_continued", # the user continued past a checkpoint
  "plan_halted",    # the runner stopped on a refusal / failure
  "plan_done",      # every step of a plan finished
  "plan_cancelled", # the user cancelled a running plan
  "plan_abandoned", # the session ended with a plan live
  "plan_declined",  # the user declined a proposed plan
  "plan_step_failed", # L4: a step failed and is waiting for a retry decision
  "plan_retry",     # L4: a failed step was retried (by the agent or the user)
  "note"            # anything else worth recording
)

makeRunLog <- function(tick = NULL, max_entries = 2000L) {
  log <- new.env(parent = emptyenv())
  log$entries     <- list()
  log$seq         <- 0L
  log$tick        <- tick
  log$max_entries <- as.integer(max_entries)
  log
}

rl_bump <- function(log) {
  if (is.function(log$tick)) {
    cur <- tryCatch(shiny::isolate(log$tick()), error = function(e) 0)
    if (is.null(cur) || !is.numeric(cur)) cur <- 0
    log$tick(cur + 1)
  }
  invisible(NULL)
}

# Append one entry. Unknown kinds are kept but tagged "note" so a typo in a
# caller shows up in the table rather than silently vanishing. Returns the entry.
rl_append <- function(log, kind, ..., at = Sys.time()) {
  if (!kind %in% GS4PB_RUN_LOG_KINDS) {
    extra <- list(...)
    extra$original_kind <- kind
    kind <- "note"
  } else {
    extra <- list(...)
  }
  log$seq <- log$seq + 1L
  entry <- c(list(seq = log$seq, at = at, kind = kind), extra)
  log$entries[[length(log$entries) + 1L]] <- entry

  # Bounded: a long L4 session must not grow without limit. The oldest entries
  # go; the exported file written at the time would still have had them.
  if (length(log$entries) > log$max_entries)
    log$entries <- utils::tail(log$entries, log$max_entries)

  rl_bump(log)
  invisible(entry)
}

rl_entries <- function(log, n = NULL, kinds = NULL) {
  e <- log$entries
  if (!is.null(kinds)) e <- Filter(function(x) x$kind %in% kinds, e)
  if (!is.null(n) && length(e) > n) e <- utils::tail(e, n)
  e
}

rl_length <- function(log) length(log$entries)

rl_clear <- function(log) {
  log$entries <- list()
  rl_bump(log)
  invisible(NULL)
}

# ── Formatting ───────────────────────────────────────────────────────────────
# Parameters as `k=5, CVMet=CV2`. Vectors are collapsed; long lists are cut so a
# table cell stays a cell.
rl_format_params <- function(params, max_chars = 160L) {
  if (is.null(params) || !length(params)) return("")
  parts <- vapply(names(params), function(nm) {
    v <- params[[nm]]
    v <- if (is.null(v)) "NULL" else paste(format(v), collapse = "/")
    paste0(nm, "=", v)
  }, character(1))
  s <- paste(parts, collapse = ", ")
  if (nchar(s) > max_chars) s <- paste0(substr(s, 1, max_chars - 1), "…")
  s
}

# One line per entry, for the UI table and the context sent to the model.
rl_describe <- function(entry) {
  e <- entry
  who <- if (!is.null(e$source)) paste0("[", e$source, "] ") else ""
  switch(e$kind,
    tool_call = paste0("tool ", e$tool %||% "?", " -> ", e$verdict %||% "?",
                       if (!is.null(e$code)) paste0(" (", e$code, ")") else "",
                       if (!is.null(e$level)) paste0(" at ", e$level) else ""),
    proposal  = paste0("proposed ", e$step %||% "?",
                       if (!is.null(e$proposal_id)) paste0(" as ", e$proposal_id) else "",
                       if (length(e$params)) paste0(": ", rl_format_params(e$params)) else ""),
    approved  = paste0("approved ", e$proposal_id %||% "?", " (", e$step %||% "?", ")",
                       # the click was "approve"; the outcome may still be a
                       # refusal (level dropped) or a failed launch
                       if (!is.null(e$status) && !identical(e$status, "approved"))
                         paste0(" [", toupper(e$status), "]") else "",
                       if (!is.null(e$message)) paste0(" -> ", e$message) else ""),
    declined  = paste0("declined ", e$proposal_id %||% "?", " (", e$step %||% "?", ")",
                       if (!is.null(e$reason) && nzchar(e$reason)) paste0(": ", e$reason) else ""),
    step_start   = paste0(who, "started ", e$step %||% "?",
                          if (length(e$params)) paste0(": ", rl_format_params(e$params)) else ""),
    step_refused = paste0(who, "refused ", e$step %||% "?",
                          if (!is.null(e$code)) paste0(" (", e$code, ")") else "",
                          if (!is.null(e$reason)) paste0(": ", e$reason) else ""),
    job_done      = paste0("job ", e$ticket %||% "?", " (", e$step %||% "?", ") finished",
                           if (!is.null(e$elapsed_min)) paste0(" in ", round(e$elapsed_min, 1), " min") else "",
                           if (!is.null(e$reason)) paste0("; ", e$reason) else ""),
    job_failed    = paste0("job ", e$ticket %||% "?", " (", e$step %||% "?", ") FAILED",
                           if (!is.null(e$reason)) paste0(": ", e$reason) else ""),
    job_cancelled = paste0("job ", e$ticket %||% "?", " (", e$step %||% "?", ") cancelled"),
    level_change  = paste0("autonomy ", e$from %||% "?", " -> ", e$to %||% "?"),
    plan_proposed = paste0("proposed plan ", e$plan_id %||% "?", ": ", e$goal %||% "",
                           if (!is.null(e$n_steps)) paste0(" (", e$n_steps, " steps, ~", e$minutes %||% "?", " min)") else ""),
    plan_approved = paste0("approved plan ", e$plan_id %||% "?", ": ", e$goal %||% "",
                           if (!is.null(e$n_steps)) paste0(" (", e$n_steps, " steps, ~", e$minutes %||% "?", " min)") else ""),
    plan_step     = paste0("[plan ", e$plan_id %||% "?", "] step ", e$step_index %||% "?", " started: ",
                           e$step %||% "?", if (!is.null(e$ticket)) paste0(" ", e$ticket) else ""),
    plan_checkpoint = paste0("[plan ", e$plan_id %||% "?", "] paused after step ", e$step_index %||% "?",
                             " (", e$step %||% "?", ")"),
    plan_continued  = paste0("[plan ", e$plan_id %||% "?", "] continued to step ", e$step_index %||% "?"),
    plan_halted     = paste0("[plan ", e$plan_id %||% "?", "] HALTED at step ", e$step_index %||% "?",
                             if (!is.null(e$code)) paste0(" (", e$code, ")") else "",
                             if (!is.null(e$reason)) paste0(": ", e$reason) else ""),
    plan_done       = paste0("[plan ", e$plan_id %||% "?", "] complete: ", e$goal %||% ""),
    plan_cancelled  = paste0("[plan ", e$plan_id %||% "?", "] cancelled at step ", e$step_index %||% "?",
                             if (!is.null(e$reason) && nzchar(e$reason)) paste0(": ", e$reason) else ""),
    plan_abandoned  = paste0("[plan ", e$plan_id %||% "?", "] abandoned at step ", e$step_index %||% "?",
                             " (session ended)"),
    plan_step_failed = paste0("[plan ", e$plan_id %||% "?", "] step ", e$step_index %||% "?", " (",
                              e$step %||% "?", ") failed, awaiting retry decision",
                              if (!is.null(e$code)) paste0(" (", e$code, ")") else ""),
    plan_retry      = paste0("[plan ", e$plan_id %||% "?", "] ", who, "retried step ", e$step_index %||% "?",
                             " (", e$step %||% "?", ")",
                             if (length(e$params)) paste0(" with ", rl_format_params(e$params)) else " unchanged"),
    plan_declined   = paste0("declined plan ", e$plan_id %||% "?", ": ", e$goal %||% "",
                             if (!is.null(e$reason) && nzchar(e$reason)) paste0(" (", e$reason, ")") else ""),
    paste0(e$original_kind %||% "note", ": ", e$message %||% "")
  )
}

rl_as_df <- function(log, n = NULL) {
  e <- rl_entries(log, n)
  if (!length(e))
    return(data.frame(seq = integer(0), time = character(0), kind = character(0),
                      what = character(0), stringsAsFactors = FALSE))
  data.frame(
    seq  = vapply(e, function(x) as.integer(x$seq), integer(1)),
    time = vapply(e, function(x) format(x$at, "%H:%M:%S"), character(1)),
    kind = vapply(e, function(x) x$kind, character(1)),
    what = vapply(e, rl_describe, character(1)),
    stringsAsFactors = FALSE
  )
}

# Markdown export: the audit trail a user can attach to a report.
rl_format_md <- function(log, title = "GS4PB Run Log", output_dir = NULL,
                         autonomy_level = NULL) {
  e <- rl_entries(log)
  hdr <- c(
    paste0("# ", title), "",
    paste0("**Exported:** ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "  "),
    if (!is.null(output_dir)) paste0("**Output directory:** ", output_dir, "  "),
    if (!is.null(autonomy_level)) paste0("**Autonomy level at export:** ", autonomy_level, "  "),
    paste0("**Entries:** ", length(e)),
    "", "| # | Time | Kind | What |", "|---|---|---|---|"
  )
  rows <- vapply(e, function(x) paste0(
    "| ", x$seq, " | ", format(x$at, "%Y-%m-%d %H:%M:%S"), " | ", x$kind, " | ",
    gsub("|", "\\|", rl_describe(x), fixed = TRUE), " |"), character(1))
  c(hdr, rows)
}

rl_export <- function(log, path, ...) {
  writeLines(rl_format_md(log, ...), path)
  invisible(path)
}

# Compact text block for the model's context: the last few events, so the
# assistant knows what it (and the user) just did without a tool call.
rl_context_lines <- function(log, n = 8L) {
  e <- rl_entries(log, n)
  if (!length(e)) return(character(0))
  vapply(e, function(x) paste0(format(x$at, "%H:%M"), " ", rl_describe(x)),
         character(1))
}

`%||%` <- function(a, b) if (is.null(a)) b else a
