# job_manager.R — one registry, one poller, for all background pipeline jobs
#
# Replaces the per-step `reactive({ invalidateLater(1000, session); ... })`
# pollers. Those had three problems this fixes:
#
#   1. Completion fired repeatedly. Only processStatus6 guarded with
#      `if (!processComplete6())`; processStatus7c re-called $get_result() and
#      re-set its reactiveVal every second, forever, after the job had died.
#   2. Nothing could be cancelled. The single $kill() in the app runs in the
#      !is_alive() branch — a reap after death, not a cancellation.
#   3. A poller lived inside a reactive that only ran while its tab was
#      rendering, so a job's completion was not noticed until the user looked.
#
# The state machine below is deliberately free of Shiny: jm_poll_once() is an
# ordinary function over an environment, so completion-once, cancellation and
# outcome classification are all unit-testable with a fake process object. The
# only Shiny-aware piece is jm_start_poller(), which calls jm_poll_once() on a
# timer inside an eager observer.

# ── Construction ─────────────────────────────────────────────────────────────
# `tick` is an optional reactiveVal used purely as a change signal: bumping it
# invalidates any output that reads it, which is how status text re-renders
# without every output taking a dependency on the job list itself.
# `run_log` is an optional makeRunLog(): every settlement (done / failed /
# cancelled) is recorded there, so the audit trail does not depend on each
# step's on_done remembering to write it.
makeJobManager <- function(tick = NULL, run_log = NULL) {
  jm <- new.env(parent = emptyenv())
  jm$jobs    <- list()
  jm$seq     <- 0L
  jm$tick    <- tick
  jm$run_log <- run_log
  jm$settle_hooks <- list()
  jm
}

# Register a function(job) called after every settlement (done / error /
# cancelled), after the job's own on_done. Used by the plan runner to learn
# that the step it is waiting on has finished without app.R's per-step on_done
# callbacks having to know a plan exists.
jm_on_settle <- function(jm, fn) {
  jm$settle_hooks[[length(jm$settle_hooks) + 1L]] <- fn
  invisible(length(jm$settle_hooks))
}

jm_fire_settle <- function(jm, job) {
  for (fn in jm$settle_hooks)
    tryCatch(fn(job), error = function(e)
      message("job ", job$ticket, " settle hook failed: ", conditionMessage(e)))
  invisible(NULL)
}

jm_record <- function(jm, kind, job) {
  end <- if (is.null(job$finished)) Sys.time() else job$finished
  elapsed_sec <- as.numeric(difftime(end, job$started, units = "secs"))

  # Profiling is a separate sink from the run log, and runs even when there is
  # no run log attached: the run log is the user's record of what happened, the
  # profile is a developer's record of what it cost.
  if (prof_enabled()) {
    tryCatch(
      prof_record(gs4pb_profiler(), job$step,
                  elapsed_sec   = elapsed_sec,
                  peak_rss_mb   = job$peak_rss_mb,
                  predicted_min = prof_predicted_min(job$step),
                  mode = "async", ok = identical(job$status, "done"),
                  samples = job$rss_samples %||% 0L, at = end),
      error = function(e) NULL)
  }

  if (is.null(jm$run_log)) return(invisible(NULL))
  tryCatch(
    rl_append(jm$run_log, kind, ticket = job$ticket, step = job$step,
              params = job$params, reason = job$reason,
              elapsed_min = elapsed_sec / 60),
    error = function(e) NULL)
  invisible(NULL)
}

jm_bump <- function(jm) {
  if (is.function(jm$tick)) {
    n <- tryCatch(jm$tick(), error = function(e) 0)
    tryCatch(jm$tick((if (is.numeric(n)) n else 0) + 1), error = function(e) NULL)
  }
  invisible(NULL)
}

# ── Submit ───────────────────────────────────────────────────────────────────
# `proc`      : anything exposing is_alive(), get_result(), kill() — callr::r_bg
#               in the app, a stub in tests.
# `classify`  : function(result) -> list(ok = logical, reason = character).
#               Lets a job that *returned* still be judged a failure; see
#               classify_me_cv_result().
# `on_done`   : function(job) called exactly once when the job settles.
jm_submit <- function(jm, step, proc, temp_file = NULL,
                      on_done = NULL, classify = NULL, params = list()) {
  jm$seq <- jm$seq + 1L
  ticket <- paste0("job_", jm$seq)
  # The worker's pid, for profiling. Test stubs expose no get_pid(), and a
  # process can exit between r_bg() and here, so neither is an error.
  pid <- tryCatch(
    if (is.function(proc$get_pid)) as.integer(proc$get_pid()) else NA_integer_,
    error = function(e) NA_integer_)
  jm$jobs[[ticket]] <- list(
    ticket = ticket, step = step, proc = proc, temp_file = temp_file,
    on_done = on_done, classify = classify, params = params,
    status = "running", started = Sys.time(), finished = NULL,
    result = NULL, reason = NULL, settled = FALSE,
    pid = pid, peak_rss_mb = NA_real_, rss_samples = 0L
  )
  jm_bump(jm)
  ticket
}

# ── Log tail ─────────────────────────────────────────────────────────────────
# The worker's stdout/stderr is redirected to temp_file; that text is the only
# progress signal these jobs produce.
jm_log <- function(jm, ticket, n = NULL) {
  job <- jm$jobs[[ticket]]
  if (is.null(job) || is.null(job$temp_file) || !nzchar(job$temp_file)) return("")
  if (!file.exists(job$temp_file)) return("")
  lines <- tryCatch(readLines(job$temp_file, warn = FALSE),
                    error = function(e) character(0))
  if (!is.null(n) && length(lines) > n) lines <- utils::tail(lines, n)
  paste(lines, collapse = "\n")
}

# ── Poll ─────────────────────────────────────────────────────────────────────
# Settles every job whose process has exited. Idempotent: a settled job is never
# revisited, so on_done fires exactly once no matter how often this is called.
jm_poll_once <- function(jm) {
  settled <- character(0)
  for (ticket in names(jm$jobs)) {
    job <- jm$jobs[[ticket]]
    if (!identical(job$status, "running") || isTRUE(job$settled)) next

    alive <- tryCatch(job$proc$is_alive(), error = function(e) FALSE)
    if (isTRUE(alive)) {
      # Peak memory, sampled on the poll that is already running. Statistical,
      # not exact: a spike shorter than the poll interval is missed, so treat
      # the number as a floor on peak RSS rather than the peak itself.
      if (prof_enabled() && is.finite(job$pid)) {
        rss <- prof_rss_mb(job$pid)
        if (is.finite(rss)) {
          job$peak_rss_mb <- prof_max(job$peak_rss_mb, rss)
          job$rss_samples <- (job$rss_samples %||% 0L) + 1L
          jm$jobs[[ticket]] <- job
        }
      }
      next
    }

    # Exited. Collect the result; a worker that threw surfaces here.
    res <- tryCatch(list(ok = TRUE, value = job$proc$get_result()),
                    error = function(e) list(ok = FALSE, value = NULL,
                                             reason = conditionMessage(e)))

    if (!isTRUE(res$ok)) {
      job$status <- "error"
      job$reason <- res$reason
    } else {
      job$result <- res$value
      verdict <- if (is.function(job$classify)) {
        tryCatch(job$classify(res$value),
                 error = function(e)
                   list(ok = FALSE,
                        reason = paste("could not interpret the result:",
                                       conditionMessage(e))))
      } else list(ok = TRUE)
      if (isTRUE(verdict$ok)) {
        job$status <- "done"
        # A classifier may pass a job while flagging what went wrong inside it
        # (some CV folds failed). Keep that: on_done callbacks and the plan
        # runner treat a done-with-reason as "finished with warnings".
        job$reason <- verdict$reason
      } else {
        job$status <- "error"
        job$reason <- verdict$reason
      }
    }

    job$finished <- Sys.time()
    job$settled  <- TRUE
    jm$jobs[[ticket]] <- job
    settled <- c(settled, ticket)
    jm_record(jm, if (identical(job$status, "done")) "job_done" else "job_failed", job)

    if (is.function(job$on_done)) {
      tryCatch(job$on_done(job),
               error = function(e)
                 message("job ", ticket, " on_done failed: ", conditionMessage(e)))
    }
    jm_fire_settle(jm, job)
  }
  if (length(settled)) jm_bump(jm)
  settled
}

# ── Cancel ───────────────────────────────────────────────────────────────────
# A real cancellation: kills the process and marks the job settled so on_done
# never fires for it.
jm_cancel <- function(jm, ticket) {
  job <- jm$jobs[[ticket]]
  if (is.null(job))
    return(list(ok = FALSE, reason = paste0("No job with ticket '", ticket, "'.")))
  if (!identical(job$status, "running"))
    return(list(ok = FALSE,
                reason = paste0("Job ", ticket, " is already ", job$status, ".")))

  kill_err <- NULL
  killed <- tryCatch({ job$proc$kill(); TRUE },
                     error = function(e) { kill_err <<- conditionMessage(e); FALSE })
  if (!is.null(kill_err)) job$reason <- kill_err
  job$status   <- "cancelled"
  job$settled  <- TRUE
  job$finished <- Sys.time()
  jm$jobs[[ticket]] <- job
  jm_record(jm, "job_cancelled", job)
  jm_fire_settle(jm, job)
  jm_bump(jm)
  list(ok = TRUE, killed = killed,
       reason = paste0("Job ", ticket, " (", job$step, ") cancelled."))
}

# ── Query ────────────────────────────────────────────────────────────────────
jm_status <- function(jm, ticket) {
  job <- jm$jobs[[ticket]]
  if (is.null(job))
    return(list(ticket = ticket, status = "unknown",
                reason = paste0("No job with ticket '", ticket, "'.")))
  end <- if (is.null(job$finished)) Sys.time() else job$finished
  list(ticket = ticket, step = job$step, status = job$status,
       reason = job$reason,
       elapsed_sec = round(as.numeric(difftime(end, job$started, units = "secs"))),
       log = jm_log(jm, ticket, n = 20))
}

jm_list <- function(jm) lapply(names(jm$jobs), function(t) jm_status(jm, t))

jm_running <- function(jm) {
  if (!length(jm$jobs)) return(character(0))
  st <- vapply(jm$jobs, function(j) j$status, character(1))
  names(st)[st == "running"]
}

# Most recent job for a step, which is what a status box wants to display.
jm_latest <- function(jm, step) {
  hits <- Filter(function(j) identical(j$step, step), jm$jobs)
  if (!length(hits)) return(NULL)
  hits[[length(hits)]]$ticket
}

# ── Shiny binding ────────────────────────────────────────────────────────────
# One eager observer for every job, rather than one lazy reactive per step.
# Eager matters: a lazy poller inside a render body stops running when its tab
# is hidden, so a job that finished while the user was elsewhere stayed
# "running" until they navigated back.
jm_start_poller <- function(jm, session, poll_ms = 1000) {
  shiny::observe({
    shiny::invalidateLater(poll_ms, session)
    jm_poll_once(jm)
  })
}

# ── Outcome classification ───────────────────────────────────────────────────
# getME_CV() catches every fold error and normalises it to status = "error",
# then returns successfully. A non-NULL return is therefore not evidence that
# anything worked: if every fold failed, metrics_summary comes back as a bare
# 0-column data.frame and the run produced nothing. Without this the assistant
# would cheerfully report a completed cross-validation.
classify_me_cv_result <- function(result) {
  if (is.null(result))
    return(list(ok = FALSE, reason = "Cross-validation returned nothing."))

  per_trait <- result$results
  if (is.null(per_trait) || !length(per_trait))
    return(list(ok = FALSE, reason = "Cross-validation produced no per-trait results."))

  total <- 0L; failed <- 0L; first_error <- NULL
  for (trait in per_trait) {
    reps <- trait$results
    if (is.null(reps)) next
    for (rep in reps) {
      folds <- rep$folds
      if (is.null(folds)) next
      for (fold in folds) {
        total <- total + 1L
        if (identical(fold$status, "error")) {
          failed <- failed + 1L
          if (is.null(first_error) && !is.null(fold$error))
            first_error <- as.character(fold$error)[1]
        }
      }
    }
  }

  if (total == 0L)
    return(list(ok = FALSE, reason = "Cross-validation ran no folds."))
  if (failed == total)
    return(list(ok = FALSE,
                reason = paste0("All ", total, " folds failed",
                                if (!is.null(first_error))
                                  paste0(" (first error: ", first_error, ")") else "",
                                ".")))
  if (failed > 0L)
    return(list(ok = TRUE,
                reason = paste0(failed, " of ", total,
                                " folds failed; results cover the rest.")))
  list(ok = TRUE)
}

# ME prediction returns named list(Cor, vcomp, preds); anything else is a failure.
classify_me_gebv_result <- function(result) {
  if (is.null(result))
    return(list(ok = FALSE, reason = "Prediction returned nothing."))
  if (!is.list(result) || !("preds" %in% names(result)))
    return(list(ok = FALSE, reason = "Prediction returned no 'preds' table."))
  p <- result$preds
  if (is.null(p) || (is.data.frame(p) && nrow(p) == 0L))
    return(list(ok = FALSE, reason = "Prediction produced an empty table."))
  list(ok = TRUE)
}

# Training-set optimisation returns list(comparisons, Train_STPGA, Train_Random).
# The worker returns NULL instead whenever STPGA or the random draw came back
# empty, and it reaches that point having exited cleanly — so without this the
# job settles as "done" and the tab then subscripts NULL.
classify_ts_optim_result <- function(result) {
  if (is.null(result))
    return(list(ok = FALSE,
                reason = paste("Optimisation produced no training sets. STPGA or the",
                               "random draw returned nothing, usually because the",
                               "candidate population is too small for the requested",
                               "training population size.")))
  if (!is.list(result) || length(result) < 3L)
    return(list(ok = FALSE,
                reason = "Optimisation did not return the comparison table and both training sets."))
  if (is.null(result[[1]]))
    return(list(ok = FALSE,
                reason = "Optimisation returned no cross-validation comparison."))
  list(ok = TRUE)
}
