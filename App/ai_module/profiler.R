# profiler.R — internal step profiling: wall time, peak memory, estimate vs actual
#
# Off unless GS4PB_PROFILE is set, and deliberately absent from the UI. This is
# a developer instrument for two questions the app cannot otherwise answer:
#
#   1. Is `cost_minutes` in the action registry anywhere near the truth? Those
#      numbers are hand-written estimates, and the autonomy governor halts plans
#      on them. An estimate that is wrong in either direction is a real defect:
#      too high and a plan with budget left is refused, too low and the budget
#      is gone before the plan is.
#   2. Which steps are memory-bound? Nothing in the app has ever measured that,
#      so the first time anyone learns a panel is too big is when a worker dies.
#
# Why resident set size rather than Rprof:
#
#   Heavy steps run in callr::r_bg workers, so Rprof() in the Shiny process
#   profiles an idle event loop and sees none of the work. And the memory that
#   matters is allocated by BGLR, sommer and bWGR in compiled code, which
#   Rprof(memory.profiling = TRUE) does not count at all — it tracks R-level
#   allocation only, so it would report a confident number that is wrong in
#   exactly the direction that hurts. RSS of the worker process counts
#   everything the process actually holds, and the job manager already polls
#   once a second, so sampling it costs nothing.
#
# Rprof still has a place, but a narrower one: once this says a step is slow,
# start Rprof *inside* the r_bg closure to find out where the time goes. That
# roughly doubles the step's cost, so it is not something to leave switched on.

# ── On/off ───────────────────────────────────────────────────────────────────
# Tolerant of the spellings people actually type into a .env file.
prof_enabled <- function() {
  v <- tolower(trimws(Sys.getenv("GS4PB_PROFILE", unset = "")))
  v %in% c("1", "true", "t", "yes", "y", "on")
}

# ── Store ────────────────────────────────────────────────────────────────────
makeProfiler <- function(max_rows = 500L) {
  p <- new.env(parent = emptyenv())
  p$rows     <- list()
  p$max_rows <- max_rows
  p
}

# One per process. withStepError lives in the pipeline functions file and has
# no session object to reach through, so the store has to be findable without
# one; everything else takes it as an argument for testability.
.gs4pb_prof_singleton <- local({
  inst <- NULL
  function() {
    if (is.null(inst)) inst <<- makeProfiler()
    inst
  }
})

gs4pb_profiler <- function() .gs4pb_prof_singleton()

# ── Memory ───────────────────────────────────────────────────────────────────
# RSS of a pid in MB, or NA if the process is gone or ps is unavailable. Never
# throws: a profiler that can break a pipeline step is worse than no profiler.
prof_rss_mb <- function(pid) {
  if (is.null(pid) || !is.finite(pid)) return(NA_real_)
  tryCatch({
    h <- ps::ps_handle(as.integer(pid))
    as.numeric(ps::ps_memory_info(h)[["rss"]]) / (1024^2)
  }, error = function(e) NA_real_)
}

prof_self_rss_mb <- function() prof_rss_mb(Sys.getpid())

# Running maximum, NA-safe in both directions.
prof_max <- function(a, b) {
  if (!is.finite(a)) return(b)
  if (!is.finite(b)) return(a)
  max(a, b)
}

# ── Registry estimate ────────────────────────────────────────────────────────
# The number the governor budgets with, for the same step. NA when the step is
# not a registry step (a UI action the agent never drives).
# Async rows arrive with a registry step id and match directly. Sync rows
# arrive with withStepError's human label ("PC analysis"), so the normalised
# form is tried as well. Most sync labels are sub-steps the registry has no
# entry for at all ("Filter 1 statistics", "Writing output tables") and come
# back NA — correctly: the registry never estimated them, so there is nothing
# to compare against and a fabricated estimate would be worse than a blank.
prof_predicted_min <- function(step_id, registry = NULL) {
  if (is.null(step_id) || !nzchar(step_id)) return(NA_real_)
  reg <- registry
  if (is.null(reg)) {
    reg <- tryCatch(
      if (exists("gs4pb_registry", mode = "function")) gs4pb_registry() else NULL,
      error = function(e) NULL)
  }
  if (is.null(reg)) return(NA_real_)
  keys <- unique(c(step_id, gsub("[^a-z0-9]+", "_", tolower(step_id))))
  for (k in keys) {
    s <- reg[[k]]
    if (!is.null(s) && !is.null(s$cost_minutes)) return(as.numeric(s$cost_minutes))
  }
  NA_real_
}

# ── Record ───────────────────────────────────────────────────────────────────
# mode: "async" (a callr worker, peak RSS sampled by the poller) or "sync" (ran
# in the Shiny process, where peak is not observable and the delta is reported
# instead). Keeping the two apart matters: a sync delta and an async peak are
# not the same measurement and must not be averaged together.
prof_record <- function(prof, step, elapsed_sec,
                        peak_rss_mb = NA_real_, delta_rss_mb = NA_real_,
                        predicted_min = NA_real_, mode = "async",
                        ok = TRUE, samples = NA_integer_, at = Sys.time()) {
  if (is.null(prof)) return(invisible(NULL))
  row <- list(
    at            = at,
    step          = as.character(step %||% "<unnamed>"),
    mode          = mode,
    ok            = isTRUE(ok),
    elapsed_sec   = as.numeric(elapsed_sec),
    elapsed_min   = as.numeric(elapsed_sec) / 60,
    predicted_min = as.numeric(predicted_min),
    peak_rss_mb   = as.numeric(peak_rss_mb),
    delta_rss_mb  = as.numeric(delta_rss_mb),
    samples       = as.integer(samples)
  )
  prof$rows[[length(prof$rows) + 1L]] <- row
  if (length(prof$rows) > prof$max_rows)
    prof$rows <- utils::tail(prof$rows, prof$max_rows)
  invisible(row)
}

# ── Synchronous steps ────────────────────────────────────────────────────────
# Some steps never reach the job manager: PC analysis, the kinship steps and the
# filters all run inline in their observer. withStepError wraps every one of
# them, so timing there covers them all without touching 24 call sites.
#
# `expr` is promised, so it is evaluated here and exactly once.
#
# gc(reset = TRUE) before and gc() after give R-level peak usage, which is a
# different and weaker number than the worker RSS peak — it misses compiled
# allocation. It is recorded as the delta, never as a peak, so the two are not
# confused downstream.
prof_time_sync <- function(step, expr, prof = gs4pb_profiler()) {
  if (!prof_enabled()) return(expr)
  t0   <- Sys.time()
  rss0 <- prof_self_rss_mb()
  ok   <- FALSE
  on.exit({
    rss1 <- prof_self_rss_mb()
    prof_record(prof, step,
                elapsed_sec  = as.numeric(difftime(Sys.time(), t0, units = "secs")),
                peak_rss_mb  = NA_real_,
                delta_rss_mb = if (is.finite(rss0) && is.finite(rss1)) rss1 - rss0 else NA_real_,
                predicted_min = prof_predicted_min(step),
                mode = "sync", ok = ok)
  }, add = TRUE)
  out <- expr
  ok  <- TRUE
  out
}

# ── Reporting ────────────────────────────────────────────────────────────────
prof_df <- function(prof = gs4pb_profiler()) {
  if (is.null(prof) || !length(prof$rows))
    return(data.frame(at = as.POSIXct(character(0)), step = character(0),
                      mode = character(0), ok = logical(0),
                      elapsed_sec = numeric(0), elapsed_min = numeric(0),
                      predicted_min = numeric(0), over_under = numeric(0),
                      peak_rss_mb = numeric(0), delta_rss_mb = numeric(0),
                      samples = integer(0), stringsAsFactors = FALSE))
  g <- function(f, type) vapply(prof$rows, function(r) {
    v <- r[[f]]; if (is.null(v) || length(v) != 1L) type else v
  }, type)
  df <- data.frame(
    at            = as.POSIXct(vapply(prof$rows, function(r) as.numeric(r$at), numeric(1)),
                               origin = "1970-01-01", tz = ""),
    step          = g("step", character(1)),
    mode          = g("mode", character(1)),
    ok            = g("ok", logical(1)),
    elapsed_sec   = round(g("elapsed_sec", numeric(1)), 2),
    elapsed_min   = round(g("elapsed_min", numeric(1)), 3),
    predicted_min = g("predicted_min", numeric(1)),
    peak_rss_mb   = round(g("peak_rss_mb", numeric(1)), 1),
    delta_rss_mb  = round(g("delta_rss_mb", numeric(1)), 1),
    samples       = g("samples", integer(1)),
    stringsAsFactors = FALSE
  )
  # >1 means the step took longer than the registry promised. The ratio, not the
  # difference: being 3 minutes over on a 1-minute estimate and on a 45-minute
  # one are not the same mistake.
  # 3 decimals, not 2: a step that finished in seconds against a 45-minute
  # estimate is a ratio of 0.002, and rounding that to 0.00 hides the very
  # over-estimate the column exists to show.
  df$over_under <- round(df$elapsed_min / df$predicted_min, 3)
  df$over_under[!is.finite(df$over_under)] <- NA_real_
  df[, c("at", "step", "mode", "ok", "elapsed_sec", "elapsed_min",
         "predicted_min", "over_under", "peak_rss_mb", "delta_rss_mb",
         "samples")]
}

prof_export <- function(path, prof = gs4pb_profiler()) {
  df <- prof_df(prof)
  if (!nrow(df)) return(invisible(NULL))
  tryCatch({
    utils::write.csv(df, path, row.names = FALSE)
    path
  }, error = function(e) NULL)
}

# Console summary, for a developer reading the container log.
prof_summary <- function(prof = gs4pb_profiler()) {
  df <- prof_df(prof)
  if (!nrow(df)) return(invisible("no profile rows"))
  out <- utils::capture.output(print(df, row.names = FALSE))
  message(paste(c("GS4PB step profile", out), collapse = "\n"))
  invisible(df)
}

`%||%` <- function(a, b) if (is.null(a)) b else a
