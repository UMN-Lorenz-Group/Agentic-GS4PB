# tests/testthat/test_run_log.R
# Unit tests for ai_module/run_log.R — the session audit trail. Shiny-free.

library(testthat)

find_app_root <- function(start = getwd(), max_up = 4) {
  d <- normalizePath(start, winslash = "/", mustWork = FALSE)
  for (i in seq_len(max_up + 1)) {
    if (file.exists(file.path(d, "ai_module", "run_log.R"))) return(d)
    parent <- dirname(d)
    if (identical(parent, d)) break
    d <- parent
  }
  NULL
}
APP_ROOT <- find_app_root()
READY <- !is.null(APP_ROOT)
if (READY) source(file.path(APP_ROOT, "ai_module", "run_log.R"))
skip_unless_log <- function() if (!READY) skip("needs App/ai_module/run_log.R")

test_that("entries are appended in order with increasing seq", {
  skip_unless_log()
  log <- makeRunLog()
  rl_append(log, "note", message = "one")
  rl_append(log, "note", message = "two")
  e <- rl_entries(log)
  expect_length(e, 2)
  expect_equal(vapply(e, function(x) x$seq, integer(1)), 1:2)
  expect_equal(e[[2]]$message, "two")
})

test_that("an unknown kind is kept as a note, not dropped", {
  # A typo in a caller should show up in the table, not vanish.
  skip_unless_log()
  log <- makeRunLog()
  rl_append(log, "stpe_start", step = "me_cv")
  e <- rl_entries(log)[[1]]
  expect_equal(e$kind, "note")
  expect_equal(e$original_kind, "stpe_start")
})

test_that("the tick is bumped on every append (change signal for the UI)", {
  skip_unless_log()
  n <- 0
  tick <- function(v) { if (missing(v)) n else n <<- v }
  log <- makeRunLog(tick = tick)
  rl_append(log, "note"); rl_append(log, "note")
  expect_equal(n, 2)
  rl_clear(log)
  expect_equal(n, 3)
  expect_equal(rl_length(log), 0)
})

test_that("the log is bounded", {
  skip_unless_log()
  log <- makeRunLog(max_entries = 5)
  for (i in 1:8) rl_append(log, "note", message = as.character(i))
  e <- rl_entries(log)
  expect_length(e, 5)
  expect_equal(e[[1]]$message, "4")   # oldest three dropped
  expect_equal(e[[5]]$seq, 8L)        # seq keeps counting
})

test_that("rl_entries filters by kind and tails by n", {
  skip_unless_log()
  log <- makeRunLog()
  rl_append(log, "tool_call", tool = "a", verdict = "auto")
  rl_append(log, "job_done", ticket = "job_1", step = "me_cv")
  rl_append(log, "tool_call", tool = "b", verdict = "deny")
  expect_length(rl_entries(log, kinds = "tool_call"), 2)
  expect_equal(rl_entries(log, n = 1)[[1]]$tool, "b")
})

test_that("rl_describe gives a readable line for every kind", {
  skip_unless_log()
  cases <- list(
    list("tool_call", tool = "run_step", verdict = "confirm", code = "PROPOSED", level = "L2"),
    list("proposal", proposal_id = "P1", step = "me_cv", params = list(k = 5)),
    list("approved", proposal_id = "P1", step = "me_cv", message = "started"),
    list("declined", proposal_id = "P2", step = "me_cv", reason = "not now"),
    list("step_start", step = "me_cv", source = "agent", params = list(k = 5, CVMet = "CV2")),
    list("step_refused", step = "me_cv", source = "ui", code = "ME_NOT_MERGED", reason = "merge first"),
    list("job_done", ticket = "job_1", step = "me_cv", elapsed_min = 11.7),
    list("job_failed", ticket = "job_2", step = "me_gebv", reason = "boom"),
    list("job_cancelled", ticket = "job_3", step = "me_cv"),
    list("level_change", from = "L1", to = "L2"),
    list("note", message = "hello")
  )
  for (cs in cases) {
    log <- makeRunLog()
    do.call(rl_append, c(list(log), cs))
    line <- rl_describe(rl_entries(log)[[1]])
    expect_true(is.character(line) && nzchar(line), info = cs[[1]])
  }
  log <- makeRunLog()
  rl_append(log, "declined", proposal_id = "P2", step = "me_cv", reason = "not now")
  expect_match(rl_describe(rl_entries(log)[[1]]), "declined P2 \\(me_cv\\): not now")
  log <- makeRunLog()
  rl_append(log, "step_start", step = "me_cv", source = "agent", params = list(k = 5))
  expect_match(rl_describe(rl_entries(log)[[1]]), "^\\[agent\\] started me_cv: k=5")
})

test_that("rl_format_params collapses and truncates", {
  skip_unless_log()
  expect_equal(rl_format_params(list()), "")
  expect_equal(rl_format_params(list(k = 5, CVMet = "CV2")), "k=5, CVMet=CV2")
  expect_equal(rl_format_params(list(traits = c("a", "b"))), "traits=a/b")
  long <- rl_format_params(setNames(as.list(1:80), paste0("p", 1:80)), max_chars = 40)
  expect_lte(nchar(long), 40)
})

test_that("rl_as_df has one row per entry with the expected columns", {
  skip_unless_log()
  log <- makeRunLog()
  expect_equal(nrow(rl_as_df(log)), 0)
  rl_append(log, "note", message = "x")
  rl_append(log, "level_change", from = "L1", to = "L2")
  df <- rl_as_df(log)
  expect_equal(nrow(df), 2)
  expect_named(df, c("seq", "time", "kind", "what"))
  expect_equal(df$kind, c("note", "level_change"))
})

test_that("markdown export writes a table with one row per entry", {
  skip_unless_log()
  log <- makeRunLog()
  rl_append(log, "approved", proposal_id = "P1", step = "me_cv", message = "a | b")
  rl_append(log, "job_done", ticket = "job_1", step = "me_cv", elapsed_min = 2)
  path <- tempfile(fileext = ".md")
  rl_export(log, path, output_dir = "C:/out", autonomy_level = "L2")
  txt <- readLines(path)
  expect_match(txt[1], "^# GS4PB Run Log")
  expect_true(any(grepl("Autonomy level at export:\\*\\* L2", txt)))
  rows <- grep("^\\| [0-9]+ \\|", txt)
  expect_length(rows, 2)
  # a pipe inside a cell must be escaped or it breaks the table
  expect_true(any(grepl("a \\\\| b", txt)))
})

test_that("context lines are the last n entries, oldest first", {
  skip_unless_log()
  log <- makeRunLog()
  for (i in 1:10) rl_append(log, "note", message = paste0("m", i))
  cl <- rl_context_lines(log, 3)
  expect_length(cl, 3)
  expect_match(cl[1], "m8$"); expect_match(cl[3], "m10$")
  expect_length(rl_context_lines(makeRunLog()), 0)
})
