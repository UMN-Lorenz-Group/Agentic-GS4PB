# tests/testthat/test_mcp_state.R
# The state JSON the app writes and the read-only MCP server that serves it,
# including the agentic layer (plan, proposals, run log, step readiness).
# Pure R: a plain-list ps stands in for reactiveValues; reactiveVals are
# functions returning their value.

library(testthat)

find_app_root <- function(start = getwd(), max_up = 4) {
  d <- normalizePath(start, winslash = "/", mustWork = FALSE)
  for (i in seq_len(max_up + 1)) {
    if (file.exists(file.path(d, "mcp_server", "mcp_server.R"))) return(d)
    parent <- dirname(d)
    if (identical(parent, d)) break
    d <- parent
  }
  NULL
}
APP_ROOT <- find_app_root()
READY <- !is.null(APP_ROOT) && requireNamespace("jsonlite", quietly = TRUE)
if (READY) {
  source(file.path(APP_ROOT, "ai_module", "action_registry.R"))
  source(file.path(APP_ROOT, "ai_module", "run_log.R"))
  source(file.path(APP_ROOT, "ai_module", "approvals.R"))
  source(file.path(APP_ROOT, "ai_module", "plans.R"))
  source(file.path(APP_ROOT, "ai_module", "pipeline_state.R"))
}
skip_unless_mcp <- function() if (!READY) skip("needs App/mcp_server and jsonlite")

# A ps with results, a live plan, a pending proposal and a run log.
fake_ps <- function() {
  log <- makeRunLog()
  rl_append(log, "tool_call", tool = "run_step", verdict = "confirm", code = "PROPOSED", level = "L2")
  rl_append(log, "plan_step", plan_id = "PL1", step_index = 1L, step = "me_cv", ticket = "job_1")
  reg <- gs4pb_registry()
  plan <- plan_approve(new_plan("PL1", "cv then gp", list("me_cv", "me_gebv")))
  plan$steps[[1]]$status <- "running"; plan$steps[[1]]$ticket <- "job_1"
  prop <- new_proposal("P1", reg$me_cv, params = list(k = 5L), overrides = list(k = 5L))
  list(
    current_stage = "me_merged", workflow_selected = "ME", output_dir = "C:/out",
    last_updated = as.POSIXct("2026-09-18 10:00:00", tz = "UTC"),
    me_cv_results = c("model cor", "G+E 0.41"), me_cv_scheme = "CV2",
    se_gebv_results = c("LineID Predicted", paste0("L", 1:30, " 0.", 1:30)),
    autonomy_level = "L3", compute_minutes_used = 12.5,
    plan = function() plan,
    proposals = function() prop_add(list(), prop),
    run_log = log
  )
}

# Source the plumber file's functions in a private env with the state path set.
mcp_env <- function(path) {
  Sys.setenv(GS4PB_STATE_JSON = path)
  e <- new.env()
  sys.source(file.path(APP_ROOT, "mcp_server", "mcp_server.R"), envir = e)
  e
}

test_that("the state JSON carries the agent section", {
  skip_unless_mcp()
  ps <- fake_ps()
  path <- tempfile(fileext = ".json")
  steps <- list(list(id = "me_cv", title = "ME CV", class = "compute_heavy", tab = "MECV",
                     cost_minutes = 12, runnable = TRUE, reason = NULL, fix = NULL))
  writePipelineStateJSON(ps, path, steps = steps)
  s <- jsonlite::read_json(path, simplifyVector = FALSE)
  expect_equal(s$agent$autonomy_level, "L3")
  expect_equal(s$agent$plan$id, "PL1")
  expect_equal(s$agent$plan$status, "running")
  expect_equal(s$agent$plan$steps[[1]]$ticket, "job_1")
  expect_length(s$agent$pending_proposals, 1)
  expect_equal(s$agent$pending_proposals[[1]]$overrides$k, 5)
  expect_length(s$agent$run_log, 2)
  expect_match(s$agent$run_log[[2]]$what, "step 1 started: me_cv job_1")
  expect_equal(s$agent$steps[[1]]$id, "me_cv")
  expect_true(s$agent$steps[[1]]$runnable)
  expect_equal(s$agent$compute_minutes_used, 12.5)
  # the pipeline fields are still there
  expect_equal(s$current_stage, "me_merged")
  expect_match(s$me_cv_results, "G\\+E 0.41")
})

test_that("a ps without the agentic layer still writes (fields NULL / empty)", {
  skip_unless_mcp()
  ps <- list(current_stage = "not_started", last_updated = Sys.time())
  path <- tempfile(fileext = ".json")
  expect_silent(writePipelineStateJSON(ps, path))
  s <- jsonlite::read_json(path, simplifyVector = FALSE)
  expect_null(s$agent$plan)
  expect_length(s$agent$pending_proposals, 0)
  expect_length(s$agent$run_log, 0)
})

test_that("the MCP tools read results by their real field names", {
  skip_unless_mcp()
  path <- tempfile(fileext = ".json")
  writePipelineStateJSON(fake_ps(), path)
  e <- mcp_env(path)
  cv <- e$tool_get_cv_results()
  expect_equal(cv$status, "available")
  expect_equal(cv$available, "me")
  expect_match(cv$me, "G\\+E 0.41")
  expect_equal(cv$schemes$me, "CV2")
  gebv <- e$tool_get_gebv_predictions(5L)
  expect_equal(gebv$available, "se_st")
  expect_length(strsplit(gebv$se_st, "\n")[[1]], 6)          # header + 5 rows
})

test_that("the MCP agent tools and run-log resource work", {
  skip_unless_mcp()
  path <- tempfile(fileext = ".json")
  writePipelineStateJSON(fake_ps(), path,
                         steps = list(list(id = "me_cv", title = "ME CV", class = "compute_heavy",
                                           tab = "MECV", cost_minutes = 12, runnable = FALSE,
                                           reason = "not merged", fix = "merge first")))
  e <- mcp_env(path)
  a <- e$tool_get_agent_status()
  expect_equal(a$autonomy_level, "L3")
  expect_equal(a$plan$goal, "cv then gp")
  expect_length(a$pending_proposals, 1)
  rl <- e$tool_get_run_log(1L)
  expect_equal(rl$count, 1)
  expect_equal(rl$entries[[1]]$kind, "plan_step")
  st <- e$tool_list_pipeline_steps()
  expect_equal(st$status, "available")
  expect_equal(st$steps[[1]]$blocked_because, "not merged")
  expect_match(e$resource_run_log(), "plan_step")
})

test_that("the MCP server stays read-only: no tool starts anything", {
  skip_unless_mcp()
  src <- readLines(file.path(APP_ROOT, "mcp_server", "mcp_server.R"))
  expect_false(any(grepl("run_step\\(|jm_submit\\(|propose_plan\\(|pr_start\\(", src)))
})

test_that("the JSON-RPC handler lists and calls the new tools", {
  skip_unless_mcp()
  path <- tempfile(fileext = ".json")
  writePipelineStateJSON(fake_ps(), path)
  e <- mcp_env(path)
  # the last top-level expression in the plumber file is the /mcp handler
  exprs <- parse(file.path(APP_ROOT, "mcp_server", "mcp_server.R"))
  handler <- eval(exprs[[length(exprs)]], envir = e)
  req <- function(method, params = list())
    list(body = charToRaw(jsonlite::toJSON(list(jsonrpc = "2.0", id = 1, method = method, params = params),
                                           auto_unbox = TRUE)))
  tools <- handler(req("tools/list"))$result$tools
  expect_true(all(c("get_agent_status", "get_run_log", "list_pipeline_steps") %in%
                    vapply(tools, `[[`, "", "name")))
  res <- handler(req("tools/call", list(name = "get_agent_status", arguments = list())))
  txt <- res$result$content[[1]]$text
  expect_match(txt, "\"autonomy_level\": \"L3\"")
  rr <- handler(req("resources/read", list(uri = "gs4pb://agent/run-log")))
  expect_match(rr$result$contents[[1]]$text, "GS4PB run log")
})
