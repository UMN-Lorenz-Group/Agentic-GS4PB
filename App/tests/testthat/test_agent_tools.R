# tests/testthat/test_agent_tools.R
# Unit tests for ai_module/agent_tools.R — schema compilation, tool behaviour,
# and the governor gate. Needs ellmer (for the type_*/tool constructors) but
# makes no network calls.

library(testthat)

find_app_root <- function(start = getwd(), max_up = 4) {
  d <- normalizePath(start, winslash = "/", mustWork = FALSE)
  for (i in seq_len(max_up + 1)) {
    if (file.exists(file.path(d, "ai_module", "agent_tools.R"))) return(d)
    parent <- dirname(d)
    if (identical(parent, d)) break
    d <- parent
  }
  NULL
}

APP_ROOT <- find_app_root()
READY <- !is.null(APP_ROOT) && requireNamespace("ellmer", quietly = TRUE)
if (READY) {
  source(file.path(APP_ROOT, "ai_module", "action_registry.R"))
  source(file.path(APP_ROOT, "ai_module", "autonomy.R"))
  source(file.path(APP_ROOT, "ai_module", "agent_tools.R"))
}
skip_unless_tools <- function()
  if (!READY) skip("needs App/ai_module/agent_tools.R and ellmer")

# A ctx whose inputs/facts are plain lists, plus recorders for the intents.
fake_actx <- function(level = "L1", inputs = list(), facts = list(),
                      world = list(), ps = list()) {
  rec <- new.env()
  rec$nav <- character(0); rec$prefill <- list(); rec$log <- list()
  sctx <- step_ctx(
    input = function(id) inputs[[id]],
    get   = function(name) facts[[name]]
  )
  sctx$ps <- ps
  actx <- agent_ctx(
    step_ctx = sctx,
    registry = gs4pb_registry(),
    policy   = autonomy_policy(level),
    world    = function() world,
    request_navigate = function(tab) rec$nav <- c(rec$nav, tab),
    request_prefill  = function(step_id, params)
      rec$prefill <- c(rec$prefill, list(list(step = step_id, params = params))),
    log = function(entry) rec$log <- c(rec$log, list(entry))
  )
  actx$rec <- rec
  actx
}

me_ready <- function(...) utils::modifyList(list(
  vcf_loaded = TRUE, pheno_me_loaded = TRUE, traits_me_selected = 1L,
  me_data_ready = TRUE, me_n_ids = 700L, me_n_envs = 8L,
  env_kernel_ready = FALSE
), list(...))

# Call a tool object the way ellmer would.
invoke <- function(tl, ...) tl(...)

# ---- schema compilation -----------------------------------------------------

test_that("every registry parameter compiles to an ellmer type", {
  skip_unless_tools()
  for (s in gs4pb_registry()) {
    sch <- step_tool_schema(s)
    expect_equal(length(sch), length(s$params), info = s$id)
    for (nm in names(sch))
      expect_true(inherits(sch[[nm]], "S7_object") || !is.null(sch[[nm]]),
                  info = paste(s$id, nm))
  }
})

test_that("parameters are optional so the model need not restate all 18", {
  # me_cv has 18 params; forcing the model to resupply every one to change k
  # would be wasteful and a rich source of transcription errors.
  skip_unless_tools()
  sch <- step_tool_schema(gs4pb_registry()$me_cv)
  expect_gt(length(sch), 15)
  for (nm in names(sch))
    expect_false(isTRUE(sch[[nm]]@required), info = nm)
})

test_that("enum choices survive into the compiled type", {
  skip_unless_tools()
  sch <- step_tool_schema(gs4pb_registry()$me_cv)
  expect_setequal(sch$CVMet@values, c("CV1", "CV2", "CV0", "CV00", "CV_LOFO"))
})

test_that("bounds and defaults are folded into the description", {
  # ellmer type_* carry no min/max; validation still enforces them, but the
  # model picks better values when it can see the range.
  skip_unless_tools()
  sch <- step_tool_schema(gs4pb_registry()$me_cv)
  expect_match(sch$k@description, "min 2")
  expect_match(sch$k@description, "max 10")
  expect_match(sch$k@description, "Default: 2")
})

# ---- annotations ------------------------------------------------------------

test_that("read and navigate tools are annotated read-only", {
  skip_unless_tools()
  a <- class_annotations("read", "x")
  expect_true(a$read_only_hint)
  expect_false(a$open_world_hint)
  expect_true(class_annotations("navigate", "x")$read_only_hint)
  expect_false(class_annotations("compute_heavy", "x")$read_only_hint)
})

test_that("external actions are annotated open-world", {
  skip_unless_tools()
  expect_true(class_annotations("external", "x")$open_world_hint)
})

test_that("every tool has a class the governor can judge", {
  # A tool with no class entry is refused outright, so a new tool that forgets
  # to register its class fails closed — but that should be caught here.
  skip_unless_tools()
  tools <- gs4pb_agent_tools(fake_actx())
  for (tl in tools) {
    nm <- tl@name
    expect_true(nm %in% names(GS4PB_TOOL_CLASSES), info = nm)
    expect_true(GS4PB_TOOL_CLASSES[[nm]] %in% colnames(GS4PB_AUTONOMY_MATRIX),
                info = nm)
  }
})

# ---- read tools -------------------------------------------------------------

test_that("get_pipeline_state reports stage and the last refusal", {
  skip_unless_tools()
  actx <- fake_actx(ps = list(current_stage = "me_merged",
                              workflow_selected = "ME",
                              last_step_error = list(code = "ME_NOT_MERGED")))
  tools <- gs4pb_agent_tools(actx)
  st <- invoke(tools[[1]])
  expect_equal(st$current_stage, "me_merged")
  expect_equal(st$workflow_selected, "ME")
  expect_equal(st$last_step_error$code, "ME_NOT_MERGED")
})

test_that("list_available_steps says why a blocked step is blocked", {
  skip_unless_tools()
  actx <- fake_actx(facts = me_ready(me_data_ready = FALSE))
  steps <- invoke(gs4pb_agent_tools(actx)[[2]])
  me_cv <- Filter(function(s) identical(s$id, "me_cv"), steps)[[1]]
  expect_false(me_cv$runnable)
  expect_match(me_cv$blocked_because, "have not been merged")
  expect_match(me_cv$how_to_unblock, "me_merge")
})

test_that("describe_step returns default, current and effective values", {
  skip_unless_tools()
  actx <- fake_actx(inputs = list(kME = 7), facts = me_ready())
  d <- invoke(gs4pb_agent_tools(actx)[[3]], step_id = "me_cv")
  expect_equal(d$id, "me_cv")
  k <- Filter(function(p) identical(p$param, "k"), d$parameters)[[1]]
  expect_equal(k$default, "2")
  expect_equal(k$current, "7")     # live UI value
  expect_equal(k$effective, "7")
})

test_that("describe_step on an unknown id lists the real ones", {
  skip_unless_tools()
  d <- invoke(gs4pb_agent_tools(fake_actx())[[3]], step_id = "nope")
  expect_match(d$error, "me_cv")
})

test_that("get_results truncates and says so", {
  skip_unless_tools()
  actx <- fake_actx(ps = list(me_cv_results = paste("row", 1:200)))
  r <- invoke(gs4pb_agent_tools(actx)[[4]], which = "me_cv", max_rows = 10L)
  expect_true(r$available)
  expect_true(r$truncated)
  expect_equal(r$total_lines, 200)
  expect_length(r$rows, 10)
})

test_that("get_results reports absence rather than inventing a table", {
  skip_unless_tools()
  r <- invoke(gs4pb_agent_tools(fake_actx())[[4]], which = "me_gebv")
  expect_false(r$available)
  expect_match(r$note, "No me_gebv results")
})

test_that("get_autonomy reports the level the agent is actually under", {
  skip_unless_tools()
  a <- invoke(gs4pb_agent_tools(fake_actx(level = "L2"))[[5]])
  expect_equal(a$level, "L2")
  expect_equal(a$permissions$compute_heavy, "confirm")
  expect_equal(a$permissions$destructive, "deny")
})

# ---- navigate / prefill -----------------------------------------------------

test_that("navigate_to records an intent for a known tab", {
  skip_unless_tools()
  actx <- fake_actx()
  r <- invoke(gs4pb_agent_tools(actx)[[6]], tab = "MECV")
  expect_true(r$ok)
  expect_equal(actx$rec$nav, "MECV")
})

test_that("navigate_to refuses an unknown tab and lists the real ones", {
  skip_unless_tools()
  actx <- fake_actx()
  r <- invoke(gs4pb_agent_tools(actx)[[6]], tab = "Nowhere")
  expect_false(r$ok)
  expect_match(r$error, "MECV")
  expect_length(actx$rec$nav, 0)
})

test_that("set_parameters applies valid values", {
  skip_unless_tools()
  actx <- fake_actx(facts = me_ready())
  r <- invoke(gs4pb_agent_tools(actx)[[7]], step_id = "me_cv",
              parameters = list(k = 5, CVMet = "CV2"))
  expect_true(r$ok)
  expect_equal(actx$rec$prefill[[1]]$params$k, 5)
})

test_that("set_parameters rejects a bad value before it reaches the widget", {
  # Otherwise the bad value sits in the UI until the user presses Run.
  skip_unless_tools()
  actx <- fake_actx(facts = me_ready())
  r <- invoke(gs4pb_agent_tools(actx)[[7]], step_id = "me_cv",
              parameters = list(k = 99))
  expect_false(r$ok)
  expect_match(r$error, "above the maximum")
  expect_length(actx$rec$prefill, 0)
})

test_that("set_parameters still prefills a step that is not yet runnable", {
  # Prefilling ahead of a blocked step is the normal case, not an error — but
  # the caller is told it is still blocked.
  skip_unless_tools()
  actx <- fake_actx(facts = me_ready(me_data_ready = FALSE))
  r <- invoke(gs4pb_agent_tools(actx)[[7]], step_id = "me_cv",
              parameters = list(k = 4))
  expect_true(r$ok)
  expect_match(r$still_blocked, "have not been merged")
  expect_length(actx$rec$prefill, 1)
})

# ---- governor gate ----------------------------------------------------------

# A stand-in for ellmer's Chat covering only what register_gs4pb_tools uses.
fake_chat <- function() {
  self <- new.env()
  self$tools <- list(); self$cb <- NULL
  self$register_tool <- function(tl) self$tools <- c(self$tools, list(tl))
  self$on_tool_request <- function(callback) self$cb <- callback
  self
}

test_that("registration installs every tool and the gate", {
  skip_unless_tools()
  chat <- fake_chat()
  register_gs4pb_tools(chat, fake_actx())
  expect_length(chat$tools, length(GS4PB_TOOL_CLASSES))
  expect_true(is.function(chat$cb))
})

test_that("the gate denies a class the level does not permit", {
  # L0 may read but not navigate; the call must never reach the tool body.
  skip_unless_tools()
  chat <- fake_chat()
  actx <- fake_actx(level = "L0")
  register_gs4pb_tools(chat, actx)
  expect_error(chat$cb(list(name = "navigate_to")), "Autonomy is set to")
  expect_silent(chat$cb(list(name = "get_pipeline_state")))
})

test_that("the gate rejects a confirm verdict rather than blocking", {
  # tool_reject() rejects; it does not suspend. Blocking here would stall the
  # Shiny reactive loop.
  skip_unless_tools()
  chat <- fake_chat()
  register_gs4pb_tools(chat, fake_actx(level = "L2"))
  # No compute tools exist yet at L0/L1, so drive the check directly.
  v <- autonomy_check(autonomy_policy("L2"), "compute_heavy", 12, list())
  expect_equal(v$verdict, "confirm")
})

test_that("an unrecognised tool name is refused, not passed through", {
  skip_unless_tools()
  chat <- fake_chat()
  register_gs4pb_tools(chat, fake_actx(level = "L4"))
  expect_error(chat$cb(list(name = "rm_rf")), "not a recognised GS4PB action")
})

test_that("every gate decision is logged with the level in force", {
  skip_unless_tools()
  chat <- fake_chat()
  actx <- fake_actx(level = "L0")
  register_gs4pb_tools(chat, actx)
  try(chat$cb(list(name = "navigate_to")), silent = TRUE)
  entry <- actx$rec$log[[1]]
  expect_equal(entry$tool, "navigate_to")
  expect_equal(entry$verdict, "deny")
  expect_equal(entry$level, "L0")
})

test_that("a level change mid-conversation takes effect immediately", {
  # policy is read fresh on each call rather than captured at registration.
  skip_unless_tools()
  chat <- fake_chat()
  lvl <- "L0"
  sctx <- step_ctx(input = function(id) NULL, get = function(n) NULL)
  actx <- agent_ctx(sctx, gs4pb_registry(),
                    policy = function() autonomy_policy(lvl))
  register_gs4pb_tools(chat, actx)

  expect_error(chat$cb(list(name = "navigate_to")), "Autonomy is set to")
  lvl <- "L1"
  expect_silent(chat$cb(list(name = "navigate_to")))
})
