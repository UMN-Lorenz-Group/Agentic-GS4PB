# tests/testthat/test_tool_guard.R
# Unit tests for the provider-neutral guardrails in ai_module/agent_tools.R:
# the refusal grammar, the per-request tool-call budget, and the repeat-refusal
# cap.
#
# Why these exist: the design assumes the model stops when it is told to. That
# assumption held because it was only ever tested against Claude. These tests
# cover what happens when it does not hold — the behaviour has to be enforced
# in R, not requested in prose. No network and no key.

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
  source(file.path(APP_ROOT, "ai_module", "run_log.R"))
  source(file.path(APP_ROOT, "ai_module", "autonomy.R"))
  source(file.path(APP_ROOT, "ai_module", "approvals.R"))
  source(file.path(APP_ROOT, "ai_module", "profiler.R"))
  source(file.path(APP_ROOT, "ai_module", "job_manager.R"))
  source(file.path(APP_ROOT, "ai_module", "plans.R"))
  source(file.path(APP_ROOT, "ai_module", "plan_runner.R"))
  source(file.path(APP_ROOT, "ai_module", "agent_tools.R"))
}
skip_unless_tools <- function()
  if (!READY) skip("needs App/ai_module/agent_tools.R and ellmer")

guard_actx <- function(level = "L1", facts = list(), world = list(),
                       wire = FALSE) {
  rec  <- new.env()
  rec$log <- list(); rec$proposals <- list(); rec$runs <- list()
  sctx <- step_ctx(input = function(id) NULL,
                   get   = function(name) facts[[name]],
                   log   = function(e) invisible(NULL))
  sctx$ps <- list()
  # Executors are attached in app.R, not in the registry, so a bare registry
  # refuses me_cv as NOT_WIRED before the governor is ever consulted.
  reg <- gs4pb_registry()
  if (wire) reg$me_cv$run <- function(params, ctx)
    step_ok("me_cv", params, kind = "job", ticket = "job_1", message = "started")
  actx <- agent_ctx(
    step_ctx = sctx,
    registry = reg,
    policy   = autonomy_policy(level),
    world    = function() world,
    propose  = function(p) { p$id <- paste0("P", length(rec$proposals) + 1L)
                             rec$proposals <- c(rec$proposals, list(p)); p },
    log      = function(entry) rec$log <- c(rec$log, list(entry)),
    run_log  = makeRunLog()
  )
  actx$rec <- rec
  actx
}

guard_chat <- function() {
  self <- new.env()
  self$tools <- list(); self$cb <- NULL
  self$prompt <- "BASE PROMPT"
  self$register_tool   <- function(tl) self$tools <- c(self$tools, list(tl))
  self$on_tool_request <- function(callback) self$cb <- callback
  self$get_system_prompt <- function() self$prompt
  self$set_system_prompt <- function(p) self$prompt <- p
  self
}

read_req <- function() list(name = "get_pipeline_state", arguments = list())
nav_req  <- function() list(name = "navigate_to", arguments = list(tab = "loadGeno"))

# The tag every refusal must carry, as a model would parse it. Not anchored at
# the start: ellmer prefixes "Tool call rejected. " to whatever tool_reject()
# is given, so the tag is the second thing the model reads, not the first.
TAG_RE <- "\\[GS4PB (refused|pending|invalid) code=[A-Z_]+( id=[^ ]+)? retry=(never|after_approval|fix_and_retry)\\]"

# ── The refusal grammar ─────────────────────────────────────────────────────

test_that("the refusal tag is well formed for each disposition", {
  skip_unless_tools()
  expect_match(gate_refusal_text("LEVEL_TOO_LOW", "because"), TAG_RE)
  expect_match(gate_refusal_text("PROPOSED", "x", retry = "after_approval",
                                 id = "P3"), TAG_RE)
  expect_match(gate_refusal_text("TOO_MANY_STEPS", "x",
                                 retry = "fix_and_retry"), TAG_RE)

  # The id must be machine-readable: the old design made the model parse "PL1"
  # out of an English sentence.
  tag <- gate_refusal_text("PLAN_PROPOSED", "x", retry = "after_approval",
                           id = "PL1")
  expect_match(tag, "id=PL1", fixed = TRUE)
  expect_match(tag, "retry=after_approval", fixed = TRUE)

  # The original prose survives verbatim after the tag.
  expect_match(gate_refusal_text("C", "the original words"),
               "the original words", fixed = TRUE)
})

test_that("a governor refusal reaching the model carries a tag and the prose", {
  skip_unless_tools()
  chat <- guard_chat()
  register_gs4pb_tools(chat, guard_actx("L0"))
  err <- tryCatch(chat$cb(nav_req()), error = conditionMessage)
  expect_match(err, TAG_RE)
  expect_match(err, "retry=never", fixed = TRUE)
  expect_match(err, "Autonomy is set to")         # unchanged prose
})

test_that("a proposal is tagged as a success awaiting approval, with its id", {
  skip_unless_tools()
  chat <- guard_chat()
  actx <- guard_actx("L2", wire = TRUE, facts = list(
    vcf_loaded = TRUE, pheno_me_loaded = TRUE, traits_me_selected = 1L,
    me_data_ready = TRUE, me_n_ids = 700L, me_n_envs = 8L))
  register_gs4pb_tools(chat, actx)
  err <- tryCatch(chat$cb(list(name = "run_step",
                               arguments = list(step_id = "me_cv"))),
                  error = conditionMessage)
  expect_match(err, "\\[GS4PB pending code=PROPOSED id=P1 retry=after_approval\\]")
  expect_length(actx$rec$proposals, 1)
})

test_that("an unrecognised tool is tagged too", {
  skip_unless_tools()
  chat <- guard_chat()
  register_gs4pb_tools(chat, guard_actx("L4"))
  err <- tryCatch(chat$cb(list(name = "rm_rf", arguments = list())),
                  error = conditionMessage)
  expect_match(err, "code=UNREGISTERED_ACTION", fixed = TRUE)
  expect_match(err, "not a recognised GS4PB action")
})

# ── The per-request tool-call budget ────────────────────────────────────────

test_that("limits come from the environment and refuse nonsense values", {
  skip_unless_tools()
  withr::with_envvar(c(GS4PB_CHAT_MAX_TOOL_CALLS = "5",
                       GS4PB_CHAT_MAX_REPEAT_REFUSALS = "2"), {
    expect_identical(gs4pb_turn_limits()$max_calls, 5L)
    expect_identical(gs4pb_turn_limits()$max_repeats, 2L)
  })
  withr::with_envvar(c(GS4PB_CHAT_MAX_TOOL_CALLS = "0",
                       GS4PB_CHAT_MAX_REPEAT_REFUSALS = "banana"), {
    expect_identical(gs4pb_turn_limits()$max_calls, 24L)
    expect_identical(gs4pb_turn_limits()$max_repeats, 3L)
  })
})

test_that("a request runs out of tool calls and is told to stop", {
  skip_unless_tools()
  withr::with_envvar(c(GS4PB_CHAT_MAX_TOOL_CALLS = "3"), {
    chat <- guard_chat()
    actx <- guard_actx("L4")
    register_gs4pb_tools(chat, actx)
    gate_turn_reset(actx)

    # Reads are allowed at every level, so these pass the governor and only the
    # budget can stop them.
    for (i in 1:3) expect_silent(chat$cb(read_req()))

    err <- tryCatch(chat$cb(read_req()), error = conditionMessage)
    expect_match(err, "code=TOOL_BUDGET_EXCEEDED", fixed = TRUE)
    expect_match(err, "retry=never", fixed = TRUE)
    expect_match(err, "Summarise what you established")

    # It stays tripped for the rest of the request …
    expect_error(chat$cb(read_req()), "TOOL_BUDGET_EXCEEDED")
    # … and the audit trail records that a cap fired.
    codes <- vapply(actx$rec$log, function(e) e$code %||% "", character(1))
    expect_true("TOOL_BUDGET_EXCEEDED" %in% codes)

    # A new request clears it. This is what run_request() does per turn.
    gate_turn_reset(actx)
    expect_silent(chat$cb(read_req()))
  })
})

test_that("the budget counts tool names that are not registered actions", {
  skip_unless_tools()
  # Otherwise a model inventing names spins for free: the class lookup fails
  # before the counter would ever have run.
  withr::with_envvar(c(GS4PB_CHAT_MAX_TOOL_CALLS = "2"), {
    chat <- guard_chat()
    actx <- guard_actx("L4")
    register_gs4pb_tools(chat, actx)
    gate_turn_reset(actx)
    expect_error(chat$cb(list(name = "bogus_one", arguments = list())),
                 "UNREGISTERED_ACTION")
    expect_error(chat$cb(list(name = "bogus_two", arguments = list())),
                 "UNREGISTERED_ACTION")
    expect_error(chat$cb(list(name = "bogus_three", arguments = list())),
                 "TOOL_BUDGET_EXCEEDED")
  })
})

test_that("each request has its own budget and they do not share state", {
  skip_unless_tools()
  withr::with_envvar(c(GS4PB_CHAT_MAX_TOOL_CALLS = "2"), {
    a <- guard_actx("L4"); b <- guard_actx("L4")
    ca <- guard_chat();    cb_ <- guard_chat()
    register_gs4pb_tools(ca, a); register_gs4pb_tools(cb_, b)
    gate_turn_reset(a);          gate_turn_reset(b)

    expect_silent(ca$cb(read_req())); expect_silent(ca$cb(read_req()))
    expect_error(ca$cb(read_req()), "TOOL_BUDGET_EXCEEDED")
    # b is untouched by a's exhaustion.
    expect_silent(cb_$cb(read_req()))
  })
})

# ── The repeat-refusal cap ─────────────────────────────────────────────────

test_that("the same refusal repeated becomes terminal", {
  skip_unless_tools()
  withr::with_envvar(c(GS4PB_CHAT_MAX_TOOL_CALLS = "50",
                       GS4PB_CHAT_MAX_REPEAT_REFUSALS = "2"), {
    chat <- guard_chat()
    actx <- guard_actx("L0")
    register_gs4pb_tools(chat, actx)
    gate_turn_reset(actx)

    expect_error(chat$cb(nav_req()), "code=LEVEL_TOO_LOW")
    expect_error(chat$cb(nav_req()), "code=LEVEL_TOO_LOW")
    err <- tryCatch(chat$cb(nav_req()), error = conditionMessage)
    expect_match(err, "code=REFUSAL_LOOP", fixed = TRUE)
    expect_match(err, "Explain the refusal to the user")
    expect_match(err, "LEVEL_TOO_LOW")        # names the underlying reason

    codes <- vapply(actx$rec$log, function(e) e$code %||% "", character(1))
    expect_true("REFUSAL_LOOP" %in% codes)
  })
})

test_that("a different refusal does not inherit another code's count", {
  skip_unless_tools()
  withr::with_envvar(c(GS4PB_CHAT_MAX_TOOL_CALLS = "50",
                       GS4PB_CHAT_MAX_REPEAT_REFUSALS = "2"), {
    chat <- guard_chat()
    actx <- guard_actx("L0")
    register_gs4pb_tools(chat, actx)
    gate_turn_reset(actx)

    expect_error(chat$cb(nav_req()), "code=LEVEL_TOO_LOW")
    expect_error(chat$cb(nav_req()), "code=LEVEL_TOO_LOW")
    # A different tool/code pair starts its own count …
    expect_error(chat$cb(list(name = "nope", arguments = list())),
                 "code=UNREGISTERED_ACTION")
    expect_error(chat$cb(list(name = "nope", arguments = list())),
                 "code=UNREGISTERED_ACTION")
    # … and the first pair is still only one call from terminal.
    expect_error(chat$cb(nav_req()), "code=REFUSAL_LOOP")
  })
})

test_that("resetting the request clears the repeat counts", {
  skip_unless_tools()
  withr::with_envvar(c(GS4PB_CHAT_MAX_REPEAT_REFUSALS = "1"), {
    chat <- guard_chat()
    actx <- guard_actx("L0")
    register_gs4pb_tools(chat, actx)
    gate_turn_reset(actx)
    expect_error(chat$cb(nav_req()), "code=LEVEL_TOO_LOW")
    expect_error(chat$cb(nav_req()), "code=REFUSAL_LOOP")
    gate_turn_reset(actx)
    expect_error(chat$cb(nav_req()), "code=LEVEL_TOO_LOW")
  })
})

test_that("a context with no turn store still works", {
  skip_unless_tools()
  # agent_ctx() defaults the store, but a caller constructing the list by hand
  # must degrade to "no caps" rather than erroring inside the gate.
  actx <- guard_actx("L4")
  actx$turn <- NULL
  chat <- guard_chat()
  register_gs4pb_tools(chat, actx)
  expect_silent(gate_turn_reset(actx))
  for (i in 1:30) expect_silent(chat$cb(read_req()))
})

# ── The agent rules must not vanish silently ───────────────────────────────

test_that("the agent rules are installed and reported", {
  skip_unless_tools()
  chat <- guard_chat()
  seen <- NULL
  actx <- guard_actx()
  actx$set_prompt_status <- function(s) seen <<- s
  register_gs4pb_tools(chat, actx)

  expect_match(chat$prompt, "=== AGENT ACTIONS ===", fixed = TRUE)
  expect_match(chat$prompt, "BASE PROMPT", fixed = TRUE)   # appended, not replaced
  expect_true(isTRUE(seen$ok))
})

test_that("the rules are not appended twice", {
  skip_unless_tools()
  chat <- guard_chat()
  register_gs4pb_tools(chat, guard_actx())
  once <- chat$prompt
  register_gs4pb_tools(chat, guard_actx())
  expect_identical(chat$prompt, once)
})

test_that("a client with no prompt accessors is reported, not ignored", {
  skip_unless_tools()
  # This was silent: the tools registered and every "do not retry" rule was
  # dropped. The tool set stays armed, so the failure has to be visible.
  chat <- guard_chat()
  chat$get_system_prompt <- NULL
  chat$set_system_prompt <- NULL
  seen <- NULL
  actx <- guard_actx()
  actx$set_prompt_status <- function(s) seen <<- s

  expect_message(register_gs4pb_tools(chat, actx), "agent rules")
  expect_false(isTRUE(seen$ok))
  expect_match(seen$reason, "accessors")
  expect_length(chat$tools, length(GS4PB_TOOL_CLASSES))   # still armed
})

test_that("a throwing setter is reported", {
  skip_unless_tools()
  chat <- guard_chat()
  chat$set_system_prompt <- function(p) stop("read-only prompt")
  seen <- NULL
  actx <- guard_actx()
  actx$set_prompt_status <- function(s) seen <<- s

  expect_message(register_gs4pb_tools(chat, actx), "agent rules")
  expect_false(isTRUE(seen$ok))
  expect_match(seen$reason, "read-only prompt")
})

test_that("a setter that silently does nothing is caught", {
  skip_unless_tools()
  # Verify after writing: a wrapper can accept the call and ignore it, which
  # no amount of error handling would have detected.
  chat <- guard_chat()
  chat$set_system_prompt <- function(p) invisible(NULL)
  seen <- NULL
  actx <- guard_actx()
  actx$set_prompt_status <- function(s) seen <<- s

  expect_message(register_gs4pb_tools(chat, actx), "agent rules")
  expect_false(isTRUE(seen$ok))
  expect_match(seen$reason, "did not take effect")
})

test_that("the prompt documents the refusal grammar it relies on", {
  skip_unless_tools()
  sec <- gs4pb_agent_prompt_section()
  expect_match(sec, "retry=never", fixed = TRUE)
  expect_match(sec, "retry=after_approval", fixed = TRUE)
  expect_match(sec, "retry=fix_and_retry", fixed = TRUE)
  expect_match(sec, "TOOL_BUDGET_EXCEEDED", fixed = TRUE)
  expect_match(sec, "REFUSAL_LOOP", fixed = TRUE)
})

# ── Parameter bags: two wire forms, one meaning ────────────────────────────

test_that("the open-object bag is rejected by the OpenAI schema and the JSON one is not", {
  skip_unless_tools()
  # This is the regression test for the bug that made every tool call fail
  # against the UMN gateway. If a future change puts .additional_properties
  # back into the schema unconditionally, this goes red.
  oai <- ellmer::chat_openai_compatible(base_url = "https://x.test", model = "m",
                                        credentials = function() "k", echo = "none")
  prov <- oai$get_provider()
  as_json <- get("as_json", envir = asNamespace("ellmer"))

  expect_error(as_json(prov, gs4pb_param_arg("object", "p")),
               "additional_properties")
  expect_silent(as_json(prov, gs4pb_param_arg("json", "p")))
})

test_that("every tool schema serialises for an OpenAI-shaped provider in json style", {
  skip_unless_tools()
  oai <- ellmer::chat_openai_compatible(base_url = "https://x.test", model = "m",
                                        credentials = function() "k", echo = "none")
  prov <- oai$get_provider()
  as_json <- get("as_json", envir = asNamespace("ellmer"))

  tools <- gs4pb_agent_tools(guard_actx(), param_style = "json")
  expect_length(tools, length(GS4PB_TOOL_CLASSES))
  for (tl in tools)
    for (nm in names(tl@arguments@properties))
      expect_silent(as_json(prov, tl@arguments@properties[[nm]]))
})

test_that("a JSON bag parses to real types, not strings", {
  skip_unless_tools()
  # validate_step_params() checks is.numeric() and is.logical() and does not
  # coerce, so a wire format delivering everything as a string would refuse
  # every numeric parameter as BAD_PARAM.
  r <- gs4pb_params_from_arg('{"k": 5, "nIter": 2, "CVMet": "CV2", "flag": true}')
  expect_true(r$ok)
  expect_true(is.numeric(r$params$k))
  expect_equal(r$params$k, 5)
  expect_true(is.character(r$params$CVMet))
  expect_true(is.logical(r$params$flag))
})

test_that("both wire forms give the same named list", {
  skip_unless_tools()
  a <- gs4pb_params_from_arg(list(k = 5, CVMet = "CV2"))
  b <- gs4pb_params_from_arg('{"k": 5, "CVMet": "CV2"}')
  expect_true(a$ok); expect_true(b$ok)
  expect_identical(names(a$params), names(b$params))
  expect_equal(a$params$k, b$params$k)
})

test_that("an empty or absent bag is empty, not an error", {
  skip_unless_tools()
  for (x in list(NULL, "", "{}", list()))
    expect_identical(gs4pb_params_from_arg(x)$params, list())
})

test_that("a malformed bag is a refusal that says how to fix it", {
  skip_unless_tools()
  bad <- gs4pb_params_from_arg('{"k": 5')
  expect_false(bad$ok)
  expect_identical(bad$code, "BAD_PARAMS_JSON")
  expect_match(bad$reason, "JSON object like")

  arr <- gs4pb_params_from_arg('[1, 2, 3]')
  expect_false(arr$ok)
  expect_identical(arr$code, "BAD_PARAMS_JSON")
})

test_that("a malformed bag reaches the model as fix_and_retry, not a crash", {
  skip_unless_tools()
  chat <- guard_chat()
  actx <- guard_actx("L2", wire = TRUE, facts = list(
    vcf_loaded = TRUE, pheno_me_loaded = TRUE, traits_me_selected = 1L,
    me_data_ready = TRUE, me_n_ids = 700L, me_n_envs = 8L))
  register_gs4pb_tools(chat, actx)
  err <- tryCatch(chat$cb(list(name = "run_step",
                               arguments = list(step_id = "me_cv",
                                                parameters = '{"k": '))),
                  error = conditionMessage)
  expect_match(err, "code=BAD_PARAMS_JSON", fixed = TRUE)
  expect_match(err, "retry=fix_and_retry", fixed = TRUE)
  expect_length(actx$rec$proposals, 0)
})

# ── The trampoline cap lives in chat_module.R ──────────────────────────────

test_that("the automatic follow-up cap reads its limit sanely", {
  skip_if(is.null(APP_ROOT))
  # Sourced on its own: chat_module.R needs shiny, so only pull in the helper
  # when it is available.
  skip_if_not_installed("shiny")
  # chat_module.R sources its siblings by relative path, so it has to be read
  # from the app root.
  withr::with_dir(APP_ROOT,
    source(file.path(APP_ROOT, "ai_module", "chat_module.R"), local = TRUE))
  withr::with_envvar(c(GS4PB_CHAT_MAX_AUTO_TURNS = "4"),
                     expect_identical(gs4pb_max_auto_turns(), 4L))
  withr::with_envvar(c(GS4PB_CHAT_MAX_AUTO_TURNS = ""),
                     expect_identical(gs4pb_max_auto_turns(), 12L))
  withr::with_envvar(c(GS4PB_CHAT_MAX_AUTO_TURNS = "-3"),
                     expect_identical(gs4pb_max_auto_turns(), 12L))
})
