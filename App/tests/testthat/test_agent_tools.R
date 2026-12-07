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

# A ctx whose inputs/facts are plain lists, plus recorders for the intents.
fake_actx <- function(level = "L1", inputs = list(), facts = list(),
                      world = list(), ps = list(), wire = FALSE) {
  rec <- new.env()
  rec$nav <- character(0); rec$prefill <- list(); rec$log <- list()
  rec$proposals <- list(); rec$runs <- list()
  sctx <- step_ctx(
    input = function(id) inputs[[id]],
    get   = function(name) facts[[name]],
    log   = function(e) rec$steps <- c(rec$steps, list(e))
  )
  sctx$ps <- ps
  reg <- gs4pb_registry()
  # An executor for me_cv only, when asked for: records the call, returns a
  # job-style result. me_gebv stays unwired so NOT_WIRED can be tested.
  if (wire) reg$me_cv$run <- function(params, ctx) {
    rec$runs <- c(rec$runs, list(params))
    step_ok("me_cv", params, kind = "job", ticket = "job_1", message = "started")
  }
  actx <- agent_ctx(
    step_ctx = sctx,
    registry = reg,
    policy   = autonomy_policy(level),
    world    = function() world,
    request_navigate = function(tab) rec$nav <- c(rec$nav, tab),
    request_prefill  = function(step_id, params)
      rec$prefill <- c(rec$prefill, list(list(step = step_id, params = params))),
    propose = function(p) {
      p$id <- paste0("P", length(rec$proposals) + 1L)
      rec$proposals <- c(rec$proposals, list(p))
      p
    },
    log = function(entry) rec$log <- c(rec$log, list(entry)),
    run_log = makeRunLog()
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
    # run_step's class is per call (the step's own class); every static one
    # must be a real column of the matrix.
    cls <- tool_action_class(nm, list(step_id = "me_cv"), gs4pb_registry())
    expect_true(cls %in% colnames(GS4PB_AUTONOMY_MATRIX), info = nm)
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

# A tool request the way the gate sees it (name + arguments).
run_req <- function(step_id, parameters = NULL)
  list(name = "run_step",
       arguments = c(list(step_id = step_id),
                     if (!is.null(parameters)) list(parameters = parameters)))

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
  # Shiny reactive loop. See the run_step section below for the full flow.
  skip_unless_tools()
  actx <- fake_actx(level = "L2", facts = me_ready(), wire = TRUE)
  chat <- fake_chat(); register_gs4pb_tools(chat, actx)
  expect_error(chat$cb(run_req("me_cv")), "shown to the user for approval")
  expect_length(actx$rec$runs, 0)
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

# ---- run_step: class resolution -------------------------------------------

test_that("run_step is judged by the class of the step it names", {
  skip_unless_tools()
  reg <- gs4pb_registry()
  expect_equal(tool_action_class("run_step", list(step_id = "me_cv"), reg), "compute_heavy")
  expect_equal(tool_action_class("run_step", list(step_id = "filter_sites"), reg), "compute_cheap")
  # unknown step: no side effects possible, let the tool body explain
  expect_equal(tool_action_class("run_step", list(step_id = "nope"), reg), "read")
  expect_equal(tool_action_class("run_step", list(), reg), "read")
  # every other tool keeps its static class; unknown tools fail closed
  expect_equal(tool_action_class("navigate_to", list(), reg), "navigate")
  expect_null(tool_action_class("rm_rf", list(), reg))
})

test_that("tool_request_args reads arguments from a list or an S7 request", {
  skip_unless_tools()
  expect_equal(tool_request_args(list(arguments = list(a = 1)))$a, 1)
  expect_equal(tool_request_args(list(name = "x")), list())
  r <- ellmer::ContentToolRequest(id = "t", name = "run_step",
                                  arguments = list(step_id = "me_cv"))
  expect_equal(tool_request_args(r)$step_id, "me_cv")
  expect_equal(tool_request_name(r), "run_step")
})

test_that("the registered tool set includes run_step", {
  skip_unless_tools()
  chat <- fake_chat()
  register_gs4pb_tools(chat, fake_actx())
  nms <- vapply(chat$tools, function(t) t@name, character(1))
  expect_true("run_step" %in% nms)
  expect_length(chat$tools, length(GS4PB_TOOL_CLASSES))
})

# ---- run_step: the gate -----------------------------------------------------

test_that("L1 denies run_step outright and nothing is proposed or run", {
  skip_unless_tools()
  actx <- fake_actx(level = "L1", facts = me_ready(), wire = TRUE)
  chat <- fake_chat(); register_gs4pb_tools(chat, actx)
  expect_error(chat$cb(run_req("me_cv")), "does not permit starting long-running jobs")
  expect_length(actx$rec$proposals, 0)
  expect_length(actx$rec$runs, 0)
})

test_that("L2 turns run_step into a proposal with resolved params and rejects", {
  skip_unless_tools()
  actx <- fake_actx(level = "L2", facts = me_ready(), wire = TRUE,
                    inputs = list(kME = 2, nIterME = 2))
  chat <- fake_chat(); register_gs4pb_tools(chat, actx)

  err <- tryCatch(chat$cb(run_req("me_cv", list(k = 5))), error = function(e) e)
  expect_match(conditionMessage(err), "Proposal P1 \\(run me_cv with k=5\\)")
  expect_match(conditionMessage(err), "Do NOT call run_step again")

  expect_length(actx$rec$proposals, 1)
  p <- actx$rec$proposals[[1]]
  expect_equal(p$step_id, "me_cv")
  expect_equal(p$params$k, 5)                 # override
  expect_equal(p$params$nIter, 2)             # from the screen
  expect_equal(p$overrides, list(k = 5))
  expect_equal(p$class, "compute_heavy")
  expect_length(actx$rec$runs, 0)             # nothing ran

  # audit trail: a gate decision and a proposal entry
  kinds <- vapply(rl_entries(actx$run_log), function(e) e$kind, character(1))
  expect_true("proposal" %in% kinds)
  gate <- actx$rec$log[[length(actx$rec$log)]]
  expect_equal(gate$code, "PROPOSED"); expect_equal(gate$proposal_id, "P1")
})

test_that("a proposal is not posted for a step that would be refused anyway", {
  # The user must never approve something that fails a moment later.
  skip_unless_tools()
  actx <- fake_actx(level = "L2", facts = me_ready(me_data_ready = FALSE), wire = TRUE)
  chat <- fake_chat(); register_gs4pb_tools(chat, actx)
  expect_error(chat$cb(run_req("me_cv")), "Not proposed: Cannot run me_cv")
  expect_length(actx$rec$proposals, 0)
})

test_that("a bad parameter value is refused before proposing", {
  skip_unless_tools()
  actx <- fake_actx(level = "L2", facts = me_ready(), wire = TRUE)
  chat <- fake_chat(); register_gs4pb_tools(chat, actx)
  expect_error(chat$cb(run_req("me_cv", list(k = 99))), "Not proposed")
  expect_length(actx$rec$proposals, 0)
})

test_that("a step with no executor is refused with guidance, at any level", {
  skip_unless_tools()
  for (lvl in c("L2", "L4")) {
    actx <- fake_actx(level = lvl, facts = me_ready(), wire = TRUE)
    chat <- fake_chat(); register_gs4pb_tools(chat, actx)
    expect_error(chat$cb(run_req("me_gebv")), "cannot be started by the assistant")
    expect_length(actx$rec$proposals, 0)
    expect_equal(actx$rec$log[[1]]$code, "NOT_WIRED")
  }
})

test_that("a step the agent may never start is refused with a navigate hint", {
  skip_unless_tools()
  actx <- fake_actx(level = "L4", facts = me_ready())
  actx$registry$load_vcf$run <- function(params, ctx) step_ok("load_vcf")
  chat <- fake_chat(); register_gs4pb_tools(chat, actx)
  expect_error(chat$cb(run_req("load_vcf")), "must be started by the user")
  expect_equal(actx$rec$log[[1]]$code, "NOT_AGENT_RUNNABLE")
})

test_that("L3 confirms a heavy step outside a plan but runs it inside one", {
  skip_unless_tools()
  actx <- fake_actx(level = "L3", facts = me_ready(), wire = TRUE)
  chat <- fake_chat(); register_gs4pb_tools(chat, actx)
  expect_error(chat$cb(run_req("me_cv")), "shown to the user for approval")
  expect_length(actx$rec$proposals, 1)

  actx2 <- fake_actx(level = "L3", facts = me_ready(), wire = TRUE,
                     world = list(plan_active = TRUE))
  chat2 <- fake_chat(); register_gs4pb_tools(chat2, actx2)
  expect_silent(chat2$cb(run_req("me_cv")))   # auto: passes through to the body
  expect_length(actx2$rec$proposals, 0)
})

test_that("the budget is enforced before a card is posted", {
  skip_unless_tools()
  actx <- fake_actx(level = "L2", facts = me_ready(), wire = TRUE,
                    world = list(running_heavy = 2L))
  chat <- fake_chat(); register_gs4pb_tools(chat, actx)
  expect_error(chat$cb(run_req("me_cv")), "already in flight")
  expect_length(actx$rec$proposals, 0)
})

test_that("an unknown step id passes the gate and the tool body explains", {
  skip_unless_tools()
  actx <- fake_actx(level = "L2", facts = me_ready())
  chat <- fake_chat(); register_gs4pb_tools(chat, actx)
  expect_silent(chat$cb(run_req("nope")))
  tl <- Filter(function(t) identical(t@name, "run_step"), chat$tools)[[1]]
  out <- invoke(tl, "nope")
  expect_false(out$ok)
  expect_equal(out$code, "UNKNOWN_STEP")
  expect_match(out$error, "No pipeline step with id 'nope'")
})

# ---- run_step: the tool body ----------------------------------------------

test_that("the run_step body dispatches with source = agent and returns the ticket", {
  skip_unless_tools()
  actx <- fake_actx(level = "L4", facts = me_ready(), wire = TRUE)
  tl <- Filter(function(t) identical(t@name, "run_step"),
               gs4pb_agent_tools(actx))[[1]]
  out <- invoke(tl, "me_cv", list(k = 4))
  expect_true(out$ok)
  expect_equal(out$kind, "job")
  expect_equal(out$ticket, "job_1")
  expect_equal(out$parameters_used$k, 4)
  expect_match(out$note, "background")
  expect_equal(actx$rec$runs[[1]]$k, 4)
  starts <- Filter(function(e) identical(e$kind, "step_start"), actx$rec$steps)
  expect_equal(starts[[1]]$source, "agent")
  expect_equal(starts[[1]]$ticket, "job_1")
})

test_that("the run_step body reports a refusal with code and fix", {
  skip_unless_tools()
  actx <- fake_actx(level = "L4", facts = me_ready(me_data_ready = FALSE), wire = TRUE)
  tl <- Filter(function(t) identical(t@name, "run_step"),
               gs4pb_agent_tools(actx))[[1]]
  out <- invoke(tl, "me_cv")
  expect_false(out$ok)
  expect_equal(out$code, "ME_NOT_MERGED")
  expect_match(out$fix, "me_merge")
})

# ---- system prompt ----------------------------------------------------------

test_that("registration appends the agent-actions section to the prompt once", {
  skip_unless_tools()
  chat <- fake_chat()
  chat$prompt <- "You are a GS expert."
  chat$get_system_prompt <- function() chat$prompt
  chat$set_system_prompt <- function(x) chat$prompt <- x
  register_gs4pb_tools(chat, fake_actx())
  expect_match(chat$prompt, "^You are a GS expert\\.")
  expect_match(chat$prompt, "=== AGENT ACTIONS ===")
  n1 <- nchar(chat$prompt)
  register_gs4pb_tools(chat, fake_actx())   # idempotent
  expect_equal(nchar(chat$prompt), n1)
})

# ---- propose_plan / cancel_plan: the gate --------------------------------------

plan_req <- function(goal, steps) list(name = "propose_plan",
                                       arguments = list(goal = goal, steps = steps))

# fake_actx with plan hooks: a recorder for proposed plans, a plain store, and
# me_gebv's mask factor on screen so a two-step ME plan validates.
plan_actx <- function(level = "L3", ...) {
  actx <- fake_actx(level = level, facts = me_ready(), wire = TRUE,
                    inputs = list(mskFactrVar = "Env", kME = 2), ...)
  actx$rec$plans <- list()
  actx$propose_plan <- function(p) {
    p$id <- paste0("PL", length(actx$rec$plans) + 1L)
    actx$rec$plans <- c(actx$rec$plans, list(p))
    actx$plan_store$set(p)
    p
  }
  # me_gebv needs an executor too for a plan to validate
  actx$registry$me_gebv$run <- function(params, ctx)
    step_ok("me_gebv", params, kind = "job", ticket = "job_2", message = "started")
  actx
}

test_that("the tool set includes the plan tools with the right classes", {
  skip_unless_tools()
  chat <- fake_chat(); register_gs4pb_tools(chat, plan_actx())
  nms <- vapply(chat$tools, function(t) t@name, character(1))
  expect_true(all(c("propose_plan", "get_plan_status", "cancel_plan") %in% nms))
  expect_equal(GS4PB_TOOL_CLASSES[["propose_plan"]], "plan")
  expect_equal(GS4PB_TOOL_CLASSES[["cancel_plan"]], "plan_control")
})

test_that("propose_plan is denied below L3 and nothing is posted", {
  skip_unless_tools()
  for (lvl in c("L1", "L2")) {
    actx <- plan_actx(level = lvl)
    chat <- fake_chat(); register_gs4pb_tools(chat, actx)
    expect_error(chat$cb(plan_req("cv then gp", list(list(step_id = "me_cv")))),
                 "does not permit running multi-step plans")
    expect_length(actx$rec$plans, 0)
  }
})

test_that("at L3 propose_plan posts a validated plan and rejects with its id", {
  skip_unless_tools()
  actx <- plan_actx(level = "L3")
  chat <- fake_chat(); register_gs4pb_tools(chat, actx)
  err <- tryCatch(chat$cb(plan_req("CV then predict", list(
    list(step_id = "me_cv", parameters = list(k = 5), checkpoint_after = TRUE),
    list(step_id = "me_gebv")))), error = function(e) e)
  expect_match(conditionMessage(err), "Plan PL1 \\(2 steps, ~[0-9]+ min\\)")
  expect_match(conditionMessage(err), "Do NOT call propose_plan or run_step")

  expect_length(actx$rec$plans, 1)
  p <- actx$rec$plans[[1]]
  expect_equal(p$status, "pending")
  expect_equal(p$goal, "CV then predict")
  expect_equal(p$steps[[1]]$params$k, 5)
  expect_true(p$steps[[1]]$checkpoint_after)
  expect_equal(p$steps[[2]]$step_id, "me_gebv")
  expect_length(actx$rec$runs, 0)                       # nothing ran

  kinds <- vapply(rl_entries(actx$run_log), function(e) e$kind, character(1))
  expect_true("plan_proposed" %in% kinds)
  gate <- actx$rec$log[[length(actx$rec$log)]]
  expect_equal(gate$code, "PROPOSED"); expect_equal(gate$plan_id, "PL1")
})

test_that("an invalid plan is refused with the reason, before any card", {
  skip_unless_tools()
  actx <- plan_actx(level = "L3")
  chat <- fake_chat(); register_gs4pb_tools(chat, actx)
  expect_error(chat$cb(plan_req("bad", list(list(step_id = "nope")))),
               "Plan not proposed: Step 1: no pipeline step")
  expect_error(chat$cb(plan_req("bad", list(list(step_id = "me_cv", parameters = list(k = 99))))),
               "Plan not proposed")
  expect_error(chat$cb(plan_req("bad", list())), "Plan not proposed: The plan has no steps")
  expect_length(actx$rec$plans, 0)
})

test_that("a plan that exceeds the compute budget is refused", {
  skip_unless_tools()
  actx <- plan_actx(level = "L3", world = list(minutes_used = 230))  # 240-min default budget
  chat <- fake_chat(); register_gs4pb_tools(chat, actx)
  expect_error(chat$cb(plan_req("g", list(list(step_id = "me_cv")))), "session budget")
})

test_that("a second plan cannot be proposed while one is live", {
  skip_unless_tools()
  actx <- plan_actx(level = "L3")
  live <- plan_approve(new_plan("PL0", "running", list("me_cv")))
  actx$plan_store$set(live)
  chat <- fake_chat(); register_gs4pb_tools(chat, actx)
  expect_error(chat$cb(plan_req("g", list(list(step_id = "me_cv")))), "PL0 is still running")
})

test_that("cancel_plan passes the gate at L3 without a card and is denied at L2", {
  skip_unless_tools()
  actx <- plan_actx(level = "L3")
  chat <- fake_chat(); register_gs4pb_tools(chat, actx)
  expect_silent(chat$cb(list(name = "cancel_plan", arguments = list())))
  actx2 <- plan_actx(level = "L2")
  chat2 <- fake_chat(); register_gs4pb_tools(chat2, actx2)
  expect_error(chat2$cb(list(name = "cancel_plan", arguments = list())), "does not permit")
})

test_that("get_plan_status reports the stored plan", {
  skip_unless_tools()
  actx <- plan_actx(level = "L3")
  tl <- Filter(function(t) identical(t@name, "get_plan_status"), gs4pb_agent_tools(actx))[[1]]
  expect_false(invoke(tl)$active)
  p <- plan_approve(new_plan("PL9", "g", list("me_cv", "me_gebv")))
  actx$plan_store$set(p)
  out <- invoke(tl)
  expect_true(out$active); expect_equal(out$id, "PL9"); expect_equal(out$n_steps, 2)
})

test_that("the prompt section tells the model about plans", {
  skip_unless_tools()
  expect_match(gs4pb_agent_prompt_section(), "propose_plan ONCE")
})

# ---- retry_step (L4) -----------------------------------------------------------

test_that("retry_step is denied below L4 and passes the gate at L4", {
  skip_unless_tools()
  expect_equal(GS4PB_TOOL_CLASSES[["retry_step"]], "retry")
  for (lvl in c("L2", "L3")) {
    chat <- fake_chat(); register_gs4pb_tools(chat, plan_actx(level = lvl))
    expect_error(chat$cb(list(name = "retry_step", arguments = list())),
                 "does not permit retrying")
  }
  chat <- fake_chat(); register_gs4pb_tools(chat, plan_actx(level = "L4"))
  expect_silent(chat$cb(list(name = "retry_step", arguments = list(parameters = list(k = 3)))))
})

test_that("the retry_step body reports when nothing is waiting", {
  skip_unless_tools()
  actx <- plan_actx(level = "L4")
  tl <- Filter(function(t) identical(t@name, "retry_step"), gs4pb_agent_tools(actx))[[1]]
  expect_match(invoke(tl)$error, "No plan runner")
  st <- new.env(); st$plan <- NULL
  actx$runner <- makePlanRunner(actx, list(get = function() st$plan, set = function(p) st$plan <- p))
  tl <- Filter(function(t) identical(t@name, "retry_step"), gs4pb_agent_tools(actx))[[1]]
  out <- invoke(tl, list(k = 3))
  expect_false(out$ok); expect_equal(out$code, "NOT_RETRY_PENDING")
})

test_that("the prompt section covers L4 retries", {
  skip_unless_tools()
  expect_match(gs4pb_agent_prompt_section(), "retry_step ONCE")
})
