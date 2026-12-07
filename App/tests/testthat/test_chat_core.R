# tests/testthat/test_chat_core.R
# Fast unit tests for makeChatCore() — the shared chat core in ai_module/chat_module.R.
# No ellmer and no network: only the turn bookkeeping and rendering contract.
#
# Why this exists: chatModuleServer (tab) and floatingChatServer (float) used to
# carry verbatim copies of this logic, and the copies drifted until the float's
# image path called call_claude_multimodal(), a function that no longer existed
# anywhere — every float turn carrying an image (including one auto-attached from
# the ME GP tab, needing no upload) died inside the input observer and left the
# widget spinning. The logic now lives in one place; these tests pin the
# behaviour that a future divergence would break.
#
# Run with: testthat::test_file("tests/testthat/test_chat_core.R")
# or via:   Rscript tests/run_tests.R

library(testthat)

# ---- setup -----------------------------------------------------------------

# testthat runs with the working directory set to tests/testthat, but
# chat_module.R sources its siblings by paths relative to App/. Walk up to find
# the app root so the file can be sourced either way.
find_app_root <- function(start = getwd(), max_up = 4) {
  d <- normalizePath(start, winslash = "/", mustWork = FALSE)
  for (i in seq_len(max_up + 1)) {
    if (file.exists(file.path(d, "ai_module", "chat_module.R"))) return(d)
    parent <- dirname(d)
    if (identical(parent, d)) break
    d <- parent
  }
  NULL
}

# Load makeChatCore once, from the app root so its relative source() calls work.
CHAT_CORE_READY <- local({
  app_root <- find_app_root()
  if (is.null(app_root) || !requireNamespace("shiny", quietly = TRUE)) return(FALSE)
  old_wd <- setwd(app_root)
  on.exit(setwd(old_wd), add = TRUE)
  # chat_module.R sources system_prompt + context_builder itself; the agentic
  # layer it leans on for approvals is sourced here the way app.R does it.
  source("ai_module/action_registry.R")
  source("ai_module/run_log.R")
  source("ai_module/autonomy.R")
  source("ai_module/approvals.R")
  source("ai_module/profiler.R")
  source("ai_module/job_manager.R")
  source("ai_module/plans.R")
  source("ai_module/plan_runner.R")
  source("ai_module/agent_tools.R")
  source("ai_module/chat_module.R")   # defines makeChatCore (+ helpers)
  TRUE
})

skip_unless_core <- function() {
  skip_if_not_installed("shiny")
  if (!isTRUE(CHAT_CORE_READY)) skip("could not locate/source App/ai_module/chat_module.R")
}

# A testServer app whose module wires up makeChatCore and records every message
# that would have been pushed to the browser. Tests reach the recorder, the core
# and the state through session$userData.
chat_core_app <- function() {
  server <- function(input, output, session) {
    sent <- new.env(); sent$msgs <- list()
    session$sendCustomMessage <- function(type, message) {
      sent$msgs <- c(sent$msgs, list(message)); invisible(NULL)
    }
    ps <- shiny::reactiveValues(
      chat_history       = shiny::reactiveVal(list()),
      chat_client        = NULL,   # no ellmer client in tests
      me_gp_current_plot = NULL,
      last_auto_plot     = NULL
    )
    staged <- shiny::reactiveVal(NULL)

    session$userData$sent <- sent
    session$userData$ps   <- ps
    session$userData$core <- makeChatCore(session, ps, staged)

    output$n <- shiny::renderText(as.character(length(ps$chat_history())))
  }
  shiny::shinyApp(shiny::fluidPage(), server)
}

# Append straight into shared history, i.e. what the OTHER widget's push_turn does.
inject_from_other_widget <- function(ps, turn) {
  shiny::isolate(ps$chat_history(c(ps$chat_history(), list(turn))))
}

# ---- turn bookkeeping ------------------------------------------------------

test_that("assistant turn is recorded once and rendered once", {
  skip_unless_core()
  shiny::testServer(chat_core_app(), {
    session$userData$core$push_turn(list(role = "assistant", content = "hello"))
    m <- session$userData$sent$msgs
    expect_equal(output$n, "1")
    expect_length(m, 1)
    expect_equal(m[[1]]$obj$role, "assistant")
    expect_equal(m[[1]]$obj$content, "hello")
    # Non-chunk handler: creates a bubble even on an empty widget, and reliably
    # re-enables the input.
    expect_equal(m[[1]]$handler, "shiny-chat-append-message")
  })
})

test_that("user turn is recorded but not re-rendered", {
  # The browser already drew the user's bubble; rendering it again double-prints
  # every message the user sends. This is the render = FALSE contract.
  skip_unless_core()
  shiny::testServer(chat_core_app(), {
    session$userData$core$push_turn(list(role = "user", content = "hi"), render = FALSE)
    expect_equal(output$n, "1")
    expect_length(session$userData$sent$msgs, 0)
  })
})

test_that("sync observer does not re-render this widget's own turns", {
  skip_unless_core()
  shiny::testServer(chat_core_app(), {
    session$userData$core$push_turn(list(role = "assistant", content = "hello"))
    expect_length(session$userData$sent$msgs, 1)
    session$flushReact()
    expect_length(session$userData$sent$msgs, 1)   # push_turn advanced last_shown
  })
})

test_that("a turn added by the other widget is rendered here", {
  skip_unless_core()
  shiny::testServer(chat_core_app(), {
    inject_from_other_widget(session$userData$ps,
                             list(role = "assistant", content = "from other widget"))
    session$flushReact()
    m <- session$userData$sent$msgs
    expect_length(m, 1)
    expect_equal(m[[1]]$obj$content, "from other widget")
  })
})

# ---- rendering -------------------------------------------------------------

test_that("image turn embeds the thumbnail and marks auto-attached plots", {
  skip_unless_core()
  shiny::testServer(chat_core_app(), {
    inject_from_other_widget(session$userData$ps, list(
      role    = "user",
      content = "what is this?",
      image   = list(mime = "image/png", b64 = "AAA", filename = "p.png", auto = TRUE)
    ))
    session$flushReact()
    body <- session$userData$sent$msgs[[1]]$obj$content
    expect_true(grepl('src="data:image/png;base64,AAA"', body, fixed = TRUE))
    expect_true(grepl("Attached automatically",         body, fixed = TRUE))
    expect_true(grepl("what is this?",                  body, fixed = TRUE))
  })
})

test_that("a user-uploaded image is not labelled as auto-attached", {
  skip_unless_core()
  shiny::testServer(chat_core_app(), {
    inject_from_other_widget(session$userData$ps, list(
      role    = "user",
      content = "look",
      image   = list(mime = "image/png", b64 = "BBB", filename = "u.png")
    ))
    session$flushReact()
    body <- session$userData$sent$msgs[[1]]$obj$content
    expect_true(grepl("BBB", body, fixed = TRUE))
    expect_false(grepl("Attached automatically", body, fixed = TRUE))
  })
})

# ---- failure surfacing -----------------------------------------------------

test_that("missing chat client emits a visible turn instead of hanging", {
  # Returning silently leaves the shinychat spinner running with no explanation,
  # which is exactly how the old float-only call_claude_multimodal bug presented.
  skip_unless_core()
  shiny::testServer(chat_core_app(), {
    session$userData$core$send_message("anything")
    m <- session$userData$sent$msgs
    expect_length(m, 1)
    expect_match(m[[1]]$obj$content, "AI Assistant unavailable")
    expect_equal(m[[1]]$obj$role, "assistant")
  })
})

# ---- approvals (L2) ---------------------------------------------------------
# The card and the click handling live in the core (mount_approvals / decide).
# No model: with chat_client NULL the event turn is pushed and then the
# "unavailable" turn follows, which is enough to see the decision was recorded
# and the transcript told.

me_ready_facts <- list(
  vcf_loaded = TRUE, filt1_done = TRUE, filt2_done = TRUE, impute_done = TRUE,
  pheno_me_loaded = TRUE, traits_me_selected = 1L, me_data_ready = TRUE,
  me_n_ids = 700L, me_n_envs = 8L, env_kernel_ready = FALSE
)

approvals_app <- function(level = "L2") {
  server <- function(input, output, session) {
    sent <- new.env(); sent$msgs <- list(); sent$runs <- list()
    session$sendCustomMessage <- function(type, message) {
      sent$msgs <- c(sent$msgs, list(message)); invisible(NULL)
    }
    ps <- shiny::reactiveValues(
      chat_history   = shiny::reactiveVal(list()),
      chat_client    = NULL,
      proposals      = shiny::reactiveVal(list()),
      autonomy_level = level
    )
    run_log <- makeRunLog()
    ps$run_log <- run_log
    reg <- gs4pb_registry()
    reg$me_cv$run <- function(params, ctx) {
      sent$runs <- c(sent$runs, list(params))
      step_ok("me_cv", params, kind = "job", ticket = "job_7", message = "ME CV started.")
    }
    sctx <- step_ctx(input = function(id) input[[id]],
                     get   = function(name) me_ready_facts[[name]])
    actx <- agent_ctx(
      step_ctx = sctx, registry = reg,
      policy   = function() autonomy_policy(shiny::isolate(ps$autonomy_level)),
      propose  = proposal_sink(ps), run_log = run_log)

    session$userData$sent <- sent
    session$userData$ps   <- ps
    session$userData$actx <- actx
    core <- makeChatCore(session, ps, shiny::reactiveVal(NULL), actx)
    core$mount_approvals(input, output)
    session$userData$core <- core
  }
  shiny::shinyApp(shiny::fluidPage(), server)
}

# Post a proposal the way the gate does.
post_proposal <- function(actx, overrides = list(k = 5L)) {
  chk <- check_step("me_cv", actx$step_ctx, overrides = overrides, registry = actx$registry)
  stopifnot(chk$ok)
  actx$propose(new_proposal(NULL, actx$registry$me_cv, params = chk$params,
                            overrides = overrides, class = "compute_heavy"))
}

test_that("a pending proposal renders a card with both buttons; none renders nothing", {
  skip_unless_core()
  shiny::testServer(approvals_app(), {
    expect_null(output$approvals$html)
    p <- post_proposal(session$userData$actx)
    session$flushReact()
    html <- as.character(output$approvals$html)
    expect_match(html, "gs4pb-approval")
    expect_match(html, p$id, fixed = TRUE)
    expect_match(html, "Approve &amp; run")
    expect_match(html, "Decline")
    expect_match(html, "<code>k</code>")          # the changed parameter is shown
    expect_match(html, "approval_click")             # wired to the shared click input
  })
})

test_that("approving runs the step, records it and posts an event turn", {
  skip_unless_core()
  shiny::testServer(approvals_app(), {
    p <- post_proposal(session$userData$actx)
    session$flushReact()
    session$setInputs(approval_click = list(id = p$id, action = "approve", nonce = 1))

    sent <- session$userData$sent
    expect_length(sent$runs, 1)
    expect_equal(sent$runs[[1]]$k, 5L)

    store <- shiny::isolate(session$userData$ps$proposals())
    expect_equal(store[[p$id]]$status, "approved")
    expect_equal(store[[p$id]]$outcome$ticket, "job_7")

    kinds <- vapply(rl_entries(session$userData$ps$run_log), function(e) e$kind, character(1))
    expect_true("approved" %in% kinds)

    # the event turn is in the transcript, on the user's side, flagged as an event
    h <- shiny::isolate(session$userData$ps$chat_history())
    ev <- Filter(function(t) isTRUE(t$event), h)
    expect_length(ev, 1)
    expect_equal(ev[[1]]$role, "user")
    expect_match(ev[[1]]$content, "ME CV started")

    # and the card is gone
    session$flushReact()
    expect_null(output$approvals$html)
  })
})

test_that("declining runs nothing and keeps the user's note", {
  skip_unless_core()
  shiny::testServer(approvals_app(), {
    p <- post_proposal(session$userData$actx)
    session$flushReact()
    do.call(session$setInputs, setNames(list("use CV1"), paste0("approval_reason_", p$id)))
    session$setInputs(approval_click = list(id = p$id, action = "decline", nonce = 2))

    expect_length(session$userData$sent$runs, 0)
    store <- shiny::isolate(session$userData$ps$proposals())
    expect_equal(store[[p$id]]$status, "declined")
    expect_equal(store[[p$id]]$reason, "use CV1")
    ev <- Filter(function(t) isTRUE(t$event), shiny::isolate(session$userData$ps$chat_history()))
    expect_match(ev[[1]]$content, "declined: use CV1")
  })
})

test_that("approving after the level dropped to L1 refuses and runs nothing", {
  skip_unless_core()
  shiny::testServer(approvals_app(), {
    p <- post_proposal(session$userData$actx)
    session$flushReact()
    session$userData$ps$autonomy_level <- "L1"
    session$setInputs(approval_click = list(id = p$id, action = "approve", nonce = 3))
    expect_length(session$userData$sent$runs, 0)
    store <- shiny::isolate(session$userData$ps$proposals())
    expect_equal(store[[p$id]]$status, "refused")
    expect_equal(store[[p$id]]$outcome$code, "LEVEL_TOO_LOW")
  })
})

test_that("a second click on a decided card is a no-op", {
  skip_unless_core()
  shiny::testServer(approvals_app(), {
    p <- post_proposal(session$userData$actx)
    session$flushReact()
    session$setInputs(approval_click = list(id = p$id, action = "approve", nonce = 4))
    session$setInputs(approval_click = list(id = p$id, action = "approve", nonce = 5))
    expect_length(session$userData$sent$runs, 1)
  })
})

test_that("a newer proposal for the same step supersedes the card on screen", {
  skip_unless_core()
  shiny::testServer(approvals_app(), {
    p1 <- post_proposal(session$userData$actx, list(k = 5L))
    p2 <- post_proposal(session$userData$actx, list(k = 3L))
    store <- shiny::isolate(session$userData$ps$proposals())
    expect_equal(store[[p1$id]]$status, "declined")
    expect_equal(names(prop_pending(store)), p2$id)
  })
})

test_that("without an agent context the card cannot execute anything", {
  skip_unless_core()
  shiny::testServer(chat_core_app(), {
    expect_silent(session$userData$core$decide("P1", "approve"))
  })
})

# ---- dispatch queue ----------------------------------------------------------
# One request in flight per ellmer client. A fake client hands back promises
# the test settles by hand, so the ordering is observable.

queue_app <- function() {
  server <- function(input, output, session) {
    sent <- new.env(); sent$msgs <- list(); sent$calls <- list(); sent$resolvers <- list(); sent$rejecters <- list()
    session$sendCustomMessage <- function(type, message) {
      sent$msgs <- c(sent$msgs, list(message)); invisible(NULL)
    }
    fake_client <- list(chat_async = function(...) {
      sent$calls <- c(sent$calls, list(list(...)))
      promises::promise(function(resolve, reject) {
        sent$resolvers <- c(sent$resolvers, list(resolve))
        sent$rejecters <- c(sent$rejecters, list(reject))
      })
    })
    q <- new.env(parent = emptyenv()); q$busy <- FALSE; q$pending <- list()
    ps <- shiny::reactiveValues(
      chat_history = shiny::reactiveVal(list()),
      chat_client  = fake_client,
      chat_queue   = q,
      current_stage = "not_started", last_updated = Sys.time()
    )
    session$userData$sent <- sent
    session$userData$ps   <- ps
    session$userData$q    <- q
    session$userData$core <- makeChatCore(session, ps, shiny::reactiveVal(NULL))
  }
  shiny::shinyApp(shiny::fluidPage(), server)
}

# Settle the oldest in-flight request and let the promise callbacks run.
settle <- function(sent, text = "ok") {
  r <- sent$resolvers[[1]]; sent$resolvers <- sent$resolvers[-1]
  r(text)
  for (i in 1:5) later::run_now(0.05)
}

last_text_arg <- function(call) {
  args <- Filter(is.character, call)
  args[[length(args)]]
}

test_that("a second message waits until the first reply has landed", {
  skip_unless_core()
  shiny::testServer(queue_app(), {
    core <- session$userData$core; sent <- session$userData$sent
    core$send_message("first")
    core$send_message("second")
    expect_length(sent$calls, 1)                    # only one in flight
    expect_true(session$userData$q$busy)
    expect_length(session$userData$q$pending, 1)

    settle(sent, "reply one")
    expect_length(sent$calls, 2)                    # second left after the first settled
    expect_match(last_text_arg(sent$calls[[2]]), "User question: second$")
    # transcript order: first, second (typed while waiting), reply one
    h <- shiny::isolate(session$userData$ps$chat_history())
    expect_equal(h[[3]]$content, "reply one")

    settle(sent, "reply two")
    expect_false(session$userData$q$busy)
    expect_length(session$userData$q$pending, 0)
  })
})

test_that("events queued while busy coalesce into one request", {
  skip_unless_core()
  shiny::testServer(queue_app(), {
    core <- session$userData$core; sent <- session$userData$sent
    core$send_message("question")
    core$send_event("job 1 done", "[Job event] job_1 finished")
    core$send_event("job 2 done", "[Job event] job_2 finished")
    expect_length(sent$calls, 1)
    # both event turns are already in the transcript, on the user's side
    ev <- Filter(function(t) isTRUE(t$event), shiny::isolate(session$userData$ps$chat_history()))
    expect_length(ev, 2)

    settle(sent, "answer")
    expect_length(sent$calls, 2)                    # one request for both events
    body <- last_text_arg(sent$calls[[2]])
    expect_match(body, "job_1 finished")
    expect_match(body, "job_2 finished")
    settle(sent, "acknowledged")
    expect_false(session$userData$q$busy)
  })
})

test_that("the pipeline context is built when the request leaves, not when queued", {
  skip_unless_core()
  shiny::testServer(queue_app(), {
    core <- session$userData$core; sent <- session$userData$sent
    core$send_message("first")
    core$send_message("second")
    session$userData$ps$current_stage <- "me_cv_done"   # changes while #2 waits
    settle(sent, "r1")
    expect_match(last_text_arg(sent$calls[[2]]), "Current stage: me_cv_done")
  })
})

test_that("a request error frees the line for the next one", {
  skip_unless_core()
  shiny::testServer(queue_app(), {
    core <- session$userData$core; sent <- session$userData$sent
    core$send_message("first")
    core$send_message("second")
    sent$rejecters[[1]](simpleError("boom"))
    for (i in 1:5) later::run_now(0.05)
    expect_length(sent$calls, 2)                    # the queue moved on
    h <- shiny::isolate(session$userData$ps$chat_history())
    # Names no provider: the provider is a runtime setting now, so a hermetic
    # test must not depend on which one is configured.
    expect_match(h[[3]]$content, "Error communicating with the AI provider.*boom")
  })
})

# ---- plans (L3): card, clicks, runner, events ----------------------------------
# The whole L3 loop inside testServer: a plan is posted the way the gate does
# it, the card renders, Approve starts the runner, a stub job settles, the
# checkpoint pauses, Continue resumes, and every transition reaches the
# transcript through the event drain. No model (chat_client NULL).

plan_stub_proc <- function() {
  p <- new.env(); p$alive <- TRUE
  p$is_alive   <- function() p$alive
  p$get_result <- function() list(ok = TRUE)
  p$kill       <- function() { p$alive <- FALSE; p$killed <- TRUE }
  p$finish     <- function() p$alive <- FALSE
  p
}

plans_app <- function(level = "L3") {
  server <- function(input, output, session) {
    sent <- new.env(); sent$msgs <- list(); sent$runs <- list(); sent$procs <- list()
    session$sendCustomMessage <- function(type, message) {
      sent$msgs <- c(sent$msgs, list(message)); invisible(NULL)
    }
    ps <- shiny::reactiveValues(
      chat_history = shiny::reactiveVal(list()), chat_client = NULL,
      proposals = shiny::reactiveVal(list()),
      plan = shiny::reactiveVal(NULL), plan_seq = 0L,
      agent_events = shiny::reactiveVal(list()),
      autonomy_level = level, current_stage = "me_merged", last_updated = Sys.time()
    )
    run_log <- makeRunLog(); ps$run_log <- run_log
    jm  <- makeJobManager(run_log = run_log)
    reg <- gs4pb_registry()
    job_exec <- function(step_id) function(params, ctx) {
      sent$runs <- c(sent$runs, list(step_id))
      p <- plan_stub_proc(); sent$procs <- c(sent$procs, list(p))
      t <- jm_submit(jm, step_id, p, params = params)
      step_ok(step_id, params, kind = "job", ticket = t, message = paste(step_id, "started"))
    }
    reg$me_cv$run   <- job_exec("me_cv")
    reg$me_gebv$run <- job_exec("me_gebv")
    facts <- me_ready_facts
    sctx <- step_ctx(input = function(id) list(mskFactrVar = "Env", mskFactrLev = "E1")[[id]],
                     get   = function(name) facts[[name]])
    actx <- agent_ctx(
      step_ctx = sctx, registry = reg,
      policy   = function() autonomy_policy(shiny::isolate(ps$autonomy_level)),
      world    = function() list(plan_active = FALSE, running_heavy = 0L, minutes_used = 0),
      propose  = proposal_sink(ps), run_log = run_log,
      plan_store = plan_store_on(ps), propose_plan = plan_sink(ps),
      cancel_job = function(t) jm_cancel(jm, t))
    runner <- makePlanRunner(actx, plan_store_on(ps), emit = plan_emit(ps))
    actx$runner <- runner
    jm_on_settle(jm, function(job) pr_on_job_settled(runner, job))

    session$userData$sent <- sent; session$userData$ps <- ps
    session$userData$actx <- actx; session$userData$jm <- jm
    core <- makeChatCore(session, ps, shiny::reactiveVal(NULL), actx)
    core$mount_approvals(input, output)
    core$mount_events()
    session$userData$core <- core
  }
  shiny::shinyApp(shiny::fluidPage(), server)
}

# Post a plan the way the gate does.
post_plan <- function(actx, steps = list(list(step_id = "me_cv", overrides = list(k = 5L),
                                                checkpoint_after = TRUE), "me_gebv")) {
  v <- plan_validate(new_plan(NULL, "CV then predict", steps), actx$step_ctx, actx$registry)
  stopifnot(v$ok)
  actx$propose_plan(v$plan)
}

click <- function(session, id, action, extra = "", nonce = as.numeric(Sys.time()))
  session$setInputs(approval_click = list(id = id, action = action, extra = extra, nonce = nonce))

events_in_transcript <- function(ps)
  vapply(Filter(function(t) isTRUE(t$event), shiny::isolate(ps$chat_history())),
         function(t) t$content, character(1))

test_that("a pending plan renders a card with toggles, Approve and Decline", {
  skip_unless_core()
  shiny::testServer(plans_app(), {
    expect_null(output$approvals$html)
    p <- post_plan(session$userData$actx)
    expect_equal(p$id, "PL1")
    session$flushReact()
    html <- as.character(output$approvals$html)
    expect_match(html, "gs4pb-plan")
    expect_match(html, "PL1 · Plan: CV then predict")
    expect_match(html, "Approve plan"); expect_match(html, "Decline")
    expect_match(html, "type=\"checkbox\"")
    expect_match(html, "k=5")
  })
})

test_that("toggling a checkpoint before approval changes the plan", {
  skip_unless_core()
  shiny::testServer(plans_app(), {
    p <- post_plan(session$userData$actx); session$flushReact()
    expect_true(shiny::isolate(session$userData$ps$plan())$steps[[1]]$checkpoint_after)
    click(session, "PL1", "plan_toggle", "1")
    expect_false(shiny::isolate(session$userData$ps$plan())$steps[[1]]$checkpoint_after)
    click(session, "PL1", "plan_toggle", "2")
    expect_true(shiny::isolate(session$userData$ps$plan())$steps[[2]]$checkpoint_after)
  })
})

test_that("approve runs the plan: job -> checkpoint -> continue -> job -> done", {
  skip_unless_core()
  shiny::testServer(plans_app(), {
    ps <- session$userData$ps; sent <- session$userData$sent; jm <- session$userData$jm
    post_plan(session$userData$actx); session$flushReact()

    click(session, "PL1", "plan_approve")
    p <- shiny::isolate(ps$plan())
    expect_equal(p$status, "running"); expect_equal(p$current, 1L)
    expect_equal(unlist(sent$runs), "me_cv")
    session$flushReact()
    ev <- events_in_transcript(ps)
    expect_match(ev[length(ev)], "Plan PL1 approved")
    html <- as.character(output$approvals$html)
    expect_match(html, "Cancel plan"); expect_false(grepl("Approve plan", html))

    sent$procs[[1]]$finish(); jm_poll_once(jm)
    p <- shiny::isolate(ps$plan())
    expect_equal(p$status, "paused")
    expect_equal(unlist(sent$runs), "me_cv")                        # me_gebv NOT started
    session$flushReact()
    ev <- events_in_transcript(ps)
    expect_match(ev[length(ev)], "paused after step 1/2")
    html <- as.character(output$approvals$html)
    expect_match(html, "Continue"); expect_match(html, "Stop here")

    click(session, "PL1", "plan_continue")
    p <- shiny::isolate(ps$plan())
    expect_equal(p$status, "running"); expect_equal(p$current, 2L)
    expect_equal(unlist(sent$runs), c("me_cv", "me_gebv"))

    sent$procs[[2]]$finish(); jm_poll_once(jm)
    p <- shiny::isolate(ps$plan())
    expect_equal(p$status, "done")
    session$flushReact()
    ev <- events_in_transcript(ps)
    expect_match(ev[length(ev)], "Plan PL1 complete")
    html <- as.character(output$approvals$html)
    expect_match(html, "Dismiss")

    click(session, "PL1", "plan_dismiss"); session$flushReact()
    expect_null(output$approvals$html)

    kinds <- vapply(rl_entries(ps$run_log), function(e) e$kind, character(1))
    expect_true(all(c("plan_approved", "plan_step", "plan_checkpoint",
                      "plan_continued", "plan_done") %in% kinds))
  })
})

test_that("declining records the note and emits a declined event", {
  skip_unless_core()
  shiny::testServer(plans_app(), {
    ps <- session$userData$ps
    post_plan(session$userData$actx); session$flushReact()
    do.call(session$setInputs, setNames(list("not today"), "approval_reason_PL1"))
    click(session, "PL1", "plan_decline")
    p <- shiny::isolate(ps$plan())
    expect_equal(p$status, "declined"); expect_equal(p$reason, "not today")
    expect_length(session$userData$sent$runs, 0)
    session$flushReact()
    expect_match(events_in_transcript(ps)[1], "declined: not today")
  })
})

test_that("cancel mid-run kills the job and halts nothing else", {
  skip_unless_core()
  shiny::testServer(plans_app(), {
    ps <- session$userData$ps; sent <- session$userData$sent
    post_plan(session$userData$actx); session$flushReact()
    click(session, "PL1", "plan_approve")
    click(session, "PL1", "plan_cancel")
    p <- shiny::isolate(ps$plan())
    expect_equal(p$status, "cancelled")
    expect_true(isTRUE(sent$procs[[1]]$killed))
    expect_equal(unlist(sent$runs), "me_cv")
    session$flushReact()
    ev <- events_in_transcript(ps)
    expect_match(ev[length(ev)], "cancelled")
  })
})

test_that("lowering the level to L2 while paused halts on Continue", {
  skip_unless_core()
  shiny::testServer(plans_app(), {
    ps <- session$userData$ps; sent <- session$userData$sent; jm <- session$userData$jm
    post_plan(session$userData$actx); session$flushReact()
    click(session, "PL1", "plan_approve")
    sent$procs[[1]]$finish(); jm_poll_once(jm)
    expect_equal(shiny::isolate(ps$plan())$status, "paused")
    ps$autonomy_level <- "L2"
    click(session, "PL1", "plan_continue")
    p <- shiny::isolate(ps$plan())
    expect_equal(p$status, "halted")
    expect_equal(p$code, "NEEDS_CONFIRM")
    expect_equal(unlist(sent$runs), "me_cv")
    session$flushReact()
    expect_match(as.character(output$approvals$html), "Halted:")
  })
})

test_that("GS4PB_AGENT_EVENTS=checkpoints keeps step events out of the model queue", {
  skip_unless_core()
  withr::with_envvar(c(GS4PB_AGENT_EVENTS = "checkpoints"), {
    shiny::testServer(plans_app(), {
      ps <- session$userData$ps
      emit <- plan_emit(ps)
      p <- plan_approve(new_plan("PLx", "g", list("me_cv", "me_gebv")))
      emit("approved", p); emit("checkpoint", p, p$steps[[1]])
      evs <- shiny::isolate(ps$agent_events())
      expect_false(evs[[1]]$to_model)
      expect_true(evs[[2]]$to_model)
    })
  })
})

test_that("a new proposal supersedes a pending plan card", {
  skip_unless_core()
  shiny::testServer(plans_app(), {
    actx <- session$userData$actx
    post_plan(actx)
    p2 <- post_plan(actx, steps = list("me_cv"))
    expect_equal(p2$id, "PL2")
    expect_equal(shiny::isolate(session$userData$ps$plan())$id, "PL2")
  })
})

# ---- L4 retry card ---------------------------------------------------------------

test_that("at L4 a failed step shows Retry as-is / Stop and retry re-dispatches", {
  skip_unless_core()
  shiny::testServer(plans_app(level = "L4"), {
    ps <- session$userData$ps; sent <- session$userData$sent; jm <- session$userData$jm
    post_plan(session$userData$actx, steps = list("me_cv", "me_gebv")); session$flushReact()
    click(session, "PL1", "plan_approve")
    # fail the CV worker
    sent$procs[[1]]$alive <- FALSE
    sent$procs[[1]]$get_result <- function() stop("worker died")
    jm_poll_once(jm)
    p <- shiny::isolate(ps$plan())
    expect_equal(p$status, "retry_pending")
    session$flushReact()
    html <- as.character(output$approvals$html)
    expect_match(html, "Retry as-is"); expect_match(html, "Stop here")
    expect_match(html, "Step failed:")
    ev <- events_in_transcript(ps)
    expect_match(ev[length(ev)], "failed .* Waiting for a retry decision")

    click(session, "PL1", "plan_retry")
    p <- shiny::isolate(ps$plan())
    expect_equal(p$status, "running"); expect_equal(p$current, 1L)
    expect_equal(unlist(sent$runs), c("me_cv", "me_cv"))
    expect_equal(p$steps[[1]]$retries, 1L)

    sent$procs[[2]]$finish(); jm_poll_once(jm)
    expect_equal(shiny::isolate(ps$plan())$current, 2L)
    expect_equal(unlist(sent$runs), c("me_cv", "me_cv", "me_gebv"))
  })
})

test_that("at L3 the same failure halts and offers only Dismiss", {
  skip_unless_core()
  shiny::testServer(plans_app(level = "L3"), {
    ps <- session$userData$ps; sent <- session$userData$sent; jm <- session$userData$jm
    post_plan(session$userData$actx, steps = list("me_cv", "me_gebv")); session$flushReact()
    click(session, "PL1", "plan_approve")
    sent$procs[[1]]$alive <- FALSE
    sent$procs[[1]]$get_result <- function() stop("worker died")
    jm_poll_once(jm)
    expect_equal(shiny::isolate(ps$plan())$status, "halted")
    session$flushReact()
    html <- as.character(output$approvals$html)
    expect_match(html, "Dismiss"); expect_false(grepl("Retry as-is", html))
  })
})
