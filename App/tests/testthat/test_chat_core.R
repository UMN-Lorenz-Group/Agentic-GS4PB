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
    expect_match(h[[3]]$content, "Error communicating with Claude.*boom")
  })
})
