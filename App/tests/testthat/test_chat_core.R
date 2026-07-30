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
