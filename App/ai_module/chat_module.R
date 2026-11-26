# chat_module.R — Shiny module for in-app AI chat

source("ai_module/system_prompt.R",   local = TRUE)
source("ai_module/context_builder.R", local = TRUE)
# Provider/model/credential resolution. Sourced here, like the two above, so
# this module is usable anywhere it is sourced — initSharedChat() and the
# Assistant Model panel both call into it, and a test harness or a smaller app
# that sourced only chat_module.R would otherwise fail at the first one.
source("ai_module/provider.R",        local = TRUE)

# promises' infix operators are used in send_message. app.R happens to attach
# promises through its mass library() sweep, but depending on that makes this
# module silently fragile — sourced anywhere that sweep has not run (a test
# harness, a smaller app), send_message dies with "could not find function
# %...!%" the first time a user sends a message. Import them explicitly.
`%...>%` <- promises::`%...>%`
`%...!%` <- promises::`%...!%`

# ── Image content for a chat turn ────────────────────────────────────────────
# Images go through ellmer, exactly like text. This used to be a separate direct
# httr2 request to the Messages API, which sent only the system prompt and the
# single image+question: every image turn silently dropped the conversation
# history, and the model had to be configured in two places. ellmer's provider
# encodes ContentImageInline as an `image` block, so one path now serves both.
#
# ContentImageInline (not content_image_file) because the latter always resizes
# and so requires the magick package; the app already has the base64 in hand.
img_content <- function(img) {
  ellmer::ContentImageInline(type = img$mime, data = img$b64)
}

# ── MIME type helper ─────────────────────────────────────────────────────────
# NULL for anything unrecognised, and the callers refuse the attachment.
#
# The fallback used to be "image/png", which mislabelled every unknown
# extension. That is worse than refusing: some providers reject a mislabelled
# image outright, others silently re-encode it, and with more than one provider
# in play the behaviour would differ between deployments for no visible reason.
mime_from_ext <- function(path) {
  switch(tolower(tools::file_ext(path)),
    png  = "image/png",
    jpg  = ,
    jpeg = "image/jpeg",
    gif  = "image/gif",
    webp = "image/webp",
    NULL
  )
}

# ── Auto-attach the ME GP plot the user is currently viewing ─────────────────
# The ME genomic-prediction tab shows one predictive-ability plot at a time,
# chosen from the model dropdown. Without this the assistant only ever saw the
# file path, so "why does this plot look like that?" could not be answered from
# the figure itself. A manually uploaded image always wins over this.
#
# Only the plot on screen is attached, never all of them: one 760x760 PNG is a
# few hundred tokens, and the remaining models' plots are listed by path in the
# context if the user wants to ask about them.
#
# A given plot is attached once. The conversation history is shared and
# persistent, so re-sending the same image on every subsequent turn would pile
# up identical copies and grow the cost of the conversation without adding
# anything -- the model can still see the earlier one. Switching model, or
# re-running the prediction, produces a new path and so attaches again.
#
# Both reads are isolated: this runs inside the chat-input observer, so taking a
# reactive dependency on the value written below would make the observer
# re-trigger itself.
autoAttachPlot <- function(ps) {
  p <- shiny::isolate(ps$me_gp_current_plot)
  if (is.null(p) || !nzchar(p) || !file.exists(p)) return(NULL)
  if (identical(shiny::isolate(ps$last_auto_plot), p)) return(NULL)
  mime <- mime_from_ext(p)
  if (is.null(mime)) return(NULL)      # unrecognised: do not guess a type
  img <- tryCatch(
    list(mime     = mime,
         b64      = base64enc::base64encode(p),
         filename = basename(p),
         path     = p,
         auto     = TRUE),
    error = function(e) NULL
  )
  if (!is.null(img)) ps$last_auto_plot <- p
  img
}

# ── Shared chat state — call once from server() in app.R ─────────────────────
# Creates ps$chat_client (ellmer) and ps$chat_history (reactiveVal)
# Both chatModuleServer and floatingChatServer read/write these.

initSharedChat <- function(ps, run_log = NULL) {
  # Which provider, which model, whose key: all of it resolved in
  # ai_module/provider.R and kept on ps, so the UI can report the configuration
  # without re-reading the environment and nothing else in the app has to know
  # a provider's name.
  #
  # The up-front check stays, for the reason it always did: ellmer resolves
  # credentials lazily inside chat_async, so a missing key would otherwise
  # reach base_request → key_get → cli_abort and crash the observer
  # synchronously, past the %...!% promise handler. What changed is that it
  # checks the configured provider's own variable and names that one, rather
  # than always naming ANTHROPIC_API_KEY — which was wrong, and unhelpfully so,
  # for every other provider.
  cfg <- gs4pb_provider_config()
  ps$chat_provider <- cfg

  if (!isTRUE(cfg$ok)) {
    ps$chat_client             <- NULL
    ps$chat_unavailable_reason <- cfg$reason
    message("AI Assistant unavailable: ", cfg$reason)
  } else {
    ps$chat_client <- tryCatch(
      gs4pb_make_chat(gs4pb_system_prompt(), cfg),
      error = function(e) {
        reason <- paste("AI Assistant init failed:", conditionMessage(e))
        ps$chat_unavailable_reason <- reason
        message(reason)
        NULL
      }
    )
  }
  # Endpoint probe: once, here, and cached — not on every render. The failure
  # it exists for is real and specific (a compute node with no egress, where
  # the pipeline works and the assistant does not), but the user should learn
  # that from a panel rather than from a spinner that gives up after three
  # minutes. Three seconds, not five: this is on the session startup path.
  ps$chat_probe <- tryCatch(
    gs4pb_endpoint_reachable(timeout_sec = 3, cfg = cfg),
    error = function(e) NULL)

  ps$chat_history  <- reactiveVal(list())
  ps$welcome_sent  <- FALSE          # shared flag — only ONE module sends the welcome

  # Request queue for the one ellmer client (see dispatch() in makeChatCore):
  # one request in flight at a time, shared by both widgets.
  q <- new.env(parent = emptyenv()); q$busy <- FALSE; q$pending <- list()
  q$auto_turns <- 0L                 # trampoline cap; see dispatch()
  ps$chat_queue <- q

  # Autonomy governor. L1 by default: a fresh session can be navigated and
  # prefilled but cannot start anything.
  # Validate before writing: reactiveValues permits a write outside a reactive
  # context but not a read, so `if (!ps$x %in% ...)` here aborts server startup.
  lvl <- Sys.getenv("GS4PB_AUTONOMY_LEVEL", unset = "L1")
  if (!lvl %in% GS4PB_AUTONOMY_LEVELS) lvl <- "L1"
  ps$autonomy_level <- lvl

  # Intent queues. The agent tools never touch Shiny directly — they record what
  # they want here and app.R applies it with its own session handle. That is
  # what lets agent_tools.R stay Shiny-free and testable, and avoids threading a
  # parent session down into this module just so a tool can switch tabs.
  ps$nav_request     <- reactiveVal(NULL)   # list(tab, at)
  ps$prefill_request <- reactiveVal(NULL)   # list(step_id, params, at)
  # The assistant page's own link to the Home tab. Same reason as the two
  # above: this module has no handle on the session that owns the sidebar.
  ps$goto_setup      <- reactiveVal(NULL)   # timestamp of the last request

  # L2 proposals awaiting the user's decision, keyed by id (approvals.R). One
  # shared store: a card posted while the floating widget is open is the same
  # card the full-page tab shows, and either can approve it.
  ps$proposals <- reactiveVal(list())

  # L3: the one current plan (plans.R), and the queue of events the plan runner
  # and job manager want the model to hear about. Events are produced from
  # non-widget code (a job settling), so they cannot pick a widget to speak
  # through; the full-page tab drains this queue (mount_events) and sends them.
  ps$plan         <- reactiveVal(NULL)
  ps$plan_seq     <- 0L
  ps$agent_events <- reactiveVal(list())

  # The run log. app.R normally creates it earlier (the job manager needs it
  # before the chat exists) and passes it in; a caller that does not gets one.
  # The tick is created as a local first: assigning a reactiveVal into ps and
  # then reading it back here would be a reactiveValues read outside a reactive
  # context, which aborts server startup.
  if (is.null(run_log)) run_log <- makeRunLog()
  if (!is.function(run_log$tick)) run_log$tick <- reactiveVal(0)
  ps$run_log      <- run_log
  ps$run_log_tick <- run_log$tick
}

# ── Plans on ps ──────────────────────────────────────────────────────────────
# Three small adapters that let plans.R / plan_runner.R stay Shiny-free while
# the plan itself lives in a reactiveVal the cards can watch.
#
# All reads are isolated: these are called from the tool gate (a promise
# callback) and from the runner (inside the job poller), neither of which is a
# reactive consumer that should take a dependency.
plan_store_on <- function(ps) list(
  get = function() shiny::isolate(ps$plan()),
  set = function(p) { ps$plan(p); invisible(p) }
)

# For agent_ctx(propose_plan = ...): assign the id and store. A pending plan the
# user never decided on is simply replaced — one card, the newest proposal.
# (A live plan never reaches here: propose_plan_from_args refuses first.)
plan_sink <- function(ps) {
  function(p) {
    n <- shiny::isolate(ps$plan_seq) + 1L
    ps$plan_seq <- n
    if (is.null(p$id)) p$id <- paste0("PL", n)
    ps$plan(p)
    invisible(p)
  }
}

# For makePlanRunner(emit = ...): turn a runner transition into a queued event
# — a short display line for the transcript, the fuller text for the model,
# and whether the model should be asked to respond at all. GS4PB_AGENT_EVENTS
# bounds the cost: "all" (default) sends every event, "checkpoints" only those
# that need a human or a summary, "none" keeps the transcript record only.
plan_emit <- function(ps) {
  # Messages from executors and the runner may or may not end in punctuation.
  dot <- function(s) if (is.null(s) || !nzchar(s)) "" else if (grepl("[.!?]$", s)) s else paste0(s, ".")
  function(event, plan, step = NULL, extra = NULL) {
    mode <- Sys.getenv("GS4PB_AGENT_EVENTS", unset = "all")
    n    <- length(plan$steps)
    display <- switch(event,
      approved   = paste0("\U0001f4cb Plan ", plan$id, " approved — running step 1/", n,
                          " (", plan$steps[[1]]$step_id, ")."),
      step_done  = paste0("✅ Plan ", plan$id, ": step ", step$index, "/", n, " (",
                          step$step_id, ") ", dot(step$message %||% "finished")),
      checkpoint = paste0("⏸ Plan ", plan$id, " paused after step ", step$index, "/", n,
                          " (", step$step_id, ") — review, then Continue or Stop."),
      halted     = paste0("⛔ Plan ", plan$id, " halted: ", dot(plan$reason %||% "stopped")),
      step_failed = paste0("⚠️ Plan ", plan$id, ": step ", step$index, "/", n, " (",
                           step$step_id, ") failed — ", dot(step$message %||% "unknown reason"),
                           " Waiting for a retry decision."),
      retrying   = paste0("\U0001f501 Plan ", plan$id, ": retrying step ", step$index, "/", n, " (",
                          step$step_id, ")", if (!is.null(extra) && nzchar(extra)) paste0(" with ", extra) else "", "."),
      done       = paste0("\U0001f3c1 Plan ", plan$id, " complete: all ", n, " steps finished."),
      cancelled  = paste0("❌ Plan ", plan$id, " cancelled",
                          if (!is.null(plan$reason) && nzchar(plan$reason)) paste0(": ", plan$reason) else "", "."),
      declined   = paste0("❌ Plan ", plan$id, " declined",
                          if (!is.null(plan$reason) && nzchar(plan$reason)) paste0(": ", plan$reason) else "", "."),
      paste0("Plan ", plan$id, ": ", event))
    to_model <- switch(mode,
      none        = FALSE,
      checkpoints = event %in% c("checkpoint", "halted", "done", "declined", "cancelled", "step_failed"),
      TRUE)
    ev <- list(display = display, model_text = plan_event_text(plan, event, step, extra),
               to_model = to_model, kind = event, at = Sys.time())
    ps$agent_events(c(shiny::isolate(ps$agent_events()), list(ev)))
    invisible(ev)
  }
}

# Model selection, provider selection and endpoint reachability all moved to
# ai_module/provider.R: gs4pb_chat_model(), gs4pb_provider_config(),
# gs4pb_make_chat(), gs4pb_endpoint_reachable().
#
# gs4pb_routine_model() and GS4PB_CHAT_MODEL_ROUTINE went with them — deleted
# rather than moved. They described a two-tier cheap/expensive model split that
# was never built: the function was called from nowhere and there was no second
# client to route to. A documented knob that does nothing is worse than no
# knob, so it is gone from the architecture doc too.



# ── Shared chat core ─────────────────────────────────────────────────────────
# chatModuleServer (full-page tab) and floatingChatServer (widget) render the
# same shared conversation into two different shinychat widgets. Everything
# below the UI is identical between them, so it lives here once.
#
# It was previously copy-pasted into both servers, and the copies drifted: the
# tab was migrated to the unified ellmer image path while the float kept calling
# call_claude_multimodal(), a helper that no longer exists anywhere in the
# codebase. Any float-chat turn carrying an image therefore raised "could not
# find function" synchronously inside the input observer — and because that call
# was not wrapped in tryCatch, the widget spun forever with no error shown. That
# needed no image upload to trigger: autoAttachPlot() attaches the ME GP plot
# whenever one is on screen.
#
# Arguments are the only genuinely per-widget things: the module's own `session`
# (for ns() and sendCustomMessage) and its local staged-image reactiveVal.
# `actx` (agent_ctx from agent_tools.R) is needed only for the L2 approval
# flow; without it the widgets still chat, they just cannot approve anything.
# How many app-generated turns in a row before automatic follow-ups pause.
# This is a different scope from the per-request tool budget in agent_tools.R
# and it has to be: the per-request counter resets on every request, and the
# trampoline creates a request per event, so it can never bound the trampoline
# itself.
gs4pb_max_auto_turns <- function() {
  x <- suppressWarnings(as.integer(
    Sys.getenv("GS4PB_CHAT_MAX_AUTO_TURNS", unset = "")))
  if (is.na(x) || x < 1L) 12L else x
}

makeChatCore <- function(session, ps, staged_img, actx = NULL) {

  # Index of the last turn this widget has rendered. Each widget tracks its own,
  # so the sync observer below can append only what the OTHER widget added.
  last_shown <- reactiveVal(0L)

  # append_msg: shiny-chat-append-message (non-chunk).
  #   Creates a fresh bubble even on an empty widget, and reliably re-enables the
  #   input. When turn$image is set, prepends a thumbnail inside the bubble.
  #
  #   Note there is deliberately no chunk-handler counterpart: an earlier
  #   fill_placeholder() using shiny-chat-append-message-chunk existed in both
  #   servers but was never called from either.
  append_msg <- function(turn) {
    display_content <- if (!is.null(turn$image)) {
      paste0(
        '<img class="gs4pb-chat-img" src="data:', turn$image$mime,
        ';base64,', turn$image$b64, '" alt="', turn$image$filename, '">',
        # Say when the app attached the plot rather than the user, so the
        # thumbnail is not mistaken for something they uploaded.
        if (isTRUE(turn$image$auto))
          paste0("\n\n*<small>Attached automatically: the ME prediction plot on screen (",
                 turn$image$filename, ")</small>*")
        else "",
        "\n\n", turn$content
      )
    } else {
      turn$content
    }
    session$sendCustomMessage("shinyChatMessage", list(
      id      = session$ns("chat"),
      handler = "shiny-chat-append-message",
      obj     = list(
        role         = turn$role,
        content      = display_content,
        content_type = "markdown",
        html_deps    = "[]",
        chunk_type   = NULL,
        operation    = NULL
      )
    ))
  }

  # Push a turn onto the shared history and render it here, keeping last_shown in
  # step so this widget's sync observer does not render it a second time.
  push_turn <- function(turn, render = TRUE) {
    new_h <- c(shiny::isolate(ps$chat_history()), list(turn))
    ps$chat_history(new_h)
    last_shown(length(new_h))
    if (render) append_msg(turn)
    invisible(new_h)
  }

  # ── Sync observer: appends turns added by the OTHER module ─────────────────
  observe({
    turns <- ps$chat_history()
    n     <- length(turns)
    ls    <- shiny::isolate(last_shown())
    if (n > ls) {
      for (turn in turns[(ls + 1):n]) append_msg(turn)
      last_shown(n)
    }
  })

  # Clear widget and replay all turns from shared history.
  do_full_replay <- function() {
    turns <- shiny::isolate(ps$chat_history())
    n     <- length(turns)
    last_shown(n)                           # advance first — sync observer stays idle
    shinychat::chat_clear("chat")
    for (turn in turns) append_msg(turn)
  }

  # Failsafe: emit an assistant turn so the spinner placeholder resolves and the
  # input is re-enabled. Returning silently leaves the widget spinning with no
  # explanation.
  emit_error <- function(reason) {
    showNotification(reason, type = "error", duration = 10)
    push_turn(list(role    = "assistant",
                   content = paste0("**AI Assistant unavailable.** ", reason)))
  }

  # ── send_message ───────────────────────────────────────────────────────────
  # Every turn goes through ellmer. An image is included when one is staged by
  # the user, or failing that when the ME GP tab has a plot on screen
  # (autoAttachPlot); the image is also embedded in the user's bubble.
  send_message <- function(user_text) {
    if (!client_ready()) return(invisible(NULL))
    img  <- shiny::isolate(staged_img())
    # Nothing uploaded → attach the ME GP plot the user is looking at, if any,
    # so questions about "this plot" are answered from the actual figure.
    if (is.null(img)) img <- autoAttachPlot(ps)
    push_turn(list(role = "user", content = user_text, image = img),
              render = FALSE)   # browser already drew the user bubble
    staged_img(NULL)            # clear staged image after capture
    dispatch(paste0("User question: ", user_text), img, kind = "user")
  }

  # ── send_event ─────────────────────────────────────────────────────────────
  # An app-originated turn: the user approved or declined a proposal, and the
  # model needs to know so it can continue. `display` is the short line kept in
  # the transcript and rendered in the user's column (the browser drew nothing,
  # so it is rendered here); `model_text` is the fuller instruction the model
  # receives. Nothing is typed into the input box — that would be putting words
  # in the user's mouth.
  send_event <- function(display, model_text, to_model = TRUE) {
    # Recorded before the client check: the decision happened whether or not
    # the model is reachable to comment on it.
    push_turn(list(role = "user", content = display, event = TRUE), render = TRUE)
    if (!isTRUE(to_model)) return(invisible(NULL))
    if (!client_ready()) return(invisible(NULL))
    showNotification("Assistant is responding…", id = session$ns("event_wait"),
                     duration = NULL, type = "message")
    dispatch(model_text, NULL, kind = "event",
             after = function() removeNotification(session$ns("event_wait")))
  }

  client_ready <- function() {
    if (!is.null(ps$chat_client)) return(TRUE)
    reason <- ps$chat_unavailable_reason
    if (is.null(reason) || !nzchar(reason)) reason <- "AI Assistant is not initialised."
    emit_error(reason)
    FALSE
  }

  # ── dispatch ───────────────────────────────────────────────────────────────
  # The one place a request leaves for the model — through a queue, one request
  # in flight at a time.
  #
  # ellmer's Chat is not re-entrant: it appends the user turn, sends the whole
  # history, then appends the reply. Two chat_async() calls overlapping on the
  # same client interleave those appends and corrupt the conversation. Before
  # Phase 5 that needed a user to click Approve while a reply was streaming;
  # with job completions resuming the model on their own (the trampoline) it
  # would be routine. So requests wait their turn here.
  #
  # `body` is the text after the pipeline context; the context is built when
  # the request actually leaves, so a queued item sees the freshest state, not
  # the state at the moment it was queued. Consecutive queued *events* (kind =
  # "event") coalesce into one request — two jobs finishing while the model is
  # busy produce one turn about both, not two turns.
  #
  # The queue lives on ps (shared by both widgets), so the float and the tab
  # cannot each believe the line is free. Each item keeps the closures of the
  # widget that queued it, so its reply renders where the request came from.
  dispatch <- function(body, img = NULL, after = NULL, kind = "user") {
    q <- shiny::isolate(ps$chat_queue)
    if (is.null(q)) {                    # a caller that skipped initSharedChat
      q <- new.env(parent = emptyenv()); q$busy <- FALSE; q$pending <- list()
      q$auto_turns <- 0L
      ps$chat_queue <- q
    }

    # The trampoline is where the loop can actually run away: a plan or
    # approval outcome is re-injected as a synthetic user turn, each of which
    # starts a fresh request with a fresh tool budget. Nothing bounded how many
    # times that could happen — a model that keeps producing events for itself
    # had only the session's lifetime as a limit.
    #
    # A turn the human actually typed always resets the count; only
    # app-generated ones accumulate.
    if (identical(kind, "user")) {
      q$auto_turns <- 0L
    } else {
      lim <- gs4pb_max_auto_turns()
      if ((q$auto_turns %||% 0L) >= lim) {
        push_turn(list(role = "assistant", content = paste0(
          "*Paused automatic follow-ups after ", lim, " app-generated turns in ",
          "a row. Any running plan and its jobs are unaffected, and every event ",
          "is still recorded in the Run Log. Send me a message when you want me ",
          "to pick up again.*")))
        # Running after() matters: it is what clears the "Assistant is
        # responding" notification, which would otherwise stay up for good.
        if (is.function(after)) tryCatch(after(), error = function(e) NULL)
        return(invisible(0L))
      }
      q$auto_turns <- (q$auto_turns %||% 0L) + 1L
    }

    q$pending[[length(q$pending) + 1L]] <- list(
      body = body, img = img, after = after, kind = kind, run = run_request)
    if (!isTRUE(q$busy)) start_next(q)
    invisible(length(q$pending))
  }

  start_next <- function(q) {
    if (!length(q$pending)) { q$busy <- FALSE; return(invisible(NULL)) }
    item <- q$pending[[1]]; q$pending <- q$pending[-1]

    # Coalesce the run of events at the head of the queue into this one.
    if (identical(item$kind, "event")) {
      afters <- list(item$after)
      while (length(q$pending) && identical(q$pending[[1]]$kind, "event")) {
        nxt <- q$pending[[1]]; q$pending <- q$pending[-1]
        item$body <- paste(item$body, nxt$body, sep = "\n\n")
        afters <- c(afters, list(nxt$after))
      }
      item$after <- function() for (f in afters)
        if (is.function(f)) tryCatch(f(), error = function(e) NULL)
    }

    q$busy <- TRUE
    # Whichever widget queued it runs it, with its own push_turn/emit_error.
    # A synchronous failure before the promise exists (say, the context builder
    # erroring) must not leave the line busy forever.
    tryCatch(item$run(item, done = function() start_next(q)),
             error = function(e) {
               message("chat dispatch failed: ", conditionMessage(e))
               start_next(q)
             })
  }

  run_request <- function(item, done) {
    # One request, one tool-call budget. Reset here rather than in dispatch()
    # because a queued item may wait while another request is in flight, and
    # the counter has to belong to the request that is actually running.
    if (!is.null(actx)) gate_turn_reset(actx)

    full <- paste0(buildPipelineContext(ps), "\n\n", item$body)
    img  <- item$img
    after <- item$after
    finish <- function() {
      if (is.function(after)) tryCatch(after(), error = function(e) NULL)
      done()
    }
    on_response <- function(response) {
      push_turn(list(role = "assistant", content = response))
      finish()
    }
    on_error <- function(e) {
      showNotification(paste("AI error:", conditionMessage(e)), type = "error", duration = 8)
      push_turn(list(role    = "assistant",
                     content = paste0("*Error communicating with the AI provider:* ",
                                      conditionMessage(e))))
      finish()
    }

    # One path for text and images alike: ellmer keeps the conversation history,
    # so an image turn no longer resets the conversation.
    # Credential checks fire synchronously inside chat_async (before the promise
    # is constructed), so they bypass %...!%. Wrap in tryCatch.
    fut <- tryCatch(
      if (is.null(img)) ps$chat_client$chat_async(full)
      else              ps$chat_client$chat_async(img_content(img), full),
      error = function(e) {
        emit_error(paste0("Could not start request: ", conditionMessage(e)))
        finish()
        NULL
      }
    )
    if (!is.null(fut)) {
      # Timeout. There was none: a hung request left the widget spinning
      # forever with no way back. Racing against a timer bounds it, and the
      # loser of the race is discarded — whichever settles first wins, and
      # `settled` makes sure only one of them writes a turn.
      settled <- FALSE
      once <- function(f) function(x) {
        if (settled) return(invisible(NULL))
        settled <<- TRUE
        f(x)
      }
      secs <- suppressWarnings(as.numeric(
        Sys.getenv("GS4PB_CHAT_TIMEOUT_SEC", unset = "180")))
      if (is.na(secs) || secs <= 0) secs <- 180

      timeout <- promises::promise(function(resolve, reject) {
        later::later(function() reject(simpleError(paste0(
          "no response after ", round(secs), " seconds. The request may still ",
          "be running; try again, or open the Assistant Model panel to check ",
          "which provider and endpoint are in use."
        ))), delay = secs)
      })

      # promises::then(), not the %...>% / %...!% operators: those use
      # magrittr-style NSE, so `p %...>% once(on_response)` is rewritten to
      # once(value, on_response) and fails with "unused argument". then() takes
      # the handlers as plain arguments, which is what is wanted here.
      promises::then(
        promises::promise_race(fut, timeout),
        onFulfilled = once(on_response),
        onRejected  = once(on_error)
      )
    }
  }

  # ── Approvals (L2) ─────────────────────────────────────────────────────────
  # Renders every pending proposal as a card with real buttons, and acts on the
  # clicks. Each widget server mounts this with its own input/output so the
  # card appears in both places, backed by the single shared store on ps.
  #
  # Cards are Shiny UI, not HTML injected into a chat bubble: shinychat's
  # markdown renderer sanitises what it is given, so a button wired through an
  # onclick inside a message could not be relied on to survive. A renderUI
  # above the input box is ordinary Shiny and behaves.
  #
  # One click input for all cards (`approval_click` = list(id, action)) rather
  # than one observer per card: cards come and go, observers would not.
  decide <- function(id, action, reason = NULL) {
    if (is.null(actx)) {
      showNotification("Approvals are not available in this session.",
                       type = "error", duration = 6)
      return(invisible(NULL))
    }
    store <- shiny::isolate(ps$proposals())
    p     <- prop_get(store, id)
    if (is.null(p)) return(invisible(NULL))

    d <- if (identical(action, "approve")) approve_proposal(p, actx)
         else                              decline_proposal(p, reason)
    if (identical(d$code, "NOT_PENDING")) {
      showNotification(d$message, type = "warning", duration = 5)
      return(invisible(NULL))
    }

    ps$proposals(prop_set(store, id, status = d$status, decided_at = Sys.time(),
                          outcome = d, reason = d$reason))
    if (!is.null(actx$run_log)) {
      kind <- if (identical(action, "approve")) "approved" else "declined"
      rl_append(actx$run_log, kind, proposal_id = id, step = p$step_id,
                status = d$status,
                message = if (identical(action, "approve")) d$message else NULL,
                reason = d$reason, code = d$code, ticket = d$ticket)
    }
    showNotification(d$message, type = if (isTRUE(d$ok)) "message" else "error",
                     duration = 8)

    glyph <- switch(d$status, approved = "✅", declined = "❌",
                    refused = "⛔", failed = "⚠️", "ℹ️")
    send_event(paste0(glyph, " ", d$message), proposal_event_text(p, d))
    invisible(d)
  }

  proposal_card <- function(p) {
    step    <- if (!is.null(actx)) actx$registry[[p$step_id]] else NULL
    changes <- if (!is.null(step) && !is.null(actx$step_ctx))
      tryCatch(proposal_changes(p, step, actx$step_ctx), error = function(e) NULL) else NULL
    ns <- session$ns
    click <- function(action) paste0(
      "Shiny.setInputValue('", ns("approval_click"), "', {id:'", p$id,
      "', action:'", action, "', nonce: Date.now()}, {priority:'event'});")

    tags$div(class = "gs4pb-approval panel panel-warning",
      tags$div(class = "panel-heading",
        icon("clipboard-check"),
        tags$strong(paste0(" ", p$id, " · Run ", p$step_title)),
        tags$span(class = "pull-right small",
                  paste0(if (!is.null(p$cost_minutes) && p$cost_minutes > 0)
                           paste0("~", p$cost_minutes, " min · ") else "",
                         p$class))
      ),
      tags$div(class = "panel-body",
        if (!is.null(changes) && nrow(changes)) {
          tags$table(class = "table table-condensed gs4pb-approval-table",
            tags$thead(tags$tr(tags$th("Parameter"), tags$th("On screen"),
                               tags$th("Proposed"))),
            tags$tbody(lapply(seq_len(nrow(changes)), function(i)
              tags$tr(tags$td(tags$code(changes$param[i])),
                      tags$td(changes$current[i]),
                      tags$td(tags$strong(changes$proposed[i]))))))
        } else {
          tags$p(class = "small text-muted",
                 "Runs with the parameters currently on screen.")
        },
        tags$div(class = "gs4pb-approval-actions",
          textInput(ns(paste0("approval_reason_", p$id)), label = NULL,
                    placeholder = "Note to the assistant (optional)", width = "100%"),
          tags$button("Approve & run", class = "btn btn-success btn-sm",
                      onclick = click("approve")),
          tags$button("Decline", class = "btn btn-default btn-sm",
                      onclick = click("decline"))
        )
      )
    )
  }

  # ── Plans (L3) ─────────────────────────────────────────────────────────────
  # One card with three faces: a pending plan to approve (with per-step
  # "pause after" toggles the user can flip first), a live plan's progress
  # (Cancel), and a paused plan's checkpoint (Continue / Stop). A finished plan
  # stays visible until dismissed so the outcome is seen.
  plan_click <- function(action, id, extra = "") paste0(
    "Shiny.setInputValue('", session$ns("approval_click"), "', {id:'", id,
    "', action:'", action, "', extra:'", extra, "', nonce: Date.now()}, {priority:'event'});")

  plan_card <- function(p) {
    if (is.null(p) || isTRUE(p$dismissed)) return(NULL)
    n     <- length(p$steps)
    total <- plan_total_minutes(p)
    face  <- if (identical(p$status, "pending")) "pending" else
             if (plan_is_live(p)) "live" else "final"
    status_cls <- switch(p$status, pending = "panel-warning", running = "panel-info",
                         paused = "panel-primary", retry_pending = "panel-warning",
                         done = "panel-success", "panel-danger")

    step_rows <- lapply(p$steps, function(s) {
      glyph <- switch(s$status, done = "✓", running = "▶", failed = "✗", "·")
      is_cur <- identical(s$index, p$current) && plan_is_live(p)
      tags$tr(class = if (is_cur) "gs4pb-plan-current" else NULL,
        tags$td(glyph, " ", s$index),
        tags$td(tags$strong(s$title %||% s$step_id),
                if (length(s$overrides)) tags$div(class = "small text-muted",
                                                  rl_format_params(s$overrides))),
        tags$td(class = "text-right", if ((s$cost_minutes %||% 0) > 0) paste0("~", s$cost_minutes, " min")),
        tags$td(
          if (identical(face, "pending"))
            tags$input(type = "checkbox", title = "Pause for review after this step",
                       checked = if (isTRUE(s$checkpoint_after)) "checked" else NULL,
                       onclick = plan_click("plan_toggle", p$id, s$index))
          else if (isTRUE(s$checkpoint_after)) tags$span(class = "small text-muted", "⏸")
        )
      )
    })

    tags$div(class = paste("gs4pb-approval gs4pb-plan panel", status_cls),
      tags$div(class = "panel-heading",
        icon("list-check"),
        tags$strong(paste0(" ", p$id, " · Plan: ", p$goal)),
        tags$span(class = "pull-right small",
                  paste0(n, " steps · ~", total, " min · ", p$status))
      ),
      tags$div(class = "panel-body",
        tags$table(class = "table table-condensed gs4pb-approval-table",
          tags$thead(tags$tr(tags$th("#"), tags$th("Step"), tags$th(""),
                             tags$th(if (identical(face, "pending")) "Pause after" else ""))),
          tags$tbody(step_rows)),
        if (identical(p$status, "halted"))
          tags$p(class = "text-danger small", tags$strong("Halted: "), p$reason),
        if (identical(p$status, "paused"))
          tags$p(class = "small", "Paused for your review. Continue with the next step, or stop here."),
        if (identical(p$status, "retry_pending"))
          tags$p(class = "text-warning small", tags$strong("Step failed: "), p$reason,
                 " The assistant may retry it with adjusted parameters; you can retry it unchanged, or stop."),
        tags$div(class = "gs4pb-approval-actions",
          switch(face,
            pending = tagList(
              textInput(session$ns(paste0("approval_reason_", p$id)), label = NULL,
                        placeholder = "Note to the assistant (optional)", width = "100%"),
              tags$button("Approve plan", class = "btn btn-success btn-sm",
                          onclick = plan_click("plan_approve", p$id)),
              tags$button("Decline", class = "btn btn-default btn-sm",
                          onclick = plan_click("plan_decline", p$id))),
            live = tagList(
              if (identical(p$status, "paused"))
                tags$button("Continue", class = "btn btn-primary btn-sm",
                            onclick = plan_click("plan_continue", p$id)),
              if (identical(p$status, "retry_pending"))
                tags$button("Retry as-is", class = "btn btn-warning btn-sm",
                            onclick = plan_click("plan_retry", p$id)),
              tags$button(if (p$status %in% c("paused", "retry_pending")) "Stop here" else "Cancel plan",
                          class = "btn btn-danger btn-sm",
                          onclick = plan_click("plan_cancel", p$id))),
            final = tags$button("Dismiss", class = "btn btn-default btn-xs",
                                onclick = plan_click("plan_dismiss", p$id))
          )
        )
      )
    )
  }

  plan_decide <- function(id, action, extra = NULL, reason = NULL) {
    p <- shiny::isolate(ps$plan())
    if (is.null(p) || !identical(p$id, id)) return(invisible(NULL))
    if (is.null(actx) || is.null(actx$runner)) {
      showNotification("Plans are not available in this session.", type = "error", duration = 6)
      return(invisible(NULL))
    }
    r <- actx$runner
    switch(action,
      plan_toggle = {
        i <- suppressWarnings(as.integer(extra))
        if (!is.na(i) && identical(p$status, "pending")) ps$plan(plan_toggle_checkpoint(p, i))
      },
      plan_approve = {
        res <- pr_start(r, p)
        if (!isTRUE(res$ok)) showNotification(res$message, type = "error", duration = 8)
      },
      plan_decline = {
        p <- plan_decline(p, reason); ps$plan(p)
        if (!is.null(actx$run_log))
          rl_append(actx$run_log, "plan_declined", plan_id = p$id, goal = p$goal, reason = reason)
        plan_emit(ps)("declined", p)
      },
      plan_continue = {
        res <- pr_continue(r)
        if (!isTRUE(res$ok)) showNotification(res$message, type = "warning", duration = 6)
      },
      plan_retry = {
        res <- pr_retry(r, list(), by = "user")
        if (!isTRUE(res$ok)) showNotification(res$message, type = "warning", duration = 6)
      },
      plan_cancel = {
        res <- pr_cancel(r, reason, cancel_job = actx$cancel_job)
        if (!isTRUE(res$ok)) showNotification(res$message, type = "warning", duration = 6)
      },
      plan_dismiss = ps$plan(plan_set(p, dismissed = TRUE)),
      NULL)
    invisible(NULL)
  }

  mount_approvals <- function(input, output, out_id = "approvals") {
    output[[out_id]] <- renderUI({
      pend  <- prop_pending(ps$proposals())
      cards <- lapply(unname(pend), proposal_card)
      pc    <- if (is.function(ps$plan)) plan_card(ps$plan()) else NULL
      if (!length(cards) && is.null(pc)) return(NULL)
      tagList(pc, cards)
    })
    observeEvent(input$approval_click, {
      ev <- input$approval_click
      req(is.list(ev), !is.null(ev$id), !is.null(ev$action))
      reason <- input[[paste0("approval_reason_", ev$id)]]
      if (!is.null(reason) && !nzchar(trimws(reason))) reason <- NULL
      if (startsWith(ev$action, "plan_")) plan_decide(ev$id, ev$action, ev$extra, reason)
      else decide(ev$id, ev$action, reason)
    })
    invisible(NULL)
  }

  # ── Event drain ────────────────────────────────────────────────────────────
  # Runner / job events land on ps$agent_events (see plan_emit). Exactly one
  # widget should mount this — the full-page tab does — or every event would be
  # spoken twice. Each event becomes a transcript turn and, when to_model is
  # set, a request; the dispatch queue coalesces bursts.
  mount_events <- function() {
    observeEvent(ps$agent_events(), {
      evs <- ps$agent_events()
      if (!length(evs)) return()
      ps$agent_events(list())
      # Events drained together (a sync step finishing in the same flush as
      # the approval, say) become one request, not one reply each: every
      # display line goes into the transcript, the model texts are joined.
      for (ev in evs) {
        showNotification(ev$display, type = if (ev$kind %in% c("halted", "cancelled")) "error"
                                            else if (identical(ev$kind, "checkpoint")) "warning"
                                            else "message", duration = 8)
        push_turn(list(role = "user", content = ev$display, event = TRUE), render = TRUE)
      }
      to_model <- Filter(function(ev) isTRUE(ev$to_model), evs)
      if (length(to_model) && client_ready()) {
        showNotification("Assistant is responding…", id = session$ns("event_wait"),
                         duration = NULL, type = "message")
        dispatch(paste(vapply(to_model, `[[`, "", "model_text"), collapse = "\n\n"),
                 NULL, kind = "event",
                 after = function() removeNotification(session$ns("event_wait")))
      }
    }, ignoreNULL = TRUE)
    invisible(NULL)
  }

  list(
    append_msg      = append_msg,
    push_turn       = push_turn,
    do_full_replay  = do_full_replay,
    emit_error      = emit_error,
    send_message    = send_message,
    send_event      = send_event,
    decide          = decide,
    plan_decide     = plan_decide,
    mount_approvals = mount_approvals,
    mount_events    = mount_events,
    last_shown      = last_shown
  )
}

# Styles for the approval cards and the run-log table; included by both chat
# UIs so the harness (which has none of app.R's CSS) renders them too.
gs4pb_agent_css <- function() tags$style(HTML("
  .gs4pb-approval { margin: 6px 0 4px 0; }
  .gs4pb-approval .panel-heading { padding: 6px 10px; font-size: 13px; }
  .gs4pb-approval .panel-body { padding: 8px 10px; }
  .gs4pb-approval-table { margin-bottom: 6px; }
  .gs4pb-approval-table th, .gs4pb-approval-table td {
    padding: 2px 6px !important; font-size: 12px; }
  .gs4pb-approval-actions { display: flex; gap: 6px; align-items: center; }
  .gs4pb-approval-actions .form-group { margin: 0; flex: 1; }
  .gs4pb-approval-actions input { height: 28px; font-size: 12px; }
  .gs4pb-float-approvals { max-height: 220px; overflow-y: auto; padding: 0 6px; }
  .gs4pb-plan-current td { background: #fff8e1; }
  .gs4pb-plan .panel-heading strong { font-weight: 600; }
  .gs4pb-runlog table { font-size: 11px; margin-bottom: 4px; }
  .gs4pb-runlog td, .gs4pb-runlog th { padding: 2px 4px !important; }
"))


# ── Assistant page styling ───────────────────────────────────────────────────
# Scoped to this page's own classes and to #shiny-tab-ai_chat so nothing here
# reaches the pipeline tabs, which keep the app's existing look. The panels are
# black and dark grey; the remaining accents inside them use the dashboard's
# own palette (#3c8dbc primary, #00a65a success, #f39c12 warning).
gs4pb_assistant_css <- function() tags$style(HTML("
  /* Panel headers. shinydashboard colours a box by its status, and the only
     two statuses on this page that are not already black were success (green,
     the chat) and warning (orange, the autonomy selector). Both are restated
     here in black and dark grey.

     Everything is scoped to #shiny-tab-ai_chat because success and warning
     boxes are used elsewhere in the app, where the dashboard's own colours
     still apply. The black matches .box.box-primary, which app.R already
     overrides to black, so the four panels in this column now read as one set. */
  #shiny-tab-ai_chat .box.box-success { border-top-color: #000 !important; }
  #shiny-tab-ai_chat .box.box-success > .box-header {
    background-color: #000 !important;
    color: #fff !important;
    border-bottom: 2px solid #4a5055;
  }
  #shiny-tab-ai_chat .box.box-warning { border-top-color: #3d4347 !important; }
  #shiny-tab-ai_chat .box.box-warning > .box-header {
    background-color: #3d4347 !important;
    color: #fff !important;
    border-bottom: 2px solid #5a6166;
  }
  /* The collapse/expand control has to stay legible on a dark header. */
  #shiny-tab-ai_chat .box.box-success > .box-header .btn-box-tool,
  #shiny-tab-ai_chat .box.box-warning > .box-header .btn-box-tool {
    color: #cfd4d8 !important;
  }
  #shiny-tab-ai_chat .box.box-success > .box-header .btn-box-tool:hover,
  #shiny-tab-ai_chat .box.box-warning > .box-header .btn-box-tool:hover {
    color: #fff !important;
  }

  /* Opening banner */
  .gs4pb-intro {
    display: flex; gap: 18px; align-items: stretch;
    background: linear-gradient(135deg, #f4f8fb 0%, #eef4f8 100%);
    border: 1px solid #d6e4ee; border-left: 4px solid #3c8dbc;
    border-radius: 4px; padding: 14px 18px; margin-bottom: 14px;
  }
  .gs4pb-intro-main { flex: 1 1 auto; min-width: 0; }
  .gs4pb-intro-main h3 {
    margin: 0 0 6px 0; font-size: 18px; font-weight: 600; color: #2c5282;
  }
  .gs4pb-intro-main p { margin: 0 0 6px 0; font-size: 13px; color: #44515c; line-height: 1.55; }
  .gs4pb-intro-steps { font-size: 12.5px !important; color: #2c5282 !important; }
  .gs4pb-intro-arrow { color: #8aa7bb; margin: 0 7px; }
  .gs4pb-intro-side {
    flex: 0 0 150px; display: flex; flex-direction: column;
    justify-content: center; align-items: stretch; gap: 8px;
    border-left: 1px solid #d6e4ee; padding-left: 16px;
  }
  .gs4pb-intro-level { text-align: center; line-height: 1.2; }
  .gs4pb-intro-level > span {
    display: block; font-size: 22px; font-weight: 700; color: #3c8dbc;
  }
  .gs4pb-intro-level > small { display: block; color: #6c7a86; font-size: 11px; }
  .gs4pb-intro-btn { white-space: normal; }

  /* Autonomy ladder */
  .gs4pb-ladder { margin: 8px 0 4px 0; }
  .gs4pb-rung {
    display: flex; gap: 8px; align-items: flex-start;
    padding: 5px 7px; border-radius: 3px; border-left: 3px solid transparent;
    opacity: 0.62;
  }
  .gs4pb-rung + .gs4pb-rung { margin-top: 2px; }
  .gs4pb-rung-on {
    opacity: 1; background: #fdf6e6; border-left-color: #f39c12;
  }
  .gs4pb-rung-tag {
    flex: 0 0 26px; font-weight: 700; font-size: 12px; color: #8a7a5c;
    padding-top: 1px;
  }
  .gs4pb-rung-on .gs4pb-rung-tag { color: #c87f0a; }
  .gs4pb-rung-body { flex: 1 1 auto; min-width: 0; }
  .gs4pb-rung-title { font-size: 12.5px; font-weight: 600; color: #3b4651; }
  .gs4pb-rung-desc { font-size: 11px; color: #6c7a86; line-height: 1.45; }
  /* Only the level in force needs its full explanation on screen. */
  .gs4pb-rung:not(.gs4pb-rung-on) .gs4pb-rung-desc { display: none; }
  .gs4pb-autonomy-hint {
    margin: 8px 0 0 0; font-size: 11.5px; color: #6c7a86; line-height: 1.5;
    border-top: 1px solid #eee; padding-top: 7px;
  }

  /* Before Planning checklist */
  .gs4pb-setup-row {
    display: flex; align-items: baseline; gap: 7px;
    font-size: 12.5px; padding: 3px 0;
  }
  .gs4pb-setup-mark { flex: 0 0 14px; }
  .gs4pb-setup-ok   .gs4pb-setup-mark { color: #00a65a; }
  .gs4pb-setup-todo .gs4pb-setup-mark { color: #c6ccd2; }
  .gs4pb-setup-label { flex: 0 0 auto; color: #3b4651; font-weight: 600; }
  .gs4pb-setup-value {
    flex: 1 1 auto; min-width: 0; text-align: right;
    overflow: hidden; text-overflow: ellipsis; white-space: nowrap;
  }
  .gs4pb-setup-ok   .gs4pb-setup-value { color: #2c5282; }
  .gs4pb-setup-todo .gs4pb-setup-value { color: #a0a8af; font-style: italic; }
  .gs4pb-setup-ready {
    margin: 8px 0 6px 0; font-size: 11.5px; color: #2b7a4b; line-height: 1.5;
  }
  .gs4pb-setup-hint {
    margin: 8px 0 6px 0; font-size: 11.5px; color: #6c7a86; line-height: 1.5;
  }
  .gs4pb-setup-link { font-size: 12.5px; }
  .gs4pb-setup-links { display: flex; gap: 14px; flex-wrap: wrap; }
  .gs4pb-credits { font-size: 12px; color: #6c7a86; margin: 2px 0; }
  .gs4pb-have-results { margin-bottom: 2px; }

  /* The Troubleshooting grouping in the sidebar at L3/L4.
     AdminLTE's own .sidebar-menu > li.header clips its text with nowrap +
     ellipsis, which cut the second line off, hence the overrides. */
  .gs4pb-ts-header {
    display: none;
    padding: 13px 15px 5px 15px !important;
    border-top: 1px solid #39434d; margin-top: 6px;
    white-space: normal !important; overflow: visible !important;
    text-overflow: clip !important;
  }
  .gs4pb-ts-header .gs4pb-ts-title {
    display: block; color: #8c9aa6; font-size: 10.5px; font-weight: 700;
    letter-spacing: 0.08em; text-transform: uppercase; line-height: 1.3;
  }
  .gs4pb-ts-header .gs4pb-ts-sub {
    display: block; color: #6b7883; font-size: 10px;
    font-style: italic; line-height: 1.35; margin-top: 1px;
  }
  .gs4pb-ts-grouped > a {
    padding-left: 24px !important;
    border-left: 2px solid #4b5560;
  }

  @media (max-width: 991px) {
    .gs4pb-intro { flex-direction: column; }
    .gs4pb-intro-side {
      flex: 0 0 auto; border-left: none; padding-left: 0;
      border-top: 1px solid #d6e4ee; padding-top: 10px;
      flex-direction: row; justify-content: space-between; align-items: center;
    }
  }
"))


# ── Full-page AI Assistant tab ────────────────────────────────────────────────

chatModuleUI <- function(id) {
  ns <- NS(id)
  tagList(
    gs4pb_assistant_css(),
    # The landing page of the agentic build. Two things have to be obvious on
    # arrival: how much the assistant is allowed to do, and that it needs a
    # workflow and an output directory before it can plan anything. Hence the
    # banner above the two columns rather than a line of help text inside one.
    uiOutput(ns("intro_banner")),
    fluidRow(
      column(4,
        box(
          width = 12, title = "Assistant Autonomy",
          solidHeader = TRUE, status = "warning",
          selectInput(
            ns("autonomy_level"), label = NULL,
            choices  = setNames(GS4PB_AUTONOMY_LEVELS,
                                unname(GS4PB_AUTONOMY_LABELS[GS4PB_AUTONOMY_LEVELS])),
            selected = "L1", width = "100%"
          ),
          # The whole ladder, not just the level in force: the point the user
          # needs is what the next rung would add, and a one-line description of
          # the current level alone never conveyed that.
          uiOutput(ns("autonomy_ladder")),
          uiOutput(ns("autonomy_note"))
        ),
        box(
          width = 12, title = "Before Planning",
          solidHeader = TRUE, status = "primary",
          uiOutput(ns("setup_card"))
        ),
        box(
          width = 12, title = "Pipeline Status",
          solidHeader = TRUE, status = "primary", collapsible = TRUE,
          uiOutput(ns("status_card"))
        ),
        # Which model is answering, on whose account, at which endpoint.
        # Collapsed by default: a breeder never needs it, and whoever deployed
        # the container needs it exactly once, on the first boot. It is also
        # the only place that says whether the key was found — deliberately
        # separate from "Before Planning", which lists things the user can act
        # on.
        box(
          width = 12, title = "Assistant Model",
          solidHeader = TRUE, status = "info",
          collapsible = TRUE, collapsed = TRUE,
          uiOutput(ns("provider_card"))
        ),
        # What the assistant and the user actually did this session — the
        # answer to "what just ran?" without scrolling the transcript.
        box(
          width = 12, title = "Run Log",
          solidHeader = TRUE, status = "info", collapsible = TRUE,
          tags$div(class = "gs4pb-runlog", tableOutput(ns("run_log_table"))),
          actionButton(ns("export_log"), icon("file-export"),
                       label = "Export run log", class = "btn-xs btn-default")
        )
      ),
      column(8,
        box(
          # No provider in the title: a box title is static UI, and the
          # provider is now a runtime setting. It is reported, live, in the
          # Assistant Model panel instead.
          width = 12, title = "GS4PB Agentic AI Assistant",
          solidHeader = TRUE, status = "success",
          shinychat::chat_ui(ns("chat"), height = "560px"),
          # L2 proposals awaiting a decision (empty when there are none)
          gs4pb_agent_css(),
          uiOutput(ns("approvals")),
          # ── Image upload strip ──────────────────────────────────────────
          tags$div(
            style = "display:flex; align-items:flex-start; gap:6px; margin-top:4px;",
            tags$div(
              class = "gs4pb-img-upload",
              fileInput(ns("chat_img_upload"), label = NULL,
                        accept      = c("image/png","image/jpeg","image/gif","image/webp"),
                        buttonLabel = tagList(icon("image"), " Attach image"),
                        placeholder = "No file selected")
            ),
            uiOutput(ns("chat_img_preview"))
          ),
          # The per-result shortcut buttons are gone. They were a menu of
          # questions to pick from, which is the wrong shape for a build whose
          # premise is that the user says what they want in their own words and
          # the assistant plans it.
          hr(),
          tags$div(style = "display:flex; gap:6px; align-items:center;",
            actionButton(ns("export_md"),   icon("file-alt"),
                         label = "Export as MD",
                         class = "btn-sm btn-default"),
            actionButton(ns("export_html"), icon("file-code"),
                         label = "Export as HTML",
                         class = "btn-sm btn-default")
          ),
          # Rendered, not static. The one claim here that must never be stale
          # is where the data goes, and that is now a runtime setting.
          uiOutput(ns("privacy_note"))
        )
      )
    )
  )
}

chatModuleServer <- function(id, ps, active_tab = reactive(NULL), actx = NULL) {
  moduleServer(id, function(input, output, session) {

    # ── Staged image reactive ────────────────────────────────────────────────
    staged_img <- reactiveVal(NULL)   # NULL or list(mime, b64, filename)

    observeEvent(input$chat_img_upload, {
      req(input$chat_img_upload)
      f    <- input$chat_img_upload
      mime <- mime_from_ext(f$datapath)
      # Refuse rather than guess a type — see mime_from_ext().
      if (is.null(mime)) {
        showNotification(
          paste0("Could not attach ", f$name,
                 ": only PNG, JPEG, GIF and WebP images are supported."),
          type = "warning", duration = 8)
        return(invisible(NULL))
      }
      b64  <- base64enc::base64encode(f$datapath)
      staged_img(list(mime = mime, b64 = b64, filename = f$name))
    })

    observeEvent(input$chat_img_clear, { staged_img(NULL) })

    output$chat_img_preview <- renderUI({
      img <- staged_img()
      req(!is.null(img))
      tags$div(
        class = "gs4pb-img-preview",
        tags$img(src = paste0("data:", img$mime, ";base64,", img$b64)),
        tags$span(img$filename, class = "gs4pb-img-fname"),
        tags$button("×", id = session$ns("chat_img_clear"),
                    class = "gs4pb-img-clear",
                    onclick = paste0("Shiny.setInputValue('", session$ns("chat_img_clear"), "', Math.random());"))
      )
    })

    # ── Shared chat core ─────────────────────────────────────────────────────
    # Conversation state, rendering and dispatch are identical in both chat
    # widgets and live in makeChatCore(). Aliased locally so the observers
    # below read the same as they did when the code was inline.
    core           <- makeChatCore(session, ps, staged_img, actx)
    do_full_replay <- core$do_full_replay
    send_message   <- core$send_message
    core$mount_approvals(input, output)
    core$mount_events()                 # this widget only: see mount_events()

    # ── Autonomy level ────────────────────────────────────────────────────────
    # Announced in the transcript rather than changed silently, so the record
    # always shows what the assistant was permitted to do at each point.
    observeEvent(input$autonomy_level, {
      lvl  <- input$autonomy_level
      if (!lvl %in% GS4PB_AUTONOMY_LEVELS) return()
      prev <- ps$autonomy_level
      if (identical(lvl, prev)) return()
      ps$autonomy_level <- lvl
      ps$last_updated   <- Sys.time()
      if (!is.null(ps$run_log))
        rl_append(ps$run_log, "level_change", from = prev, to = lvl)
      core$push_turn(list(
        role    = "assistant",
        content = paste0("*Autonomy set to **", GS4PB_AUTONOMY_LABELS[[lvl]],
                         "**. ", GS4PB_AUTONOMY_DESCRIPTIONS[[lvl]], "*")
      ))
    }, ignoreInit = TRUE)

    # ── Run log ───────────────────────────────────────────────────────────────
    output$run_log_table <- renderTable({
      if (!is.null(ps$run_log_tick)) ps$run_log_tick()
      log <- ps$run_log
      if (is.null(log) || rl_length(log) == 0)
        return(data.frame(what = "Nothing yet.", stringsAsFactors = FALSE))
      df <- rl_as_df(log, n = 15)
      df[rev(seq_len(nrow(df))), c("time", "kind", "what")]   # newest first
    }, striped = TRUE, spacing = "xs", width = "100%", rownames = FALSE,
       colnames = TRUE)

    observeEvent(input$export_log, {
      out_dir <- ps$output_dir
      if (is.null(out_dir) || !nzchar(out_dir) || !dir.exists(out_dir)) {
        showNotification("Set an output directory first (Home tab).",
                         type = "warning", duration = 5)
        return()
      }
      if (is.null(ps$run_log) || rl_length(ps$run_log) == 0) {
        showNotification("The run log is empty.", type = "warning", duration = 4)
        return()
      }
      path <- file.path(out_dir, paste0("gs4pb_run_log_",
                                        format(Sys.time(), "%Y%m%d_%H%M%S"), ".md"))
      tryCatch({
        rl_export(ps$run_log, path, output_dir = out_dir,
                  autonomy_level = ps$autonomy_level)
        showNotification(paste0("Run log saved: ", basename(path)),
                         type = "message", duration = 6)
      }, error = function(e)
        showNotification(paste("Could not save the run log:", conditionMessage(e)),
                         type = "error", duration = 8))
    })

    # Which model is answering, on whose account, at which endpoint. Rows come
    # from gs4pb_provider_status() in provider.R, which returns plain data and
    # has no access to a key value — see the note there.
    output$provider_card <- renderUI({
      cfg <- ps$chat_provider %||% gs4pb_provider_config()
      rows <- gs4pb_provider_status(cfg, ps$chat_probe, ps$agent_prompt_ok)

      tagList(
        lapply(rows, function(r) tags$div(
          class = paste("gs4pb-setup-row",
                        if (isTRUE(r$ok)) "gs4pb-setup-ok" else "gs4pb-setup-todo"),
          tags$span(class = "gs4pb-setup-mark",
                    if (isTRUE(r$ok)) icon("check-circle") else icon("circle", class = "far")),
          tags$span(class = "gs4pb-setup-label", r$label),
          tags$span(class = "gs4pb-setup-value", r$value)
        )),
        if (!isTRUE(cfg$ok))
          tags$p(class = "gs4pb-setup-hint", cfg$reason),
        # Settings that were set but will have no effect. Silence here is how
        # a deployer loses an afternoon.
        lapply(cfg$warnings, function(w)
          tags$p(class = "gs4pb-setup-hint",
                 tags$small(class = "text-warning", icon("exclamation-triangle"), " ", w))),
        tags$p(class = "gs4pb-setup-hint",
               tags$small("Set with GS4PB_CHAT_PROVIDER, GS4PB_CHAT_MODEL and ",
                          "GS4PB_CHAT_BASE_URL at run time. See .env.example."))
      )
    })

    # What leaves this app, and where it goes. Rendered rather than static
    # because the destination is now a deployment setting: the old text named
    # Anthropic's training policy, which is a claim we cannot make on behalf of
    # whichever provider someone else configures.
    output$privacy_note <- renderUI({
      cfg <- ps$chat_provider %||% gs4pb_provider_config()
      dest <- if (!is.na(cfg$endpoint))
        paste0(cfg$label, " (", cfg$endpoint, ")") else cfg$label

      tags$div(
        style = paste("margin-top:12px; padding:8px 12px; background-color:#f8f9fa;",
                      "border-left:3px solid #adb5bd; border-radius:3px;"),
        tags$p(
          style = "margin:0; font-size:11px; color:#6c757d; line-height:1.6;",
          icon("shield-alt", style = "margin-right:4px;"),
          tags$strong("Data Privacy: "),
          "Your uploaded files (VCF, phenotype, coordinates) ",
          tags$strong("never leave this app."),
          " Each turn sends the configured AI provider: pipeline summary",
          " statistics (e.g. sample counts, marker counts, CV accuracy), your",
          " chat messages, the assistant's own instructions and tool",
          " definitions, and — if you ask about a plot, or have one open on",
          " the ME GP tab — that plot as an image. Nothing else.",
          tags$br(),
          "Currently configured: ", tags$strong(dest), ". ",
          if (isTRUE(cfg$local_endpoint))
            tags$span(style = "color:#2d7a4f;",
                      "That endpoint is on your own network, so nothing is sent",
                      " to a third party.")
          else
            tags$span("How that provider stores, retains or trains on what it",
                      " receives is governed by its own terms; this app makes no",
                      " claim about it. If your data must not leave your network,",
                      " configure a local provider (ollama, vllm, or",
                      " openai_compatible pointed at your own endpoint).")
        )
      )
    })

    output$autonomy_note <- renderUI({
      lvl <- ps$autonomy_level %||% "L1"
      # Was gs4pb_api_reachable() — a blocking HTTP GET of up to five seconds,
      # on the Shiny main thread, inside renderUI. It re-ran on every autonomy
      # change, so on a compute node with no outbound internet (the very case
      # it was written for) it stalled the UI for five seconds each time.
      # The endpoint probe now runs once at startup and is reported in the
      # Assistant Model panel; what belongs here is the instant, local check.
      reason <- ps$chat_unavailable_reason
      tagList(
        if (lvl %in% c("L3", "L4"))
          tags$p(class = "gs4pb-autonomy-hint",
                 icon("tasks"),
                 " At this level the pipeline tabs move under",
                 tags$strong(" TROUBLESHOOTING"),
                 " in the sidebar. You do not need them — they are there to",
                 " see what was done.")
        else
          tags$p(class = "gs4pb-autonomy-hint",
                 icon("hand-pointer"),
                 " At this level you drive the pipeline tabs yourself. Raise the",
                 " level to L3 to have a plan drafted and run for you."),
        if (!is.null(reason) && nzchar(reason) && is.null(ps$chat_client))
          tags$p(tags$small(class = "text-danger",
                            tags$strong("Assistant unavailable: "), reason))
      )
    })

    # ── The autonomy ladder ───────────────────────────────────────────────────
    # All five rungs at once, with the one in force marked. A single sentence
    # about the current level never answered the question the user actually has,
    # which is what changes if they move up or down.
    output$autonomy_ladder <- renderUI({
      cur <- ps$autonomy_level %||% "L1"
      tags$div(
        class = "gs4pb-ladder",
        lapply(GS4PB_AUTONOMY_LEVELS, function(lvl) {
          active <- identical(lvl, cur)
          tags$div(
            class = paste("gs4pb-rung", if (active) "gs4pb-rung-on" else ""),
            tags$div(class = "gs4pb-rung-tag", lvl),
            tags$div(
              class = "gs4pb-rung-body",
              tags$div(class = "gs4pb-rung-title",
                       sub("^L[0-9] - ", "", GS4PB_AUTONOMY_LABELS[[lvl]])),
              tags$div(class = "gs4pb-rung-desc",
                       GS4PB_AUTONOMY_DESCRIPTIONS[[lvl]])
            )
          )
        })
      )
    })

    # ── What the assistant needs before it can plan ───────────────────────────
    # All three live on other tabs, so this is both the readout and the way to
    # get there. Without it the assistant's "choose a workflow first" was a dead
    # end: nothing on this page said where.
    output$setup_card <- renderUI({
      wf      <- ps$workflow_selected
      out_dir <- ps$output_dir
      wf_ok   <- !is.null(wf) && nzchar(wf)
      dir_ok  <- !is.null(out_dir) && nzchar(out_dir)
      # The genotype upload is the third prerequisite and the only one the
      # assistant can never do itself, so it belongs on the same checklist.
      vcf_ok  <- !is.null(ps$vcf_stats)

      row <- function(ok, label, value) tags$div(
        class = paste("gs4pb-setup-row", if (ok) "gs4pb-setup-ok" else "gs4pb-setup-todo"),
        tags$span(class = "gs4pb-setup-mark",
                  if (ok) icon("check-circle") else icon("circle", class = "far")),
        tags$span(class = "gs4pb-setup-label", label),
        tags$span(class = "gs4pb-setup-value", value)
      )

      tagList(
        row(wf_ok, "Workflow",
            if (wf_ok) switch(wf, SE = "Single-Environment", ME = "Multi-Environment", wf)
            else "not chosen"),
        row(dir_ok, "Output directory",
            if (dir_ok) basename(out_dir) else "not set"),
        row(vcf_ok, "Genotypes", if (vcf_ok) "loaded" else "not uploaded"),
        if (wf_ok && dir_ok && vcf_ok)
          tags$p(class = "gs4pb-setup-ready",
                 "Ready. Tell the assistant what you want to analyse and ask it",
                 " to plan the run.")
        else
          tags$p(class = "gs4pb-setup-hint",
                 "The assistant needs all three before it can plan a run."),
        tags$div(
          class = "gs4pb-setup-links",
          actionLink(session$ns("open_setup"),
                     label = tagList(icon("home"), " Home"),
                     class = "gs4pb-setup-link"),
          actionLink(session$ns("open_upload"),
                     label = tagList(icon("upload"), " Upload Data"),
                     class = "gs4pb-setup-link")
        )
      )
    })

    observeEvent(input$open_setup, { ps$goto_setup(Sys.time()) })
    # Reuses the existing nav queue rather than a second one: app.R already
    # applies a tab name from here with its own session handle.
    observeEvent(input$open_upload,
                 { ps$nav_request(list(tab = "loadGeno", at = Sys.time())) })

    # ── The opening banner ────────────────────────────────────────────────────
    # Shown until the user has set up and started talking, then it stops taking
    # space. This is the only place that explains what the assistant is for, so
    # it says it in two lines rather than a paragraph nobody reads.
    output$intro_banner <- renderUI({
      # Deliberately a reactive read, not isolate(): the banner has to retire
      # itself once the conversation is under way.
      turns <- tryCatch(length(ps$chat_history()), error = function(e) 0L)
      cur   <- ps$autonomy_level %||% "L1"
      if (turns > 4L) return(NULL)
      tags$div(
        class = "gs4pb-intro",
        tags$div(
          class = "gs4pb-intro-main",
          tags$h3(icon("robot"), " Plan your analysis with the assistant"),
          tags$p("Say what you are trying to find out — which lines to advance,",
                 " how well a trait predicts, whether genotype-by-environment",
                 " effects matter — and the assistant drafts the pipeline steps",
                 " for it. You approve the plan once; it runs the steps, reports",
                 " each one, and stops at anything it did not expect."),
          tags$p(class = "gs4pb-intro-steps",
                 tags$strong("1."), " Home: workflow and output directory",
                 tags$span(class = "gs4pb-intro-arrow", "→"),
                 tags$strong("2."), " Upload Data: your VCF and phenotypes",
                 tags$span(class = "gs4pb-intro-arrow", "→"),
                 tags$strong("3."), " Set the autonomy level",
                 tags$span(class = "gs4pb-intro-arrow", "→"),
                 tags$strong("4."), " Describe the analysis and approve the plan")
        ),
        tags$div(
          class = "gs4pb-intro-side",
          tags$div(class = "gs4pb-intro-level", tags$span(cur),
                   tags$small(sub("^L[0-9] - ", "",
                                  GS4PB_AUTONOMY_LABELS[[cur]]))),
          actionLink(session$ns("open_setup_banner"),
                     label = tagList(icon("home"), " Home"),
                     class = "btn btn-sm btn-primary gs4pb-intro-btn")
        )
      )
    })

    observeEvent(input$open_setup_banner, { ps$goto_setup(Sys.time()) })

    # Status card
    output$status_card <- renderUI({
      stage <- ps$current_stage
      stage_labels <- list(
        not_started  = list(label = "Not started",               color = "text-muted"),
        vcf_loaded   = list(label = "VCF loaded",                color = "text-info"),
        filtered     = list(label = "Filter 1 applied",          color = "text-info"),
        filtered_2   = list(label = "Filter 2 applied",          color = "text-info"),
        imputed      = list(label = "Imputed",                   color = "text-primary"),
        se_merged    = list(label = "SE: Merged (Geno+Pheno)",   color = "text-primary"),
        me_merged    = list(label = "ME: Merged (Geno+Pheno)",   color = "text-primary"),
        cv_done      = list(label = "SE:ST CV complete",         color = "text-success"),
        me_cv_done   = list(label = "ME CV complete",            color = "text-success"),
        mt_cv_done   = list(label = "SE:MT CV complete",         color = "text-success"),
        gebv_done       = list(label = "SE:ST GEBVs predicted",  color = "text-success"),
        se_mt_gebv_done = list(label = "SE:MT GEBVs predicted",  color = "text-success"),
        me_gebv_done    = list(label = "ME GEBVs predicted",     color = "text-success")
      )
      info <- stage_labels[[stage]]
      if (is.null(info)) info <- list(label = stage, color = "text-muted")

      wf_label <- if (identical(ps$workflow_selected, "SE")) "Single-Environment (SE)" else
                  if (identical(ps$workflow_selected, "ME")) "Multi-Environment (ME)" else
                  "Not selected"
      tagList(
        tags$p(tags$strong("Stage: "), tags$span(info$label, class = info$color)),
        tags$p(tags$strong("Workflow: "), tags$span(wf_label,
          class = if (is.null(ps$workflow_selected)) "text-muted" else "text-primary")),
        if (!is.null(ps$traits_selected))
          tags$p(tags$strong("Traits: "), paste(ps$traits_selected, collapse = ", ")),
        if (!is.null(ps$gp_model))
          tags$p(tags$strong("Model: "), ps$gp_model),
        # Results the assistant already holds. These used to end in "click
        # shortcut to interpret", naming buttons that no longer exist; what the
        # user needs to know is simply that asking about them will work.
        local({
          have <- c(
            if (!is.null(ps$se_cv_results))      "SE:ST CV",
            if (!is.null(ps$se_gebv_results))    "SE:ST GEBVs",
            if (!is.null(ps$mt_cv_results))      "SE:MT CV",
            if (!is.null(ps$se_mt_gebv_results)) "SE:MT GEBVs",
            if (!is.null(ps$me_cv_results))      "ME CV",
            if (!is.null(ps$me_gebv_results))    "ME GEBVs"
          )
          if (!length(have)) return(NULL)
          tagList(
            tags$p(class = "gs4pb-have-results",
                   tags$strong("Results it can discuss: "),
                   lapply(have, function(h)
                     tags$span(h, class = "label label-info",
                               style = "margin-right:4px;"))),
            tags$p(tags$small(class = "text-muted",
                              "Ask about any of these in your own words."))
          )
        }),
        if (!is.null(ps$output_dir))
          tags$p(tags$strong("Output dir: "), tags$small(ps$output_dir))
      )
    })

    # ── Navigate to AI tab: replay history then trigger welcome if first time ─
    tab_welcome_done <- FALSE
    do_tab_open <- function() {
      do_full_replay()
      if (!tab_welcome_done &&
          !shiny::isolate(ps$welcome_sent) &&
          !is.null(shiny::isolate(ps$chat_client))) {
        tab_welcome_done <<- TRUE
        ps$welcome_sent  <- TRUE
        shinychat::update_chat_user_input("chat", value = "Hi", submit = TRUE)
      }
    }

    observeEvent(active_tab(), {
      if (!isTRUE(active_tab() == "ai_chat")) return()
      do_tab_open()
    }, ignoreNULL = TRUE, ignoreInit = TRUE)

    # Handle user messages
    observeEvent(input$chat_user_input, {
      req(nchar(trimws(input$chat_user_input)) > 0)
      send_message(input$chat_user_input)
    })

    # Helper: build markdown lines from shared history
    build_md_lines <- function(turns, out_dir) {
      ts <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
      header <- c(
        "# GS4PB AI Chat Session Export", "",
        paste0("**Exported:** ", ts, "  "),
        paste0("**Output directory:** ", out_dir, "  "),
        paste0("**Turns:** ", length(turns)),
        "", "---", ""
      )
      body <- character(0)
      for (turn in turns) {
        if (isTRUE(turn$event)) {
          # An approval event: app-originated, shown on the user's side of the
          # transcript but not something they typed.
          body <- c(body, "## ⚙ Event", "", turn$content, "", "---", "")
        } else if (turn$role == "user") {
          body <- c(body, "## \U0001f464 User", "", turn$content, "", "---", "")
        } else {
          body <- c(body, "## \U0001f916 Assistant", "", turn$content, "", "---", "")
        }
      }
      c(header, body)
    }

    # Export as Markdown
    observeEvent(input$export_md, {
      out_dir <- ps$output_dir
      if (is.null(out_dir) || !nzchar(out_dir)) {
        showNotification("Set an output directory first (Home tab).", type = "warning", duration = 5)
        return()
      }
      turns <- shiny::isolate(ps$chat_history())
      if (length(turns) == 0) {
        showNotification("No chat history to export yet.", type = "warning", duration = 4)
        return()
      }
      fname <- paste0("AI_Chat_Export_", format(Sys.time(), "%Y-%m-%d_%H-%M-%S"), ".md")
      fpath <- file.path(out_dir, fname)
      tryCatch({
        writeLines(build_md_lines(turns, out_dir), fpath, useBytes = TRUE)
        showNotification(paste0("Markdown saved: ", fname), type = "message", duration = 6)
      }, error = function(e) {
        showNotification(paste("Export failed:", e$message), type = "error", duration = 8)
      })
    })

    # Export as HTML
    observeEvent(input$export_html, {
      out_dir <- ps$output_dir
      if (is.null(out_dir) || !nzchar(out_dir)) {
        showNotification("Set an output directory first (Home tab).", type = "warning", duration = 5)
        return()
      }
      turns <- shiny::isolate(ps$chat_history())
      if (length(turns) == 0) {
        showNotification("No chat history to export yet.", type = "warning", duration = 4)
        return()
      }
      md_text   <- paste(build_md_lines(turns, out_dir), collapse = "\n")
      html_body <- commonmark::markdown_html(md_text)
      fname <- paste0("AI_Chat_Export_", format(Sys.time(), "%Y-%m-%d_%H-%M-%S"), ".html")
      fpath <- file.path(out_dir, fname)
      html_doc <- paste0(
        '<!DOCTYPE html><html><head><meta charset="UTF-8">',
        '<title>GS4PB AI Chat Export</title>',
        '<script>MathJax={tex:{inlineMath:[["$","$"]],displayMath:[["$$","$$"]],processEscapes:true},',
        'options:{skipHtmlTags:["script","noscript","style","textarea","pre","code"]}};</script>',
        '<script src="https://cdn.jsdelivr.net/npm/mathjax@3/es5/tex-chtml-full.js" async></script>',
        '<style>',
        'body{font-family:sans-serif;max-width:860px;margin:40px auto;padding:0 20px;line-height:1.6;color:#333;}',
        'h1{border-bottom:2px solid #ccc;padding-bottom:8px;}',
        'h2{margin-top:28px;color:#2c5282;}',
        'code{background:#f4f4f4;padding:2px 5px;border-radius:3px;}',
        'pre{background:#f4f4f4;padding:12px;border-radius:5px;overflow-x:auto;}',
        'hr{border:none;border-top:1px solid #ddd;margin:20px 0;}',
        'table{border-collapse:collapse;width:100%;}',
        'th,td{border:1px solid #ccc;padding:6px 12px;text-align:left;}',
        'th{background:#f0f0f0;}',
        '</style></head><body>', html_body, '</body></html>'
      )
      tryCatch({
        writeLines(html_doc, fpath, useBytes = TRUE)
        showNotification(paste0("HTML saved: ", fname), type = "message", duration = 6)
      }, error = function(e) {
        showNotification(paste("Export failed:", e$message), type = "error", duration = 8)
      })
    })

    # Proactive nudges when stage changes
    observeEvent(ps$current_stage, {
      stage <- ps$current_stage
      msg <- switch(stage,
        vcf_loaded      = 'VCF loaded — ask the AI Assistant (\U0001f4ac) about your QC results.',
        cv_done         = 'SE:ST CV complete — ask the AI Assistant (\U0001f4ac) to interpret results.',
        me_cv_done      = 'ME CV complete — ask the AI Assistant (\U0001f4ac) to interpret results.',
        mt_cv_done      = 'SE:MT CV complete — ask the AI Assistant (\U0001f4ac) to interpret results.',
        gebv_done       = 'SE:ST GEBVs predicted — ask the AI Assistant (\U0001f4ac) to rank results.',
        se_mt_gebv_done = 'SE:MT GEBVs predicted — ask the AI Assistant (\U0001f4ac) to rank results.',
        me_gebv_done    = 'ME GEBVs predicted — ask the AI Assistant (\U0001f4ac) to rank results.',
        NULL
      )
      if (!is.null(msg)) showNotification(msg, type = "message", duration = 8)
    }, ignoreInit = TRUE)

  })
}


# ── Floating chat widget (always visible, overlays all tabs) ─────────────────

floatingChatUI <- function(id) {
  ns <- NS(id)
  tagList(
    # Toggle button — fixed bottom-right, visible by default
    tags$button(
      id    = "gs4pb-float-btn",
      HTML('\U0001f4ac'),
      title = "Open AI Assistant",
      class = "gs4pb-float-toggle-btn",
      onclick = paste0(
        "document.getElementById('gs4pb-float-btn').style.display='none';",
        "document.getElementById('gs4pb-float-panel').style.display='flex';",
        "Shiny.setInputValue('", ns("opened"), "', Date.now(), {priority: 'event'});"
      )
    ),
    # Floating panel — hidden by default
    tags$div(
      id    = "gs4pb-float-panel",
      class = "gs4pb-float-panel",
      style = "display:none;",
      # Header
      tags$div(
        class = "gs4pb-float-header",
        tags$span(icon("robot", style = "margin-right:6px;"), "GS4PB AI Assistant"),
        tags$div(style = "display:flex; gap:4px; align-items:center;",
          # Fullscreen — navigate to AI Assistant tab and close float
          tags$button(
            HTML("&#x26F6;"),
            title = "Open full page",
            class = "gs4pb-float-minimize",
            onclick = paste0(
              "$('[data-value=\"ai_chat\"]').click();",
              "document.getElementById('gs4pb-float-panel').style.display='none';",
              "document.getElementById('gs4pb-float-btn').style.display='block';",
              "Shiny.setInputValue('ai_chat_mod-chat_refresh', Date.now(), {priority:'event'});"
            )
          ),
          # Minimize
          tags$button(
            HTML("&#8722;"),
            title = "Minimize",
            class = "gs4pb-float-minimize",
            onclick = paste0(
              "document.getElementById('gs4pb-float-panel').style.display='none';",
              "document.getElementById('gs4pb-float-btn').style.display='block';"
            )
          )
        )
      ),
      # Chat area
      tags$div(
        class = "gs4pb-float-body",
        shinychat::chat_ui(ns("chat"), height = "360px")
      ),
      # L2 proposals awaiting a decision (empty when there are none)
      gs4pb_agent_css(),
      uiOutput(ns("approvals"), class = "gs4pb-float-approvals"),
      # No shortcut bar: the full page dropped its canned questions too.
      # ── Image upload strip (floating) ───────────────────────────────────
      tags$div(
        style = "padding:4px 8px; border-top:1px solid #eee; background:#fafafa; display:flex; align-items:flex-start; gap:6px;",
        tags$div(
          class = "gs4pb-img-upload",
          fileInput(ns("float_img_upload"), label = NULL,
                    accept      = c("image/png","image/jpeg","image/gif","image/webp"),
                    buttonLabel = tagList(icon("image"), " Image"),
                    placeholder = "No file selected")
        ),
        uiOutput(ns("float_img_preview"))
      )
    )
  )
}

floatingChatServer <- function(id, ps, actx = NULL) {
  moduleServer(id, function(input, output, session) {

    # ── Staged image reactive (floating) ────────────────────────────────────
    staged_img <- reactiveVal(NULL)

    observeEvent(input$float_img_upload, {
      req(input$float_img_upload)
      f    <- input$float_img_upload
      mime <- mime_from_ext(f$datapath)
      # Refuse rather than guess a type — see mime_from_ext().
      if (is.null(mime)) {
        showNotification(
          paste0("Could not attach ", f$name,
                 ": only PNG, JPEG, GIF and WebP images are supported."),
          type = "warning", duration = 8)
        return(invisible(NULL))
      }
      b64  <- base64enc::base64encode(f$datapath)
      staged_img(list(mime = mime, b64 = b64, filename = f$name))
    })

    observeEvent(input$float_img_clear, { staged_img(NULL) })

    output$float_img_preview <- renderUI({
      img <- staged_img()
      req(!is.null(img))
      tags$div(
        class = "gs4pb-img-preview",
        tags$img(src = paste0("data:", img$mime, ";base64,", img$b64)),
        tags$span(img$filename, class = "gs4pb-img-fname"),
        tags$button("×", id = session$ns("float_img_clear"),
                    class = "gs4pb-img-clear",
                    onclick = paste0("Shiny.setInputValue('", session$ns("float_img_clear"), "', Math.random());"))
      )
    })

    # ── Shared chat core ─────────────────────────────────────────────────────
    # Conversation state, rendering and dispatch are identical in both chat
    # widgets and live in makeChatCore(). Aliased locally so the observers
    # below read the same as they did when the code was inline.
    core           <- makeChatCore(session, ps, staged_img, actx)
    do_full_replay <- core$do_full_replay
    send_message   <- core$send_message
    core$mount_approvals(input, output)

    # ── On float open: replay history then trigger welcome if first time ──────
    float_welcome_done <- FALSE
    observeEvent(input$opened, {
      do_full_replay()
      if (!float_welcome_done &&
          !shiny::isolate(ps$welcome_sent) &&
          !is.null(shiny::isolate(ps$chat_client))) {
        float_welcome_done <<- TRUE
        ps$welcome_sent  <- TRUE
        shinychat::update_chat_user_input("chat", value = "Hi", submit = TRUE)
      }
    }, ignoreInit = TRUE)


    observeEvent(input$chat_user_input, {
      req(nchar(trimws(input$chat_user_input)) > 0)
      send_message(input$chat_user_input)
    })

  })
}
