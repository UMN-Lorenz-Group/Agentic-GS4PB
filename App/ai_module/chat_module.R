# chat_module.R — Shiny module for in-app AI chat

source("ai_module/system_prompt.R",   local = TRUE)
source("ai_module/context_builder.R", local = TRUE)

# ── Shared chat state — call once from server() in app.R ─────────────────────
# Creates ps$chat_client (ellmer) and ps$chat_history (reactiveVal)
# Both chatModuleServer and floatingChatServer read/write these.

initSharedChat <- function(ps) {
  # ellmer resolves credentials lazily inside chat_async, so a missing key
  # would otherwise reach base_request → key_get → cli_abort and crash the
  # observer synchronously (past the %...!% promise handler). Check up front.
  api_key <- Sys.getenv("ANTHROPIC_API_KEY")
  if (!nzchar(api_key)) {
    reason <- paste0(
      "ANTHROPIC_API_KEY is not set. Add it to .Renviron at the project root ",
      "(or .env for Docker), then restart R or run readRenviron('.Renviron') ",
      "and reload the app."
    )
    ps$chat_client             <- NULL
    ps$chat_unavailable_reason <- reason
    message("AI Assistant unavailable: ", reason)
  } else {
    ps$chat_client <- tryCatch(
      ellmer::chat_anthropic(
        system_prompt = gs4pb_system_prompt(),
        # Model is runtime-configurable via GS4PB_CHAT_MODEL (.Renviron / -e in Docker).
        # Default: claude-opus-4-8. Swap without a code change or rebuild.
        model         = Sys.getenv("GS4PB_CHAT_MODEL", unset = "claude-opus-4-8")
      ),
      error = function(e) {
        reason <- paste("AI Assistant init failed:", conditionMessage(e))
        ps$chat_unavailable_reason <- reason
        message(reason)
        NULL
      }
    )
  }
  ps$chat_history  <- reactiveVal(list())
  ps$welcome_sent  <- FALSE          # shared flag — only ONE module sends the welcome
}


# ── Full-page AI Assistant tab ────────────────────────────────────────────────

chatModuleUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(4,
        box(
          width = 12, title = "Pipeline Status",
          solidHeader = TRUE, status = "primary",
          uiOutput(ns("status_card"))
        )
      ),
      column(8,
        box(
          width = 12, title = "GS4PB AI Assistant (Claude)",
          solidHeader = TRUE, status = "success",
          # Minimize back to floating widget
          tags$div(style = "text-align:right; margin-bottom:6px;",
            tags$button(
              HTML("&#8600; Minimize to float"),
              title = "Collapse to floating chat widget",
              class = "btn btn-xs btn-default",
              onclick = paste0(
                "$('[data-value=\"home\"]').click();",
                "document.getElementById('gs4pb-float-panel').style.display='flex';",
                "document.getElementById('gs4pb-float-btn').style.display='none';"
              )
            )
          ),
          shinychat::chat_ui(ns("chat"), height = "520px"),
          hr(),
          tags$strong("SE: Single-Trait shortcuts:"),
          fluidRow(
            column(12,
              actionButton(ns("ask_vcf"),     "VCF stats",              class = "btn-xs btn-info", style = "margin:2px"),
              actionButton(ns("ask_filt"),    "Filtering summary",      class = "btn-xs btn-info", style = "margin:2px"),
              actionButton(ns("ask_cv_se"),   "Interpret SE:ST CV",     class = "btn-xs btn-info", style = "margin:2px"),
              actionButton(ns("ask_gebv_se"), "Rank SE:ST GEBVs",       class = "btn-xs btn-info", style = "margin:2px")
            )
          ),
          tags$strong("SE: Multi-Trait shortcuts:"),
          fluidRow(
            column(12,
              actionButton(ns("ask_cv_mt"),      "Interpret SE:MT CV",  class = "btn-xs btn-danger", style = "margin:2px"),
              actionButton(ns("ask_gebv_mt_se"), "Rank SE:MT GEBVs",    class = "btn-xs btn-danger", style = "margin:2px")
            )
          ),
          tags$strong("Multi-Env shortcuts:"),
          fluidRow(
            column(12,
              actionButton(ns("ask_me_merge"), "ME merge stats",     class = "btn-xs btn-warning", style = "margin:2px"),
              actionButton(ns("ask_cv_me"),    "Interpret ME CV",    class = "btn-xs btn-warning", style = "margin:2px"),
              actionButton(ns("ask_gebv_me"),  "Rank ME GEBVs",      class = "btn-xs btn-warning", style = "margin:2px"),
              actionButton(ns("ask_next"),     "What next?",         class = "btn-xs btn-success", style = "margin:2px")
            )
          ),
          hr(),
          tags$div(style = "display:flex; gap:6px; align-items:center;",
            actionButton(ns("export_md"),   icon("file-alt"),
                         label = "Export as MD",
                         class = "btn-sm btn-default"),
            actionButton(ns("export_html"), icon("file-code"),
                         label = "Export as HTML",
                         class = "btn-sm btn-default")
          ),
          tags$div(
            style = "margin-top:12px; padding:8px 12px; background-color:#f8f9fa; border-left:3px solid #adb5bd; border-radius:3px;",
            tags$p(
              style = "margin:0; font-size:11px; color:#6c757d; line-height:1.6;",
              icon("shield-alt", style = "margin-right:4px;"),
              tags$strong("Data Privacy: "),
              "Your uploaded files (VCF, phenotype, coordinates) ",
              tags$strong("never leave this app."),
              " Only pipeline summary statistics (e.g., sample counts, marker counts, CV accuracy) and your chat messages are sent to the Claude API.",
              " Per Anthropic\u2019s API policy, this data is not used to train Claude."
            )
          )
        )
      )
    )
  )
}

chatModuleServer <- function(id, ps, active_tab = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {

    # ── Message helpers ──────────────────────────────────────────────────────
    # append_msg: shiny-chat-append-message (non-chunk).
    #   Creates a fresh bubble even on an empty widget.
    #   Used by: sync observer, do_full_replay.
    append_msg <- function(turn) {
      session$sendCustomMessage("shinyChatMessage", list(
        id      = session$ns("chat"),
        handler = "shiny-chat-append-message",
        obj     = list(
          role         = turn$role,
          content      = turn$content,
          content_type = "markdown",
          html_deps    = "[]",
          chunk_type   = NULL,
          operation    = NULL
        )
      ))
    }

    # fill_placeholder: shiny-chat-append-message-chunk (chunk handler).
    #   Fills the empty assistant spinner placeholder that the browser creates
    #   when the user presses Enter (shiny-chat-input-sent).
    #   Used by: send_message async callback ONLY (placeholder always exists).
    fill_placeholder <- function(turn) {
      session$sendCustomMessage("shinyChatMessage", list(
        id      = session$ns("chat"),
        handler = "shiny-chat-append-message-chunk",
        obj     = list(
          role         = turn$role,
          content      = turn$content,
          content_type = "markdown",
          html_deps    = "[]",
          chunk_type   = NULL,
          operation    = NULL
        )
      ))
    }

    # ── Sync observer: appends turns added by the OTHER module ───────────────
    last_shown <- reactiveVal(0L)
    observe({
      turns <- ps$chat_history()
      n     <- length(turns)
      ls    <- shiny::isolate(last_shown())
      if (n > ls) {
        for (turn in turns[(ls + 1):n]) append_msg(turn)
        last_shown(n)
      }
    })

    # Helper: clear widget and replay all turns from shared history.
    do_full_replay <- function() {
      turns <- shiny::isolate(ps$chat_history())
      n     <- length(turns)
      last_shown(n)                           # advance first — sync observer stays idle
      shinychat::chat_clear("chat")
      for (turn in turns) append_msg(turn)
    }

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
        if (!is.null(ps$se_cv_results))
          tags$p(tags$span("SE:ST CV", class="label label-info"), " ready — click shortcut to interpret"),
        if (!is.null(ps$se_gebv_results))
          tags$p(tags$span("SE:ST GEBVs", class="label label-info"), " ready — click shortcut to rank"),
        if (!is.null(ps$mt_cv_results))
          tags$p(tags$span("SE:MT CV", class="label label-danger"), " ready — click shortcut to interpret"),
        if (!is.null(ps$se_mt_gebv_results))
          tags$p(tags$span("SE:MT GEBVs", class="label label-danger"), " ready — click shortcut to rank"),
        if (!is.null(ps$me_cv_results))
          tags$p(tags$span("ME CV", class="label label-warning"), " ready — click shortcut to interpret"),
        if (!is.null(ps$output_dir))
          tags$p(tags$strong("Output dir: "), tags$small(ps$output_dir))
      )
    })

    # ── send_message ─────────────────────────────────────────────────────────
    # Always called via input$chat_user_input (direct typing OR shortcut button
    # routing through update_chat_user_input). The browser has already added a
    # user bubble + empty spinner placeholder via shiny-chat-input-sent.
    # We advance last_shown past the user turn so the sync observer skips it,
    # then fill_placeholder() fills the spinner when the response arrives.
    # IMPORTANT: fill_placeholder MUST be called in both success and error paths —
    # shinychat keeps the input disabled until the spinner placeholder is resolved.
    send_message <- function(user_text) {
      ctx       <- buildPipelineContext(ps)
      full      <- paste0(ctx, "\n\nUser question: ", user_text)
      user_turn <- list(role = "user", content = user_text)
      new_h     <- c(shiny::isolate(ps$chat_history()), list(user_turn))
      ps$chat_history(new_h)
      last_shown(length(new_h))             # skip user turn in sync observer for THIS widget

      # Failsafe: resolves the spinner placeholder so input is re-enabled.
      emit_error <- function(reason) {
        showNotification(reason, type = "error", duration = 10)
        err_turn <- list(role = "assistant",
                         content = paste0("**AI Assistant unavailable.** ", reason))
        new_h_err <- c(shiny::isolate(ps$chat_history()), list(err_turn))
        ps$chat_history(new_h_err)
        last_shown(length(new_h_err))
        append_msg(err_turn)
      }

      if (is.null(ps$chat_client)) {
        reason <- ps$chat_unavailable_reason
        if (is.null(reason) || !nzchar(reason)) reason <- "AI Assistant is not initialised."
        emit_error(reason)
        return(invisible(NULL))
      }

      # Credential checks fire synchronously inside chat_async (before the
      # promise is constructed), so they bypass %...!%. Wrap in tryCatch.
      fut <- tryCatch(
        ps$chat_client$chat_async(full),
        error = function(e) {
          emit_error(paste0("Could not start request: ", conditionMessage(e)))
          NULL
        }
      )
      if (is.null(fut)) return(invisible(NULL))

      fut %...>% (function(response) {
        resp_turn <- list(role = "assistant", content = response)
        new_h2    <- c(shiny::isolate(ps$chat_history()), list(resp_turn))
        ps$chat_history(new_h2)
        last_shown(length(new_h2))          # skip response in sync observer for THIS widget
        append_msg(resp_turn)               # non-chunk: reliably re-enables input
      }) %...!% (function(e) {
        showNotification(paste("AI error:", conditionMessage(e)), type = "error", duration = 8)
        err_turn <- list(role = "assistant",
                         content = paste0("*Error communicating with Claude:* ", conditionMessage(e)))
        new_h_err <- c(shiny::isolate(ps$chat_history()), list(err_turn))
        ps$chat_history(new_h_err)
        last_shown(length(new_h_err))
        append_msg(err_turn)
      })
    }

    # ── Navigate to AI tab: replay history then trigger welcome if first time ─
    tab_welcome_done <- FALSE
    do_tab_open <- function() {
      do_full_replay()
      if (tab_welcome_done || shiny::isolate(ps$welcome_sent)) return()
      tab_welcome_done <<- TRUE
      ps$welcome_sent  <- TRUE
      if (!is.null(shiny::isolate(ps$chat_client))) {
        shinychat::update_chat_user_input("chat", value = "Hi", submit = TRUE)
      } else {
        # Failsafe welcome: chat client missing, show the reason proactively.
        reason <- shiny::isolate(ps$chat_unavailable_reason)
        if (is.null(reason) || !nzchar(reason)) reason <- "AI Assistant is not initialised."
        welcome <- list(role = "assistant",
                        content = paste0("**AI Assistant unavailable.** ", reason))
        new_h <- c(shiny::isolate(ps$chat_history()), list(welcome))
        ps$chat_history(new_h)
        last_shown(length(new_h))
        append_msg(welcome)
      }
    }

    observeEvent(active_tab(), {
      if (!isTRUE(active_tab() == "ai_chat")) return()
      do_tab_open()
    }, ignoreNULL = TRUE, ignoreInit = TRUE)

    # ── Shortcut buttons ──────────────────────────────────────────────────────
    # Route through update_chat_user_input so the browser creates the user
    # bubble + spinner placeholder before send_message fills it.
    observeEvent(input$ask_vcf,
      shinychat::update_chat_user_input("chat",
        value  = "Please explain my genotype QC results from the VCF file in plain language.",
        submit = TRUE))
    observeEvent(input$ask_filt,
      shinychat::update_chat_user_input("chat",
        value  = "Summarise the effect of my genotype filtering steps. Did I lose a lot of markers or individuals?",
        submit = TRUE))
    observeEvent(input$ask_cv_se,
      shinychat::update_chat_user_input("chat",
        value  = "Interpret my single-environment single-trait (SE:ST) cross-validation predictive ability results. Which model performed best? Is it good enough for selection?",
        submit = TRUE))
    observeEvent(input$ask_gebv_se,
      shinychat::update_chat_user_input("chat",
        value  = "List and interpret my top-ranked single-environment single-trait (SE:ST) GEBV predictions. Flag any lines with low reliability scores.",
        submit = TRUE))
    observeEvent(input$ask_gebv_mt_se,
      shinychat::update_chat_user_input("chat",
        value  = "List and interpret my top-ranked single-environment multi-trait (SE:MT) GEBV predictions. Compare performance across traits and flag any lines with low reliability scores. Does the multi-trait model change the ranking compared to single-trait predictions?",
        submit = TRUE))
    observeEvent(input$ask_me_merge,
      shinychat::update_chat_user_input("chat",
        value  = "Describe the multi-environment merged dataset. How many genotypes and environments are in the merged table?",
        submit = TRUE))
    observeEvent(input$ask_cv_me,
      shinychat::update_chat_user_input("chat",
        value  = "Interpret my multi-environment cross-validation results. Explain the CV scheme used and what the predictive ability means for each environment.",
        submit = TRUE))
    observeEvent(input$ask_gebv_me,
      shinychat::update_chat_user_input("chat",
        value  = "List and interpret my top-ranked multi-environment GEBV predictions. Which genotypes perform consistently well across environments?",
        submit = TRUE))
    observeEvent(input$ask_next,
      shinychat::update_chat_user_input("chat",
        value  = "Based on the current pipeline stage, what should I do next?",
        submit = TRUE))
    observeEvent(input$ask_cv_mt,
      shinychat::update_chat_user_input("chat",
        value  = "Interpret my single-environment multi-trait (SE:MT) cross-validation predictive ability results. Explain the CV scheme used (CV1 or CV2), what the correlations mean for each trait, and whether borrowing information across traits improves predictive ability compared to single-trait models.",
        submit = TRUE))

    # Handle user messages (direct typing AND shortcut button routing)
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
        if (turn$role == "user") {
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
      # Shortcut bar
      tags$div(
        class = "gs4pb-float-shortcuts",
        actionButton(ns("ask_next"),       icon("arrow-right"), class = "btn-xs btn-default", style = "margin:2px", title = "What next?"),
        actionButton(ns("ask_cv_se"),      "SE:ST CV",          class = "btn-xs btn-info",    style = "margin:2px"),
        actionButton(ns("ask_cv_me"),      "ME CV",             class = "btn-xs btn-warning", style = "margin:2px"),
        actionButton(ns("ask_gebv_se"),    "SE:ST GEBVs",       class = "btn-xs btn-info",    style = "margin:2px"),
        actionButton(ns("ask_gebv_me"),    "ME GEBVs",          class = "btn-xs btn-warning", style = "margin:2px")
      )
    )
  )
}

floatingChatServer <- function(id, ps) {
  moduleServer(id, function(input, output, session) {

    # ── Message helpers (same pattern as chatModuleServer) ───────────────────
    append_msg <- function(turn) {
      session$sendCustomMessage("shinyChatMessage", list(
        id      = session$ns("chat"),
        handler = "shiny-chat-append-message",
        obj     = list(
          role         = turn$role,
          content      = turn$content,
          content_type = "markdown",
          html_deps    = "[]",
          chunk_type   = NULL,
          operation    = NULL
        )
      ))
    }

    fill_placeholder <- function(turn) {
      session$sendCustomMessage("shinyChatMessage", list(
        id      = session$ns("chat"),
        handler = "shiny-chat-append-message-chunk",
        obj     = list(
          role         = turn$role,
          content      = turn$content,
          content_type = "markdown",
          html_deps    = "[]",
          chunk_type   = NULL,
          operation    = NULL
        )
      ))
    }

    # ── Sync observer: appends turns added by the OTHER module ───────────────
    last_shown <- reactiveVal(0L)
    observe({
      turns <- ps$chat_history()
      n     <- length(turns)
      ls    <- shiny::isolate(last_shown())
      if (n > ls) {
        for (turn in turns[(ls + 1):n]) append_msg(turn)
        last_shown(n)
      }
    })

    # Helper: clear widget and replay all turns from shared history.
    do_full_replay <- function() {
      turns <- shiny::isolate(ps$chat_history())
      n     <- length(turns)
      last_shown(n)
      shinychat::chat_clear("chat")
      for (turn in turns) append_msg(turn)
    }

    # ── send_message ─────────────────────────────────────────────────────────
    send_message <- function(user_text) {
      ctx       <- buildPipelineContext(ps)
      full      <- paste0(ctx, "\n\nUser question: ", user_text)
      user_turn <- list(role = "user", content = user_text)
      new_h     <- c(shiny::isolate(ps$chat_history()), list(user_turn))
      ps$chat_history(new_h)
      last_shown(length(new_h))             # skip user turn in sync observer for THIS widget

      emit_error <- function(reason) {
        showNotification(reason, type = "error", duration = 10)
        err_turn <- list(role = "assistant",
                         content = paste0("**AI Assistant unavailable.** ", reason))
        new_h_err <- c(shiny::isolate(ps$chat_history()), list(err_turn))
        ps$chat_history(new_h_err)
        last_shown(length(new_h_err))
        append_msg(err_turn)
      }

      if (is.null(ps$chat_client)) {
        reason <- ps$chat_unavailable_reason
        if (is.null(reason) || !nzchar(reason)) reason <- "AI Assistant is not initialised."
        emit_error(reason)
        return(invisible(NULL))
      }

      fut <- tryCatch(
        ps$chat_client$chat_async(full),
        error = function(e) {
          emit_error(paste0("Could not start request: ", conditionMessage(e)))
          NULL
        }
      )
      if (is.null(fut)) return(invisible(NULL))

      fut %...>% (function(response) {
        resp_turn <- list(role = "assistant", content = response)
        new_h2    <- c(shiny::isolate(ps$chat_history()), list(resp_turn))
        ps$chat_history(new_h2)
        last_shown(length(new_h2))          # skip response in sync observer for THIS widget
        append_msg(resp_turn)               # non-chunk: reliably re-enables input
      }) %...!% (function(e) {
        showNotification(paste("AI error:", conditionMessage(e)), type = "error", duration = 8)
        err_turn <- list(role = "assistant",
                         content = paste0("*Error communicating with Claude:* ", conditionMessage(e)))
        new_h_err <- c(shiny::isolate(ps$chat_history()), list(err_turn))
        ps$chat_history(new_h_err)
        last_shown(length(new_h_err))
        append_msg(err_turn)
      })
    }

    # ── On float open: replay history then trigger welcome if first time ──────
    float_welcome_done <- FALSE
    observeEvent(input$opened, {
      do_full_replay()
      if (float_welcome_done || shiny::isolate(ps$welcome_sent)) return()
      float_welcome_done <<- TRUE
      ps$welcome_sent  <- TRUE
      if (!is.null(shiny::isolate(ps$chat_client))) {
        shinychat::update_chat_user_input("chat", value = "Hi", submit = TRUE)
      } else {
        reason <- shiny::isolate(ps$chat_unavailable_reason)
        if (is.null(reason) || !nzchar(reason)) reason <- "AI Assistant is not initialised."
        welcome <- list(role = "assistant",
                        content = paste0("**AI Assistant unavailable.** ", reason))
        new_h <- c(shiny::isolate(ps$chat_history()), list(welcome))
        ps$chat_history(new_h)
        last_shown(length(new_h))
        append_msg(welcome)
      }
    }, ignoreInit = TRUE)

    # Shortcut buttons — route through update_chat_user_input for placeholder
    observeEvent(input$ask_next,
      shinychat::update_chat_user_input("chat",
        value = "Based on the current pipeline stage, what should I do next?", submit = TRUE))
    observeEvent(input$ask_cv_se,
      shinychat::update_chat_user_input("chat",
        value = "Interpret my single-environment single-trait (SE:ST) cross-validation predictive ability results. Which model performed best? Is it good enough for selection?", submit = TRUE))
    observeEvent(input$ask_cv_me,
      shinychat::update_chat_user_input("chat",
        value = "Interpret my multi-environment cross-validation results. Explain the CV scheme used and what the predictive ability means for each environment.", submit = TRUE))
    observeEvent(input$ask_gebv_se,
      shinychat::update_chat_user_input("chat",
        value = "List and interpret my top-ranked single-environment single-trait (SE:ST) GEBV predictions. Flag any lines with low reliability scores.", submit = TRUE))
    observeEvent(input$ask_gebv_me,
      shinychat::update_chat_user_input("chat",
        value = "List and interpret my top-ranked multi-environment GEBV predictions. Which genotypes perform consistently well across environments?", submit = TRUE))

    observeEvent(input$chat_user_input, {
      req(nchar(trimws(input$chat_user_input)) > 0)
      send_message(input$chat_user_input)
    })

  })
}
