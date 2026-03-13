# chat_module.R — Shiny module for in-app AI chat

source(file.path(dirname(sys.frame(1)$ofile), "system_prompt.R"),   local = TRUE)
source(file.path(dirname(sys.frame(1)$ofile), "context_builder.R"), local = TRUE)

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
          width = 12, title = "AI Assistant (Claude)",
          solidHeader = TRUE, status = "success",
          shinychat::chat_ui(ns("chat"), height = "560px"),
          hr(),
          fluidRow(
            column(12,
              actionButton(ns("ask_vcf"),    "Ask about VCF stats",    class = "btn-xs btn-info", style = "margin:2px"),
              actionButton(ns("ask_filt"),   "Ask about filtering",    class = "btn-xs btn-info", style = "margin:2px"),
              actionButton(ns("ask_cv"),     "Interpret CV results",   class = "btn-xs btn-info", style = "margin:2px"),
              actionButton(ns("ask_gebv"),   "Rank top GEBV lines",    class = "btn-xs btn-info", style = "margin:2px"),
              actionButton(ns("ask_next"),   "What should I do next?", class = "btn-xs btn-warning", style = "margin:2px")
            )
          )
        )
      )
    )
  )
}

chatModuleServer <- function(id, ps) {
  moduleServer(id, function(input, output, session) {

    # Initialise ellmer chat client
    chat_client <- tryCatch(
      ellmer::chat_anthropic(
        system_prompt = gs4pb_system_prompt(),
        model         = "claude-sonnet-4-6"
      ),
      error = function(e) {
        showNotification(
          paste("AI Assistant unavailable:", conditionMessage(e)),
          type = "error", duration = 10
        )
        NULL
      }
    )

    # Status card
    output$status_card <- renderUI({
      stage <- ps$current_stage
      stage_labels <- list(
        not_started = list(label = "Not started",          color = "text-muted"),
        vcf_loaded  = list(label = "VCF loaded",           color = "text-info"),
        filtered    = list(label = "Filter 1 applied",     color = "text-info"),
        filtered_2  = list(label = "Filter 2 applied",     color = "text-info"),
        imputed     = list(label = "Imputed",              color = "text-primary"),
        merged      = list(label = "Merged (Geno+Pheno)",  color = "text-primary"),
        cv_done     = list(label = "CV complete",          color = "text-success"),
        gebv_done   = list(label = "GEBVs predicted",      color = "text-success")
      )
      info <- stage_labels[[stage]]
      if (is.null(info)) info <- list(label = stage, color = "text-muted")

      tagList(
        tags$p(tags$strong("Stage: "), tags$span(info$label, class = info$color)),
        if (!is.null(ps$traits_selected))
          tags$p(tags$strong("Traits: "), paste(ps$traits_selected, collapse = ", ")),
        if (!is.null(ps$gp_model))
          tags$p(tags$strong("Model: "), ps$gp_model),
        if (!is.null(ps$cv_results))
          tags$p(tags$strong("CV complete"), tags$span(" — open chat for interpretation", class = "text-success"))
      )
    })

    # Helper: send a message through the chat (appends user bubble + streams AI response)
    send_message <- function(user_text) {
      req(!is.null(chat_client))
      ctx   <- buildPipelineContext(ps)
      full  <- paste0(ctx, "\n\nUser question: ", user_text)
      shinychat::chat_append("chat", list(role = "user", content = user_text))
      stream <- chat_client$stream(full)
      shinychat::chat_append_stream("chat", stream)
    }

    # Shortcut buttons
    observeEvent(input$ask_vcf,  { send_message("Please explain my genotype QC results from the VCF file in plain language.") })
    observeEvent(input$ask_filt, { send_message("Summarise the effect of my genotype filtering steps. Did I lose a lot of markers or individuals?") })
    observeEvent(input$ask_cv,   { send_message("Interpret my cross-validation predictive ability results. Which model performed best? Is it good enough for selection?") })
    observeEvent(input$ask_gebv, { send_message("List and interpret my top-ranked GEBV predictions. Flag any lines with low reliability scores.") })
    observeEvent(input$ask_next, { send_message("Based on the current pipeline stage, what should I do next?") })

    # Handle user-typed messages from shinychat
    observeEvent(input$chat_user_input, {
      req(nchar(trimws(input$chat_user_input)) > 0)
      send_message(input$chat_user_input)
    })

    # Proactive nudges when stage changes
    observeEvent(ps$current_stage, {
      stage <- ps$current_stage
      msg <- switch(stage,
        vcf_loaded  = 'VCF loaded. Open "AI Assistant" tab and click "Ask about VCF stats".',
        cv_done     = 'CV complete. Open "AI Assistant" tab and click "Interpret CV results".',
        gebv_done   = 'GEBVs predicted. Open "AI Assistant" tab and click "Rank top GEBV lines".',
        NULL
      )
      if (!is.null(msg)) showNotification(msg, type = "message", duration = 8)
    }, ignoreInit = TRUE)

  })
}
