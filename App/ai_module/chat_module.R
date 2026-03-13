# chat_module.R — Shiny module for in-app AI chat

source("ai_module/system_prompt.R",   local = TRUE)
source("ai_module/context_builder.R", local = TRUE)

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
          shinychat::chat_ui(ns("chat"), height = "520px"),
          hr(),
          tags$strong("Single-Env shortcuts:"),
          fluidRow(
            column(12,
              actionButton(ns("ask_vcf"),    "VCF stats",           class = "btn-xs btn-info", style = "margin:2px"),
              actionButton(ns("ask_filt"),   "Filtering summary",   class = "btn-xs btn-info", style = "margin:2px"),
              actionButton(ns("ask_cv_se"),  "Interpret SE CV",     class = "btn-xs btn-info", style = "margin:2px"),
              actionButton(ns("ask_gebv_se"),"Rank SE GEBVs",       class = "btn-xs btn-info", style = "margin:2px")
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
        not_started  = list(label = "Not started",               color = "text-muted"),
        vcf_loaded   = list(label = "VCF loaded",                color = "text-info"),
        filtered     = list(label = "Filter 1 applied",          color = "text-info"),
        filtered_2   = list(label = "Filter 2 applied",          color = "text-info"),
        imputed      = list(label = "Imputed",                   color = "text-primary"),
        se_merged    = list(label = "SE: Merged (Geno+Pheno)",   color = "text-primary"),
        me_merged    = list(label = "ME: Merged (Geno+Pheno)",   color = "text-primary"),
        cv_done      = list(label = "SE: CV complete",           color = "text-success"),
        me_cv_done   = list(label = "ME: CV complete",           color = "text-success"),
        gebv_done    = list(label = "SE: GEBVs predicted",       color = "text-success"),
        me_gebv_done = list(label = "ME: GEBVs predicted",       color = "text-success")
      )
      info <- stage_labels[[stage]]
      if (is.null(info)) info <- list(label = stage, color = "text-muted")

      tagList(
        tags$p(tags$strong("Stage: "), tags$span(info$label, class = info$color)),
        if (!is.null(ps$traits_selected))
          tags$p(tags$strong("Traits: "), paste(ps$traits_selected, collapse = ", ")),
        if (!is.null(ps$gp_model))
          tags$p(tags$strong("Model: "), ps$gp_model),
        if (!is.null(ps$se_cv_results))
          tags$p(tags$span("SE CV", class="label label-info"), " ready — click shortcut to interpret"),
        if (!is.null(ps$me_cv_results))
          tags$p(tags$span("ME CV", class="label label-warning"), " ready — click shortcut to interpret")
      )
    })

    # Helper: show user bubble + stream AI response
    send_message <- function(user_text) {
      req(!is.null(chat_client))
      ctx  <- buildPipelineContext(ps)
      full <- paste0(ctx, "\n\nUser question: ", user_text)
      shinychat::chat_append_message("chat",
        list(role = "user", content = user_text))
      shinychat::chat_append("chat",
        chat_client$stream_async(full))
    }

    # Shortcut buttons — Single-Env
    observeEvent(input$ask_vcf,
      send_message("Please explain my genotype QC results from the VCF file in plain language."))
    observeEvent(input$ask_filt,
      send_message("Summarise the effect of my genotype filtering steps. Did I lose a lot of markers or individuals?"))
    observeEvent(input$ask_cv_se,
      send_message("Interpret my single-environment cross-validation predictive ability results. Which model performed best? Is it good enough for selection?"))
    observeEvent(input$ask_gebv_se,
      send_message("List and interpret my top-ranked single-environment GEBV predictions. Flag any lines with low reliability scores."))

    # Shortcut buttons — Multi-Env
    observeEvent(input$ask_me_merge,
      send_message("Describe the multi-environment merged dataset. How many genotypes and environments are in the merged table?"))
    observeEvent(input$ask_cv_me,
      send_message("Interpret my multi-environment cross-validation results. Explain the CV scheme used and what the predictive ability means for each environment."))
    observeEvent(input$ask_gebv_me,
      send_message("List and interpret my top-ranked multi-environment GEBV predictions. Which genotypes perform consistently well across environments?"))
    observeEvent(input$ask_next,
      send_message("Based on the current pipeline stage, what should I do next?"))

    # Handle user-typed messages from chat_ui input
    observeEvent(input$chat_user_input, {
      req(nchar(trimws(input$chat_user_input)) > 0)
      ctx  <- buildPipelineContext(ps)
      full <- paste0(ctx, "\n\nUser question: ", input$chat_user_input)
      shinychat::chat_append("chat",
        chat_client$stream_async(full))
    })

    # Proactive nudges when stage changes
    observeEvent(ps$current_stage, {
      stage <- ps$current_stage
      msg <- switch(stage,
        vcf_loaded   = 'VCF loaded. Open "AI Assistant" tab and click "VCF stats".',
        cv_done      = 'SE CV complete. Open "AI Assistant" tab and click "Interpret SE CV".',
        me_cv_done   = 'ME CV complete. Open "AI Assistant" tab and click "Interpret ME CV".',
        gebv_done    = 'SE GEBVs predicted. Open "AI Assistant" tab and click "Rank SE GEBVs".',
        me_gebv_done = 'ME GEBVs predicted. Open "AI Assistant" tab and click "Rank ME GEBVs".',
        NULL
      )
      if (!is.null(msg)) showNotification(msg, type = "message", duration = 8)
    }, ignoreInit = TRUE)

  })
}
