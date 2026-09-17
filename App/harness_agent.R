# harness_agent.R — Tier 1 wiring smoke test (L0/L1 tools, L2 approvals)
#
# A minimal Shiny app that mounts ONLY the agentic layer: the action registry,
# the autonomy governor, the agent tools and the chat module, against a stub
# pipeline state. No pipeline functions, no rTASSEL, no Java, no genotype data.
#
# The point is to exercise the wiring that unit tests cannot reach — tools
# actually registering on a live ellmer client, the governor rejecting through
# on_tool_request during a real tool-calling round trip, and navigate/prefill
# intents arriving at real widgets — without paying for a full app boot or a
# 12-minute ME CV.
#
# Run:  Rscript harness_agent.R      (or via .claude/launch.json)
# Needs ANTHROPIC_API_KEY; makes real API calls.

library(shiny)
library(shinydashboard)

source("ai_module/pipeline_state.R")
source("ai_module/action_registry.R")
source("ai_module/job_manager.R")
source("ai_module/run_log.R")
source("ai_module/autonomy.R")
source("ai_module/approvals.R")
source("ai_module/agent_tools.R")
source("ai_module/system_prompt.R")
source("ai_module/context_builder.R")
source("ai_module/chat_module.R")

# A pipeline that looks like it has finished an ME cross-validation, so the
# read tools have something real to report and describe_step has live values.
stub_facts <- list(
  vcf_loaded = TRUE, filt1_done = TRUE, filt2_done = TRUE, impute_done = TRUE,
  pheno_me_loaded = TRUE, traits_me_selected = 1L, me_data_ready = TRUE,
  me_n_ids = 758L, me_n_envs = 8L, env_kernel_ready = FALSE
)

ui <- dashboardPage(
  dashboardHeader(title = "GS4PB agent wiring harness"),
  dashboardSidebar(sidebarMenu(
    id = "sidebarMenu",
    menuItem("Home",     tabName = "home",     icon = icon("house")),
    menuItem("ME CV",    tabName = "MECV",     icon = icon("table")),
    menuItem("ME GP",    tabName = "MEGP",     icon = icon("chart-line")),
    menuItem("Assistant", tabName = "ai_chat", icon = icon("robot"))
  )),
  dashboardBody(
    tags$style(HTML(".shiny-notification{color:darkgreen !important;font-size:125%}")),
    tabItems(
      tabItem("home", h3("Wiring harness"),
              p("Stubbed pipeline state; no real pipeline is loaded."),
              verbatimTextOutput("probe"),
              tags$hr(),
              # Posts a proposal exactly as the tool gate would, so the L2 card
              # and the approve/decline path can be exercised without a model.
              actionButton("fake_proposal", "Debug: post an ME CV proposal (k=5)",
                           class = "btn-xs btn-warning")),
      # The real ME CV widget ids, so set_parameters has genuine targets.
      tabItem("MECV", h3("ME Cross-Validation"),
              selectInput("CVMet", "CV Method",
                          c("CV1", "CV2", "CV0", "CV00", "CV_LOFO"), "CV1"),
              numericInput("kME", "k folds", 2, min = 2, max = 10),
              numericInput("nIterME", "Repetitions", 2, min = 2, max = 10),
              selectInput("GKernelMet_MECV", "Kernel",
                          c("Linear", "Gaussian"), "Linear"),
              checkboxInput("fitEnvCovs_MECV", "Enviromics kernel", FALSE),
              checkboxInput("reaction_MECV", "Reaction norm", FALSE),
              tags$hr(), tags$strong("Job status"),
              verbatimTextOutput("mecv_status")),
      tabItem("MEGP", h3("ME Genomic Prediction"),
              selectInput("MEModelEnvR", "ME Model",
                          c("Main Effect (G+E)",
                            "Homogeneous Variance (G+E+GxE)",
                            "Heterogeneous Variance (G+E+GxEi)"),
                          "Main Effect (G+E)"),
              numericInput("mskProp", "Masking proportion", 1, min = 0, max = 1)),
      tabItem("ai_chat", chatModuleUI("ai_chat_mod"))
    )
  )
)

server <- function(input, output, session) {
  ps <- makePipelineState()
  ps$current_stage     <- "me_cv_done"
  ps$workflow_selected <- "ME"
  ps$output_dir        <- "(harness — no output directory)"
  ps$traits_selected   <- "IDC_Blue"
  ps$me_cv_scheme      <- "CV2"
  ps$cv_k              <- 2
  ps$cv_niter          <- 2
  ps$me_cv_results     <- c("    model    cor_mean cor_sd cor_n",
                            "1     G+E  0.33550154      0     2",
                            "2 G+E+GxE  0.46288462      0     2",
                            "3 G+E+GxEi -0.09119167     0     2")

  run_log_tick <- reactiveVal(0)
  run_log      <- makeRunLog(tick = run_log_tick)
  jobs_tick    <- reactiveVal(0)
  jobs         <- makeJobManager(tick = jobs_tick, run_log = run_log)
  jm_start_poller(jobs, session)   # settles jobs; without it nothing ever finishes

  step_ctx_obj <- step_ctx(
    input  = function(id) input[[id]],
    get    = function(name) stub_facts[[name]],
    notify = function(msg, type = "message")
      showNotification(msg, type = type, duration = 8, session = session),
    log    = function(entry) {
      kind <- entry$kind %||% if (isTRUE(entry$ok)) "step_start" else "step_refused"
      entry$kind <- NULL
      do.call(rl_append, c(list(run_log, kind), entry))
    },
    ps = ps
  )

  # One stub executor so the L2 propose -> approve -> run path can be exercised
  # end to end. It spawns a real background process that sleeps for a few
  # seconds and returns a CV-shaped result, so the job manager, the status
  # reader and the run log all see a genuine job — just not a 12-minute one.
  # me_gebv is left without an executor on purpose: the gate must refuse it
  # with NOT_WIRED rather than post a card the user can approve to no effect.
  app_registry <- local({
    reg <- gs4pb_registry()
    reg$me_cv$run <- function(params, ctx) {
      tf <- tempfile()
      proc <- callr::r_bg(function(tf, k, niter, secs) {
        sink(tf)
        cat("Harness ME CV: k =", k, " reps =", niter, "
")
        for (i in seq_len(secs)) { Sys.sleep(1); cat("... fold", i, "
") }
        cat("done
")
        sink()
        list(status = "ok", cor_mean = 0.41)
      }, args = list(tf = tf, k = params$k, niter = params$nIter,
                     secs = as.integer(Sys.getenv("GS4PB_HARNESS_JOB_SECS", "8"))),
      # The project .Rprofile would otherwise bootstrap renv inside the child.
      env = c(callr::rcmd_safe_env(), RENV_CONFIG_AUTOLOADER_ENABLED = "FALSE"),
      stdout = tf, stderr = tf)
      ticket <- jm_submit(jobs, "me_cv", proc, tf, params = params,
        on_done = function(job) {
          showNotification(paste0("Harness job ", job$ticket, " ", job$status, "."),
                           type = if (identical(job$status, "done")) "message" else "error",
                           duration = 6, session = session)
          if (identical(job$status, "done")) {
            ps$me_cv_results <- c("    model cor_mean", "1     G+E     0.41")
            ps$current_stage <- "me_cv_done"; ps$last_updated <- Sys.time()
          }
        })
      step_ok("me_cv", params, kind = "job", ticket = ticket,
              message = paste0("Harness ME CV started (", params$CVMet, ", k=",
                               params$k, ", ", params$nIter, " reps)."))
    }
    reg
  })

  initSharedChat(ps, run_log = run_log)

  agent_context <- agent_ctx(
    step_ctx = step_ctx_obj,
    registry = app_registry,
    # isolate(): these run from inside the ellmer tool loop, which is reached
    # through a promise callback. Reading a reactiveValues field there must not
    # depend on being in a reactive consumer, and must not create a dependency.
    policy   = function() autonomy_policy(
      shiny::isolate(ps$autonomy_level) %||% "L1"),
    world    = function() list(plan_active = FALSE,
                               running_heavy = length(jm_running(jobs)),
                               minutes_used = 0, now = Sys.time()),
    request_navigate = function(tab) ps$nav_request(list(tab = tab, at = Sys.time())),
    request_prefill  = function(step_id, params)
      ps$prefill_request(list(step_id = step_id, params = params, at = Sys.time())),
    propose = proposal_sink(ps),
    run_log = run_log,
    log = function(entry) {
      ps$last_tool_decision <- entry
      message("[gate] ", entry$tool, " -> ", entry$verdict,
              if (!is.null(entry$code)) paste0(" (", entry$code, ")") else "")
      if (!identical(entry$code, "PROPOSED"))
        rl_append(run_log, "tool_call", tool = entry$tool, class = entry$class,
                  verdict = entry$verdict, code = entry$code, level = entry$level,
                  step = entry$step)
    }
  )

  local({
    client <- shiny::isolate(ps$chat_client)   # server body is not a consumer
    if (!is.null(client))
      tryCatch(register_gs4pb_tools(client, agent_context),
               error = function(e)
                 message("tools not registered: ", conditionMessage(e)))
    else message("no chat client — is ANTHROPIC_API_KEY set?")
  })

  # Mounted after the tools so the approval cards share the agent context.
  chatModuleServer("ai_chat_mod", ps, reactive(input$sidebarMenu), actx = agent_context)

  observeEvent(input$fake_proposal, {
    chk <- check_step("me_cv", step_ctx_obj, overrides = list(k = 5L),
                      registry = app_registry)
    if (!isTRUE(chk$ok)) { showNotification(format(chk), type = "error"); return() }
    p <- agent_context$propose(new_proposal(NULL, app_registry$me_cv,
                                            params = chk$params, overrides = list(k = 5L),
                                            class = "compute_heavy"))
    rl_append(run_log, "proposal", proposal_id = p$id, step = "me_cv",
              params = list(k = 5L), source = "debug", level = shiny::isolate(ps$autonomy_level))
    updateTabItems(session, "sidebarMenu", "ai_chat")
  })

  output$mecv_status <- renderText({
    jobs_tick()
    t <- jm_latest(jobs, "me_cv")
    if (is.null(t)) return("No ME CV job yet.")
    s <- jm_status(jobs, t)
    paste0("[", s$status, " ", s$elapsed_sec, "s] ", s$log)
  })

  observeEvent(ps$nav_request(), {
    req(ps$nav_request())
    updateTabItems(session, "sidebarMenu", ps$nav_request()$tab)
  }, ignoreNULL = TRUE)

  observeEvent(ps$prefill_request(), {
    r <- ps$prefill_request(); req(r)
    step <- app_registry[[r$step_id]]; if (is.null(step)) return()
    resolved <- resolve_step_params(step, step_ctx_obj, r$params)
    for (nm in names(r$params)) {
      spec <- step$params[[nm]]; if (is.null(spec)) next
      iid <- param_input_id(spec, resolved); if (is.null(iid)) next
      v <- r$params[[nm]]
      switch(spec$type,
        integer = , number = updateNumericInput(session, iid, value = v),
        boolean = updateCheckboxInput(session, iid, value = isTRUE(v)),
        updateSelectInput(session, iid, selected = v))
    }
    showNotification(paste0("Assistant set ", length(r$params),
                            " parameter(s) for ", step$title, "."),
                     type = "message", duration = 5, session = session)
  }, ignoreNULL = TRUE)

  output$probe <- renderText({
    r <- gs4pb_api_reachable()
    paste0(
      "API reachable : ", r$ok, if (!r$ok) paste0(" (", r$code, ")") else "", "\n",
      "chat client   : ", !is.null(ps$chat_client), "\n",
      "model         : ", gs4pb_chat_model(), "\n",
      "autonomy      : ", ps$autonomy_level %||% "L1", "\n",
      "tools         : ", length(GS4PB_TOOL_CLASSES), " registered\n",
      "registry      : ", length(app_registry), " steps"
    )
  })
}

shinyApp(ui, server)
