

library(renv)
options(java.parameters = "-Xmx30g")
options(error=NULL)
installed_packages <- renv::dependencies()$Package
lapply(installed_packages, library, character.only = TRUE)

### Change source file path to working directory

FN <- paste(getwd(),"/GS_Pipeline_Jan_2026_FnsApp.R",sep="")
source(FN)

reticulate::use_virtualenv("./renv/python/virtualenvs/renv-python-3.12", required = TRUE)

## Set the file upload limit to X MB
options(shiny.maxRequestSize=1000*1024^2)
library(shiny)
library(shinydashboard)
library(shinyFiles)
library(fs)
library(htmlwidgets)
library(DT)

### Async support
library(future)
library(promises)
plan(multisession, workers = 4)

# AI module and MCP
library(jsonlite)
library(base64enc)
source("ai_module/pipeline_state.R")
source("ai_module/action_registry.R")
source("ai_module/profiler.R")
source("ai_module/job_manager.R")
source("ai_module/run_log.R")
source("ai_module/autonomy.R")
source("ai_module/approvals.R")
source("ai_module/plans.R")
source("ai_module/plan_runner.R")
source("ai_module/agent_tools.R")
source("ai_module/system_prompt.R")
source("ai_module/context_builder.R")
source("ai_module/provider.R")
source("ai_module/chat_module.R")

# Initialise pipeline state JSON path (used by MCP server + AI chat)
ps_json_path <- tempfile(fileext = ".json")


# Custom CSS to make primary box black

custom_css <- tags$style(HTML("

   /* ── Home page ── */
   /* The lede and the headings are sized to match the flowchart's own text.
      The diagram is an SVG of viewBox width 760 whose labels are 13 units, and
      it is drawn at width 100%, so its text lands on screen at
      13 / 760 = 1.711% of the box width and grows with the window. A fixed px
      cannot follow that: it matched at one width and looked small at every
      other. 1.711cqw is the same fraction of the same box, so the two track
      each other exactly. The clamp floor keeps prose readable in a narrow
      column, where matching the diagram would mean 8px text, and the px rule
      below is the fallback wherever container queries are unsupported. */
   .gs4pb-home-lede {
     font-size: 16px; line-height: 1.6; color: #35414b;
     text-align: center;
   }
   .gs4pb-home-h {
     margin: 18px 0 8px 0; font-size: 16px; font-weight: 600; color: #2c5282;
     border-bottom: 1px solid #e3eaf0; padding-bottom: 5px;
   }
   .gs4pb-home-about .box-body { container-type: inline-size; }
   .gs4pb-home-about .gs4pb-home-lede,
   .gs4pb-home-about .gs4pb-home-h {
     font-size: clamp(15px, 1.711cqw, 24px);
   }
   .gs4pb-home-note {
     font-size: 12.5px; color: #6c7a86; font-style: italic; margin-top: 10px;
   }

   .gs4pb-back-strip { margin: 0 0 12px 0; }
   .gs4pb-setup-back { margin: 2px 0 14px 0; }

   /* ── AI Instructions (Home side panel) ── */
   /* A narrow column, so the variable names sit on their own line above the
      description rather than beside it; a two-column table would wrap every
      cell to one word. */
   .gs4pb-ai-instr-lede { font-size: 13px; line-height: 1.55; color: #35414b; }
   .gs4pb-ai-instr { margin: 10px 0 0 0; }
   .gs4pb-ai-instr dt { margin-top: 9px; font-weight: 600; }
   .gs4pb-ai-instr dt:first-child { margin-top: 0; }
   .gs4pb-ai-instr dd {
     margin: 2px 0 0 0; font-size: 12.5px; line-height: 1.5; color: #4a5a68;
   }
   /* nowrap, not break-all: a variable name split across two lines reads as
      two different names (google_gem / ini). They are short enough to fit the
      column, and the line breaks at the spaces around them instead.
      No padded pill inline either: the side padding reads as a space before
      the following comma, as in 'openai , google_gemini'. */
   .gs4pb-ai-instr code, .gs4pb-ai-instr-note code, .gs4pb-ai-instr-lede code {
     font-size: 11.5px; padding: 0; background: none; color: #1f4e6b;
     white-space: nowrap; font-weight: 600;
   }
   .gs4pb-ai-instr dt code {
     padding: 1px 5px; background: #eef4f8; border-radius: 3px;
   }
   /* Copyable blocks. white-space: pre with overflow-x so the run command keeps
      its shape in a narrow column rather than reflowing into prose. */
   .gs4pb-ai-instr-cap {
     margin: 13px 0 0 0; font-size: 10.5px; font-weight: 700; color: #7b8894;
     text-transform: uppercase; letter-spacing: .06em;
   }
   .gs4pb-ai-instr-pre {
     margin: 5px 0 0 0; padding: 8px 9px; background: #f6f9fb;
     border: 1px solid #dfe8ef; border-radius: 4px; color: #1f4e6b;
     font-size: 10.5px; line-height: 1.6; white-space: pre; overflow-x: auto;
   }
   .gs4pb-ai-instr-note {
     margin-top: 12px; padding-top: 9px; border-top: 1px solid #e3eaf0;
     font-size: 12.5px; line-height: 1.5; color: #4a5a68;
   }

   /* ── Workflow split diagram ── */
   .gs4pb-diagram { margin: 14px 0 2px 0; }
   .gs4pb-diagram svg { width: 100%; height: auto; display: block; }
   .gs4pb-dg-step   { fill: #f6f9fb; stroke: #cfe0ec; stroke-width: 1; }
   .gs4pb-dg-shared { fill: #eef4f8; stroke: #9fc0d6; }
   .gs4pb-dg-se     { fill: #f4f8fb; stroke: #cfe0ec; }
   .gs4pb-dg-me     { fill: #f0f9f4; stroke: #c6e5d4; }
   .gs4pb-dg-final  { fill: #fdf6e6; stroke: #f0c070; }
   /* Optional side analyses. Pink-orange rather than the shared blue, because
      the pipeline runs straight past this node if you skip it. */
   .gs4pb-dg-optional { fill: #fdeadd; stroke: #f0ab7e; }
   .gs4pb-dg-opttxt   { fill: #8a4718; }
   .gs4pb-dg-steptxt {
     font-family: inherit; font-size: 13px; fill: #35414b; text-anchor: middle;
   }
   .gs4pb-dg-finaltxt { font-weight: 600; fill: #8a5d08; }
   .gs4pb-dg-head-se { fill: #3c8dbc; }
   .gs4pb-dg-head-me { fill: #00a65a; }
   .gs4pb-dg-branchtxt {
     font-family: inherit; font-size: 13px; font-weight: 700; fill: #ffffff;
     letter-spacing: 0.05em; text-anchor: middle;
   }
   .gs4pb-dg-line { stroke: #8aa7bb; stroke-width: 2; fill: none; }
   .gs4pb-dg-head { fill: #8aa7bb; }

   /* Center-align box titles */
   .box.box-primary .box-header h3 {
        text-align: center;
        font-weight: bold;
        width: 100%;
   }
  
   .box.box-primary {
    border-top-color: black !important;
   }
   
  .box.box-primary > .box-header {
    background-color: black !important;
    color: white !important;
    border-bottom: 2px solid #4CAF50;
  }

  /* Dark-green notification text on the blue shinydashboard background */
  .shiny-notification {
    color: darkgreen !important;
    font-weight: bold;
    font-size: 125%;
  }
  .shiny-notification-message {
    color: darkgreen !important;
    font-weight: bold;
    font-size: 125%;
  }

  /* ── Floating AI chat widget ── */
  .gs4pb-float-toggle-btn {
    position: fixed !important;
    bottom: 24px !important;
    right: 24px !important;
    z-index: 9999 !important;
    width: 54px !important;
    height: 54px !important;
    border-radius: 50% !important;
    background: #222d32 !important;
    color: white !important;
    border: none !important;
    font-size: 24px !important;
    cursor: pointer !important;
    box-shadow: 0 3px 12px rgba(0,0,0,0.30) !important;
    line-height: 54px !important;
    text-align: center !important;
    padding: 0 !important;
  }
  .gs4pb-float-toggle-btn:hover { background: #1a1f23 !important; }

  .gs4pb-float-panel {
    position: fixed !important;
    bottom: 24px !important;
    right: 24px !important;
    z-index: 9998 !important;
    width: 390px !important;
    flex-direction: column !important;
    background: white !important;
    border-radius: 10px !important;
    box-shadow: 0 4px 20px rgba(0,0,0,0.22) !important;
    overflow: hidden !important;
  }
  .gs4pb-float-header {
    background: #222d32 !important;
    color: white !important;
    padding: 9px 14px !important;
    display: flex !important;
    justify-content: space-between !important;
    align-items: center !important;
    font-weight: bold !important;
    font-size: 14px !important;
  }
  .gs4pb-float-minimize {
    background: none !important;
    border: none !important;
    color: white !important;
    font-size: 20px !important;
    cursor: pointer !important;
    line-height: 1 !important;
    padding: 0 4px !important;
  }
  .gs4pb-float-body {
    flex: 1 !important;
    padding: 4px !important;
    overflow: hidden !important;
  }

  /* ── Image upload for AI chat ── */
  /* Collapse margin only; do NOT hide all label elements -- Shiny wraps the  */
  /* file button inside a label.input-group-btn, so hiding all labels hides   */
  /* the button too. Only hide the Shiny text-label (.control-label).         */
  .gs4pb-img-upload .form-group   { margin-bottom: 0 !important; }
  .gs4pb-img-upload .control-label { display: none !important; }
  /* Hide filename text box while keeping it in layout (width:0 avoids table  */
  /* collapse in Bootstrap 3 input-group / display:table).                    */
  .gs4pb-img-upload .form-control[readonly] {
    width: 0 !important;
    padding: 0 !important;
    border: none !important;
    min-width: 0 !important;
    overflow: hidden !important;
  }
  /* Style the Attach button */
  .gs4pb-img-upload .btn-file {
    padding: 3px 9px !important;
    font-size: 12px !important;
    background-color: #f0f0f0 !important;
    border: 1px solid #ccc !important;
    border-radius: 4px !important;
    color: #333 !important;
    cursor: pointer !important;
    white-space: nowrap !important;
  }
  .gs4pb-img-upload .btn-file:hover { background-color: #e0e0e0 !important; }

  /* Staged image preview strip */
  .gs4pb-img-preview {
    display: flex;
    align-items: center;
    gap: 6px;
    padding: 4px 6px;
    background: #f8f9fa;
    border: 1px solid #dee2e6;
    border-radius: 5px;
    margin-top: 4px;
  }
  .gs4pb-img-preview img {
    max-height: 52px;
    max-width: 80px;
    border-radius: 3px;
    object-fit: cover;
  }
  .gs4pb-img-preview .gs4pb-img-fname {
    font-size: 11px;
    color: #555;
    flex: 1;
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .gs4pb-img-preview .gs4pb-img-clear {
    background: none !important;
    border: none !important;
    color: #999 !important;
    font-size: 16px !important;
    line-height: 1 !important;
    padding: 0 2px !important;
    cursor: pointer !important;
  }
  .gs4pb-img-preview .gs4pb-img-clear:hover { color: #c00 !important; }

  /* Inline image in chat bubble */
  .gs4pb-chat-img {
    display: block;
    max-width: 100%;
    max-height: 220px;
    border-radius: 6px;
    margin-bottom: 6px;
  }

"))

###

# A way back to the assistant from any page that exists because the user has to
# do something themselves. Each gets its own input id so the three buttons do
# not collide; they all mean the same thing to the server.
# The two setup controls, side by side. They live on the assistant page rather
# than Home, because that is where the user is when they need them.
#
# Built here in app.R and NOT inside chatModuleUI(), deliberately: these are
# main-UI inputs. `workflow_select` and `directory` are read all over the
# server by their bare ids, and anything emitted from inside the module would
# be namespaced to `ai_chat_mod-...` and silently stop matching — the same trap
# as shinyjs::click() without asis = TRUE.
# Numbered 2 and 3 because Assistant Autonomy, directly above them in the same
# side panel, is step 1.
gs4pb_setup_panels <- function() tagList(
  box(width = 12, title = "2. Select Workflow", solidHeader = TRUE, status = "primary",
      selectizeInput(
        inputId  = "workflow_select",
        label    = NULL,
        choices  = c("NULL" = "", "Single Environment (SE)" = "SE",
                     "Multi Environment (ME)"  = "ME"),
        selected = NULL,
        options  = list(placeholder = "-- Select a workflow --"),
        width    = "100%"
      ),
      tags$p(class = "gs4pb-setup-hint",
             "Single Environment pools trials; Multi Environment models",
             "genotype-by-environment effects per site-year.")
  ),
  box(width = 12, title = "3. Set Output Directory", solidHeader = TRUE, status = "primary",
      shinyDirButton("directory", "Select Output Directory", "Please select a folder"),
      tags$br(), tags$br(),
      verbatimTextOutput("dir_path"),
      tags$p(class = "gs4pb-setup-hint",
             "Logs, result tables and plots are written here, and it is",
             "where the assistant exports the transcript and run log.")
  )
)

gs4pb_back_to_assistant <- function(id) tags$div(
  class = "gs4pb-back-strip",
  actionButton(id, label = tagList(icon("robot"), " Back to the AI Assistant"),
               class = "btn btn-primary btn-sm")
)

# ── Where the workflow splits ────────────────────────────────────────────────
# Inline SVG rather than a PNG: it stays sharp at any width, the labels are real
# text, and it can be corrected in a diff. None of the bundled pipeline images
# shows the SE/ME fork, which is the one thing a new user has to decide.
#
# Geometry: everything shared is centred on x = 380; the two branches sit on
# x = 190 and x = 570 and rejoin at the bottom.
gs4pb_workflow_diagram <- function() {
  box_w   <- 300
  lx      <- 40            # left branch x
  rx      <- 420           # right branch x
  step_h  <- 32
  # Shifted down by 54 when the optional-analysis node was added above the fork.
  step_y  <- c(260, 300, 340, 380)

  se_steps <- c("Merge with SE phenotypes",
                "Optimise training population (optional)",
                "Cross-validation — single or multi-trait",
                "Predict GEBVs")
  me_steps <- c("Merge with ME phenotypes",
                "Enviromics covariates & kernel (optional)",
                "ME cross-validation",
                "Predict ME GEBVs")

  stepbox <- function(x, y, label, cls) tags$g(
    tags$rect(x = x, y = y, width = box_w, height = step_h, rx = 4,
              class = paste0("gs4pb-dg-step ", cls)),
    tags$text(x = x + box_w / 2, y = y + step_h / 2 + 4,
              class = "gs4pb-dg-steptxt", label)
  )

  tags$div(
    class = "gs4pb-diagram",
    tags$svg(
      xmlns = "http://www.w3.org/2000/svg", viewBox = "0 0 760 524",
      role = "img", `aria-labelledby` = "gs4pb-dg-title gs4pb-dg-desc",
      tags$title(id = "gs4pb-dg-title", "Where the GS4PB workflow splits"),
      tags$desc(id = "gs4pb-dg-desc",
                paste("Genotypes and phenotypes are uploaded, then markers and taxa",
                      "are filtered and imputed. Optional genetic data analysis —",
                      "principal components and the genomic kinship matrix — can be",
                      "run at that point. The pipeline then splits into a",
                      "Single Environment branch (merge with SE phenotypes, optional",
                      "training population optimisation, single or multi-trait",
                      "cross-validation, GEBVs) and a Multi Environment branch (merge",
                      "with ME phenotypes, optional enviromics kernel, ME",
                      "cross-validation, ME GEBVs). Both end in a selection decision.")),
      tags$defs(
        tags$marker(id = "gs4pb-dg-arrow", viewBox = "0 0 10 10",
                    refX = "8", refY = "5", markerWidth = "6", markerHeight = "6",
                    orient = "auto-start-reverse",
                    tags$path(d = "M 0 0 L 10 5 L 0 10 z", class = "gs4pb-dg-head"))
      ),

      # -- shared stages --
      tags$rect(x = 230, y = 12, width = box_w, height = 40, rx = 5,
                class = "gs4pb-dg-step gs4pb-dg-shared"),
      tags$text(x = 380, y = 37, class = "gs4pb-dg-steptxt",
                "Upload genotypes (VCF) and phenotypes"),
      tags$line(x1 = 380, y1 = 52, x2 = 380, y2 = 72,
                class = "gs4pb-dg-line", `marker-end` = "url(#gs4pb-dg-arrow)"),
      tags$rect(x = 230, y = 74, width = box_w, height = 40, rx = 5,
                class = "gs4pb-dg-step gs4pb-dg-shared"),
      tags$text(x = 380, y = 99, class = "gs4pb-dg-steptxt",
                "Filter markers and taxa, then impute"),

      # -- optional side analyses, before the split --
      # On the main line because that is where they happen, but coloured and
      # labelled as optional: the pipeline goes straight to the fork if you
      # skip them.
      tags$line(x1 = 380, y1 = 114, x2 = 380, y2 = 126,
                class = "gs4pb-dg-line", `marker-end` = "url(#gs4pb-dg-arrow)"),
      tags$rect(x = 230, y = 128, width = box_w, height = 40, rx = 5,
                class = "gs4pb-dg-step gs4pb-dg-optional"),
      tags$text(x = 380, y = 146, class = "gs4pb-dg-steptxt gs4pb-dg-opttxt",
                "Genetic data analysis (optional)"),
      tags$text(x = 380, y = 160, class = "gs4pb-dg-steptxt gs4pb-dg-opttxt",
                "PC analysis · genomic kinship (G matrix)"),

      # -- the fork --
      tags$line(x1 = 380, y1 = 168, x2 = 380, y2 = 196, class = "gs4pb-dg-line"),
      tags$line(x1 = 190, y1 = 196, x2 = 570, y2 = 196, class = "gs4pb-dg-line"),
      tags$line(x1 = 190, y1 = 196, x2 = 190, y2 = 218,
                class = "gs4pb-dg-line", `marker-end` = "url(#gs4pb-dg-arrow)"),
      tags$line(x1 = 570, y1 = 196, x2 = 570, y2 = 218,
                class = "gs4pb-dg-line", `marker-end` = "url(#gs4pb-dg-arrow)"),

      # -- branch headers --
      tags$rect(x = lx, y = 220, width = box_w, height = 32, rx = 4,
                class = "gs4pb-dg-head-se"),
      tags$text(x = lx + box_w / 2, y = 241, class = "gs4pb-dg-branchtxt",
                "SINGLE ENVIRONMENT (SE)"),
      tags$rect(x = rx, y = 220, width = box_w, height = 32, rx = 4,
                class = "gs4pb-dg-head-me"),
      tags$text(x = rx + box_w / 2, y = 241, class = "gs4pb-dg-branchtxt",
                "MULTI ENVIRONMENT (ME)"),

      # -- branch stages --
      lapply(seq_along(se_steps),
             function(i) stepbox(lx, step_y[i], se_steps[i], "gs4pb-dg-se")),
      lapply(seq_along(me_steps),
             function(i) stepbox(rx, step_y[i], me_steps[i], "gs4pb-dg-me")),

      # -- rejoin --
      tags$line(x1 = 190, y1 = 412, x2 = 190, y2 = 442, class = "gs4pb-dg-line"),
      tags$line(x1 = 570, y1 = 412, x2 = 570, y2 = 442, class = "gs4pb-dg-line"),
      tags$line(x1 = 190, y1 = 442, x2 = 570, y2 = 442, class = "gs4pb-dg-line"),
      tags$line(x1 = 380, y1 = 442, x2 = 380, y2 = 466,
                class = "gs4pb-dg-line", `marker-end` = "url(#gs4pb-dg-arrow)"),
      tags$rect(x = 280, y = 468, width = 200, height = 40, rx = 5,
                class = "gs4pb-dg-step gs4pb-dg-final"),
      tags$text(x = 380, y = 493, class = "gs4pb-dg-steptxt gs4pb-dg-finaltxt",
                "Selection decision")
    )
  )
}

ui <- dashboardPage(skin="black",
  dashboardHeader(title = "GS4PB App"),
  
   
  dashboardSidebar(
    sidebarMenu(
      id = "sidebarMenu",
      # Three pages carry the whole agentic session: Home says what the app is
      # and takes the two settings, the assistant plans and runs the work, and
      # Upload Data is the one part no assistant can do for you.
      menuItem("Home", tabName = "home", icon = icon("home")),
      menuItem("GS4PB Agentic AI Assistant", tabName = "ai_chat", icon = icon("robot")),

      # Deliberately outside the troubleshooting group below: the file chooser
      # is the browser's, so load_vcf is declared agent_runnable = FALSE and
      # uploading stays the user's job at every autonomy level.
      menuItem("Upload Data", tabName = "upload_data", icon = icon("upload"),
               menuSubItem("Load Genotypic Data", tabName = "loadGeno", icon = icon("dna")),
               menuSubItem("Load Phenotypic Data (SE)", tabName = "phenotypic_data_se",
                           icon = icon("chart-bar")),
               menuSubItem("Load Phenotypic Data (ME)", tabName = "phenotypic_data_me",
                           icon = icon("chart-bar")),
               # Enviromics belongs here for the same reason: it is an upload
               # (location coordinates) plus a fetch the user initiates, not a
               # processing step the assistant can run for them. It was under
               # "Enviromics Data Processing" in the ME workflow, which put a
               # user task inside the group that becomes Troubleshooting at L3.
               menuSubItem("Get Enviromics Data", tabName = "EnvrData",
                           icon = icon("cloud"))
      ),

      # Everything below is the manual pipeline. At L0-L2 it is how the work gets
      # done, so it sits at the top level. At L3-L4 the assistant runs these
      # steps and the tabs are only for looking at what it did, so this header
      # appears above them and groups them as troubleshooting. The menus are
      # collapsed parents either way, so nothing is expanded until asked for.
      tags$li(id = "gs4pb-ts-header", class = "header gs4pb-ts-header",
              tags$span(class = "gs4pb-ts-title", "Troubleshooting"),
              tags$span(class = "gs4pb-ts-sub", "the assistant runs these for you")),

      menuItem("Genotypic Data Processing",tabName="genotypic_data",icon = icon("database"),
               menuSubItem("Filter Genotypic Data",tabName="filterGeno",icon=icon("filter")),
               menuSubItem("Impute Genotypic Data",tabName="imputeGeno",icon=icon("pen")),
               # Genetic Data Analysis belongs to genotype processing: PCA and the
               # G matrix are both computed from one of the genotype tables the
               # three steps above produce.
               menuItem("Genetic Data Analysis", tabName="gda_parent", icon=icon("dna"),
                        menuSubItem("Overview",        tabName="gda_home",    icon=icon("info-circle")),
                        menuSubItem("PC Analysis",     tabName="pcaGeno",     icon=icon("chart-area")),
                        menuSubItem("Genomic Kinship", tabName="genoKinship", icon=icon("th"))
               )
      ),

      # Phenotypic Data Processing is not listed here any more: it is an upload,
      # so it lives on Upload Data with the VCF rather than halfway down a
      # workflow the assistant otherwise runs end to end.
      menuItem("Single Env GP Workflow",tabName = "SE Workflow", icon =icon("project-diagram"),
               menuItem("Merge Geno-Pheno Data", tabName = "geno_pheno_merge_se", icon = icon("code-branch")),
	  
               menuItem("Optimize Training Population", tabName = "optimize_training", icon = icon("users")),
               menuItem("Cross Validations", tabName = "cross_validations", icon = icon("check-circle"),
                        menuSubItem("Single Trait CV",tabName="STCV",icon=icon("check-circle")),
                        menuSubItem("Multi-trait CV",tabName="MTCV",icon=icon("check-circle"))
               ),
               menuItem("Genomic Prediction", tabName = "genomic_prediction", icon = icon("chart-line"), 
                        menuSubItem("Single Trait GP",tabName="STGP",icon=icon("chart-line")),
                        menuSubItem("Multi-trait GP",tabName="MTGP",icon=icon("chart-line"))
               )
      ),          
          
      menuItem("Multi-env GP Workflow",tabName = "ME Workflow", icon =icon("project-diagram"),
        menuItem("Merge Geno-Pheno Data", tabName = "geno_pheno_merge_me", icon = icon("code-branch")),
       
        # "Get Enviromics Data" moved to Upload Data: it is the user's own
        # upload-and-fetch step. What stays here is the processing the
        # assistant can run.
        menuItem("Enviromics Data Processing", tabName = "enviromics", icon = icon("cloud"),
                 menuSubItem("Get Environmental Kinship",tabName="EnvK",icon=icon("cloud"))
        ),
        menuItem("Cross Validations", tabName = "cross_validations", icon = icon("check-circle"),
                 menuSubItem("Single Trait ME CV",tabName="MECV",icon=icon("check-circle"))
        ),
        menuItem("Genomic Prediction", tabName = "genomic_prediction", icon = icon("chart-line"),
                 menuSubItem("Single Trait ME GP",tabName="MEGP",icon=icon("chart-line"))
        )
      )
  )),


  dashboardBody(
    # Required for any shinyjs::enable/disable/show/hide to have an effect. Without
    # it those calls fail silently, which disabled the whole AlphaPlantImpute
    # workflow: "Impute Data" is created disabled and is only ever re-enabled via
    # shinyjs::enable("impute_APIdata"), so neither building a library nor
    # uploading a prebuilt .phase could unlock it. The plot show/hide calls in the
    # SE:ST and SE:MT GP tabs were inert for the same reason.
    shinyjs::useShinyjs(),
    custom_css,  # Include custom CSS

    # MathJax v3 full build — includes all TeX extensions (boldsymbol, ams, etc.) pre-loaded
    # tex-chtml-full avoids lazy-loading issues that caused boldsymbol to render as comma
    tags$script(HTML("
      MathJax = {
        tex: { inlineMath: [['$','$']], displayMath: [['$$','$$']], processEscapes: true },
        options: { skipHtmlTags: ['script','noscript','style','textarea','pre','code'] }
      };
    ")),
    tags$script(src = "https://cdn.jsdelivr.net/npm/mathjax@3/es5/tex-chtml-full.js",
                async = NA),

    # Re-typeset MathJax whenever new content appears in either chat widget.
    # Debounced 250 ms so MathJax runs AFTER shinychat finishes inserting the
    # full message (markdown→HTML render + text node fill can be two mutations).
    # characterData:true catches text-node updates in addition to element inserts.
    tags$script(HTML("
      function gs4pb_mathjax_observe(selector) {
        var el = document.querySelector(selector);
        if (!el) return false;
        var timer = null;
        new MutationObserver(function() {
          clearTimeout(timer);
          timer = setTimeout(function() {
            if (window.MathJax && MathJax.typesetPromise) {
              MathJax.typesetPromise([el]).catch(function(e) {});
            }
          }, 250);
        }).observe(el, { childList: true, subtree: true, characterData: true });
        return true;
      }
      // Poll until both chat containers exist (they may be lazy-rendered)
      var gs4pb_mjx_init = setInterval(function() {
        var a = gs4pb_mathjax_observe('#ai_chat_mod-chat');
        var b = gs4pb_mathjax_observe('#ai_float_mod-chat');
        if (a && b) clearInterval(gs4pb_mjx_init);
      }, 800);
    ")),

    # Force external links inside chat widgets to open in a new tab.
    # Without this, clicking a URL navigates the Shiny session away (app "crash").
    tags$script(HTML("
      function gs4pb_newTab_observe(selector) {
        var el = document.querySelector(selector);
        if (!el) return false;
        function fixLinks(root) {
          root.querySelectorAll('a[href]').forEach(function(a) {
            if (!a.href.startsWith(window.location.origin) && a.target !== '_blank') {
              a.setAttribute('target', '_blank');
              a.setAttribute('rel', 'noopener noreferrer');
            }
          });
        }
        new MutationObserver(function() { fixLinks(el); })
          .observe(el, { childList: true, subtree: true });
        fixLinks(el);
        return true;
      }
      var gs4pb_nt_init = setInterval(function() {
        var a = gs4pb_newTab_observe('#ai_chat_mod-chat');
        var b = gs4pb_newTab_observe('#ai_float_mod-chat');
        if (a && b) clearInterval(gs4pb_nt_init);
      }, 800);
    ")),

    # JS: hide all workflow tabs on load; show relevant ones after workflow selection
    # JS: trigger a Shiny input value from the server (used to auto-send "Hi" to chat)
    tags$script(HTML("
      Shiny.addCustomMessageHandler('gs4pb-trigger-input', function(data) {
        Shiny.setInputValue(data.id, data.value, {priority: 'event'});
      });
    ")),
    # Sidebar visibility has two independent inputs, so they are kept apart and
    # re-applied together:
    #
    #   workflow  — which pipeline menus are relevant at all (none until a
    #               workflow is chosen; then the shared genotype menus plus the
    #               SE or the ME branch)
    #   autonomy  — whether those menus are the way the work gets done (L0-L2)
    #               or a place to inspect what the assistant did (L3-L4), which
    #               is what the TROUBLESHOOTING header marks
    #
    # Applying them in one function means neither can undo the other, which is
    # what happened when the workflow handler alone called .toggle().
    tags$script(HTML("
      var gs4pbMode = { workflow: '', autonomy: 'L1' };

      function sidebarItem(txt) {
        return $('.sidebar-menu li').filter(function() {
          return $(this).find('> a > span:first').text().trim() === txt;
        });
      }

      // menuSubItem() renders its label as a bare text node rather than a
      // span, so sidebarItem() cannot see it. Sub-items are matched on the tab
      // id instead, which is on the anchor and cannot drift from the label.
      function sidebarTab(tabName) {
        return $('.sidebar-menu li').filter(function() {
          return $(this).children('a').data('value') === tabName;
        });
      }

      function gs4pbApplySidebar() {
        var wf   = gs4pbMode.workflow;
        var auto = gs4pbMode.autonomy;
        var anyWf   = (wf === 'SE' || wf === 'ME');
        var agentic = (auto === 'L3' || auto === 'L4');

        var groups = sidebarItem('Genotypic Data Processing')
          .add(sidebarItem('Single Env GP Workflow'))
          .add(sidebarItem('Multi-env GP Workflow'));

        // Upload Data is never grouped under Troubleshooting: the file chooser
        // belongs to the browser, so this stays the user's job at every level.
        sidebarItem('Upload Data').toggle(anyWf);
        sidebarTab('phenotypic_data_se').toggle(wf === 'SE');
        sidebarTab('phenotypic_data_me').toggle(wf === 'ME');
        // Enviromics is multi-environment only, so it follows the ME
        // phenotype tab rather than being visible under SE.
        sidebarTab('EnvrData').toggle(wf === 'ME');

        sidebarItem('Genotypic Data Processing').toggle(anyWf);
        sidebarItem('Single Env GP Workflow').toggle(wf === 'SE');
        sidebarItem('Multi-env GP Workflow').toggle(wf === 'ME');

        // The header is a label for the group, so it is pointless on its own.
        $('#gs4pb-ts-header').toggle(agentic && anyWf);
        groups.toggleClass('gs4pb-ts-grouped', agentic);

        // Leaving a tree open across a mode change makes the grouping
        // unreadable; close them so the group reads as one shut section.
        // AdminLTE marks an open tree with menu-open on the child <ul>, not on
        // the <li>, so filtering the li by .menu-open matched nothing and the
        // trees stayed open.
        // No animation: AdminLTE animates the same element on its own click
        // handler, and the two slides fought — the tree was left at display
        // block with height 0, so it read as open to everything that asked.
        if (agentic) {
          groups.removeClass('active menu-open')
                .children('ul.treeview-menu')
                .removeClass('menu-open')
                .stop(true, true)
                .hide();
        }
      }

      $(document).on('shiny:sessioninitialized', function() { gs4pbApplySidebar(); });

      $(document).on('shiny:inputchanged', function(e) {
        if (e.name === 'workflow_select') {
          gs4pbMode.workflow = e.value || '';
          gs4pbApplySidebar();
        }
      });

      // The autonomy selector lives inside the chat module, so its input id is
      // namespaced; the server echoes the level here instead of this script
      // having to know the namespace.
      Shiny.addCustomMessageHandler('gs4pb-autonomy-mode', function(data) {
        gs4pbMode.autonomy = data.level || 'L1';
        gs4pbApplySidebar();
      });
    ")),
    floatingChatUI("ai_float_mod"),   # Persistent floating chat — always visible across all tabs
    tabItems(
      # Home — what GS4PB is, which of the two workflows you are running, and
      # the two settings the assistant needs before it can plan anything.
      tabItem(
        tabName = "home",
        fluidRow(
          column(4,
            # Above the two settings rather than beside them: it says what to do
            # with them, so it is read first and then collapsed out of the way.
            box(width = 12, title = "GS Pipeline Instructions", solidHeader = TRUE,
                status = "primary", collapsible = TRUE,
                verbatimTextOutput("pipeline_welcome")
            ),
            # How to point the assistant at a model. It sits under the pipeline
            # instructions because it is the optional half of the app: the
            # pipeline above runs whether or not any of this is set. Same four
            # settings as step 3 of the README, so the two cannot drift.
            box(width = 12, title = "AI Instructions", solidHeader = TRUE,
                status = "primary", collapsible = TRUE,
                tags$p(class = "gs4pb-ai-instr-lede", HTML(paste0(
                  "The pipeline needs none of this. For an AI assistant ",
                  "alongside it, bring your own model: three variables and a ",
                  "key, in a file named <code>.env</code>."))),
                tags$p(class = "gs4pb-ai-instr-cap", ".env"),
                tags$pre(class = "gs4pb-ai-instr-pre", paste(
                  "GS4PB_CHAT_PROVIDER=anthropic",
                  "GS4PB_CHAT_MODEL=claude-opus-4-8",
                  "ANTHROPIC_API_KEY=sk-ant-...",
                  "# GS4PB_CHAT_BASE_URL=https://gw.example.edu",
                  sep = "\n")),
                # HTML() rather than a list of tags: htmltools puts each child
                # on its own line, which HTML renders as a space, so a trailing
                # tags$code() followed by "," comes out as "openai , google".
                tags$dl(class = "gs4pb-ai-instr",
                  tags$dt(tags$code("GS4PB_CHAT_PROVIDER")),
                  tags$dd(HTML(paste0(
                    "The service. <code>anthropic</code> is the default; also ",
                    "<code>openai</code>, <code>google_gemini</code>, ",
                    "<code>ollama</code>, or <code>openai_compatible</code> ",
                    "for an institutional gateway or a self-hosted model."))),
                  tags$dt(tags$code("GS4PB_CHAT_MODEL")),
                  tags$dd("A model id, passed through verbatim. Required for every provider except Anthropic."),
                  tags$dt(HTML("Your key, in that provider's own variable")),
                  tags$dd(HTML(paste0(
                    "<code>ANTHROPIC_API_KEY</code>, <code>OPENAI_API_KEY</code>, ",
                    "<code>GOOGLE_API_KEY</code>, or <code>GS4PB_CHAT_API_KEY</code> ",
                    "for any of them."))),
                  tags$dt(tags$code("GS4PB_CHAT_BASE_URL")),
                  tags$dd(HTML(paste0(
                    "The endpoint. Only for <code>openai_compatible</code> and ",
                    "local models; leave it out otherwise.")))
                ),
                tags$p(class = "gs4pb-ai-instr-cap", "Then start the container"),
                tags$pre(class = "gs4pb-ai-instr-pre", paste(
                  "docker run --env-file .env \\",
                  "  -p 3838:3838 \\",
                  "  umnlorenzgroup/gs4pb:agentic-latest",
                  sep = "\n")),
                # The reader is inside a container that has already started, so
                # the thing worth saying here, and not in the README, is that
                # none of this takes effect until the next one.
                tags$p(class = "gs4pb-ai-instr-note", HTML(paste0(
                  "Read once at start-up, so a change means a fresh ",
                  "<code>docker run</code>. The <strong>Assistant Model</strong> ",
                  "panel on the assistant page shows what is live in ",
                  "<em>this</em> container and whether your key was found, ",
                  "never the key itself.")))
            ),
            # "1. Select Workflow" and "2. Set Output Directory" moved to the
            # assistant page — see gs4pb_setup_panels() and the ai_chat tabItem.
            tags$div(
              class = "gs4pb-setup-back",
              actionButton("back_to_assistant",
                           label = tagList(icon("robot"), " Back to the AI Assistant"),
                           class = "btn btn-primary btn-block")
            )
          ),
          column(8,
            # The class goes on the column box so its .box-body can be the
            # query container the lede and headings size themselves against.
            tagAppendAttributes(class = "gs4pb-home-about",
            box(width = 12, title = "About GS4PB", solidHeader = TRUE, status = "primary",
                collapsible = TRUE,
                tags$p(class = "gs4pb-home-lede",
                       "GS4PB implements a genomic selection pipeline to go from",
                       "data upload to genomic predictions for selection decisions."),
                # Heading and its rule above the diagram, so "The two workflows"
                # introduces both the picture and the descriptions under it.
                # The picture shows the fork; the text below says which side to
                # take, which is why it follows rather than precedes it.
                tags$h4(class = "gs4pb-home-h", "The two workflows"),
                gs4pb_workflow_diagram(),
                tags$p(
                  tags$strong("Single Environment (SE)"), " treats the phenotypes as",
                  " one environment. Trials are pooled into a single value per line,",
                  " and breeding values are predicted for one trait at a time or for",
                  " several traits jointly. Use it when you want a ranking of lines",
                  " and genotype-by-environment effects are not the question."),
                tags$p(
                  tags$strong("Multi Environment (ME)"), " keeps the site-years apart",
                  " and models genotype-by-environment interaction across them,",
                  " optionally with environmental covariates from NASA POWER. Use it",
                  " to ask where a line performs well, not just how well it performs",
                  " on average."),
                tags$p(class = "gs4pb-home-note",
                       "Both share the same genotype preparation; they diverge once",
                       "genotypes are merged with phenotypes.")
            )),
            tags$p(class = "gs4pb-credits",
                   tags$strong("Contributors: "),
                   "Vishnu Ramasubramanian, Cleiton Wartha, Paolo Vitale, ",
                   "Sushan Ru, and Aaron Lorenz"),
            tags$p(class = "gs4pb-credits",
                   tags$strong("Contact: "),
                   "Vishnu Ramasubramanian — vramasub@umn.edu")
          )
        )
       ),
      
      tabItem(
        tabName = "loadGeno",
        # Uploading is the one thing the assistant cannot do for you, so every
        # Upload Data page carries the way back to it.
        gs4pb_back_to_assistant("back_geno"),
        fluidRow(
          box(width=12,title="Load Training and Target Data",solidHeader = TRUE,status="primary",
          tags$h4("Upload genotypic data in VCF file format. Genotypic data could include the training and target data in the same file 
                              or just the training data alone.If your data includes a target population, please upload the line IDs of target population in the right panel. 
                              If not leave it blank. Once you upload the target line IDs in csv format, 
                              select tehe column containing the target IDs")
          )
        ),
        tags$br(),
        fluidRow(
          box(width = 6, title = "Load Genotypic Data", solidHeader = TRUE, status = "primary",
              fileInput("infileVCF", "Upload Genotypic Data (VCF Format)", accept = ".vcf"),
              tags$br(),
              verbatimTextOutput("messageGenoStats"),
              tags$br()
          ),
          box(width = 6, title = "Load Target Info", solidHeader = TRUE, status = "primary",
              fileInput("infileTargetTable", "Upload Target Line IDs (CSV)", accept = ".csv"),
              selectInput(inputId="TargetIDCol","Select Target ID Col",choices=NULL,multiple=FALSE),
              verbatimTextOutput("messageTargetStats")
          )
        )    
      ),
    
      tabItem(
        tabName = "filterGeno",
        fluidRow(
          box(width=12,title="Filter Genotypic Data",solidHeader = TRUE,status="primary",
               tags$h4("Filter sites (markers) and taxa (lines) in genotype table using rTASSEL (Monier et al. 2022), if you uploaded a raw genotype file or a QC genotype file that requires filtering. For example, it is common to 
                    set minimum number of sites that are not missing to 80% of the lines in the input genotype data and set the MAF threshold to 0.02/0.05. 
                    If you uploaded a QC genotype file, you can choose to skip this step")
             )
        ),
        tags$br(),
       
        fluidRow(
          
              box(width=6,title= tags$strong(tags$h4("Filter Genotype Table Sites")),solidHeader=TRUE,status="primary",
                  numericInput(inputId="siteMinCnt","Minimum Site Count (TASSEL)",value = 0,min =0, max=0),
                  numericInput(inputId="MAF","Minimum Allele Frequency",value =0.02,min =0, max=0.5),
                  actionButton(inputId="FilterSites","Filter Genotype Table Sites"),
                  checkboxInput("setGenoFilt1Tas", "Use Filtered Genotypes From Filter Sites For Next Steps", TRUE)
              ),
          
              box(width=6,title= tags$strong(tags$h4("Filter Genotype Table Taxa")),solidHeader=TRUE,status="primary",
                 numericInput(inputId="minNotMissing","Minimum Not Missing (TASSEL)",value = 0.9,min =0.5, max=1),
                 tags$br(),
                 tags$br(),
                 tags$br(),
                 actionButton(inputId="FilterTaxa","Filter Genotype Table Taxa"),
                 checkboxInput("setGenoFilt2Tas", "Use Filtered Genotypes From Filter Taxa For Next Steps", TRUE)
            )
        ),
     
        box(width=6,title="Filtered Geno Sites",solidHeader = TRUE,status = "info",
         tags$h6(verbatimTextOutput("messageGenoFilt1"))
        ),
        box(width=6,title="Filtered Geno Taxa",solidHeader = TRUE,status = "info",
         tags$h6(verbatimTextOutput("messageGenoFilt2"))
        ),
       
        tags$br(),
        tags$br()
        
      ),
      
      tabItem(
        tabName = "imputeGeno",
        
        fluidRow(
          column(4, 
                 box(title = "Select Imputation Method", width = 12,solidHeader = TRUE,status="primary",
                     tags$br(),
                     # "Numeric" is temporarily withdrawn from the choices.
                     # getImputedData_Num() calls rTASSEL::imputeNumeric(), which
                     # hands a discrete GenotypeTable to TASSEL's
                     # numericaltransform ImputationPlugin. That plugin operates
                     # on numeric data and returns its input untouched: measured
                     # on PYT23, 135,103 missing calls (9.59%) before and after,
                     # identical under byMean TRUE/FALSE and 5/30 neighbours. The
                     # missing calls then surfaced much later as
                     # "eigen(K): infinite or missing values in 'x'" during ME CV.
                     # An R replacement exists and passes its tests, but stays out
                     # until it has been validated on more datasets. To re-enable,
                     # put "Numeric" back in `choices` — the server branch, the
                     # parameter panels and the pipeline function are all intact.
                     selectInput(inputId="imputeMet","Select Imputation Method",choices=c("LDKNNI","AlphaPlantImpute"),multiple=FALSE,selected="LDKNNI"),
                     tags$br(),
                     
                     # 
                     conditionalPanel(condition = "input.imputeMet == 'LDKNNI'",
                                      numericInput(inputId="l","Number of High LD Sites",value = 30,min =30,max=1000),
                                      numericInput(inputId="kImpute","Neighboring Samples",value =10,min =10, max=100),
									  numericInput(inputId="maxD","Masimum Distance",value =1e7,min =10, max=1e12)
                     ),
                     
                     
                     conditionalPanel(condition = "input.imputeMet == 'Numeric'",
                                      numericInput(inputId="nN","Number of Nearest Neighbors",value = 5,min =2,max=100),
                                      selectInput(inputId="Dist","Distance",choices=c("Euclidean", "Manhattan", "Cosine"),multiple=FALSE,selected="Euclidean"),
									  selectInput(inputId="isMean","Impute by Mean",choices=c(TRUE,FALSE),multiple=FALSE,selected= TRUE)
                     ),
                     
                     conditionalPanel(condition = "input.imputeMet == 'Numeric' || input.imputeMet == 'LDKNNI'",
                                      actionButton(inputId="Impute","Impute Genotype Scores"),
                                      tags$br(),
                                      tags$br(),
                                      tags$br()
                     ),
                     tags$br(),
                     tags$br(),
                     conditionalPanel(condition = "input.imputeMet == 'AlphaPlantImpute'",
                                      fileInput("inHapLib", "Load Prebuilt Haplotype Library (.phase)", accept = ".phase"),
                                      tags$br(),
                                      tags$br(),
                                      tags$br()
                     ),
                     
                     checkboxInput("setGenoImpTas", "Use Imputed Genotypes For Next Steps", TRUE), 
                     tags$br(),
                     downloadButton("ExportImpGenoDF", "Export Imputed Genotypes"),
                     tags$br(),
                     tags$br(),
                     # VCF export is only meaningful for the AlphaPlantImpute
                     # route: it rebuilds the file from imputed_out.genotypes +
                     # currentVCFIDTab.txt, which only that path writes.
                     conditionalPanel(
                       condition = "input.imputeMet == 'AlphaPlantImpute'",
                       downloadButton("ExportImpGenoVCF", "Export Imputed VCF"),
                       tags$br(),
                       tags$br()
                     ),
                     tags$br()
                )
          ),
          column(8, 
                     conditionalPanel(condition = "input.imputeMet == 'LDKNNI' || input.imputeMet == 'Numeric'",
                                      
                                    box(width = 12,title = "Impute Genotype Table",solidHeader = TRUE,status="primary",      
                                     tags$h4(
                                          "Impute missing genotype scores using rTASSEL (Monier et al. 2022), if you uploaded a raw genotype file or a QC genotype file with missing scores. 
                                           Available options include numeric imputation and imputation using LD-K-Nearest Neighbors method are availble. 
                                           For LD-KNN imputation set parameters l and K (Money et al. 2015). l corresponds to the number of high LD sites  
                                           and k corresponds to the number of neighboring samples that are used to impute scores.")
                                    ),
                               
                                    tags$br(),
                                    box(width=12,title="",solidHeader=TRUE,status="info",
                                           tags$h6(verbatimTextOutput("messageImpGeno1"))
                                    ),
                                    tags$br()
                                    
                     ),
                     conditionalPanel(condition = "input.imputeMet == 'AlphaPlantImpute'",
                                      uiOutput("APIUI")
                     )
            )
        )
     ),

  ### Genetic Data Analysis Home Tab ###
  tabItem(tabName = "gda_home",
    fluidRow(
      column(12,
        box(width=12, title=tags$strong("Genetic Data Analysis — Overview"),
            solidHeader=TRUE, status="primary",
          tags$div(
            tags$h4(tags$strong("This is an optional step.")),
            tags$p("The analyses in this section are not required for genomic prediction. You may
                    proceed directly to the SE or ME workflows after genotype processing. However,
                    these tools provide valuable insight into the genetic structure of your population
                    and can inform decisions about population stratification, marker quality, and
                    relationship matrix construction."),
            tags$hr(),
            tags$h4(tags$strong("Available Analyses")),
            tags$ul(
              tags$li(tags$strong("PC Analysis"), " — Compute principal components from the genotype
                      matrix to visualize population structure and stratification."),
              tags$li(tags$strong("Genomic Kinship (G Matrix)"), " — Estimate a genomic relationship
                      matrix (G matrix) using marker data. Includes QC filtering, G-matrix construction
                      (VanRaden, Yang, Legarra, or Price methods), diagnostics, optional fine-tuning
                      (blend/bend), kinship heatmap, and kinship PCA."),
              tags$li(tags$strong("Diagnostic GWAS"), tags$em(" — Coming soon."),
                      " A marker-based association analysis to identify putative QTL before genomic prediction.")
            ),
            tags$hr(),
            tags$p(tags$em("Note: Results from PC Analysis and Genomic Kinship are available
                             to the GS4PB AI Assistant for interpretation."))
          )
        )
      )
    )
  ),

	 ### PC Analysis Tab ###
	 tabItem(
	   tabName = "pcaGeno",
	   fluidRow(
	     column(4,
	       box(width=12, title="PC Analysis Settings", solidHeader=TRUE, status="primary",
	         tags$br(),
	         selectInput("pcGenoSel", "Select Genotype Table",
	                     choices = c("Raw"="Raw","Filtered 1"="Filtered 1",
	                                 "Filtered 2"="Filtered 2","Imputed"="Imputed"),
	                     selected = "Imputed"),
	         tags$br(),
	         numericInput("nPCsComp", "Number of PCs to Compute", value=2, min=2, max=20),
	         tags$br(),
	         actionButton("RunPCA", "Run PC Analysis", icon=icon("play"), class="btn btn-primary"),
	         tags$br(), tags$br(),
	         tags$h5(tags$strong("Optional: Metadata File")),
	         tags$h6("Tab-separated or CSV file with at least two columns: one for strain IDs and one for group labels."),
	         fileInput("infilePCMeta", "Load Metadata File (.txt/.csv)", accept=c(".txt",".csv")),
	         conditionalPanel(condition="output.pcMetaLoaded",
	           selectInput("pcStrainCol", "Strain ID Column", choices=NULL),
	           selectInput("pcGroupCol",  "Group Column",     choices=NULL)
	         ),
	         tags$br(),
	         downloadButton("ExportPCScores", "Export PC Scores"),
	         tags$br(), tags$br()
	       )
	     ),
	     column(8,
	       box(width=12, title="PC Plot", solidHeader=TRUE, status="primary",
	         plotOutput("pcaPlot", height="520px")
	       ),
	       tags$br(),
	       box(width=12, title="PC Scores Table", solidHeader=TRUE, status="info",
	           collapsible=TRUE, collapsed=TRUE,
	         DTOutput("pcaTable")
	       )
	     )
	   )
	 ),

  ### Genomic Kinship Tab ###
  tabItem(
    tabName = "genoKinship",

    ## Row 1: QC Filtering
    fluidRow(
      column(4,
        box(width=12, title="Step 1: Marker QC Filtering", solidHeader=TRUE, status="primary",
            collapsible=TRUE, collapsed=FALSE,
          selectInput("kinGenoSel", "Select Genotype Table",
                      choices = c("Raw"="Raw","Filtered 1"="Filtered 1",
                                  "Filtered 2"="Filtered 2","Imputed"="Imputed"),
                      selected = "Imputed"),
          tags$br(),
          numericInput("kinMAF",      "MAF Threshold",                  value=0.02, min=0, max=0.5, step=0.01),
          numericInput("kinMarkerCR", "Marker Call Rate Threshold",     value=0.2,  min=0, max=1,   step=0.05),
          numericInput("kinIndCR",    "Individual Call Rate Threshold", value=0.20, min=0, max=1,   step=0.05),
          numericInput("kinHetero",   "Heterozygosity Threshold",       value=0.7,  min=0, max=1,   step=0.05),
          numericInput("kinFis",      "|Fis| Threshold",                value=1,    min=0, max=1,   step=0.05),
          checkboxInput("kinImpute",  "Impute Missing Genotypes",       value=TRUE),
          tags$br(),
          actionButton("RunKinQC", "Run QC Filtering", icon=icon("play"), class="btn btn-primary"),
          tags$hr(),
          downloadButton("DownloadMclean", "Download M.clean")
        )
      ),
      column(8,
        box(width=12, title="QC Filtering Output", solidHeader=TRUE, status="primary",
            collapsible=TRUE, collapsed=FALSE,
          verbatimTextOutput("kinQCMsg")
        ),
        box(width=12, title="QC Plots", solidHeader=TRUE, status="info",
            collapsible=TRUE, collapsed=TRUE,
          tabsetPanel(
            tabPanel("Heterozygosity", plotOutput("kinQCHeteroz",  height="350px")),
            tabPanel("MAF",            plotOutput("kinQCMaf",      height="350px")),
            tabPanel("Missing (Ind)",  plotOutput("kinQCMissInd",  height="350px")),
            tabPanel("Missing (SNP)",  plotOutput("kinQCMissSNP",  height="350px")),
            tabPanel("Fis",            plotOutput("kinQCFis",      height="350px"))
          )
        )
      )
    ),

    ## Row 2: G Matrix Estimation
    fluidRow(
      column(4,
        box(width=12, title="Step 2: Estimate G Matrix", solidHeader=TRUE, status="primary",
            collapsible=TRUE, collapsed=FALSE,
          selectInput("kinGmethod", "G Matrix Method",
                      choices = c("VanRaden"="VanRaden","Yang"="Yang",
                                  "Legarra"="Legarra","Price"="Price"),
                      selected = "VanRaden"),
          tags$br(),
          actionButton("RunGmat", "Estimate G Matrix", icon=icon("play"), class="btn btn-primary"),
          tags$br(), tags$br(),
          downloadButton("DownloadGmat", "Download G Matrix")
        )
      ),
      column(8,
        box(width=12, title="G Matrix Estimation Output", solidHeader=TRUE, status="primary",
            collapsible=TRUE, collapsed=FALSE,
          verbatimTextOutput("kinGmatMsg")
        )
      )
    ),

    ## Row 3: Diagnostics, Fine-tuning & Visualization
    fluidRow(
      column(4,
        box(width=12, title="Step 3: Diagnostics & Visualization", solidHeader=TRUE, status="primary",
            collapsible=TRUE, collapsed=FALSE,
          tags$h5(tags$strong("Kinship Diagnostics")),
          numericInput("kinDupThr", "Duplicate Threshold (off-diagonal)", value=0.98, min=0.5, max=1.0, step=0.01),
          actionButton("RunKinDiag", "Run Diagnostics", icon=icon("search"), class="btn btn-info"),
          tags$hr(),
          tags$h5(tags$strong("Remove Duplicates from G")),
          tags$p(tags$small(tags$em("Removes one individual per duplicate pair (keeps the first of each pair). Requires diagnostics to be run first."))),
          actionButton("RemoveDuplicates", "Remove Duplicates from G", icon=icon("user-times"), class="btn btn-danger"),
          tags$br(), tags$br(),
          downloadButton("DownloadGdedup", "Download Deduplicated G"),
          tags$hr(),
          tags$h5(tags$strong("Fine-tune G Matrix")),
          selectInput("kinTuneMethod", "Tuning Method",
                      choices = c("None"="none","Blend"="blend","Bend"="bend"),
                      selected = "none"),
          conditionalPanel(
            condition = "input.kinTuneMethod == 'blend'",
            numericInput("kinPblend", "Blend Proportion (pblend)", value=0.05, min=0.001, max=0.5, step=0.005)
          ),
          actionButton("RunKinTune", "Fine-tune G", icon=icon("sliders-h"), class="btn btn-warning"),
          tags$br(), tags$br(),
          downloadButton("DownloadGtuned", "Download Tuned G"),
          tags$hr(),
          tags$h5(tags$strong("Kinship Heatmap")),
          actionButton("RunKinHeatmap", "Generate Heatmap", icon=icon("th-large"), class="btn btn-info"),
          tags$hr(),
          tags$h5(tags$strong("Kinship PCA")),
          numericInput("kinNcp", "Number of PCs", value=20, min=2, max=50),
          actionButton("RunKinPCA", "Run Kinship PCA", icon=icon("chart-area"), class="btn btn-success")
        )
      ),
      column(8,
        box(width=12, title="Kinship Diagnostics (Original G)", solidHeader=TRUE, status="info",
            collapsible=TRUE, collapsed=FALSE,
          verbatimTextOutput("kinDiagMsg"),
          fluidRow(
            column(6, plotOutput("kinDiagPlot",    height="300px")),
            column(6, plotOutput("kinOffdiagPlot", height="300px"))
          ),
          conditionalPanel(
            condition = "output.kinHasDuplicates",
            tags$hr(),
            tags$strong("Duplicate Pairs Detected:"),
            tableOutput("kinDupTable")
          )
        ),
        box(width=12, title="Duplicate Removal Results", solidHeader=TRUE, status="danger",
            collapsible=TRUE, collapsed=TRUE,
          verbatimTextOutput("kinDedupMsg")
        ),
        box(width=12, title="Fine-tuned G Diagnostics", solidHeader=TRUE, status="warning",
            collapsible=TRUE, collapsed=TRUE,
          verbatimTextOutput("kinTuneMsg"),
          fluidRow(
            column(6, plotOutput("kinTuneDiagPlot",    height="300px")),
            column(6, plotOutput("kinTuneOffdiagPlot", height="300px"))
          )
        ),
        box(width=12, title="Kinship Heatmap", solidHeader=TRUE, status="info",
            collapsible=TRUE, collapsed=TRUE,
          plotOutput("kinHeatmap", height="500px")
        ),
        box(width=12, title="Kinship PCA", solidHeader=TRUE, status="success",
            collapsible=TRUE, collapsed=FALSE,
          tabsetPanel(
            tabPanel("Scree Plot", plotOutput("kinPCAScree", height="400px")),
            tabPanel("PC Plot",    plotOutput("kinPCAPlot",  height="400px"))
          )
        )
      )
    )
  ),

	# tabItem(
		  # tabName = "phenotypic_data",
		        # fluidRow(
		          # column(4,
		          # box(
		            # title = "Data Input Options", width = 12, solidHeader = TRUE, status = "primary",
		            # checkboxInput("chkPhenoME", "Load Pheno Data from Multi-Environs", FALSE),
		            # tags$br(),
		            # conditionalPanel(condition = "input.chkPhenoME == false",
		                             # selectInput("IDColSE", "Choose Uniq ID Col", choices = NULL, multiple = FALSE),
		                             # selectInput("strainSE", "Choose Strain Col", choices = NULL, multiple = FALSE),
		                             # numericRangeInput("traitColsNum", "Choose all the trait Cols", value = NULL, min = 1, max = 1),
		                             # br()
		            # ),
		            # conditionalPanel(condition = "input.chkPhenoME == true",
		                             # selectInput("traitCols", "Choose all the trait Cols", choices = NULL, multiple = TRUE),
		                             # selectInput("IDColME", "Choose Uniq ID Col", choices = NULL, multiple = FALSE),
		                             # selectInput("strainME", "Choose Strain Col", choices = NULL, multiple = FALSE),
		                             # br(),
		                             # tags$br(),
		                    # )
							
				    
		           # )
		          # ),
				  
				  
				  
              # column(8,
		           # box(
		            # title = "Phenotypic Data Processing", width = 12, solidHeader = TRUE, status = "primary",
		            # tags$h4("Load phenotypic data and select traits for cross-validation and genomic prediction. Check the box to load data from multi-environmental trials."),
		            # tags$br(),
		            # conditionalPanel(condition = "input.chkPhenoME == false",
		                # tags$head(
		                  # tags$style(HTML("
                             # .info-button {
                             # font-size: 10px;         /* Smaller font size for superscript effect */
                             # margin-left: 5px;        /* Space from the text */
                             # padding: 2px 5px;        /* Adjust button size */
                            # vertical-align: super;   /* Align as superscript */
                            # }
                    # "))),
		                
		                # fluidRow(
		                    # box(
		                      # fluidRow(
		                        # tags$label("Choose Phenotype File (CSV)"),
		                        # actionButton("iPh", "i", class = "info-button"),  # Small "i" as superscript
		                        # fileInput("infileBLUEsSE", label = NULL, accept = ".csv")
		                      # ),
		                      # checkboxInput("header", "Header", TRUE),
		                      # tags$br(),
		                      # verbatimTextOutput("messagePhSE")
		                    # ), 
		                        # # fluidRow(fileInput("infileBLUEsSE", "Choose Phenotype File (CSV)", accept = ".csv"),
		                        # #  actionButton("iPh", "i")),
		                    # box(
		                       # selectInput("trait", "Choose One or More Traits", choices = NULL, multiple = TRUE),
		                       # tags$br(),
		                       # tags$br(),
		                       # verbatimTextOutput("messageTrtSE")
		                    # )
		                 # )
		            # ),
		            # conditionalPanel(condition="input.chkPhenoME == true",
		                   # tags$br(),
		                   
		                   # tags$head(
		                     # tags$style(HTML("
                             # .info-button {
                              # font-size: 10px;         /* Smaller font size for superscript effect */
                              # margin-left: 5px;        /* Space from the text */
                              # padding: 2px 5px;        /* Adjust button size */
                              # vertical-align: super;   /* Align as superscript */
                             # }
                        # "))
		                   # ),
		                   # fluidRow(
		                     # box(width = 6,title = "Phenotypic Data", 
		                     # fluidRow(
		                           # tags$label("Choose Phenotype File (CSV)"),
		                           # actionButton("iPhME", "i", class = "info-button"),  # Small "i" as superscript
		                           # fileInput("infileBLUEsME", label = NULL, accept = ".csv")
		                      # ),
		                      # checkboxInput("headerME", "Header", TRUE),
		                      # tags$br(),
		                      # verbatimTextOutput("messagePhME")
		                     # ),
		                      
		                      # # fileInput("infileBLUEsME", "Choose Phenotype File (CSV)", accept = ".csv"),
		                      # # actionButton("iPhME", "i"),
		                     # box(width=6,title="Select trait(s)",
		                      # selectInput(inputId="traitME","Choose One or More Traits",choices=NULL,multiple=TRUE),
		                      # tags$br(),
		                      # tags$br(),
		                      # tags$br(),
		                      # tags$br(),
		                      # verbatimTextOutput("messageTrtME")
		                     # )
		                    # )
		                # )
		              # )        
		            # )
          # )
     # ),
	 
  
	tabItem(
		  tabName = "phenotypic_data_se",
		        gs4pb_back_to_assistant("back_pheno_se"),
		        fluidRow(
		          column(4,
					  box(
						title = "Data Input Options", width = 12, solidHeader = TRUE, status = "primary",
						#checkboxInput("chkPhenoME", "Load Pheno Data from Multi-Environs", FALSE),
						
						tags$br(),
						selectInput("IDColSE", "Choose Uniq ID Col", choices = NULL, multiple = FALSE),
						selectInput("strainSE", "Choose Strain Col", choices = NULL, multiple = FALSE),
						numericRangeInput("traitColsNum", "Choose all the trait Cols", value = NULL, min = 1, max = 1),
						br()
					   )
		           ),

                  column(8,
		           box(
		            title = "Phenotypic Data Processing", width = 12, solidHeader = TRUE, status = "primary",
		            tags$h4("Load phenotypic data and select traits for cross-validation and genomic prediction. Check the box to load data from multi-environmental trials."),
		            tags$br(),
		           
		                tags$head(
		                  tags$style(HTML("
                             .info-button {
                             font-size: 10px;         /* Smaller font size for superscript effect */
                             margin-left: 5px;        /* Space from the text */
                             padding: 2px 5px;        /* Adjust button size */
                            vertical-align: super;   /* Align as superscript */
                            }
                    "))),
		                
		             fluidRow(
		                    box(
		                      fluidRow(
		                        tags$label("Choose Phenotype File (CSV)"),
		                        actionButton("iPh", "i", class = "info-button"),  # Small "i" as superscript
		                        fileInput("infileBLUEsSE", label = NULL, accept = ".csv")
		                      ),
		                      checkboxInput("header", "Header", TRUE),
		                      tags$br(),
		                      verbatimTextOutput("messagePhSE")
		                    ), 
		                        # fluidRow(fileInput("infileBLUEsSE", "Choose Phenotype File (CSV)", accept = ".csv"),
		                        #  actionButton("iPh", "i")),
		                    box(
		                       selectInput("trait", "Choose One or More Traits", choices = NULL, multiple = TRUE),
		                       tags$br(),
		                       tags$br(),
		                       verbatimTextOutput("messageTrtSE")
		                    )
		              )
		          
		            )        
		          )
                )
     ),
	 
	tabItem( 
	tabName = "phenotypic_data_me",
		       gs4pb_back_to_assistant("back_pheno_me"),
		       fluidRow(
		        column(4,
		          box(
		            title = "Data Input Options", width = 12, solidHeader = TRUE, status = "primary",
		            
					tags$br(),
		                
		            selectInput("IDColME", "Choose Uniq ID Col", choices = NULL, multiple = FALSE),
		            selectInput("strainME", "Choose Strain Col", choices = NULL, multiple = FALSE),
					selectInput("envME","Choose Environment Col",choices = NULL, multiple = FALSE),
					selectInput("locMECol","Choose Location Col",choices = NULL, multiple = FALSE),
					selectInput("yrMECol","Choose Year Col",choices = NULL, multiple = FALSE),
					br(),
		            tags$br()
		           )
		          ),
		
                column(8,
		           box(
		            title = "Phenotypic Data Processing", width = 12, solidHeader = TRUE, status = "primary",
		            tags$h4("Load phenotypic data and select traits for cross-validation and genomic prediction. Check the box to load data from multi-environmental trials."),
		            tags$br(),
		           
		           
		            tags$head(
		               tags$style(HTML("
                             .info-button {
                              font-size: 10px;         /* Smaller font size for superscript effect */
                              margin-left: 5px;        /* Space from the text */
                              padding: 2px 5px;        /* Adjust button size */
                              vertical-align: super;   /* Align as superscript */
                             }
                      "))
		             ),
		            fluidRow(
		                    
					    box(width = 6,title = "Phenotypic Data", 
		                  fluidRow(
		                           tags$label("Choose Phenotype File (CSV)"),
		                           actionButton("iPhME", "i", class = "info-button"),  # Small "i" as superscript
		                           fileInput("infileBLUEsME", label = NULL, accept = ".csv")
		                      ),
		                      checkboxInput("headerME", "Header", TRUE),
		                      tags$br(),
		                      verbatimTextOutput("messagePhME")
		                     ),
		                      
		                      box(width=6,title="Select trait(s)",
							  selectInput("traitCols", "Choose all the trait Cols", choices = NULL, multiple = TRUE),
		                      selectInput(inputId="traitME","Choose One or More Traits",choices=NULL,multiple=TRUE),
		                      tags$br(),
		                      tags$br(),
		                      tags$br(),
		                      tags$br(),
		                      verbatimTextOutput("messageTrtME")
		                     )
		                    )
		                
		              )        
		            )
                )
    ), 
	 
	 
 
    tabItem(
      tabName = "geno_pheno_merge_se",
        fluidRow(
          column(3, 
                 box(title = "Merge Genotypic and Phenotypic Data", width = 12,solidHeader = TRUE, status = "primary",
                     tags$br(),
                     tags$br(),
                     tags$h5(tags$strong(" Merge Geno and Pheno Data")),
                     tags$br(),
                                      actionButton("MergeGP", "Merge"),
                                      tags$br(),
									  tags$br(),
									  downloadButton("ExportMergedDFSETrn", "Export Merged Training Data"),
									  tags$br(),
									  tags$br(),
									  downloadButton("ExportMergedDFSETgt", "Export Merged Target Data")
					
                )    
            ),
          
           column(8, 
                box(title = "Merge Genotypic and Phenotypic Data", width = 12,solidHeader = TRUE, status = "primary",
                     
                tags$h4("Merge genotypic and phenotypic data tables and check if the merge is successful. A successful merge is contingent on proper match of Line IDs. 
                              LineIDs with no matching IDs in either of the tables are printed in the message box."),
                      
                tags$br(), 
                fluidRow(
                      box(width=6,title=tags$h5(tags$strong("Geno Data in Merged Table")),solidHeader=T,status="primary",
                                verbatimTextOutput("messageMergedGeno")
                          ),
                                         
                      box(width=6,title=tags$h5(tags$strong("Pheno Data in Merged Table")),solidHeader=T,status="primary",
                                          verbatimTextOutput("messageMergeTrtSE")
                      )
                 ),                   
                tags$br(),
                        
                tags$head(
                            tags$style(HTML("
                                #MssgMergedData {
                                color: red;
                                }")
                             )
                  ),
                        
                  fluidRow(
                       tags$h5(tags$strong(textOutput("MssgMergedData")))
                      )
                  )
            )
       )
      ),
	  
	  
	  tabItem(
      tabName = "geno_pheno_merge_me",
        fluidRow(
          column(3, 
                 box(title = "Merge Genotypic and Phenotypic Data", width = 12,solidHeader = TRUE, status = "primary",
                     tags$br(),
                     
                     tags$br(),
                     tags$h5(tags$strong("Merge Geno and Pheno Data")),
                     tags$br(),
                     actionButton("MergeGPME", "Merge"),
                     tags$br(),
					 tags$br(),
		             downloadButton("ExportMergedDFMEPh", "Export Merged Pheno Data"),
									  tags$br(),
									  tags$br(),
					 downloadButton("ExportMergedDFMEGeno", "Export Merged Geno Data")
									  
                 )
		    ),     
                    
           column(8, 
                                  
                box(width=12,title="Merge Geno and Multi-environmental Pheno Data",solidHeader = T,status="primary",
                                           tags$h4("Merge genotypic and phenotypic data tables and check if the merge is successful. A successful merge is contingent on proper match of Line IDs. 
                                            LineIDs with no matching IDs in either of the tables are printed in the message box."),
                                   
                    fluidRow(
                                       box(width=6, title=tags$h5(tags$strong("Geno Data in Merged Table")),solidHeader=T,status="info",
                                            verbatimTextOutput("messageMergedGenoME") 
                                       ),
                                       box(width=6,title= tags$h5(tags$strong("Pheno Data in Merged Table")),solidHeader=T,status="info",
                                            verbatimTextOutput("messageMergeTrtME")
                                       )
                    ),
                                       
                    tags$br(),
                    tags$head(
                                tags$style(HTML("
                                              #MssgTrait {
                                               color: red;
                                              }")
                                         )
                                )
                    ),
                          
                          conditionalPanel(condition="input.traitME == 'NULL'",
                                                        fluidRow(
                                                          column(1),column(width=6,tags$h5(tags$strong(textOutput("MssgTrait")))))
                          ),
                                      
                          box(width=12,title="Distribution of Phenotypic Values",solidHeader=TRUE, status = "primary",
                                         uiOutput("LocDistributionME")
                          )
                  
              )
         )
      ),
	  
	  
	    
      tabItem(
        tabName = "EnvrData",
        # Now an Upload Data page, so it carries the same way back as its
        # siblings there.
        gs4pb_back_to_assistant("back_envr"),
        fluidRow(
          column(4,
            box(width = 12, title = "Enviromics Data Collection", solidHeader = TRUE, status = "primary",
              fileInput("inFileLocCoord", "Upload Location Coordinates File (CSV)", accept = ".csv"),
              dateInput("startDate", "Start Date for Weather Data"),
              dateInput("endDate", "End Date for Weather Data"),
              actionButton("getEnvData", "Get Enviromics Data"),
              verbatimTextOutput("messageEnvDat"),
			        tags$br(),
			        tags$br(),
			        tags$br(),
              downloadButton("ExportEnvData", "Export Env Data"),
              tags$br()
                    
            )
          ),
      
       column(8,
           box(width=12,title= tags$strong(tags$h4("Enviromics Data Collection and Processing")),solidHeader=TRUE,status="primary",
            tags$h4("Extract weather data from NASA POWER database to explore weather patterns and estimate environmental relationship.
                                            The user needs to upload the co-ordinates file with the following columns 'Location','Country','Lat','Long','OtherLocName','LocName'. 
                                            The 'OtherLocName' and 'LocName' columns could contain abbreviations of location names.") 
           ),
           tags$br(),
           box(width=12,title="",solidHeader = T,status = "primary",collapsible=TRUE,
             verbatimTextOutput("messageEnvDat")
           ),
           
           tags$br(),
             tabBox(
               title = "Env Data",
               side = "left",
               width = 12,  # Adjust as needed
               tabPanel(
                 "Table View",
                 div(
                   DTOutput("EnvTab"),
                   style = "overflow-x: auto; width: 100%;"  # Prevents horizontal scrolling issues
                 )
               )
             )
         )
       )
      ),
		
		  tabItem(
		    tabName="EnvK",title = "Enviromental Relationship", solidHeader = TRUE, status = "primary",
		    
		    fluidRow( 
		      
		      column(4, 
		          box(width=12,title = "Enviromental Relationship", solidHeader = TRUE, status = "primary",
		            tags$h5(tags$strong("Parameters for Environmental Relationship")),
		            selectInput("processWth", "EC Variable Selection",
		              choices = c("Raw variables only"       = "raw",
		                          "Processed variables only" = "processed",
		                          "Raw and processed"        = "both"),
		              selected = "raw"),
		            checkboxInput("GaussKE","Use Gaussian Kernel",value=FALSE),
		            tags$br(),
		            actionButton(inputId="getEnvK","Get Env K"),
		            tags$br(),
		            tags$br(),
		            downloadButton("DownloadEnvK", "Export Env K Matrix"),
		            tags$br(),
		            tags$br(),
		            tags$h5(tags$strong(" Match Env Relationship and Pheno Data")),
		            checkboxInput("OtherLoc","Use Other Location Name",value=FALSE)
		           )
		      ),
		      
		      column(8,
		            box(width=12,title="Estimate Environmental Relationship",solidHeader=TRUE,status="primary",

		               tags$h4("Using the extracted weather data from NASA POWER database, estimate environmental relationship matrix using the kernel
                                            method. Select the EC variable set and kernel type in the panel on the left, then click 'Get Env K'."),
		               tags$hr(),
		               tags$h5(tags$strong("EC Variable Descriptions")),
		               tags$p(
		                 tags$b("Raw variables (18): "),
		                 "Temperature (T2M, T2M_MAX, T2M_MIN, T2MDEW), humidity (RH2M, QV2M), wind speed (WS2M),",
		                 "precipitation (PRECTOT), evapotranspiration (EVPTRNS), soil wetness (GWETROOT, GWETTOP),",
		                 "frost days (FROST_DAYS), shortwave irradiance (ALLSKY_SFC_SW_DWN, ALLSKY_SFC_SW_DNI),",
		                 "longwave irradiance (ALLSKY_SFC_LW_DWN), PAR (ALLSKY_SFC_PAR_TOT), UV-A (ALLSKY_SFC_UVA), UV-B (ALLSKY_SFC_UVB)."
		               ),
		               tags$p(
		                 tags$b("Derived variables (8): "),
		                 "Vapour pressure deficit (VPD), precipitation-to-ET ratio (P_ETP),",
		                 "day length (N), sunshine duration (n), extraterrestrial radiation (RTA),",
		                 "cardinal temperature indices (TH1, TH2), PAR×temperature index (PAR_TEMP)."
		               )
		              ),
		                
		                tags$br(),
		                tags$br(),
		                
		             box(width = 12,title="",solidHeader=T,status="info",verbatimTextOutput("messageEnvK")),
		             
		             tags$br(),
		             box(width=12,title="Environmental Relationship",solidHeader=TRUE,status="primary",collapsible=TRUE,
		               div(  
		                  plotOutput("envPlot",height = "500px", width = "100%"), 
		                  style= "display: flex; justify-content: center;"
		               )
		             )
		                
		        )
		      )
		  ),
      
      tabItem(
        tabName = "optimize_training",
         fluidRow(
              column(4,
                  box(width = 12, title = "Optimize TP Parameters", solidHeader = TRUE, status = "primary",
                  
                  numericInput(inputId="noCandidates","Candidate Population Size",value = 0,min =0, max=0),
                  numericInput(inputId="noToSelect","Training Population Size",value =0,min =0, max=0),
                  selectInput(inputId="optCriteria","Select Optimization Criteria",choices=c("PEVMEAN2","PEVMAX2","CDMEAN2","CDMAX2","DOpt","AOpt","EOpt"),multiple=TRUE,selected="PEVMEAN2"),
                  tags$br(),
                  actionButton(inputId="Optimize","Optimize Training Population"),
                  tags$br(),
                  tags$br(),
                  tags$br(),
                  downloadButton("ExportOptTSExportOptTS", "Export Optimal Training Population"),
                  tags$br(),
                  tags$br(),
                  checkboxInput("setGA", "Use Default Genetic Algorithm Parameters", TRUE),
                  conditionalPanel(condition="input.setGA == false",
                                   numericInput(inputId="noPop","GA Population Size",value = 100,min =1,max=1000),
                                   
                                   numericInput(inputId="noElite","Elite Population Size",value =10,min =1, max=50),
                                   
                                   numericInput(inputId="mutProb","Mutation Probability",value =0.5,min =0.1, max=1),
                                   
                                   numericInput(inputId="mutInt","Mutation Intensity",value =1,min =0, max=1),
                                   
                                   numericInput(inputId="nIterGA","# Iterations",value =100,min =50, max=1000),
                                   
                                   selectInput(inputId="tabu","Tabu Search",choices=c("TRUE","FALSE"),selected="TRUE"),
                                   
                                   numericInput(inputId="tabumemsize","Tabu Memory Size",value =1,min =1, max=10),
                                   
                                   numericInput(inputId="lambda","Shrinkage Parameter (lambda)",value =1e-6,min =1e-9, max=1),
                                   
                                   numericInput(inputId="mcCores","#Cores",value =10,min =1, max=20)
                                   
                  )   
            )
        ),
        column(8,
                 
            box(width = 12, title = "Optimize Training Population using 'STPGA'", solidHeader = TRUE, status = "primary",
      
                   tags$h4("A training population for genomic prediction is selected by optimizing an objective function using a genetic algorithm.
                              The optimization method uses the 'GenAlgForSubsetSelection' function implemented in the 'STPGA' R package (Akdemir 2017).
                              In this implementation, the parameters for the genetic algorithm are set to default values."
                          ), 
                    
                      tags$br(),
                      tags$br(),
                      tags$h4("The user needs to set the candidate and training population size. Candidate population refers to the set of genotypes with phenotypic data. The default size is set to the number of genotypes in the input genotypic data that are not in the target population set. 
                             Training population size refers to the number of genotypes that are to be selected in the training population. The default value is set to 80% of the candidate set."
                              ), 
                      
                      tags$br(),
                      tags$br(),
                      tags$head(
                        tags$style(HTML("
                                              #MssgOptTS {
                                                  color: red;
                                              }")
                        )
                      ), 
                      tags$head(
                        tags$style(HTML("
                                #MssgOptTSOK {
                                       color: green;
                                }")
                        )
                      ), 
                      
                      tags$strong(textOutput("MssgOptTSOK")), 
                      tags$h5(tags$strong(textOutput("MssgOptTS"))), 
                      
                      fluidRow(box(width=6,solidHeader = T,status="info",
                                   tags$h6(verbatimTextOutput("messageOptTS")))
                      )
            ),
                      tags$br(),
                      tags$br(),
            
            fluidRow(
                    tabBox(
                      title = "Opt TS Out",
                      side = "left",
                      width = 12,  # Adjust as needed
                      tabPanel(
                        "Optimal TS Table",
                        div(
                          tableOutput("PredAccuracyTable"),
                          style = "overflow-x: auto; width: 100%;"  # Prevents horizontal scrolling issues
                        )
                      )
                    )
              )
            )
          )
     ),
	
		tabItem(
		    tabName="STCV",
		  
		    fluidRow(
		      column(4, 
		        box(width=12,title="Single Trait CV parameters",solidHeader = T,status="primary",
		            numericInput(inputId="k",label = "Enter k for k-fold cross validation",value=2,min=2,max=10),
		            numericInput(inputId="nIter",label = "Enter n for n-iterations of each cycle of cross validation",value=2,min=2,max=10),
		            tags$br(),
		            tags$br(),
		            actionButton("CrossValidationST", "Run Cross Validation for Single Trait Models"),
		            tags$br()
		        )  
		     ),
		     column(8,
		        box(width=12,title="Single Trait Cross Validation",solidHeader = T,status="primary",
		            
		            tags$h4("Perform a k-fold cross validation with training dataset to identify the model with the best prediction accuracy.
                             K-fold cross validation is performed using 'emCV' function implemented in the 'bWGR' package (Xavier et al. 2020)."),
		            tags$br(),
		            fluidRow(
		              column(1),column(width=8,tags$h5(tags$strong(textOutput("cvrHeader"))))),
		            tags$br(),
		            tags$br(),
		            tags$head(
		              tags$style(HTML("
                                    #MssgST {
                                     color: red;
                                    }")
		              )
		            ),
		            tags$head(
		              tags$style(HTML("
                                    #MssgSTOK {
                                     color: green;
                                     }")
		              )
		            ),
		            fluidRow(
		              column(1),column(width=8,tags$h5(tags$strong(textOutput("MssgSTOK"))))),
		            fluidRow(
		              column(1),column(width=8,tags$h5(tags$strong(textOutput("MssgST"))))),
		            tags$br(),
		            
		            tags$head(
		              tags$style(HTML("
                                     #messageST5{
                                        
                                          /*max-height: 1200px; Set maximum height */
                                          overflow-y: scroll; /* Enable vertical scrolling */
                                          overflow-x: scroll;  /*Hide horizontal scrolling */
                                          overflow-wrap: anywhere; /* Ensure long words do not cause horizontal scrolling */
                                          width: 600px; 
                                          /*max-width: 100%; */
                                          padding: 6px 12px;
                                          height: 150px;
                                      }
                                   "))
		            ),
		            
		            fluidRow(
		              box(width=10,title="",solidHeader=T,status="info",
		               verbatimTextOutput("messageST5")
		              )
		            )
		        ),
		            tags$br(),
		            tabBox(
		              title = "Single Trait CV ",
		              side = "left",
		              width = 12,  # Adjust as needed
		              tabPanel(
		                "GP Output Table",
		                div(
		                  tags$h5(tableOutput("emCVRST")),
		                  style = "overflow-x: auto; width: 100%;"  # Prevents horizontal scrolling issues
		                )
		              )
		            )
		        )
		     )
		),
		
### MTCV		
		  tabItem(
		   tabName="MTCV",
		   fluidRow(
		     column(4, 
		            box(width=12,title="Multitrait CV Parameters",solidHeader=TRUE,status="primary",
		              
		              selectInput(inputId = "mtCVMet","Select CV Method",choices=c("CV1","CV2"),selected="CV1",multiple=FALSE),
		              tags$br(),
		              numericInput(inputId="kMT",label = "Enter k for k-fold cross validation",value=2,min=2,max=10),
  		            numericInput(inputId="nIterMT",label = "Enter n for n-iterations of each cycle of cross validation",value=2,min=2,max=10),
  		            tags$br(),
  		            selectInput(inputId="mtCVKinSource",
  		                        label="Kinship Matrix for Kernel Models (RKHS / GBLUP)",
  		                        choices=c("Compute via rrBLUP (A.mat)"="amat",
  		                                  "Use G Matrix from Kinship Tab"="gmat"),
  		                        selected="amat"),
  		            tags$small(tags$em("'G Matrix' uses the tuned G if available, otherwise the raw G from the Genomic Kinship tab.")),
  		            tags$br(),
  		            tags$br(),
  		            actionButton("CrossValidationMT", "Run CV for MT Models"),
  		            tags$br()
		            ),
		            box(width=12, title="Bayesian MCMC Parameters (BGLR models only)",
		                solidHeader=T, status="primary", collapsible=TRUE, collapsed=TRUE,
		                numericInput(inputId="b_Iter_MTCV",  label="Enter No. of iterations",        value=5000, min=1000, max=100000),
		                numericInput(inputId="b_Burnin_MTCV",label="Enter No. of burnin iterations", value=1000, min=100,  max=50000),
		                numericInput(inputId="b_Thin_MTCV",  label="Thinning length",                value=10,   min=1,    max=100),
		                numericInput(inputId="b_R2_MTCV",    label="R2 - Prior proportion of variance due to genetic effects", value=0.5, min=0, max=1),
		                numericInput(inputId="b_Digits_MTCV",label="No. of digits",                  value=4,    min=0,    max=10),
		                tags$br()
		            )
		     ),
		     column(8,
		            box(width=12,title="Cross Validation of Multitrait GP Models",solidHeader=TRUE,status="primary",
		                fluidRow(
		                  column(width=10,
		                    tags$h4("Perform k-fold cross-validation to compare predictive models and identify the best performer on your training data. For multi-trait analyses (via BGLR's Multitrait function), two cross-validation schemes are available:"),
		                    tags$ul(
		                      tags$li(tags$strong("CV1"), " — All trait values for target population individuals are unknown; predictions rely solely on the training set."),
		                      tags$li(tags$strong("CV2"), " — Incorporates secondary trait information from the target population to improve prediction of primary trait(s) of interest.")
		                    )
		                  )),
		                tags$br(),
		                fluidRow(
		                  column(1),column(width=8,tags$h5(tags$strong(textOutput("cvrHeaderMT"))))),
		                tags$br(),
		                tags$head(
		                  tags$style(HTML("
                                              #MssgMTOK {
                                               color: green;
                                              }")
		                  )
		                ),
		                tags$head(
		                  tags$style(HTML("
                                              #MssgMT {
                                               color: red;
                                              }")
		                  )
		                ),
		                fluidRow(
		                  column(1),column(width=8,tags$h5(tags$strong(textOutput("MssgMTOK"))))),
		                fluidRow(
		                  column(1),column(width=8,tags$h5(tags$strong(textOutput("MssgMT"))))),
		                tags$br(),
		                
		                
		                tags$head(
		                  tags$style(HTML("
                                     #messageMT5{
                                        
                                          /*max-height: 1200px; Set maximum height */
                                          overflow-y: scroll; /* Enable vertical scrolling */
                                          overflow-x: scroll;  /*Hide horizontal scrolling */
                                          overflow-wrap: anywhere; /* Ensure long words do not cause horizontal scrolling */
                                          width: 600px; 
                                          /*max-width: 100%; */
                                          padding: 6px 12px;
                                          height: 150px;
                                      }
                                   "))
		                ),

		                fluidRow(
		                  box(width=10,title="",solidHeader=T,status="info",collapsible=T,
		                        verbatimTextOutput("messageMT5")
		                  )
		                ),
		                tags$br(),
		                tabBox(
		                  title = "Multitrait CV ",
		                  side = "left",
		                  width = 12,
		                  tabPanel(
		                    "Table View",
		                    div(
		                      tags$h5(tableOutput("emCVRMT")),
		                      style = "overflow-x: auto; width: 100%;"
		                    )
		                  )
		                )
		            )
		    )
		 )
		),
		 
## ME-CV
	   
	 tabItem(
		   tabName="MECV",
		    fluidRow(
		      column(4, 
		            box(width=12,title="Multi-environment CV Parameters",solidHeader=TRUE,status="primary",
		                 
						    selectInput(inputId="Package_MECV","Choose Package for MultiEnvironment GP Modeling ",c("BGGE")),
		               conditionalPanel(condition="input.Package_MECV == 'BGGE'",
		                selectInput(inputId="GKernelMet_MECV","Choose Genotype Kernel Method",c("Linear","Gaussian"),selected="Linear",multiple=FALSE),
		                tags$br()
		                ),
		                tags$br()
				        ),
										
				        box(width=12,title="Select Environments",solidHeader=T,status="primary",collapsible = TRUE,collapsed = TRUE,
		             selectInput(inputId="YearMECV","Select Year/Years",choices="",selected="",multiple=FALSE),
		             selectInput(inputId="LocationMECV","Select Location/Locations",choices="",selected="",multiple=FALSE)
		            ),
		            tags$br(),
		            
				    	  box(width=12,title="Select Covariates",solidHeader=T,status="primary",collapsible = TRUE,collapsed = TRUE,
		               selectInput(inputId = "EnvVarID_MECV", "Environmental Factor", choices = NULL, multiple = FALSE),
		               selectInput(inputId = "fixed_MECV", "Fixed Effect", choices = NULL, multiple = FALSE)
		            ),
										
         
                    tags$br(),
		            box(width=12,title="Cross Validation Scheme",solidHeader=T,status="primary",collapsible = TRUE,collapsed = TRUE,		 
						 
					    selectInput(inputId = "CVMet","Select CV Method",choices=c("CV1","CV2","CV0","CV00","CV_LOFO"),selected="CV1",multiple=FALSE),
		                 	 
					    conditionalPanel(condition = "input.CVMet=='CV1' || input.CVMet=='CV2' || input.CVMet== 'CV0' || input.CVMet=='CV00'", 
		                                  numericInput(inputId="kME",label = "Enter k for k-fold cross validation",value=2,min=2,max=10),
		                                  numericInput(inputId="nIterME",label = "Enter n for n-iterations of each cycle of cross validation",value=2,min=2,max=10),
		                                  tags$br(),
		                                  tags$br(),
		                                  checkboxInput("fitEnvCovs_MECV", "Include Enviromics Kernel from Step 3", FALSE),
										  tags$br(),
										  checkboxInput("reaction_MECV", "Include Reaction Norm and Enviromics Kernel ", FALSE),
										  tags$br(),
										  tags$br()
		                                  
		                ),
		                conditionalPanel(condition = "input.CVMet=='CV_LOFO'",
		                                  
		                                  tags$h5(tags$strong("Leave One Factor Level Out")),
		                                  selectInput(inputId = "MECVFactor","Select Factor for LOFO CV",choices=NULL,selected=NULL,multiple=FALSE),
		                                  tags$br(),  
		                                  tags$br(),
		                                  checkboxInput("fitEnvCovs_MECV_lofo", "Include Enviromics Kernel from Step 3", FALSE),
										  tags$br(),
										  checkboxInput("reaction_MECV_lofo", "Include Reaction Norm and Enviromics Kernel ", FALSE),
										  tags$br(),
										  tags$br()
		                )


		            ),
					
					tags$br(),
		        box(width=12,title="Kernel Parameters",solidHeader=T,status="primary",collapsible = TRUE,collapsed = TRUE,
		              selectInput(input="dimn_KE_MECV","KE_Dim",choices=c(NULL,"q","n"),selected=NULL,multiple=FALSE),
					        numericInput(inputId = "bandWidth_MECV", "Bandwidth for Gaussian Kernel", value=1,min=0,max=1),
		              numericInput(inputId = "quantile_MECV", "Quantile for Gaussian Kernel", value=0.5,min=0,max=1)
				    ),
					
				   tags$br(),
		       box(width=12,title="Bayesian MCMC Parameters",solidHeader=T,status="primary",collapsible = TRUE,collapsed = TRUE,	
                  numericInput(inputId="b_Iter_MECV",label = "Enter No. of iterations ",value=10000,min=1000,max=100000),
		              numericInput(inputId="b_Burnin_MECV",label = "Enter No. of burnin iterations",value=2000,min=100,max=50000),
		              numericInput(inputId="b_Thin_MECV",label = "Thinning length",value=10,min=1,max=100),  
					        numericInput(inputId="b_Tol_MECV",label = "Tolerance level for eigen value filtering",value=1e-10,min=1e-20,max=1), 					   
					        numericInput(inputId="b_R2_MECV",label = "R2 - Proportion of variance",value=0.5,min=0,max=1),
					        numericInput(inputId="b_Digits_MECV",label = "No. of digits",value=4,min=0,max=10),
					     tags$br()
					),
					box(width=12,title="Run CV",solidHeader=T,status="primary",collapsible = FALSE,collapsed = FALSE,
					    tags$br(),
		                actionButton("CrossValidationME", "Run CV for ME GP Models"),
		                tags$br()
					)
		  ),
          column(8, 
             box(width=12,title="Cross Validation of Multi-environment GP Models",solidHeader=TRUE,status="primary",
             
               tags$h4("Perform crossvalidation for Multi-Environmental (ME) models to identify the model 
                         with the best predictive ability. Crossvalidation for ME models is performed using the BGGE/BGLR packages 
						 in the backend. Set all input parameters in the expandable boxes in the side panel. 
						 The input parameters include:"),	 
						 tags$ul(
						  tags$li("Environmental parameters"), 
						  tags$li("Covariates"),
						  tags$li("Cross validation scheme"),
						  tags$li("Bayesian MCMC parameters")
						 ),
              			   
			   tags$br(),
			   tags$br(),
                
               #column(width=10,
                tags$h4("Cross validation Schemes"),
 				    tags$ul(
                            tags$li("CV1, where novel genotypes in tested environments are predicted."),
                            tags$li("CV2, where tested genotypes in tested environments are predicted."),
                            tags$li("CV0, where tested genotypes in untested novel environments are predicted."),
                            tags$li("CV00, where novel genotypes in novel environments are predicted."),
                            tags$li("CV LOFO (Leave One Factor Out), eg: Leave One Test Out/ Leave One Line Out cross validation.")
                    ),
			    
                ### Style elements for data status message				
                tags$br(),
                tags$head(
                   tags$style(HTML("
                                              #MssgMEOK {
                                               color: green;
                                              }")
                   )
                 ),
                 
                 tags$head(
                   tags$style(HTML("
                                              #MssgME {
                                               color: red;
                                              }")
                   )
                 ),
				 
				 ### 
                 fluidRow(
                   column(1),column(width=8,tags$h5(tags$strong(textOutput("MssgMEOK"))))),
                 fluidRow(
                   column(1),column(width=8,tags$h5(tags$strong(textOutput("MssgME"))))),
                
		        tags$head(
                   tags$style(HTML("
                                     #messageME6{
                                        
                                          /*max-height: 1200px; Set maximum height */
                                          overflow-y: scroll; /* Enable vertical scrolling */
                                          overflow-x: scroll;  /*Hide horizontal scrolling */
                                          overflow-wrap: anywhere; /* Ensure long words do not cause horizontal scrolling */
                                          width: 600px; 
                                          /*max-width: 100%; */
                                          padding: 6px 12px;
                                          height: 150px;
                                      }
                                   "))
                 ),
                 
                
			# ),                
			# fluidRow(
				# column(4,width=4),column(8,
		
				box(width=12,title="",solidHeader = T,status="info",collapsible=T,
                       verbatimTextOutput("messageME6")),
           
                tabBox(
                   title = "Multi-environmental CV ",
                   side = "left",
                   width = 12,  # Adjust as needed
                   tabPanel(
                     "Table View",
                     div(
                       tags$h5(tableOutput("emCVRME")),
                       style = "overflow-x: auto; width: 100%;"  # Prevents horizontal scrolling issues
                     )
                   )
                 )
			 )  
            ) 
			)
		  ),   
	  
#### ST GP
     
		 tabItem(
		  tabName="STGP",
		   
		   fluidRow(
		     column(4,
		      box(width=12,title="Single Trait GP Parameters",solidHeader=T,status="primary", 
		          selectInput(inputId="TrainSet","Choose Training Set",c("Complete Input Genotype Set","Optimal Train Set from Step 3","Random Train Set from Step 3"),selected="Complete Input Genotype Set"),
		          selectInput(inputId="fixed","Choose Fixed Effect",choices=NULL),
		          selectInput(inputId="GPModelST","Choose Prediction Model for Single Trait",c("rrBLUP (rrBLUP)","rrBLUP (bWGR)","BayesB (bWGR)","BayesLASSO (bWGR)")),
		          tags$br(),
		          tags$br(),
		          actionButton("RunPredictionsST", "Predict Single Trait!"),
		          tags$br(),
		          tags$br(),
		          tags$h5(tags$strong("View Predictions Table for Target/Training Set")),
		          selectInput(inputId="STGPOut","Choose Data Set ",c("Target","Training"),selected = "Target",multiple = FALSE),
		          tags$br(),
		          tags$br(),
		          downloadButton("ExportOut", "Export Output Table")  
		      )
		     ),
		     column(8,
		       box(width=12,title="Single Trait Genomic Prediction",solidHeader=T,status="primary",
		           tags$h4(" Select the statistical method to train the genomic prediction model and predict the values of target lines. rrBLUP method is implemented using the
                                                    rrBLUP (Endelman 2011) package. Expectation maximization based RR-BLUP, BayesB and BayesLASSO methods are implemented using the bWGR package (Xavier et al. 2020).
                                                "),
		           tags$br(),
		           tags$br(),
		           tags$head(
		             tags$style(HTML("
                                                   #MssgSTGP{
                                                    color: red;
                                                   }")
		             )
		           ),
		           tags$head(
		             tags$style(HTML("
                                                   #MssgSTGPOK{
                                                    color: green;
                                                   }")
		             )
		           ),
		           fluidRow(
		             column(2),column(width=8,tags$h5(tags$strong(textOutput("MssgSTGPOK"))))),
		           
		           fluidRow(
		             column(2),column(width=8,tags$h5(tags$strong(textOutput("MssgSTGP"))))),
		           tags$br(),
		          
		           tags$head(
		             tags$style(HTML("
                                  #messageSTGPRun{
                                        
                                                      /*max-height: 1200px; Set maximum height */
                                                      overflow-y: scroll; /* Enable vertical scrolling */
                                                      overflow-x: scroll;  /*Hide horizontal scrolling */
                                                      overflow-wrap: anywhere; /* Ensure long words do not cause horizontal scrolling */
                                                      width: 600px; 
                                                      /*max-width: 100%; */
                                                      padding: 6px 12px;
                                                      height: 150px;
                                                    }
                            "))
		           ),
		         
		           
		           fluidRow(
		         
		             box(width=12,title="",solidHeader = TRUE,status="info",collapsible=TRUE,
		               verbatimTextOutput("messageSTGPRun")
		           ))
		           
		        ),
		           tags$br(),
		           tags$h4(textOutput("RankedLinesHeader")),
		           
		           tags$br(),
		           tabBox(
		             title = "Single Trait GP Table ",
		             side = "left",
		             width = 12,  # Adjust as needed
		             tabPanel(
		               "Output Table",
		               div(
		                 DTOutput("Ranked_Lines_for_SelectionST"),
		                 style = "overflow-x: auto; width: 100%;"  # Prevents horizontal scrolling issues
		               )
		             ),
		             tabPanel(
		               "Output Plot",
		                uiOutput("STPlotsUI")
		               
		             )
		           ),
		           tags$br()        
		       )  
		    )
		),
		
### MT-GP Panel
		tabItem(
		 tabName="MTGP",
		 fluidRow(
		  column(4,
		        box(width=12,title="Multitrait GP Parameters",solidHeader=T,status="primary",
  		        selectInput(inputId="TrainSetMT","Choose Training Set",c("Complete Input Genotype Set","Optimal Train Set from Step 3","Random Train Set from Step 3")),
  		        tags$br(),
  		        tags$br(),
  		        selectInput(inputId="GPModelMT","Choose Prediction Model for Multiple Traits",c("BRR (BGLR)","RKHS (BGLR)","Spike-Slab(BGLR)","Mmer (Sommer)")),
  		        selectInput(inputId="mtGPKinSource",
  		                    label="Kinship Matrix for Kernel Models (RKHS / GBLUP)",
  		                    choices=c("Compute via rrBLUP (A.mat)"="amat",
  		                              "Use G Matrix from Kinship Tab"="gmat"),
  		                    selected="amat"),
  		        tags$small(tags$em("'G Matrix' uses the tuned G if available, otherwise the raw G from the Genomic Kinship tab.")),
  		        tags$br(),
  		        actionButton("RunPredictionsMT", "Predict Multiple Traits!"),
  		        tags$br(),
  		        tags$br(),
  		        tags$h5(tags$strong("View Predictions Table for Target/Training Set")),
  		        selectInput(inputId="MTGPOut","Choose Data Set ",c("Target","Training"),selected = "Target",multiple = FALSE),
  		        tags$br(),
  		        tags$br(),
  		        downloadButton("ExportOutMT", "Export Output Table"),
		        tags$br(),
		        tags$br()
		        ),
		        box(width=12, title="Bayesian MCMC Parameters (BGLR models only)",
		            solidHeader=T, status="primary", collapsible=TRUE, collapsed=TRUE,
		            numericInput(inputId="b_Iter_MTGP",  label="Enter No. of iterations",        value=5000, min=1000, max=100000),
		            numericInput(inputId="b_Burnin_MTGP",label="Enter No. of burnin iterations", value=1000, min=100,  max=50000),
		            numericInput(inputId="b_Thin_MTGP",  label="Thinning length",                value=10,   min=1,    max=100),
		            numericInput(inputId="b_R2_MTGP",    label="R2 - Prior proportion of variance due to genetic effects", value=0.5, min=0, max=1),
		            numericInput(inputId="b_Digits_MTGP",label="No. of digits",                  value=4,    min=0,    max=10),
		            tags$br()
		        )
		  ),
		  column(8,
		       box(width=12,title="Multitrait Genomic Prediction",solidHeader=T,status="primary",
		           tags$h4("Select a statistical method to train the genomic prediction model 
		                      and predict the values of target lines. Multi-trait predictions are 
		                      implemented using the BGLR and Sommer packages. The Multitrait function in BGLR 
		                      implements Bayesian Ridge Regression, RKHS, and Spike-slab methods (Perez-Rodriguez P and de Los Campos G, 2022). Multi-trait GBLUP is implemented using the 'mmer' 
		                      function in 'sommer' package (Covarrubias-Pazaran G 2016)."),
		      
		      tags$br(),
		    
		      tags$head(
		         tags$style(HTML("
                    #MssgMTGPOK {
                      color: green;
                    }")
		               )
		      ),
		      tags$head(
		        tags$style(HTML("
                 #MssgMTGP {
                  color: red;
                 }")
		         )
		       ),
		            
		       tags$head(
		         tags$style(HTML("
                            #messageMTGPRun{
                            /*max-height: 1200px; Set maximum height */
                                overflow-y: scroll; /* Enable vertical scrolling */
                                overflow-x: scroll;  /*Hide horizontal scrolling */
                                overflow-wrap: anywhere; /* Ensure long words do not cause horizontal scrolling */
                                width: 600px; 
                                /*max-width: 100%; */
                                  padding: 6px 12px;
                                  height: 150px;
                            }
                         "))
		       ),
		         
		       fluidRow(
		               box(width=12,title="",solidHeader = FALSE,status="info",collapsible=TRUE,
		                div(
  		                tags$h5(tags$strong(textOutput("MssgMTGPOK"))),
  		                tags$h5(tags$strong(textOutput("MssgMTGP")))
		                  ,style="overflow-wrap: anywhere;width: 100%;"
		                ),
		                tags$br(),
		                verbatimTextOutput("messageMTGPRun")
		              )
		        )
		      ), 
		      tags$br(),
      	
		      tabBox(
      		         title = "Multitrait GP Table ",
      		         side = "left",
      		         width = 12,  # Adjust as needed
      		         tabPanel(
      		           "GP Output Table",
      		           div(
      		             DTOutput("Ranked_Lines_for_SelectionMT"),
      		             style = "overflow-x: auto; width: 100%;"  # Prevents horizontal scrolling issues
      		           )
      		         ),
      		         tabPanel(
      		           "GP Output Plots",
      		           uiOutput("MTPlotsUI")
      		         )
      		 )
		    )
		  )
		),
		
### ME GP Panel

	 tabItem(
		  tabName="MEGP",
		  fluidRow(
		    column(4,
		         box(width=12,title="Multi-environmental GP Parameters",solidHeader=T,status="primary",
		               
					selectInput(inputId="Package_MEGP","Choose Package for MultiEnvironment GP Modeling ",c("BGGE")),
					conditionalPanel(condition="input.Package_MEGP == 'BGGE'",
						selectInput(inputId="GKernelMet_MEGP","Choose Genomic Kinship Kernel Method",c("Linear","Gaussian"),selected="Linear",multiple=FALSE),
						tags$br(),
						checkboxInput("fitEnvCov_MEGP", "Include Enviromics Kernel from Step 3", FALSE),
						tags$br(),
						checkboxInput("reaction_MEGP", "Include Reaction Norm and Enviromics Kernel ", FALSE),
						tags$br() 	                  
		            ),
		            tags$br()
					#checkboxInput("exportMECVParams", "Export ME Cross validation parameters", FALSE)
		          ),
				  
		          box(width=12,title="Subset Data",solidHeader=T,status="primary",collapsible = TRUE,collapsed = TRUE,
		             selectInput(inputId="YearMEGP","Select Year/Years",choices="All",selected="All",multiple=TRUE),
		             selectInput(inputId="LocationMEGP","Select Location/Locations",choices="All",selected="All",multiple=TRUE)
		          ),
		          tags$br(),
		          box(width=12,title="Choose Covariates",solidHeader=T,status="primary",collapsible = TRUE,collapsed = TRUE,
		              selectInput(inputId = "EnvVarID_MEGP", "Environmental Factor", choices = NULL, multiple = FALSE),
		              selectInput(inputId = "fixed_MEGP", "Fixed Effect", choices = NULL, multiple = FALSE)
		          ),
				  				 
				  tags$br(),
		          box(width=12,title="Mask Target Set",solidHeader=T,status="primary",collapsible = TRUE,collapsed = TRUE,
		              selectInput(inputId = "mskFactrVar", "Factor to Mask", choices = NULL, multiple = FALSE),
		              selectInput(inputId = "mskFactrLev", "Masked Factor Level", choices = NULL, multiple = FALSE),
					  numericInput(inputId = "mskProp", "Masking Proportion",value=1,min=0,max=1),
					  numericInput(inputId = "nMskSampReps", "No.of.Sampling Replicates",value=1,min=1,max=100)
				  ),
				  
				  tags$br(),
		          box(width=12,title="Kernel Parameters",solidHeader=T,status="primary",collapsible = TRUE,collapsed = TRUE,
		              selectInput(inputId="dimn_KE_MEGP","KE_Dim",choices=c(NULL,"q","n"),selected=NULL,multiple=FALSE),
					  numericInput(inputId = "bandWidth_MEGP", "Bandwidth for Gaussian Kernel", value=1,min=0,max=1),
		              numericInput(inputId = "quantile_MEGP", "Quantile for Gaussian Kernel", value=0.5,min=0,max=1)
				  ),
				  
				  tags$br(),
		          box(width=12,title="Bayesian MCMC Parameters",solidHeader=T,status="primary",collapsible = TRUE,collapsed = TRUE,	
                       # Demo defaults. 10000/2000 put a PYT23-sized ME GP at
                       # roughly twenty minutes, which is too long to show.
                       # These are the lowest the inputs allow; raise them for
                       # real work — 90 retained samples at thin = 10 is enough
                       # to see the shape of a prediction, not to report one.
                       numericInput(inputId="b_Iter_MEGP",label = "Enter No. of iterations ",value=1000,min=1000,max=100000),
		               numericInput(inputId="b_Burnin_MEGP",label = "Enter No. of burnin iterations",value=100,min=100,max=50000),
		               numericInput(inputId="b_Thin_MEGP",label = "Thinning length",value=10,min=1,max=100),  
					   numericInput(inputId="b_Tol_MEGP",label = "Tolerance level for eigen value filtering",value=1e-10,min=1e-20,max=1), 					   
					   numericInput(inputId="b_R2_MEGP",label = "R2 - Proportion of variance",value=0.5,min=0,max=1),
					   numericInput(inputId="b_Digits_MEGP",label = "No. of digits",value=4,min=0,max=10),
					   tags$br()
				  ),
				 
		          tags$br(),
		          box(width=12,title="Fit ME Model",solidHeader=T,status="primary",collapsible = FALSE,collapsed = FALSE,
				      
		              actionButton("RunPredictionsME", "Fit Multi-environmental Model!"),
					  tags$br()
		          ),
		          box(width=12,title="View Output Table",solidHeader=T,status="primary",collapsible = TRUE,collapsed = TRUE,
		               selectInput(inputId="MEModelEnvR","Choose ME Model ",c("Main Effect (G+E)","Homogeneous Variance (G+E+GxE)","Heterogeneous Variance (G+E+GxEi)"),selected = "Main Effect (G+E)",multiple = FALSE),
		             tags$br(),
		             downloadButton("ExportOutME", "Export Predictions Table")
		          )
		    ),
		    column(8,
		           box(width=12,title="Multi-environment Genomic Prediction",solidHeader=T,status="primary",
		               tags$h4("Environments are defined as combinations of year and locations in which phenotypic data are collected.
                              Multi-environmental models are implemented using the BGGE/BGLR methods in the backend.
                              Fit genomic prediction models taking into account only the main effects or the main effects + GxE effects.
                              The user needs to select one or many years and locations"
		               ),
		               tags$br(),
		               tags$br(),
		               tags$head(
		                 tags$style(HTML("
                                                     #MssgMEGPOK {
                                                        color: green;
                                                     }")
		                 )
		               ),
		               tags$head(
		                 tags$style(HTML("
                                                     #MssgMEGP {
                                                        color: red;
                                                     }")
		                 )
		               ),
		               fluidRow(
		                 column(2),column(width=8,tags$h5(tags$strong(textOutput("MssgMEGPOK"))))),
		               fluidRow(
		                 column(2),column(width=8,tags$h5(tags$strong(textOutput("MssgMEGP"))))),
		               tags$br(),
		             
		               tags$head(
		                 tags$style(HTML("
                                      #messageMEGPRun{
                                        
                                                      /*max-height: 1200px; Set maximum height */
                                                      overflow-y: scroll; /* Enable vertical scrolling */
                                                      overflow-x: scroll;  /*Hide horizontal scrolling */
                                                      overflow-wrap: anywhere; /* Ensure long words do not cause horizontal scrolling */
                                                      width: 600px; 
                                                      /*max-width: 100%; */
                                                      padding: 6px 12px;
                                                      height: 150px;
                                                    }
                                "))
		               ),

		                fluidRow(
		                 box(width=12,title="",solidHeader = T, status="info",collapsible=TRUE,
		                  verbatimTextOutput("messageMEGPRun")
		                 )
		                )
		           ),
		               tags$br(),
		            tabBox(
		                 title = "ME GP Output ",
		                 side = "left",
		                 width = 12,  
		                 tabPanel(
		                   "Table View",
		                   div(
		                     tableOutput("Ranked_Lines_for_SelectionSTME"),
		                     style = "overflow-x: auto; width: 100%;"
		                   )
		                 ),
						 tabPanel(
      		                "ME GP Output Plots",
      		                uiOutput("MEPlotsUI")
      		             )					 
		            )
		        )
		     )
		  ),
      
	 tabItem("ai_chat",
        # The panels are passed in rather than placed here, so they land inside
        # the module's side column. They are still BUILT out here, which is the
        # point: ids made inside the module would be namespaced.
        chatModuleUI("ai_chat_mod", setup_panels = gs4pb_setup_panels())
     )
	 		   #FR
    )
  )
)	  
 



#####

server <- function(input,output,session){

  # Pipeline state (shared between AI chat and MCP server)
  ps <- makePipelineState()
  # Rewritten on any pipeline change, and on agent activity (a run-log entry,
  # a plan transition) so the MCP server's view of the assistant stays current.
  # step readiness comes from the registry through the same ctx the tools use;
  # both are defined further down and only dereferenced at flush time.
  observe({
    ps$last_updated
    if (is.function(ps$run_log_tick)) ps$run_log_tick()
    if (is.function(ps$plan)) ps$plan()
    steps <- tryCatch(shiny::isolate(steps_status(step_ctx_obj, registry = app_registry)),
                      error = function(e) NULL)
    writePipelineStateJSON(ps, ps_json_path, steps = steps)
  })

  # ── Action-registry context ────────────────────────────────────────────────
  # The only channel between ai_module/action_registry.R and this server. The
  # accessors close over reactives defined further down; that is fine because
  # they are only ever called from inside a reactive context at runtime, long
  # after the whole server body has been evaluated.
  #
  # Every fact is read defensively: a precondition that cannot compute its
  # number treats it as unknown and passes rather than blocking a legitimate
  # run on a plumbing failure.
  .fact <- function(expr) tryCatch(expr, error = function(e) NULL)

  # ── Run log ────────────────────────────────────────────────────────────────
  # The session's audit trail (ai_module/run_log.R). Created before anything
  # that writes to it: the step dispatcher, the job manager, the tool gate and
  # the approval flow all append here, and the AI tab shows it.
  run_log_tick <- reactiveVal(0)
  run_log      <- makeRunLog(tick = run_log_tick)

  step_ctx_obj <- step_ctx(
    input  = function(id) input[[id]],
    notify = function(msg, type = "message")
      showNotification(msg, type = type, duration = 10, session = session),
    # run_step() reports each attempt once, after the executor has run, with
    # kind = step_start | step_refused already decided.
    log    = function(entry) {
      kind <- entry$kind %||% if (isTRUE(entry$ok)) "step_start" else "step_refused"
      entry$kind <- NULL
      do.call(rl_append, c(list(run_log, kind), entry))
    },
    ps     = ps,
    get    = function(name) switch(name,
      vcf_loaded         = .fact(!is.null(genoTasObj())),
      filt1_done         = .fact(!is.null(GenoFilt1_DF())),
      filt2_done         = .fact(!is.null(GenoFilt2_DF())),
      impute_done        = .fact(!is.null(GenoImp_DF1())),
      pheno_me_loaded    = .fact(isTRUE(isPhenoME())),
      traits_me_selected = .fact({
        n <- nSelTraitsME(); if (is.null(n)) 0L else as.integer(n)
      }),
      me_data_ready      = .fact(isTRUE(checkMEData())),
      # Rows of the ME genotype matrix are the genotypes available to CV.
      me_n_ids           = .fact({
        g <- genoDat_List()
        if (is.null(g) || !length(g)) NULL else nrow(g[[1]])
      }),
      # Environment count: the standardised "Env" column if present, else the
      # column the user nominated as the environmental factor.
      me_n_envs          = .fact({
        d <- DT_Filt_List()
        if (is.null(d) || !length(d)) return(NULL)
        tab <- d[[1]]
        col <- if ("Env" %in% names(tab)) "Env" else input$EnvVarID_MECV
        if (is.null(col) || !col %in% names(tab)) NULL
        else length(unique(tab[[col]]))
      }),
      env_kernel_ready   = .fact(!is.null(EnvK())),
      # SE workflow. PhenoSE() is a reactive that req()s its file, so an absent
      # upload surfaces as a silent error, which .fact turns into "unknown".
      pheno_se_loaded    = .fact(!is.null(PhenoSE())),
      traits_se_selected = .fact({
        n <- nSelTraits(); if (is.null(n)) 0L else as.integer(n)
      }),
      se_data_ready      = .fact(isTRUE(checkSTData())),
      mt_data_ready      = .fact(isTRUE(checkMTData())),
      # Enviromics
      ec_data_ready      = .fact(!is.null(envData())),
      loc_coords_loaded  = .fact(!is.null(LocCoords())),
      # Genetic data analysis. The G matrix is estimated from the QC-filtered
      # marker matrix, and PCA from whichever table pcGenoSel names — so both
      # depend on a result the tab produced earlier, not just on the VCF.
      kin_qc_done        = .fact(!is.null(kinQCResult())),
      kin_table_ready    = .fact(!is.null(kinGenoTable())),
      pc_table_ready     = .fact(!is.null(pcGenoTable())),
      NULL
    )
  )

  # Refuse a step out loud. Replaces the previous pattern of sink()-ing a single
  # sentence into the status temp file, which produced no notification, no state
  # and no reason — indistinguishable from a run that just returned nothing.
  # Returns the check result so callers can branch on it.
  # `result` lets a caller pass an already-computed run_step()/check_step()
  # verdict instead of re-deriving it.
  reportStepRefusal <- function(step_id, temp_file_path = NULL,
                                fallback = "Current data is not suitable for this step.",
                                result = NULL) {
    res <- if (!is.null(result)) result else
      tryCatch(check_step(step_id, step_ctx_obj, registry = app_registry),
               error = function(e)
                 step_fail(step_id, "CHECK_FAILED",
                           paste("Could not evaluate preconditions:",
                                 conditionMessage(e))))
    msg <- if (isTRUE(res$ok)) fallback else format(res)

    showNotification(msg, type = "error", duration = 10, session = session)
    if (!is.null(temp_file_path) && nzchar(temp_file_path) &&
        !identical(temp_file_path, "none")) {
      writeLines(msg, temp_file_path)
    }
    ps$last_step_error <- list(
      step   = step_id,
      code   = if (isTRUE(res$ok)) "BLOCKED_UNSPECIFIED" else res$code,
      reason = if (isTRUE(res$ok)) fallback else res$reason,
      fix    = if (isTRUE(res$ok)) NULL else res$fix,
      at     = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    )
    ps$last_updated <- Sys.time()
    invisible(res)
  }

  # ── Background jobs ────────────────────────────────────────────────────────
  # One poller for every long-running step, replacing the per-step
  # `reactive({ invalidateLater(1000, session) ... })` pollers. jobs_tick is a
  # pure change signal: outputs read it so they re-render when a job's state
  # moves, without depending on the job table itself.
  jobs_tick <- reactiveVal(0)
  jobs      <- makeJobManager(tick = jobs_tick, run_log = run_log)

  # ── Completion signals for UI-gated steps ──────────────────────────────────
  # The filter / impute chain computes inside eventReactive(input$<Button>), so
  # the agent runs those steps by clicking the button (see runUIStep() below)
  # and then has to be told when the work finished.
  #
  # Deliberately a plain environment and not a reactiveVal: these are read from
  # the job poller, which must neither take a reactive dependency on them nor
  # need a reactive context to look at them.
  uiStepSignals <- new.env(parent = emptyenv())

  uiStepSeq <- function(step_id) {
    cur <- uiStepSignals[[step_id]]
    if (is.null(cur)) 0L else cur$n
  }

  # Called by a button observer once its work has finished, either way.
  uiStepDone <- function(step_id, ok = TRUE, reason = NULL) {
    uiStepSignals[[step_id]] <- list(n = uiStepSeq(step_id) + 1L,
                                     ok = isTRUE(ok), reason = reason)
    invisible(NULL)
  }

  # A stand-in for a callr process, for work that runs in the Shiny session
  # rather than in a worker. jm_poll_once() only ever calls is_alive() and
  # get_result() on a job's process, so the job manager carries one of these
  # without needing to know it is not a real process.
  #
  # "Still alive" means the sequence number has not moved since the click. A
  # deadline is enforced so a step whose observer never reports — because an
  # upstream req() stopped it quietly — fails with a timeout the user can read,
  # instead of leaving the plan waiting forever.
  uiStepProc <- function(step_id, from, timeout_s = 600) {
    started <- Sys.time()
    list(
      is_alive = function() {
        if (!identical(uiStepSeq(step_id), from)) return(FALSE)
        as.numeric(difftime(Sys.time(), started, units = "secs")) < timeout_s
      },
      get_result = function() {
        sig <- uiStepSignals[[step_id]]
        if (is.null(sig) || identical(uiStepSeq(step_id), from))
          stop("the step did not report completion within ", timeout_s,
               " seconds; open its tab to see where it stopped")
        if (!isTRUE(sig$ok))
          stop(if (is.null(sig$reason)) "the step reported a failure" else sig$reason)
        TRUE
      },
      kill = function() invisible(NULL),
      get_exit_status = function() 0L
    )
  }

  # The parameters that actually produced each step's latest result, recorded
  # when its job settles. The pipeline-state observers below used to read the
  # widgets at that moment instead — correct only while buttons were the sole
  # launcher. The registry runs steps at resolved parameters that may differ
  # from the screen (an L3 plan asked for CV2 while the tab still showed CV1,
  # and the state then labelled the finished CV2 run "CV1").
  stepRunParams <- reactiveVal(list())
  recordRunParams <- function(step_id, params) {
    cur <- shiny::isolate(stepRunParams())
    cur[[step_id]] <- params
    stepRunParams(cur)
  }
  # What `step_id` last ran with for `name`, else the widget value.
  ranWith <- function(step_id, name, fallback) {
    p <- stepRunParams()[[step_id]]
    if (!is.null(p) && !is.null(p[[name]])) p[[name]] else fallback
  }
  jm_start_poller(jobs, session)

  # ── Registry with executors attached ───────────────────────────────────────
  # ai_module/action_registry.R stays declarative and Shiny-free so it can be
  # unit-tested; the executors have to live here, where the pipeline reactives
  # are in scope. Their bodies are not evaluated at this point, so referring to
  # reactives defined further down is fine.
  #
  # Note which arguments come from where. The registry owns the *tunable*
  # parameters (scheme, folds, kernel settings, MCMC, Loc/Yr filters) and reads
  # them from the same widgets the old code read. The data and the standardised
  # covariate names stay app-derived: factVar/fixedME/envVar must be the
  # stdizeCVCovarNames() output, not the raw widget value, because the pipeline
  # expects columns already renamed to Strain/Env.
  app_registry <- local({
    reg <- gs4pb_registry()

    # -- genotype processing: UI-gated steps ----------------------------------
    #
    # filter_sites, filter_taxa and impute are driven by
    # eventReactive(input$<Button>), so their work only happens when the button
    # is actually clicked. The executors used to call the downstream stats
    # function directly, which read an eventReactive that had never fired: that
    # signals a Shiny silent error whose message is empty, so a plan halted at
    # step 1 with "could not be started: " and nothing after the colon.
    #
    # So the executor clicks the tab's own button instead. The button remains
    # the single code path that does the work, whether a person or the agent
    # pressed it. Because the click only queues an input event, the step cannot
    # report "done" on return — it hands back a job ticket, and the observer
    # signals completion through uiStepDone() below. That is what makes the plan
    # runner wait for the step, since it waits only on kind = "job".
    runUIStep <- function(step_id, input_id, params, message, timeout_s = 600) {
      from <- uiStepSeq(step_id)
      # asis = TRUE is load-bearing. shinyjs::click() namespaces its id through
      # session$ns() whenever the default reactive domain is a session_proxy,
      # and every agent-driven path reaches here from inside the chat module:
      # approving an L2 card or an L3 plan runs in that module's observer. So
      # the click went to "ai_chat_mod-FilterSites", which matches no element —
      # no error, no click, and the step's ticket then sat until its deadline
      # expired. These are main-UI ids and must never be namespaced.
      shinyjs::click(input_id, asis = TRUE)
      ticket <- jm_submit(
        jobs, step_id, uiStepProc(step_id, from, timeout_s), params = params,
        on_done = function(job) {
          recordRunParams(step_id, job$params)
          if (!identical(job$status, "done"))
            reportStepRefusal(step_id,
                              result = step_fail(step_id, "STEP_FAILED", job$reason))
        })
      step_ok(step_id, params, kind = "job", ticket = ticket, message = message)
    }

    reg$filter_sites$run <- function(params, ctx)
      runUIStep("filter_sites", "FilterSites", params,
                paste0("Filtering sites (min count ", params$siteMinCnt,
                       ", MAF ", params$MAF, ")."))
    reg$filter_taxa$run <- function(params, ctx)
      runUIStep("filter_taxa", "FilterTaxa", params,
                paste0("Filtering taxa (min not missing ",
                       params$minNotMissing, ")."))

    # Imputation is the slow one of the three, and AlphaPlantImpute slower than
    # LDKNNI, so it gets a longer deadline before the ticket is called lost.
    reg$impute$run <- function(params, ctx)
      runUIStep("impute", "Impute", params,
                paste0("Imputing genotypes (", params$method, ")."),
                timeout_s = 3600)

    # -- Genetic data analysis and enviromics: more UI-gated steps ------------
    #
    # PCA, the G matrix, the weather download and the environmental kernel all
    # compute inside observeEvent(input$<Button>) over the tab's own widgets,
    # with no callr worker and no reactive the executor could force. So they go
    # through the same click-and-wait contract as the filter chain: the button
    # stays the only code path, and the observer reports back with uiStepDone().
    reg$pc_analysis$run <- function(params, ctx)
      runUIStep("pc_analysis", "RunPCA", params,
                paste0("Running PC analysis on the ", params$pcGenoSel,
                       " table (", params$nPCs, " PCs)."))

    # kin_qc produces the cleaned marker matrix gmat is estimated from, so
    # wiring gmat without it would leave the chain needing a human click
    # anyway.
    reg$kin_qc$run <- function(params, ctx)
      runUIStep("kin_qc", "RunKinQC", params,
                paste0("QC-filtering the ", params$kinGenoSel,
                       " table for kinship (MAF ", params$maf, ")."))

    reg$gmat$run <- function(params, ctx)
      runUIStep("gmat", "RunGmat", params,
                paste0("Estimating the G matrix (", params$method, ")."))

    # NASA POWER is a network round trip for every location, and a long season
    # over many sites is minutes rather than seconds, so this gets its own
    # deadline. `external` means the governor confirms it at every level.
    reg$ec_fetch$run <- function(params, ctx)
      runUIStep("ec_fetch", "getEnvData", params,
                "Downloading environmental covariates from NASA POWER.",
                timeout_s = 1800)

    reg$env_kernel$run <- function(params, ctx)
      runUIStep("env_kernel", "getEnvK", params,
                paste0("Building the environmental kinship matrix (",
                       if (isTRUE(params$GaussKE)) "Gaussian" else "linear",
                       " kernel, ", params$processWth, " covariates)."))

    # -- SE workflow ----------------------------------------------------------
    reg$se_merge$run <- function(params, ctx) {
      res <- mergeSEData()
      if (!isTRUE(res$ok))
        return(step_fail("se_merge", "MERGE_FAILED",
                         paste0("Merging genotypes with SE phenotypes failed: ",
                                res$reason %||% "unknown error"),
                         "Check the phenotype file, the ID column and the selected traits."))
      flagSEData()
      step_ok("se_merge", params, kind = "sync",
              message = "Genotypes merged with SE phenotypes.")
    }

    # Heavy SE/MT steps: the launch functions build the callr worker exactly as
    # the old eventReactives did, with the tunables taken from `params`.
    submitSE <- function(step_id, proc, temp_file, params, on_ok, msg_val, done_msg,
                         done_flag, label, classify = NULL) {
      force(proc)   # launch first: it sets the temp file the next argument reads
      ticket <- jm_submit(
        jobs, step_id, proc, temp_file, params = params, classify = classify,
        on_done = function(job) {
          txt <- jm_log(jobs, job$ticket)
          done_flag(TRUE)
          recordRunParams(step_id, job$params)
          if (identical(job$status, "done")) {
            on_ok(job$result)
            msg_val(paste(txt, done_msg, sep = "\n"))
            showNotification(paste(label, "complete."), type = "message",
                             duration = 5, session = session)
          } else {
            msg_val(paste(txt, paste(label, "failed:", job$reason), sep = "\n"))
            reportStepRefusal(step_id, result = step_fail(step_id, "JOB_FAILED",
                              paste(label, "failed:", job$reason)))
          }
        })
      step_ok(step_id, params, kind = "job", ticket = ticket,
              message = paste0(label, " started."))
    }
    reg$se_cv$run <- function(params, ctx)
      submitSE("se_cv", launchSECV(params), temp_file5a(), params,
               on_ok = cvrOutputListST, msg_val = STCVMssg,
               done_msg = "Cross Validation Completed", done_flag = processComplete5a,
               label = paste0("SE single-trait cross-validation (k=", params$k, ", ", params$nIter, " reps)"))
    reg$mt_cv$run <- function(params, ctx)
      submitSE("mt_cv", launchMTCV(params), temp_file5b(), params,
               on_ok = cvrOutputListMT, msg_val = MTCVMssg,
               done_msg = "Cross Validation Completed", done_flag = processComplete5b,
               label = paste0("SE multi-trait cross-validation (", params$mtCVMet, ", k=", params$k, ")"))
    reg$se_gebv$run <- function(params, ctx)
      submitSE("se_gebv", launchSEGP(params), temp_file7a(), params,
               on_ok = gpOutputListST, msg_val = STGPMssg,
               done_msg = "Computations Completed", done_flag = processComplete7a,
               label = paste0("SE single-trait genomic prediction (", params$GPModelST, ")"))
    reg$mt_gebv$run <- function(params, ctx)
      submitSE("mt_gebv", launchMTGP(params), temp_file7b(), params,
               on_ok = gpOutputListMT, msg_val = MTGPMssg,
               done_msg = "Computations completed", done_flag = processComplete7b,
               label = paste0("SE multi-trait genomic prediction (", params$GPModelMT, ")"))

    # Training-set optimisation returns three things, so its on_ok fans the
    # worker's list out into the reactiveVals the tab reads. The worker returns
    # NULL when STPGA or the random draw came back empty — a run that exited
    # cleanly having produced nothing — which classify_ts_optim_result() turns
    # into a failure with a reason instead of an error inside the poller.
    reg$ts_optim$run <- function(params, ctx)
      submitSE("ts_optim", launchTSOptim(params), temp_file4b(), params,
               on_ok = function(res) {
                 TSOptOutputTab(res[[1]]); Train_STPGA(res[[2]]); Train_Random(res[[3]])
               },
               msg_val = SEOptTSMssg, done_msg = "Computations completed",
               done_flag = processComplete4b, classify = classify_ts_optim_result,
               label = paste0("Training-population optimisation (select ",
                              params$noToSelect, " of ", params$noCandidates,
                              ", ", paste(params$optCriteria, collapse = "/"), ")"))

    # Synchronous: the merge runs in this process in a couple of seconds. The
    # Merge button's other observers only set tab messages and the ME-ready
    # flag; both are done here so a plan's next step sees me_data_ready.
    reg$me_merge$run <- function(params, ctx) {
      res <- mergeMEData()
      if (!isTRUE(res$ok))
        return(step_fail("me_merge", "MERGE_FAILED",
                         paste0("Merging genotypes with ME phenotypes failed: ",
                                res$reason %||% "unknown error"),
                         "Check the ME phenotype file, the ID column and the selected traits."))
      checkMEData(TRUE)
      Mssg3CVROK("Data OK for Multi-environmental CV")
      Mssg3GPOK("Data OK for Multi-environmental GP")
      Mssg3CVR(NULL); Mssg3GP(NULL)
      step_ok("me_merge", params, kind = "sync",
              message = "Genotypes merged with ME phenotypes.")
    }

    reg$me_cv$run <- function(params, ctx) {
      temp_file6(tempfile())
      MECV_Out(NULL)
      processComplete6(FALSE)
      # The widget offers Linear/Gaussian; getME_CV wants GB/GK.
      km <- if (identical(params$KMethod, "Gaussian")) "GK" else "GB"

      proc <- callr::r_bg(
        function(getME_CV, DT_1_Filt_List, genoDat_List, traits, KG, KE, CVMet,
                 factVar, k, niter, KMethod, FitEnvModels, Reaction, dimension_KE,
                 bandwidth, quantil, fixedME, envVar, IDColsME, IDColME, LocME,
                 YrME, b_Iter, b_Burnin, b_Thin, b_Tol, b_r2, b_digits,
                 temp_file6_path, FN) {
          Sys.setenv(RENV_ACTIVATE_PROJECT = "FALSE")  # prevent renv OOM in PSOCK cluster workers
          library(BGLR); library(BGGE); library(EnvRtype); library(foreach)
          source(FN)
          sink(temp_file6_path)
          result <- getME_CV(DT_1_Filt_List, genoDat_List, traits, KG, KE, CVMet,
                             factVar, k, niter, KMethod, FitEnvModels, Reaction,
                             dimension_KE, bandwidth, quantil, fixedME, envVar,
                             IDColsME, IDColME, LocME, YrME, b_Iter, b_Burnin,
                             b_Thin, b_Tol, b_r2, b_digits)
          sink()
          result
        },
        args = list(
          getME_CV       = getME_CV,
          DT_1_Filt_List = DT_Filt_List(),
          genoDat_List   = genoDat_List(),
          traits         = TraitME(),
          KG             = GenK_CV(),
          KE             = EnvK(),
          CVMet          = params$CVMet,
          factVar        = factVar_MECV_Mod(),
          k              = params$k,
          niter          = params$nIter,
          KMethod        = km,
          FitEnvModels   = params$fitEnvModels,
          Reaction       = params$reaction,
          dimension_KE   = params$dimension_KE,
          bandwidth      = params$bandwidth,
          quantil        = params$quantil,
          fixedME        = fix_MECV_Mod(),
          envVar         = varEnv_MECV_Mod(),
          IDColsME       = IDColsModME(),
          IDColME        = if (!is.null(stdVarPhData())) stdVarPhData()[[4]] else IDColME(),
          LocME          = params$LocME,
          YrME           = params$YrME,
          b_Iter         = params$b_iter,
          b_Burnin       = params$b_burnin,
          b_Thin         = params$b_thin,
          b_Tol          = params$b_tol,
          b_r2           = params$b_R2,
          b_digits       = params$b_digits,
          temp_file6_path = temp_file6(),
          FN             = FN
        ),
        stdout = temp_file6(), stderr = temp_file6()
      )

      ticket <- jm_submit(
        jobs, "me_cv", proc, temp_file6(), params = params,
        classify = classify_me_cv_result,
        on_done  = function(job) {
          txt <- jm_log(jobs, job$ticket)
          processComplete6(TRUE)
          recordRunParams("me_cv", job$params)
          if (identical(job$status, "done")) {
            MECV_Out(job$result)
            MECVMssg(paste(txt, "\nCross Validation Completed"))
            if (!is.null(job$reason))   # partial fold failure
              showNotification(paste("ME CV finished with warnings:", job$reason),
                               type = "warning", duration = 10, session = session)
            else
              showNotification("ME cross-validation complete.",
                               type = "message", duration = 5, session = session)
          } else {
            MECVMssg(paste(txt, "\nCross Validation failed:", job$reason))
            reportStepRefusal("me_cv", result = step_fail("me_cv", "JOB_FAILED",
                              paste("ME cross-validation failed:", job$reason)))
          }
        }
      )
      step_ok("me_cv", params, kind = "job", ticket = ticket,
              message = paste0("ME cross-validation started (", params$CVMet,
                               ", k=", params$k, ", ", params$nIter, " reps)."))
    }

    reg$me_gebv$run <- function(params, ctx) {
      temp_file7c(tempfile())
      processComplete7c(FALSE)
      km <- if (identical(params$KMethod, "Gaussian")) "GK" else "GB"

      proc <- callr::r_bg(
        function(fitMEModels_LOFO_Pred, get_kinship_kernels, fit_kernel_models,
                 DT_Filt_List, genoDat_List, TraitME, KG, EnvK, factrVar,
                 maskFactrLev, maskProp, nSampleReps, fixME, KGMethod, fitEnvCovs,
                 reaction, varEnv, IDColsME, IDColME, LocationME, YearME,
                 dimension_KE, bandwidth, quantil, b_Iter, b_Burnin, b_Thin,
                 b_Tol, b_r2, b_Digits, FN, temp_file7c_path) {
          Sys.setenv(RENV_ACTIVATE_PROJECT = "FALSE")
          library(BGGE); library(EnvRtype); library(NAM); library(sommer)
          source(FN)
          sink(temp_file7c_path)
          cat(paste("Running computations for multi-environment genomic prediction of ",
                    paste(unlist(TraitME), collapse = ", "), "\n", sep = ""))
          outputDFList <- fitMEModels_LOFO_Pred(
            DT_Filt_List, genoDat_List, TraitME, KG = KG, KE = EnvK, factrVar,
            maskFactrLev, maskProp, nSampleReps, fixedME = fixME, envVar = varEnv,
            IDColsME, IDColME, LocME = LocationME, YrME = YearME, KMethod = KGMethod,
            FitEnvModels = fitEnvCovs, Reaction = reaction, dimension_KE, bandwidth,
            quantil, b_iter = b_Iter, b_burnin = b_Burnin, b_thin = b_Thin,
            b_tol = b_Tol, b_R2 = b_r2, b_digits = b_Digits)
          cat("\n")
          sink()
          outputDFList
        },
        args = list(
          fitMEModels_LOFO_Pred = fitMEModels_LOFO_Pred,
          get_kinship_kernels = get_kinship_kernels,
          fit_kernel_models   = fit_kernel_models,
          DT_Filt_List = DT_Filt_List(),
          genoDat_List = genoDat_List(),
          TraitME      = unlist(TraitME()),
          KG           = GenK_GP(),
          EnvK         = EnvK(),
          factrVar     = mskFactorVar_Mod(),
          maskFactrLev = params$maskFactrLev,
          maskProp     = params$maskProp,
          nSampleReps  = params$nSampleReps,
          KGMethod     = km,
          fitEnvCovs   = params$fitEnvModels,
          reaction     = params$reaction,
          fixME        = fixMEGP_Mod(),
          varEnv       = varEnv_MEGP_Mod(),
          IDColsME     = IDColsModME(),
          IDColME      = if (!is.null(stdVarPhData())) stdVarPhData()[[4]] else IDColME(),
          LocationME   = params$LocME,
          YearME       = params$YrME,
          dimension_KE = params$dimension_KE,
          bandwidth    = params$bandwidth,
          quantil      = params$quantil,
          b_Iter       = params$b_iter,
          b_Burnin     = params$b_burnin,
          b_Thin       = params$b_thin,
          b_Tol        = params$b_tol,
          b_r2         = params$b_R2,
          b_Digits     = params$b_digits,
          FN           = FN,
          temp_file7c_path = temp_file7c()
        ),
        stdout = temp_file7c(), stderr = temp_file7c()
      )

      ticket <- jm_submit(
        jobs, "me_gebv", proc, temp_file7c(), params = params,
        classify = classify_me_gebv_result,
        on_done  = function(job) {
          txt <- jm_log(jobs, job$ticket)
          processComplete7c(TRUE)
          recordRunParams("me_gebv", job$params)
          if (identical(job$status, "done")) {
            gpOutputListSTME(job$result)
            STMEGPMssg(paste(txt, "\n Computations completed"))
            showNotification("ME genomic prediction complete.",
                             type = "message", duration = 5, session = session)
          } else {
            STMEGPMssg(paste(txt, "\n Computations failed:", job$reason))
            reportStepRefusal("me_gebv", result = step_fail("me_gebv", "JOB_FAILED",
                              paste("ME genomic prediction failed:", job$reason)))
          }
        }
      )
      step_ok("me_gebv", params, kind = "job", ticket = ticket,
              message = "ME genomic prediction started.")
    }

    # `reg$typo$run <- f` adds a new element rather than failing, so a mistyped
    # step id above would leave the real step unwired and show up only as the
    # assistant refusing it with NOT_WIRED at run time. Fail here instead.
    declared <- names(gs4pb_registry())
    stray <- setdiff(names(reg), declared)
    if (length(stray))
      stop("executors attached to unknown step id(s): ",
           paste(stray, collapse = ", "), call. = FALSE)
    # load_vcf is the deliberate exception: it needs the browser file chooser.
    unwired <- setdiff(declared[vapply(reg[declared],
                                       function(s) is.null(s$run), logical(1))],
                       "load_vcf")
    if (length(unwired))
      stop("pipeline step(s) with no executor: ",
           paste(unwired, collapse = ", "), call. = FALSE)

    reg
  })

  # Status text for a background step: pure reader over the job manager. It
  # re-renders on jobs_tick rather than driving the job itself, so the run no
  # longer depends on this output being visible.
  renderJobStatus <- function(step_id, idle = "Waiting for output...") {
    renderText({
      jobs_tick()
      ticket <- jm_latest(jobs, step_id)
      if (is.null(ticket)) return(idle)
      s   <- jm_status(jobs, ticket)
      log <- if (nzchar(s$log)) s$log else idle
      switch(s$status,
        running   = paste0(log, "\n\n[running, ", s$elapsed_sec, "s]"),
        done      = log,
        cancelled = paste0(log, "\n\nCancelled after ", s$elapsed_sec, "s."),
        error     = paste0(log, "\n\nFailed: ", s$reason),
        log)
    })
  }

  observeEvent(input$workflow_select, {
    ps$workflow_selected <- input$workflow_select
    ps$last_updated      <- Sys.time()
  }, ignoreNULL = TRUE)

  # Shared chat state — single ellmer client + history for both UIs
  initSharedChat(ps, run_log = run_log)

  # ── Agent tools ────────────────────────────────────────────────────────────
  # The context the tools see. `policy` and `world` are functions, not values,
  # so each tool call is judged against the level and the job state *now* —
  # changing the autonomy level mid-conversation takes effect on the next call
  # rather than at the next app restart.
  plan_runner <- NULL                          # assigned below, after the context
  agent_context <- agent_ctx(
    step_ctx = step_ctx_obj,
    registry = app_registry,
    # isolate(): reached from inside the ellmer tool loop via a promise
    # callback, so reading reactiveValues here must neither require a reactive
    # consumer nor create a dependency.
    policy   = function() autonomy_policy(
      level  = shiny::isolate(ps$autonomy_level) %||% "L1",
      budget = autonomy_budget(
        max_concurrent_heavy = 2L,
        # Session compute budget in minutes. 45 was far too small for real
        # data: one ME CV at the default 10,000 MCMC iterations took 52 minutes
        # on 1183 x 494, and the plan's next step was then refused. Tune with
        # GS4PB_COMPUTE_BUDGET_MIN; the governor refuses, never kills.
        max_total_minutes    = {
          b <- suppressWarnings(as.numeric(Sys.getenv("GS4PB_COMPUTE_BUDGET_MIN", unset = "240")))
          if (is.na(b) || b <= 0) 240 else b
        },
        # Set GS4PB_SESSION_DEADLINE (ISO 8601) when running under a scheduler,
        # so the agent will not start a job the wallclock limit will kill.
        deadline = {
          d <- Sys.getenv("GS4PB_SESSION_DEADLINE", unset = "")
          if (nzchar(d)) tryCatch(as.POSIXct(d, tz = "UTC"),
                                  error = function(e) NULL) else NULL
        },
        user_id = Sys.getenv("SHINYPROXY_USERNAME", unset = NA_character_)
      )
    ),
    world = function() list(
      # TRUE only while the plan runner itself is dispatching a step of an
      # approved plan (plan_runner.R); a run_step the model calls on its own
      # during a plan is still judged as outside one.
      plan_active   = !is.null(plan_runner) && pr_active(plan_runner),
      running_heavy = length(jm_running(jobs)),
      minutes_used  = shiny::isolate(ps$compute_minutes_used) %||% 0,
      now           = Sys.time()
    ),
    request_navigate = function(tab)
      ps$nav_request(list(tab = tab, at = Sys.time())),
    request_prefill  = function(step_id, params)
      ps$prefill_request(list(step_id = step_id, params = params, at = Sys.time())),
    # L2: a confirm verdict becomes a card in the chat widgets (approvals.R).
    propose = proposal_sink(ps),
    # L3: a validated plan becomes a card; the runner executes it (plans.R).
    plan_store   = plan_store_on(ps),
    propose_plan = plan_sink(ps),
    cancel_job   = function(ticket) jm_cancel(jobs, ticket),
    # Surfaced in the Assistant Model panel. If the agent rules did not reach
    # the system prompt, the tools are still armed and the model has none of
    # the "do not retry / wait for approval" contract — the user must be able
    # to see that rather than infer it from odd behaviour.
    set_prompt_status = function(s) {
      ps$agent_prompt_ok     <- isTRUE(s$ok)
      ps$agent_prompt_reason <- s$reason
    },
    run_log = run_log,
    log = function(entry) {
      ps$last_tool_decision <- entry
      ps$last_updated       <- Sys.time()
      # Every gate decision is part of the audit trail. PROPOSED is skipped
      # here because the gate writes a richer "proposal" entry itself.
      if (!identical(entry$code, "PROPOSED"))
        rl_append(run_log, "tool_call", tool = entry$tool, class = entry$class,
                  verdict = entry$verdict, code = entry$code, level = entry$level,
                  step = entry$step)
    }
  )

  # Compute-minute accounting for the governor's budget: wallclock of every
  # settled background job. Re-derived from the job table on each tick rather
  # than accumulated, so a cancelled or failed job is counted exactly once.
  observe({
    jobs_tick()
    used <- 0
    for (j in jm_list(jobs))
      if (!identical(j$status, "running")) used <- used + j$elapsed_sec / 60
    ps$compute_minutes_used <- used
  })

  # ── Plan runner (L3) ───────────────────────────────────────────────────────
  # Created after the context (it reads policy/world/registry through it) and
  # attached to it before the tools are registered, so cancel_plan can reach
  # it. `plan_runner` is referenced by world() above through the server
  # environment, which is why it is declared with `<-` here and not passed in.
  plan_runner <- makePlanRunner(agent_context, plan_store_on(ps), emit = plan_emit(ps))
  agent_context$runner <- plan_runner
  jm_on_settle(jobs, function(job) pr_on_job_settled(plan_runner, job))
  # A session that ends mid-plan: jobs already running keep going and write
  # their results as they always did; the plan is marked so nothing new starts.
  session$onSessionEnded(function() tryCatch(pr_abandon(plan_runner), error = function(e) NULL))

  # isolate(): this runs in the server body, which is not a reactive consumer —
  # reactiveValues permits a write there but not a read.
  local({
    client <- shiny::isolate(ps$chat_client)
    if (!is.null(client))
      tryCatch(register_gs4pb_tools(client, agent_context),
               error = function(e)
                 message("Agent tools not registered: ", conditionMessage(e)))
  })

  # The chat widgets take the agent context so their approval cards can
  # execute through the same registry and governor the tools use.
  chatModuleServer("ai_chat_mod",    ps, reactive(input$sidebarMenu), actx = agent_context)
  floatingChatServer("ai_float_mod", ps, actx = agent_context)

  # Apply a navigation intent. updateTabItems needs this server's session, which
  # the chat module does not have — hence the queue.
  observeEvent(ps$nav_request(), {
    req(ps$nav_request())
    updateTabItems(session, "sidebarMenu", ps$nav_request()$tab)
  }, ignoreNULL = TRUE)

  # The two links between the assistant page and the setup page. Kept as server
  # round trips rather than the jQuery $('[data-value=...]').click() the old
  # minimize button used, which relied on the sidebar item existing and being
  # visible — no longer true for menus hidden until a workflow is chosen.
  # Home and each Upload Data page carry their own button back to the
  # assistant; they are separate inputs only so the ids do not collide.
  lapply(c("back_to_assistant", "back_geno", "back_pheno_se", "back_pheno_me",
           "back_envr"),
         function(btn) observeEvent(input[[btn]], {
           updateTabItems(session, "sidebarMenu", "ai_chat")
         }))
  observeEvent(ps$goto_setup(), {
    req(ps$goto_setup())
    updateTabItems(session, "sidebarMenu", "home")
  }, ignoreNULL = TRUE)

  # Tell the browser which autonomy mode the sidebar should present. The
  # selector lives in the chat module under its own namespace, so the level is
  # relayed here rather than read from a hard-coded input id in JavaScript.
  observe({
    lvl <- ps$autonomy_level %||% "L1"
    session$sendCustomMessage("gs4pb-autonomy-mode", list(level = lvl))
  })

  # Apply a prefill intent. The widget type follows from the registry's declared
  # parameter type, and the target input id comes from the same spec — including
  # the function-valued ids that swap to the *_lofo widgets under CV_LOFO.
  observeEvent(ps$prefill_request(), {
    r <- ps$prefill_request(); req(r)
    step <- app_registry[[r$step_id]]
    if (is.null(step)) return()
    resolved <- resolve_step_params(step, step_ctx_obj, r$params)
    for (nm in names(r$params)) {
      spec <- step$params[[nm]]
      if (is.null(spec)) next
      iid <- param_input_id(spec, resolved)
      if (is.null(iid)) next
      v <- r$params[[nm]]
      switch(spec$type,
        integer = ,
        number  = updateNumericInput(session, iid, value = v),
        boolean = updateCheckboxInput(session, iid, value = isTRUE(v)),
        enum    = updateSelectInput(session, iid, selected = v),
        updateSelectInput(session, iid, selected = v)
      )
    }
    showNotification(
      paste0("Assistant filled in ", length(r$params), " parameter(s) for ",
             step$title, "."),
      type = "message", duration = 5, session = session)
  }, ignoreNULL = TRUE)

  # Launch MCP server as background process
  mcp_proc <- tryCatch(
    callr::r_bg(
      function(script, json_path, mcp_dir) {
        Sys.setenv(GS4PB_STATE_JSON = json_path, GS4PB_MCP_DIR = mcp_dir)
        source(script)
      },
      args = list(
        script    = file.path(getwd(), "mcp_server/start_mcp.R"),
        json_path = ps_json_path,
        mcp_dir   = file.path(getwd(), "mcp_server")
      ),
      supervise = TRUE
    ),
    error = function(e) {
      message("MCP server could not be started: ", conditionMessage(e))
      NULL
    }
  )

  # Allow the user to select directories from the home directory or root
    
  volumes <- c(
	  Home = if (dir_exists(fs::path_home())){ fs::path_home()} else {"/home"},
	  Root = "/",
	  Cyverse_Data_Store = if (dir_exists("/data-store")){"/data-store"}else {NULL}
  )
  
  
  # Set up shinyFiles to allow directory selection
  shinyDirChoose(input, "directory", roots = volumes, session = session)
  
  # Reactive variable to store the selected directory path
  selected_dir <- reactive({
    req(input$directory)
    dir_path <- parseDirPath(volumes, input$directory)
    dir_path
  })
  
  # Display selected directory path
  output$dir_path <- renderText({
    selected_dir()
  })

  # Where the AlphaPlantImpute intermediates live — the genotype table, the
  # marker table, lib.phase and imputed_out.*. See apiFilePaths() for why these
  # must not sit in the working directory: shiny::runApp() pins that to the app
  # directory, which in a container is inside the image's writable layer, so the
  # files never appear in the bind-mounted results folder and are lost with the
  # container. Falls back to the working directory only when no output directory
  # has been chosen yet, which preserves the old behaviour for that one case.
  apiWorkDir <- reactive({
    d <- outResults_Dir()
    if (is.null(d) || !nzchar(trimws(d))) getwd() else d
  })

  # Start GS Pipeline — welcome/setup message
  output$pipeline_welcome <- renderText({
    wf <- if (!is.null(input$workflow_select) && input$workflow_select == "ME")
            "Multi-Environment (ME)"
          else if (!is.null(input$workflow_select) && input$workflow_select == "SE")
            "Single Environment (SE)"
          else
            "Not selected"
    dir_set <- !is.null(ps$output_dir) && nzchar(ps$output_dir)
    done <- function(ok) if (isTRUE(ok)) "   [done]" else ""
    # Short on purpose: the stages are in the diagram above, so this box only
    # has to say what to do next and what is different about the agentic build.
    paste0(
      "Active workflow: ", wf, "\n",
      "─────────────────────────────────────────────────────────────\n\n",
      " 1. Select a workflow (box left)",
      done(nzchar(wf) && !identical(wf, "Not selected")), "\n",
      " 2. Set the output directory (box left)", done(dir_set), "\n",
      " 3. Upload your VCF and phenotype file on the Upload Data tab.\n",
      " 4. Go to the AI Assistant, say what you want to analyse, and\n",
      "    approve the plan it drafts.\n\n",
      "This is an agentic version. At autonomy L3 and L4 the assistant runs\n",
      "the pipeline steps itself and reports each one; you approve the plan\n",
      "once rather than driving each tab. The stages are shown above.\n\n",
      "The uploads are yours to do — the file chooser belongs to the browser,\n",
      "so the assistant cannot operate it. Everything after that it can run.\n\n",
      "The pipeline tabs stay available at every level. At L3 and L4 they are\n",
      "grouped under Troubleshooting: you do not need them to get the work\n",
      "done, only to look at what was done."
    )
  })
   
  
### GenoData — async VCF loading via future_promise
  # NOTE: TASSEL objects (rJava references) cannot cross R process boundaries.
  # Only the serialisable data-frame and QC string are returned from the worker.
  # GenoTas() creates the TASSEL object in the main-process JVM on demand.

  genoFilePath <- reactiveVal(NULL)   # VCF path; set after load completes
  genoDF_Data  <- reactiveVal(NULL)   # data-frame form of the genotype table
  genoTasObj   <- reactiveVal(NULL)   # TASSEL object (Java ref, lives in main-process JVM)
  genoLoadMsg  <- reactiveVal("Waiting for VCF upload...")

  observeEvent(input$infileVCF, {
    genoFile <- input$infileVCF
    req(genoFile)
    ext <- tools::file_ext(genoFile$datapath)
    if (ext != "vcf") {
      showNotification("Please upload a .vcf file", type = "error", duration = 5)
      return()
    }

    # Reset downstream data so stale results are not carried forward
    genoFilePath(NULL)
    genoDF_Data(NULL)
    genoTasObj(NULL)
    genoLoadMsg("Loading VCF file …")
    showNotification("Loading VCF file …",
                     id = "vcf_loading", duration = NULL,
                     type = "message", session = session)

    fp <- genoFile$datapath

    # Step 1 (sync, main process): read VCF once — TASSEL object stays in main JVM
    #
    # rTASSEL throws a Java exception on anything it cannot parse — verified
    # with a non-VCF file, a non-numeric POS and a header with no markers, all
    # of which raise IllegalStateException. This runs BEFORE the promise below,
    # so that chain's %...!% handler does not cover it, and an unhandled error
    # here takes down the session on the first step of the workflow.
    loaded <- tryCatch({
      tas <- getTasObj(fp)
      list(tas = tas, dfmt = getGenoTas_to_DF(tas))
    }, error = function(e) {
      removeNotification("vcf_loading")
      msg <- paste("Could not read the VCF:", conditionMessage(e))
      genoLoadMsg(msg)
      showNotification(msg, type = "error", duration = NULL, session = session)
      NULL
    })
    req(!is.null(loaded))
    tas  <- loaded$tas
    dfmt <- loaded$dfmt
    genoTasObj(tas)        # cache — GenoTas() uses this; no second VCF read needed
    genoDF_Data(dfmt)
    genoFilePath(fp)       # signal downstream reactives that geno data is ready
    removeNotification("vcf_loading")
    showNotification("VCF file loaded!", type = "message", duration = 3, session = session)
    showNotification("Computing genotype QC stats …",
                     id = "vcf_stats", duration = NULL,
                     type = "message", session = session)

    # Step 2 (async): QC stats are pure-R on the DF — offload to worker
    future_promise({
      getGenoQCStats(dfmt)
    }) %...>% (function(qc) {
      genoLoadMsg(qc)
      removeNotification("vcf_stats")
      showNotification("Genotype stats ready.", type = "message",
                       duration = 3, session = session)
    }) %...!% (function(e) {
      genoLoadMsg(paste("Error computing QC stats:", e$message))
      removeNotification("vcf_stats")
      showNotification(e$message, type = "error", duration = NULL, session = session)
    })
    NULL
  })

  # GenoTas: use the cached TASSEL object from the observer (no second VCF read).
  GenoTas <- reactive({
    req(genoTasObj())
    genoTasObj()
  })

  Geno_DF <- reactive({ genoDF_Data() })
  Geno    <- reactive({ genoDF_Data() })   # backward-compat alias

  mssgGenoStatsOut <- reactive({ genoLoadMsg() })
  output$messageGenoStats <- renderText({ genoLoadMsg() })
  
  
  
#### Target Table 

  TargetTab <- reactive({
    TargetFile <- input$infileTargetTable
    req(TargetFile)
    ext <- tools::file_ext(TargetFile$datapath)
    if (ext != "csv") {
      showNotification("Please upload a .csv file", type = "error", duration = 5)
      req(FALSE)
    }
    read.csv(TargetFile$datapath, header = input$header)
  })
  
  
  TargetIDs <- reactiveVal(NULL)
  
  observeEvent(input$infileTargetTable,{
    if (is.null(input$infileTargetTable) ||
        tools::file_ext(input$infileTargetTable$datapath) != "csv") return()
    updateSelectInput(inputId="TargetIDCol",choices=colnames(TargetTab()))})
  
  
  # checkboxInput("exportMECVParams", "Export ME Cross validation parameters", FALSE)
  # observeEvent(input$exportMECVParams,{
    
	# YearMEGP <- reactive(YearMECV())
	# LocationMEGP <- reactive(LocationMECV())
	# EnvVarID_MEGP <- reactive(EnvVarID_MECV())
	# fixed_MEGP <- reactive(fixedMECV())
	
	# dimn_KE_MEGP <- reactive(dimn_KE_MECV())
	# bandWidth_MEGP <- reactive(bandWidth_MECV())
	# quantile_MEGP <- reactive(quantile_MECV())
	
	# b_Iter_MEGP <- reactive(b_Iter_MECV()) 
	# b_Burnin_MEGP <- reactive(b_Burnin_MECV())
	# b_Thin_MEGP <- reactive(b_Thin_MECV())
	# b_Tol_MEGP <- reactive(b_Tol_MECV())
	# b_R2_MEGP <- reactive(b_R2_MECV())
	# b_Digits_MEGP <- reactive(b_Digits_MECV())
	# })
   
   
# observeEvent(input$exportMECVParams, ignoreInit = TRUE, {
  # if (isTRUE(input$exportMECVParams)) {
    # # snapshot from MECV page (your existing reactives)
    # updateSelectInput(session, "YearMEGP",     selected = isolate(YearMECV()))
    # updateSelectInput(session, "LocationMEGP", selected = isolate(LocationMECV()))
    # updateSelectInput(session, "EnvVarID_MEGP", selected = isolate(EnvVarID_MECV()))
    # updateSelectInput(session, "fixed_MEGP",     selected = isolate(fixed_MECV()))
    # updateSelectInput(session, "dimn_KE_MEGP",  selected = isolate(dimn_KE_MECV()))
    # updateNumericInput(session, "bandWidth_MEGP", value = isolate(bandWidth_MECV()))
    # updateNumericInput(session, "quantile_MEGP",  value = isolate(quantile_MECV()))
    # updateNumericInput(session, "b_Iter_MEGP",    value = isolate(b_Iter_MECV()))
    # updateNumericInput(session, "b_Burnin_MEGP",  value = isolate(b_Burnin_MECV()))
    # updateNumericInput(session, "b_Thin_MEGP",    value = isolate(b_Thin_MECV()))
    # updateNumericInput(session, "b_Tol_MEGP",     value = isolate(b_Tol_MECV()))
    # updateNumericInput(session, "b_R2_MEGP",      value = isolate(b_R2_MECV()))
    # updateNumericInput(session, "b_Digits_MEGP",  value = isolate(b_Digits_MECV()))

    # # freeze
    # shinyjs::disable(c(
      # "YearMEGP","LocationMEGP","EnvVarID_MEGP","fixed_MEGP",
      # "dimn_KE_MEGP","bandWidth_MEGP","quantile_MEGP",
      # "b_Iter_MEGP","b_Burnin_MEGP","b_Thin_MEGP","b_Tol_MEGP","b_R2_MEGP","b_Digits_MEGP"
    # ))
  # } else {
    # shinyjs::enable(c(
      # "YearMEGP","LocationMEGP","EnvVarID_MEGP","fixed_MEGP",
      # "dimn_KE_MEGP","bandWidth_MEGP","quantile_MEGP",
      # "b_Iter_MEGP","b_Burnin_MEGP","b_Thin_MEGP","b_Tol_MEGP","b_R2_MEGP","b_Digits_MEGP"
    # ))
  # }
# })

   
   
  
### TargetID Col 
  
  TargetIDCol <- reactive({
    req(input$TargetIDCol)
    input$TargetIDCol
  })
  
  observe({
    req(TargetTab())
    req(TargetIDCol)
    TargetIDs(as.character(TargetTab()[,TargetIDCol()]))
  })
  
  
  buildLib <- reactive({
    libFile <- input$inHapLib
    req(libFile)
    ext <- tools::file_ext(libFile$datapath)
    if (ext != "phase") {
      showNotification("Please upload a .phase file", type = "error", duration = 5)
      req(FALSE)
    }
    read.table(libFile$datapath, header = FALSE)
  })
  
  hapLibLoaded <- reactiveVal(FALSE)
  hapLibStats <- reactiveVal(NULL)
  
  observeEvent(input$inHapLib,withStepError("Loading the haplotype library", {
    if (is.null(input$inHapLib) ||
        tools::file_ext(input$inHapLib$datapath) != "phase") return()
    #browser()
     shinyjs::enable("impute_APIdata")
     hapLibStats(getLibStats(buildLib()))
     hapLibLoaded(TRUE)
     write.table(buildLib(),apiFilePaths(apiWorkDir())$libFile,quote=FALSE,sep=" ",row.names=FALSE,col.names=FALSE)

  }))
 
    

#### Target Table 
  
  temp_file0d <- reactiveVal('none')
  
  # Start the process in a separate R process
  
  observe({
    
    temp_file0d(tempfile())
    if(!is.null(TargetTab())){
      sink(temp_file0d())
      cat(paste("Table with information on ",nrow(TargetTab())," Target lines",sep=""))
      sink()
    }
    
  })
  
  ### Test output 
  # Periodically read the file and update the UI
  mssgTargetStatsOut <- reactiveVal(NULL)
  
  output$messageTargetStats <- renderText({
    
    invalidateLater(1000, session) # Update every second
    if(file.exists(temp_file0d())){
      lines <- readLines(temp_file0d(), warn = FALSE)
      mssgTargetStatsOut(paste(lines, collapse = "\n"))
      
      return(paste(lines, collapse = "\n"))
      
    }else {
      return("Waiting for output...")
    }
  })
  
  
  
  
  
 
### Filter Data
  
  ### Filter 1  
  observeEvent(input$infileVCF, {
    updateNumericInput(inputId = "siteMinCnt",value= 0.80,min =0, max=1)}) 
  
  
  siteMinCnt <- reactive(input$siteMinCnt)
  MAF <- reactive(input$MAF)
  
 
  
  GenoFilt1 <- eventReactive(input$FilterSites,{
    withProgress(message = 'Filtering Sites', value = 0, {
      getFilteredSitesGenoData(GenoTas(),round(siteMinCnt()*(ncol(Geno())-5),digits = 0),MAF())}) 
  })
  
  
 
  
########

  # ── Stats publishing helpers ───────────────────────────────────────────────
  # The genotype QC stats for filter 1, filter 2 and imputation are written to a
  # temp file *synchronously* inside the observer that the button triggers, so
  # the file is complete by the time that observer returns and there is nothing
  # to poll for.
  #
  # These used to be read by a `renderText({ invalidateLater(1000) ... })` body
  # that also assigned the reactiveVal as a side effect. Render bodies are lazy —
  # Shiny suspends them while their tab is hidden — so the assignment (and hence
  # ps$filt1_stats / filt2_stats / impute_stats, and the corresponding pipeline
  # stages) only happened if the user happened to be looking at that tab. That
  # makes the pipeline state unusable to anything that did not drive the UI.
  #
  # publishStatsFile() moves the assignment into the eager observer; the output
  # becomes a pure reader. Also drops three per-second timers per session.
  publishStatsFile <- function(path, target) {
    if (!is.null(path) && nzchar(path) && !identical(path, 'none') &&
        file.exists(path)) {
      target(paste(readLines(path, warn = FALSE), collapse = "\n"))
    }
  }

  renderStatsText <- function(target) renderText({
    msg <- target()
    if (is.null(msg) || !nzchar(msg)) "Waiting for output..." else msg
  })

  temp_file0b <- reactiveVal('none')


# Start the process in a separate R process
  
  # The site filter itself is the GenoFilt1() reactive over the tab's widgets;
  # pressing the button (or the registry's filter_sites executor) forces it and
  # publishes the statistics. Callable from both, so a plan can run it.
  filterSitesStats <- function() {
    showNotification("Computing filter 1 stats …",
                     id = "filt1_stats", duration = NULL,
                     type = "message", session = session)
    temp_file0b(tempfile())
    if(!is.null(GenoFilt1_DF())){
      sink(temp_file0b())
      cat(getGenoQCStatsFilt1(Geno_DF(),GenoFilt1_DF(),siteMinCnt(),MAF()))
      sink()
    }
    publishStatsFile(temp_file0b(), mssgGenoFilt1StatsOut)
    removeNotification("filt1_stats")
    showNotification("Filter 1 stats ready.", type = "message",
                     duration = 3, session = session)
    invisible(!is.null(GenoFilt1_DF()))
  }

  # The signal is registered with on.exit so it fires however the body leaves,
  # including the quiet stop withStepError() re-raises for a req() that is not
  # satisfied. Without that, an agent-clicked step would wait out its full
  # deadline instead of failing as soon as the button gave up.
  observeEvent(input$FilterSites, {
    ok <- FALSE
    on.exit(uiStepDone("filter_sites", ok,
                       if (isTRUE(ok)) NULL else
                         "the site filter produced no table"), add = TRUE)
    ok <- isTRUE(withStepError("Filter 1 statistics", {
      filterSitesStats()
    }))
  })
  
### Test output 
# Periodically read the file and update the UI

  mssgGenoFilt1StatsOut <- reactiveVal(NULL)
  
output$messageGenoFilt1 <- renderStatsText(mssgGenoFilt1StatsOut)

  
  
### Filter 2
  
  minNotMissing <- reactive(input$minNotMissing)
  
  setTasGenoFilt1 <- reactive(input$setGenoFilt1Tas)
  
  
  GenoFilt2 <- eventReactive(input$FilterTaxa,{
    
    if(setTasGenoFilt1()== FALSE){        
      withProgress(message = 'Filtering Taxa', value = 0, {getFilteredTaxaGenoData(GenoTas(),minNotMissing()) })
    }else if(setTasGenoFilt1()== TRUE){
      withProgress(message = 'Filtering Taxa', value = 0, {getFilteredTaxaGenoData(GenoFilt1(),minNotMissing())})
    }
  })
  
  setTasGenoFilt2 <- reactive(input$setGenoFilt2Tas)
  
######## 
  
  temp_file0c <- reactiveVal('none')
  
# Start the process in a separate R process
  
  filterTaxaStats <- function() {
    showNotification("Computing filter 2 stats …",
                     id = "filt2_stats", duration = NULL,
                     type = "message", session = session)
    temp_file0c(tempfile())
    if(!is.null(GenoFilt2_DF())){
      sink(temp_file0c())
      cat(getGenoQCStatsFilt2(GenoFilt1_DF(),GenoFilt2_DF(),minNotMissing()))
      sink()
    }
    publishStatsFile(temp_file0c(), mssgGenoFilt2StatsOut)
    removeNotification("filt2_stats")
    showNotification("Filter 2 stats ready.", type = "message",
                     duration = 3, session = session)
    invisible(!is.null(GenoFilt2_DF()))
  }

  observeEvent(input$FilterTaxa, {
    ok <- FALSE
    on.exit(uiStepDone("filter_taxa", ok,
                       if (isTRUE(ok)) NULL else
                         "the taxa filter produced no table"), add = TRUE)
    ok <- isTRUE(withStepError("Filter 2 statistics", {
      filterTaxaStats()
    }))
  })
  
### Test output 
# Periodically read the file and update the UI
  
  mssgGenoFilt2StatsOut <- reactiveVal(NULL)
  
  output$messageGenoFilt2 <- renderStatsText(mssgGenoFilt2StatsOut)
  
  
 
  
  GenoFilt1_DF <- reactive({
    #browser()
    if(!is.null(GenoFilt1())){ getGenoTas_to_DF(GenoFilt1())}
  })
  
  GenoFilt2_DF <- reactive({
    if(!is.null(GenoFilt2())){ getGenoTas_to_DF(GenoFilt2())}
  })
  
 
  
  
### Imputation
  
  FiltGeno <- reactive({ 
    if(setTasGenoFilt1()== FALSE  & setTasGenoFilt2()== FALSE){        
      GenoTas()
    }else if(setTasGenoFilt1()== TRUE  & setTasGenoFilt2()== FALSE){        
      GenoFilt1()
    }else if(setTasGenoFilt2()== TRUE){
      GenoFilt2()
    }
    
  })
  
  l<- reactive(input$l)
  # Named kImputeVal, not k: a later `k <- reactive(input$k)` (CV k-fold) in this
  # same server scope would shadow it, silently feeding the fold count to LD-kNNi.
  kImputeVal <- reactive(input$kImpute)

  nN <- reactive(input$nN)
  Dist <- reactive(input$Dist)
  impMethod <- reactive(input$imputeMet)
  
  
  # Imputation was an eventReactive on the Impute button, which nothing but the
  # button could trigger. It is now a plain function storing into a reactiveVal
  # of the same name, so GenoImp() reads unchanged downstream and the registry's
  # impute executor can run the same code.
  GenoImp <- reactiveVal(NULL)

  imputeGenotypes <- function() {
    withProgress(message = 'Imputing Genotypic Scores', value = 0, {
      print(impMethod())
      df <- NULL
      if(impMethod()=='Numeric'){
        df <- getImputedData_Num(FiltGeno(),nN(),Dist())
      }else if(impMethod()=='LDKNNI'){
        df <- getImputedData_LDKNNI(FiltGeno(),l(),kImputeVal())
      }
      df
    })
  }

  observeEvent(input$Impute, withStepError("Imputing genotypes", {
    GenoImp(imputeGenotypes())
  }), ignoreNULL = TRUE)


  GenoImp_DF1 <- reactiveVal(NULL)

  # GenoImp_DF1 <- eventReactive(input$Impute,{
  #   getGenoTas_to_DF(GenoImp())
  #})
  
  
   temp_file0e <- reactiveVal('none')

  # Everything that follows an imputation: the data frame the rest of the
  # pipeline reads, and the statistics. Shared by the button and the executor.
  publishImputation <- function() {
    if (is.null(GenoImp())) return(invisible(FALSE))
    GenoImp_DF1(getGenoTas_to_DF(GenoImp()))
    showNotification("Computing imputation stats …",
                     id = "imp_stats", duration = NULL,
                     type = "message", session = session)
    temp_file0e(tempfile())
    if(!is.null(GenoImp_DF1())){
      sink(temp_file0e())
      cat(getGenoImp1Stats(Geno_DF(),GenoImp_DF1()))
      sink()
    }
    publishStatsFile(temp_file0e(), mssgImpGeno1StatsOut)
    removeNotification("imp_stats")
    showNotification("Imputation stats ready.", type = "message",
                     duration = 3, session = session)
    invisible(TRUE)
  }

  # Completion for the agent's `impute` step is signalled here rather than in
  # the observer above: imputation counts as finished once the genotype table
  # has actually been published, which is what publishImputation() reports.
  # Both observers watch the same button and Shiny runs them in creation order,
  # so this one sees the genotypes the earlier one produced.
  observeEvent(input$Impute, {
    ok <- FALSE
    on.exit(uiStepDone("impute", ok,
                       if (isTRUE(ok)) NULL else
                         "imputation produced no genotype table"), add = TRUE)
    ok <- isTRUE(withStepError("Imputation statistics", {
      publishImputation()
    }))
  })
  
  ### Test output 
  ## Periodically read the file and update the UI
  
  mssgImpGeno1StatsOut <- reactiveVal(NULL) 
  
  output$messageImpGeno1 <- renderStatsText(mssgImpGeno1StatsOut)
  
  
  
  ### if you use only reactive, this will throw an error ncol(GenoImp_DF())-5
  
  #genoImpHead <- eventReactive(input$Impute,{paste("Genotype Table with ",ncol(GenoImp_DF())-5," lines and ",nrow((GenoImp_DF()))," markers",sep="")})
  
  # genoImpHead <- reactive({paste("Genotype Table with ",ncol(GenoImp_DF())-5," lines and ",nrow((GenoImp_DF()))," markers",sep="")})
  
 
  
  observeEvent(input$imputeMet,withStepError("Checking the AlphaPlantImpute Python module", {
    
    if(impMethod()=="AlphaPlantImpute"){ 
      
      reticulate::py_run_string("import sys")
      
      API_exists <- reticulate::py_module_available("alphaplantimpute2")
      print(paste("API Available",API_exists,sep=" "))
      
      output$APIUI <- renderUI({
       
        # Check if AlphaPlantImpute is selected
  
        fluidPage(
          
          fluidRow(
           box(width = 12,title="AlphaPlantImpute",solidHeader=TRUE,status="primary",
              tags$strong(tags$h4("AlphaPlantImpute (Gonen et al., 2018) implements imputation in two steps:"))
            )
          ),
          
          tags$br(),
          
          fluidRow(
            box(
              width = 12,
              title= tags$strong("Step 1: Building the haplotype library"),
              solidHeader=TRUE,
              status="primary",
              collapsible= TRUE,
              tags$ul(
                tags$li("This step constructs a haplotype library using the uploaded and filtered genotype file (available in the left panel)."),
                tags$li("Set the parameters and build the library."),
                tags$li("Once the library construction is complete, the 'Impute' button will become active."),
                tags$li("If you already have a prebuilt library in `.phase` format, you can upload it to skip the time-consuming library construction step."),
                tags$li("Uploading a `.phase` file also activates the 'Impute' button.")
              )
            )
          ),
          
          tags$br(),
          
          fluidRow(
            box(
              width = 12,
              title=tags$strong("Step 2: Genotype file imputation"),
              solidHeader=TRUE,
              status="primary",
              collapsible=TRUE,
              tags$ul(
                tags$li("The imputation process uses the constructed or uploaded haplotype library."),
                tags$li("If a founders file is provided, a faster pedigree-based imputation will be performed."),
                tags$li("If no founders file is uploaded, a population-based imputation is applied.")
              )
            )
          ),
          
        tags$br(),
         
        fluidRow(
            box(width=6,title=tags$strong(tags$h3("Build Haplotype Library ")),solidHeader = TRUE,status="primary",
                tags$br(),
                numericInput(inputId="HDthresh",label = "Enter non-missing threshold for high density genotypes",value=0.9,min=0.5,max=1),
                numericInput(inputId="nHap",label = "Enter number of haplotypes",value=20,min=2,max=100),
                numericInput(inputId="nSampRnds",label = "Enter number of sample rounds",value=5,min=2,max=100),
                tags$br(),
                actionButton("build_library", "Build Library")
              
            ),
            box(width=6,title=tags$strong(tags$h3("Impute Genotype Table ")),solidHeader = TRUE,status="primary",
                tags$br(),
                fileInput("founder_file", "Select Founder Files", multiple = FALSE,accept = ".txt"),
                tags$br(),
                tags$br(),
                shinyBS::bsButton("impute_APIdata",label="Impute Data",style="primary",disabled=TRUE)
            )
        ),
        tags$br(),

        # Run options shared by both steps. Names and defaults follow chapter 3
        # of the AlphaPlantImpute2 1.5.3 manual.
        fluidRow(
          box(width = 12, title = tags$strong(tags$h3("AlphaPlantImpute Run Options")),
              solidHeader = TRUE, status = "primary", collapsible = TRUE,
              fluidRow(
                column(3,
                  checkboxInput("apiOverwrite",
                                "Keep observed genotypes (-overwrite)", value = TRUE),
                  helpText(tags$small(
                    "On (recommended): only missing calls are imputed. Off is the",
                    "AlphaPlantImpute default, which replaces EVERY genotype with the",
                    "model's call — observed ones included — so real alleles absent",
                    "from the haplotype library are lost."))
                ),
                column(3,
                  numericInput("apiSeed", "Random seed (-seed)", value = 42, min = 0, step = 1),
                  helpText(tags$small(
                    "Leave blank for an unseeded run. A seed forces single-threaded",
                    "analysis: AlphaPlantImpute resets -maxthreads to 1 when both are set."))
                ),
                column(3,
                  numericInput("apiMaxThreads", "Analysis threads (-maxthreads)",
                               value = 1, min = 1, step = 1),
                  helpText(tags$small("Manual default: 1."))
                ),
                column(3,
                  numericInput("apiIOThreads", "I/O threads (-iothreads)",
                               value = 1, min = 1, step = 1),
                  helpText(tags$small(
                    "Manual default: 1. Above 1 is only recommended for very large",
                    "files (>10,000 individuals)."))
                )
              ),
              tags$hr(),
              checkboxInput("apiUseDefaults",
                            "Other default parameters — leave every remaining AlphaPlantImpute parameter at its default value",
                            value = TRUE),
              conditionalPanel(
                condition = "input.apiUseDefaults == false",
                helpText(tags$small(tags$em(
                  "Values below are the manual's defaults; anything you change is passed explicitly."))),
                fluidRow(
                  column(3, numericInput("apiCallThresh", "Calling threshold (-calling_threshold)",
                                         value = 0.1, min = 0, max = 1, step = 0.05),
                            helpText(tags$small("Default 0.1; below 0.25 gives best-guess genotypes."))),
                  column(3, numericInput("apiNWindows", "Windows (-n_windows)",
                                         value = 5, min = 1, step = 1),
                            helpText(tags$small("Default 5. Windows for targeted haplotype sampling."))),
                  column(3, numericInput("apiError", "Genotyping error rate (-error)",
                                         value = 0.01, min = 0, max = 1, step = 0.005),
                            helpText(tags$small("Default 0.01."))),
                  column(3, numericInput("apiRecomb", "Recombination rate (-recomb)",
                                         value = 1, min = 0, step = 0.5),
                            helpText(tags$small("Per chromosome. Default 1.")))
                ),
                fluidRow(
                  column(6, radioButtons("apiHMM", "HMM type",
                                         choices = c("Diploid (default)" = "diploid",
                                                     "Haploid (-haploid)" = "haploid",
                                                     "Joint (-joint)"     = "joint"),
                                         selected = "diploid", inline = TRUE)),
                  column(6, checkboxInput("apiIncorrectLoci",
                                          "Report incorrectly sampled loci when building the library (-incorrect_loci)",
                                          value = FALSE),
                            helpText(tags$small(
                              "Diagnostic: average loci mis-sampled from the HMM. Smaller is better;",
                              "if more sample rounds do not reduce it, raise the number of haplotypes.")))
                )
              )
          )
        ),
        tags$br(),


       fluidRow(
            
        box(width=6,title="API Build Status",solidHeader=TRUE,status="info",
                   verbatimTextOutput("message")
        ),
        box(width=6,title="API Impute Status",solidHeader=TRUE,status="info",  
                   verbatimTextOutput("message2")
        )
       ),
      tags$br(),
      
      fluidRow(
        
        box(width=12,title="APImputed Geno Stats",solidHeader=TRUE,status="info",
             verbatimTextOutput("messageAPIImpStats")
        )
      )
     )
     })
      
    } 
    
  }))
  
###
  
  observeEvent(input$imputeMet,withStepError("Preparing genotypes for AlphaPlantImpute", {
    if(impMethod()=="AlphaPlantImpute" && (!is.null(FiltGeno()))){
      getGenoData_API(FiltGeno(), apiWorkDir())
    }
  }))
  
  ####  
  
  founder <- reactive({
    founderFile <- input$founder_file
    if (is.null(founderFile)) return(NULL)
    ext <- tools::file_ext(founderFile$datapath)
    if (ext != "txt") {
      showNotification("Please upload a .txt file", type = "error", duration = 5)
      req(FALSE)
    }
    return(founderFile$datapath)
  })
  
  #### 
  temp_file <- reactiveVal()
  processComplete <- reactiveVal(FALSE)
  nHap <- reactive(input$nHap)
  nSampRnds <- reactive(input$nSampRnds)
  HDthresh <- reactive(input$HDthresh)

  # ── AlphaPlantImpute command-line options (manual chapter 3) ────────────────
  #
  # These inputs live inside output$APIUI, which only renders once
  # AlphaPlantImpute is selected, so every one of them can be NULL here. Each
  # accessor falls back to the manual's default rather than emitting a bad flag.
  numArg <- function(flag, value, default = NULL) {
    if (is.null(value) || length(value) != 1 || is.na(value)) {
      if (is.null(default)) return(character(0)) else value <- default
    }
    c(flag, format(value, scientific = FALSE, trim = TRUE))
  }

  # Options that mean the same thing to -createlib and -impute.
  apiCommonArgs <- reactive({
    a <- numArg("-seed", input$apiSeed)          # blank seed => unseeded run
    a <- c(a, numArg("-maxthreads", input$apiMaxThreads))
    a <- c(a, numArg("-iothreads",  input$apiIOThreads))
    if (isTRUE(input$apiUseDefaults)) return(a)  # nothing else passed explicitly
    a <- c(a, numArg("-calling_threshold", input$apiCallThresh),
              numArg("-error", input$apiError),
              numArg("-recomb", input$apiRecomb))
    if (identical(input$apiHMM, "haploid")) a <- c(a, "-haploid")
    if (identical(input$apiHMM, "joint"))   a <- c(a, "-joint")
    a
  })

  apiBuildArgs <- reactive({
    a <- apiCommonArgs()
    # -incorrect_loci is documented as a library-building diagnostic only.
    if (!isTRUE(input$apiUseDefaults) && isTRUE(input$apiIncorrectLoci))
      a <- c(a, "-incorrect_loci")
    a
  })

  apiImputeArgs <- reactive({
    a <- apiCommonArgs()
    # -overwrite restores observed calls at non-missing loci. Without it
    # AlphaPlantImpute replaces every genotype with its HMM call, which silently
    # discards alleles that are absent from the haplotype library. Default here
    # is on, the opposite of the tool's own default.
    if (!identical(input$apiOverwrite, FALSE)) a <- c(a, "-overwrite")
    # -n_windows drives targeted haplotype sampling, which only runs at
    # imputation time.
    if (!isTRUE(input$apiUseDefaults)) a <- c(a, numArg("-n_windows", input$apiNWindows))
    a
  })

  # eventReactive, not observeEvent: the background process handle has to remain
  # reachable so processStatus() below can poll it. Previously this was
  # `rProcess <- callr::r_bg(...)` assigned to a local inside observeEvent, so
  # the handle was discarded the moment the observer returned. Two consequences:
  # the API Build Status panel never showed the build log, and nothing ever
  # detected completion — so "Impute Data" stayed disabled and the only way
  # through the workflow was to upload a prebuilt .phase library.
  rProcess <- eventReactive(input$build_library,{
    #browser()
    # Extract necessary input values
    # Path for the temporary file
    temp_file(tempfile())

    # File paths are resolved here and passed in: the worker is a separate R
    # process and must not depend on where its working directory happens to be.
    apiPaths <- apiFilePaths(apiWorkDir())

    if (!file.exists(apiPaths$genoFile)) {
      showNotification(paste0(
        "Cannot build the haplotype library: no '", basename(apiPaths$genoFile),
        "' in ", apiPaths$dir, ". Load and filter genotypes, then re-select ",
        "AlphaPlantImpute as the imputation method."),
        type = "error", duration = 15)
      req(FALSE)
    }

    # Start the process in a separate R process
    callr::r_bg(function(nHap, nSampRnds, HDthresh, temp_file, genoFile, libPrefix, extraArgs) {
      library(reticulate)
      #reticulate::use_virtualenv("./pyEnv", required = TRUE)
      reticulate::use_virtualenv("./renv/python/virtualenvs/renv-python-3.12", required = TRUE)

      sys <- reticulate::import("sys")
      api2 <- reticulate::import("alphaplantimpute2.alphaplantimpute2")

      sys$argv <- c('alphaplantimpute2', '-createlib', '-out', libPrefix,
                    '-genotypes', genoFile,
                    '-n_haplotypes', as.character(nHap),
                    '-n_sample_rounds', as.character(nSampRnds),
                    '-hd_threshold', as.character(HDthresh),
                    extraArgs)

      sink(temp_file)
      tryCatch({
        api2$main()
      }, finally = {
        sink(NULL)
      })
    }, args = list(nHap(), nSampRnds(), HDthresh(), temp_file(),
                   apiPaths$genoFile, apiPaths$libPrefix, apiBuildArgs()),
       stdout = temp_file(), stderr = temp_file())

  })

###

  mssgAPIBuildOut <- reactiveVal(NULL)

  # Poll the build process and surface its log, mirroring processStatus2() for
  # the impute step. On completion this is also what marks the build done and
  # enables "Impute Data" — without it the button stayed disabled forever.
  processStatus <- reactive({

    invalidateLater(1000, session)  # Check every second
    if(!is.null(rProcess()) && !rProcess()$is_alive()) {
      rProcess()$kill()  # Ensures the background process is terminated
    }
    # Check if the process is running
    if(!is.null(rProcess()) && rProcess()$is_alive()) {
      if(file.exists(temp_file())){
        lines <- readLines(temp_file(), warn = FALSE)
        return(paste(lines, collapse = "\n"))
      }
      return("Waiting for output...")
    }
    # Check if the process has completed
    if(!is.null(rProcess()) && !rProcess()$is_alive()){
      if(file.exists(temp_file())){
        lines <- readLines(temp_file(), warn = FALSE)
        txt <- paste(lines, collapse = "\n")

        # "No longer alive" is not "succeeded". callr exits non-zero when the
        # worker died, and the status survives the kill() above. Without this
        # a failed build announced "Build Completed", unlocked the impute step
        # and reported success to the AI. Verified: R error -> 1, Python
        # sys.exit() through reticulate -> 1, clean run -> 0.
        status <- tryCatch(rProcess()$get_exit_status(),
                           error = function(e) NA_integer_)
        if (!identical(status, 0L)) {
          failTxt <- paste(txt, apiFailureNote("Haplotype library build", status, lines),
                           sep = "\n")
          mssgAPIBuildOut(failTxt)
          return(failTxt)
        }

        # Mark process as complete and update output
        processComplete(TRUE)
        shinyjs::enable("impute_APIdata")
        mssgAPIBuildOut(paste(txt, "Build Completed", sep = "\n"))
        return(paste(txt, "Build Completed", sep = "\n"))
      }
      return("Waiting for output...")
    }
    return("Error determining process status")
  })

  ##
  # Defined at server top level, not inside the build observer: an output
  # registered inside an observer only exists once the button has been clicked,
  # and is re-registered on every click.
   output$message <- renderText({
     invalidateLater(1000, session)
     if(hapLibLoaded()) {
       mssgLibStats <- hapLibStats()
      return(mssgLibStats)
     }else{
       processStatus()
     }
   })

  # Keep polling even when the panel is not on screen. Shiny suspends hidden
  # outputs, and mssgAPIBuildOut() is written ONLY inside processStatus(), which
  # runs only while this output renders. So leaving the Impute tab — for
  # instance to go and ask the assistant about the run — suspended the poller,
  # the reactiveVal was never written, and the AI-state observer never fired.
  # The build log and its settings were therefore invisible to the assistant
  # exactly when a user would ask about them.
  outputOptions(output, "message", suspendWhenHidden = FALSE)


######   
  
  
  temp_file2 <- reactiveVal()
  process2Complete <- reactiveVal(FALSE)
  outputRead <- reactiveVal(FALSE)
  
  
# Start the background process and return rProcess

 rProcess2 <- eventReactive(input$impute_APIdata,{
    
    #browser()
    ## Extract necessary input values
    
    founder_file <- founder()
    
    # Path for the temporary file
    
    temp_file2(tempfile())

    # As in the build step: resolve the paths in the app and hand them to the
    # worker, which has no reason to share this process's working directory.
    apiPaths <- apiFilePaths(apiWorkDir())

    # The genotype table and the library are written by two different steps, so
    # changing the output directory between them would leave them apart. Say so
    # here rather than letting the Python side fail with a bare file-not-found.
    missingFiles <- c(apiPaths$genoFile, apiPaths$libFile)
    missingFiles <- missingFiles[!file.exists(missingFiles)]
    if (length(missingFiles)) {
      showNotification(paste0(
        "Cannot impute: missing ", paste(basename(missingFiles), collapse = " and "),
        " in ", apiPaths$dir, ". If the output directory changed after the ",
        "haplotype library was built, rebuild it (or re-upload the .phase file) ",
        "so both files sit together."),
        type = "error", duration = 15)
      req(FALSE)
    }

    # Start the process in a separate R process
    callr::r_bg(function(founder_file,temp_file,genoFile,libFile,impPrefix,extraArgs){
      library(reticulate)
      reticulate::use_virtualenv("./renv/python/virtualenvs/renv-python-3.12", required = TRUE)
      sys <- import("sys")
      api2 <- import("alphaplantimpute2.alphaplantimpute2")

      argv <- c('alphaplantimpute2', '-impute', '-out', impPrefix,
                '-genotypes', genoFile,
                '-libphase', libFile)
      if(!is.null(founder_file))
        argv <- c(argv, '-founders', as.character(founder_file))
      sys$argv <- c(argv, extraArgs)

      sink(temp_file)
      tryCatch({
        api2$main()
         # Sys.sleep(20)
         # cat("Test OK")
      }, finally = {
        sink(NULL)
      })
    }, args = list(founder_file,temp_file2(),
                   apiPaths$genoFile,apiPaths$libFile,apiPaths$impPrefix,
                   apiImputeArgs()),
       stdout = temp_file2(), stderr = temp_file2())

  })
  
  mssgAPIImputeOut <- reactiveVal(NULL)
  
  # Reactive expression to check process status and read temp file

  processStatus2 <- reactive({
    
    invalidateLater(1000, session)  # Check every second
    
    
    if(!is.null(rProcess2()) && !rProcess2()$is_alive()) {
      rProcess2()$kill()  # Ensures the background process is terminated
    }
    
    # Check if the process is running
    
    if(!is.null(rProcess2()) && rProcess2()$is_alive()) {
      if(file.exists(temp_file2())){
        lines <- readLines(temp_file2(), warn = FALSE)
        return(paste(lines, collapse = "\n"))
      }
      return("Waiting for output...")
    }
    
    # Check if the process has completed
    
    if(!is.null(rProcess2()) && !rProcess2()$is_alive()){
      if(file.exists(temp_file2())){
        lines <- readLines(temp_file2(), warn = FALSE)
        txt <- paste(lines, collapse = "\n")

        # As in processStatus(): a dead worker is not a finished one. This is
        # what let a founders file naming individuals absent from the haplotype
        # library report "Imputation Completed", which set process2Complete()
        # -> outputRead() -> a read of a stale imputed_out.genotypes, and took
        # the session down.
        status <- tryCatch(rProcess2()$get_exit_status(),
                           error = function(e) NA_integer_)
        if (!identical(status, 0L)) {
          failTxt <- paste(txt, apiFailureNote("Imputation", status, lines), sep = "\n")
          mssgAPIImputeOut(failTxt)
          return(failTxt)
        }

        # Mark process as complete and update output
        process2Complete(TRUE)
        # Ensure the background process is terminated
        mssgAPIImputeOut(paste(txt, "Imputation Completed", sep = "\n"))
        return(paste(txt, "Imputation Completed", sep = "\n"))
      }
      return("Waiting for output...")
    }
    
    return("Error determining process status")
  })
  
  output$message2 <- renderText({
    processStatus2()
  })

  # Same reasoning as output$message above: mssgAPIImputeOut() and
  # process2Complete() are set inside processStatus2(), which only runs while
  # this output renders. Suspending it when hidden meant an imputation that
  # finished while the user was on another tab was never registered — neither
  # for the AI state nor for GenoImp_DF2, which gates the imputed-genotype
  # stats and the VCF export.
  outputOptions(output, "message2", suspendWhenHidden = FALSE)

  # Observe and finalize output processing
  observe({
    req(process2Complete())
    outputRead(TRUE)  # Mark output as read

  })
  
###### STOutPlots 

  output$STPlotsUI <- renderUI({
    
    
      if(nSelTraits()==1){
        div(
          plotlyOutput("plots", height = "400px", width = "100%"),
          style = "display: flex; flex-wrap: wrap; justify-content: center;" # Prevents horizontal scrolling issues
        )
          
      }else if(nSelTraits()>1){
       div(
        fluidRow(
          tagList(lapply(1:nSelTraits(), function(i) {
            plotlyOutput(outputId = paste0("plot", i), height = "400px", width = "100%")
          }))
        ),
        style = "display: flex; flex-wrap: wrap; justify-content: center;" # Prevents horizontal scrolling issues
       )
      }
  })
  
 
  output$MTPlotsUI <- renderUI({
    
    div(
      fluidRow(
        tagList(
          lapply(1:nSelTraits(), function(i) {
            plotlyOutput(outputId = paste0("plotMT", i), height = "400px", width = "100%")
          })
         )
      ),
      style = "display: flex; flex-wrap: wrap; justify-content: center;"  # Prevents horizontal scrolling issues
    )
    
  })
  
   
  # nModels <- reactiveVal(3) 
   
  # output$MEPlotsUI <- renderUI({
    
    # div(
      # fluidRow(
        # tagList(
          # lapply(1:nModels(), function(i) {
            # plotOutput(outputId = paste0("plotME", i), height = "500px", width = "100%")
          # })
         # )
      # ),
      # style = "display: flex; justify-content: center;"  # Prevents horizontal scrolling issues
    # )
    
  # })
  
  
   nModels <- reactiveVal(3)
  
  output$MEPlotsUI <- renderUI({
    req(gpOutputListSTME())
    div(
      fluidRow(
        plotOutput(outputId = "plotMESelected", height = "400px", width = "100%")
      )
    )
  })
   
   
  
  
  
#####  
  GenoImp_DF2 <- reactiveVal(NULL)
  
  observe({
    req(outputRead()) # Ensure output has been marked as read
    # An unhandled error in an observer takes the whole session down — the user
    # loses every loaded dataset, not just this step. Report and stop.
    ImpGeno <- tryCatch(
      getImpGenoData_API(outDir = apiWorkDir()),  # Retrieve imputed genotype data
      error = function(e) {
        showNotification(paste("Could not read the imputed genotypes:",
                               conditionMessage(e)),
                         type = "error", duration = NULL)
        NULL
      })
    req(!is.null(ImpGeno))
    GenoImp_DF2(ImpGeno)

  })

### Get Imputed Geno Stats 
  
  temp_file0e2 <- reactiveVal('none')

# Start the process in a separate R process
  
 
  observe(withStepError("Imputation statistics", { 
    
    temp_file0e2(tempfile())
    if(!is.null(GenoImp_DF2())){
      sink(temp_file0e2())
      cat(getGenoImp1Stats(Geno_DF(),GenoImp_DF2()))
      sink()
    }
  }))
  
### Test output 
## Periodically read the file and update the UI
  
  mssgImpGeno2StatsOut <- reactiveVal(NULL) 
  
  output$messageAPIImpStats <- renderText({
    
    invalidateLater(1000, session) # Update every second
    if(file.exists(temp_file0e2())){
      lines <- readLines(temp_file0e2(), warn = FALSE)
      mssgImpGeno2StatsOut(paste(lines, collapse = "\n"))
      return(paste(lines, collapse = "\n"))
    }else {
      return("Waiting for output...")
    }
  })
  

### Set Imputed Geno Data to geno data imputed using TASSEL / API methods  
  
  GenoImp_DF <- reactive({
    
    if(!is.null(GenoImp_DF1()) && nrow(GenoImp_DF1()) > 0){
        # GenoImp_DF1 is not NULL and has data
        return(GenoImp_DF1())
       
    }else if(!is.null(GenoImp_DF2()) && nrow(GenoImp_DF2()) > 0) {
        # GenoImp_DF2 is not NULL and has data, and GenoImp_DF1 was NULL or had no data
        return(GenoImp_DF2())
       
    }else {
      # Both are NULL or have no data, return NULL or a default value/data frame
      return(NULL)  # Or any default value you deem appropriate
    }
  })
  
  
  # genoImpHead <- reactive(paste("Genotype Table with ",ncol(GenoImp_DF())-5," lines and ",nrow((GenoImp_DF()))," markers",sep=""))
  # GenoImp_DF <- eventReactive(input$Impute,{getGenoTas_to_DF(GenoImp(),Geno())})
  # GenoImp_DF <- reactive(getGenoTas_to_DF(GenoImp(),Geno()))
  # GenoImp_DF <- reactive(getGenoTas_to_DF(GenoImp()))
  # GenoImp_DF <- reactive(as.data.frame(as.matrix(GenoImp())))



### PC Analysis

  pcGenoTable <- reactive({
    switch(input$pcGenoSel,
      "Raw"        = Geno_DF(),
      "Filtered 1" = GenoFilt1_DF(),
      "Filtered 2" = GenoFilt2_DF(),
      "Imputed"    = GenoImp_DF()
    )
  })

  pcaMeta <- reactive({
    req(input$infilePCMeta)
    fp  <- input$infilePCMeta$datapath
    ext <- tolower(tools::file_ext(input$infilePCMeta$name))
    if(ext == "csv"){
      read.csv(fp, header=TRUE, stringsAsFactors=FALSE, check.names=FALSE)
    } else {
      read.table(fp, header=TRUE, sep="\t", stringsAsFactors=FALSE, check.names=FALSE)
    }
  })

  output$pcMetaLoaded <- reactive({ !is.null(input$infilePCMeta) })
  outputOptions(output, "pcMetaLoaded", suspendWhenHidden=FALSE)

  observeEvent(input$infilePCMeta, {
    cols <- colnames(pcaMeta())
    updateSelectInput(session, "pcStrainCol", choices=cols, selected=cols[1])
    updateSelectInput(session, "pcGroupCol",  choices=cols,
                      selected=if(length(cols) >= 2) cols[2] else cols[1])
  })

  pcaResult <- reactiveVal(NULL)

  # The agent's pc_analysis executor clicks this button, so the observer has to
  # report the outcome. Registered with on.exit for the same reason as the
  # filter chain: a req() that is not satisfied leaves the body by a quiet stop,
  # and a ticket that is never settled waits out its whole deadline.
  observeEvent(input$RunPCA, {
    ok <- FALSE
    on.exit(uiStepDone("pc_analysis", ok,
                       if (isTRUE(ok)) NULL else
                         "PC analysis produced no components"), add = TRUE)
    ok <- isTRUE(withStepError("PC analysis", {
      req(pcGenoTable())
      withProgress(message="Running PC Analysis...", value=0, {
        pcaResult(getGenoPC(pcGenoTable(), input$nPCsComp))
      })
      res <- pcaResult()
      d   <- res$d
      # Fractions of TOTAL variance, from getGenoPC. The previous denominator
      # was sum(d^2) over the returned components only, so the percentages
      # always added to 100 no matter how many PCs were asked for — two PCs
      # claimed the whole of the variation, and so did five.
      pct <- round(100 * (res$varExp %||% rep(NA_real_, length(d))), 1)
      cum <- if (all(is.finite(pct))) round(sum(pct), 1) else NA_real_
      ps$pc_results <- paste(
        c(paste0("Individuals: ", nrow(res$pcDF)),
          paste0("PCs computed: ", length(d),
                 if (!is.null(res$nPCsTotal))
                   paste0(" of ", res$nPCsTotal, " possible") else ""),
          paste0("Variance explained (%) by PC: ",
                 paste(paste0("PC", seq_along(pct), "=", pct, "%"), collapse=", ")),
          if (is.finite(cum))
            paste0("Cumulative variance explained by these ", length(d),
                   " PCs: ", cum, "% of the total")
        ), collapse="\n")
      # Written alongside every other result, not just drawn on screen.
      ps$pc_plot_path <- gs4pb_save_plot(pcaGGPlot(), "PC_Analysis_PC1_PC2.png")
      !is.null(res) && length(d) > 0
    }))
  })

  # ── Saving the genetic-analysis plots ───────────────────────────────────────
  # PC analysis and the kinship plots were screen-only: everything else in the
  # pipeline writes to the output directory, and these two did not, so a run
  # exported from a container lost them entirely.
  #
  # Takes either a ggplot (printed) or a function that draws (ASRgenomics'
  # heatmap draws to the device rather than returning an object). Silent on
  # failure by design: a plot that cannot be written must never take down the
  # step that produced it.
  gs4pb_save_plot <- function(x, filename, width = 1400, height = 1100, res = 140) {
    dir <- outResults_Dir()
    if (is.null(dir) || !nzchar(dir)) return(invisible(NULL))
    fp <- file.path(dir, filename)
    tryCatch({
      grDevices::png(fp, width = width, height = height, res = res, bg = "white")
      on.exit(grDevices::dev.off(), add = TRUE)
      if (is.function(x)) x() else print(x)
      fp
    }, error = function(e) NULL)
  }

  pcaDF <- reactive({
    req(pcaResult())
    df <- pcaResult()$pcDF
    if(!is.null(input$infilePCMeta) && !is.null(pcaMeta())){
      meta      <- pcaMeta()
      strainCol <- input$pcStrainCol
      groupCol  <- input$pcGroupCol
      meta[[strainCol]] <- gsub("\\.", "-", meta[[strainCol]])
      merged <- merge(df, meta[, c(strainCol, groupCol), drop=FALSE],
                      by.x="Strain", by.y=strainCol, all.x=FALSE)
      merged <- merged[!duplicated(merged$Strain), ]
      colnames(merged)[colnames(merged) == groupCol] <- "Group"
      merged
    } else {
      df
    }
  })

  # The plot itself, as an object, so the screen and the saved PNG are built
  # from one definition and cannot drift apart.
  pcaGGPlot <- reactive({
    req(pcaDF())
    df     <- pcaDF()
    hasGrp <- "Group" %in% colnames(df)
    p <- ggplot(df, aes(x=PC1, y=PC2))
    if(hasGrp){
      p <- p +
        geom_point(aes(fill=Group), alpha=0.6, size=9, shape=21) +
        scale_fill_viridis_d(option="D") +
        guides(fill=guide_legend(override.aes=list(size=8)))
    } else {
      p <- p + geom_point(alpha=0.6, size=9, shape=21, fill="steelblue")
    }
    p +
      labs(x="PC 1", y="PC 2") +
      theme_bw() +
      theme(
        legend.position = "bottom",
        axis.title      = element_text(size=18, face="bold"),
        legend.title    = element_text(size=18, face="bold"),
        plot.background = element_rect(fill="white")
      )
  })

  output$pcaPlot <- renderPlot({ pcaGGPlot() }, bg = "white")

  output$pcaTable <- renderDT({
    req(pcaDF())
    datatable(pcaDF(), options=list(scrollX=TRUE, pageLength=15), rownames=FALSE)
  })

###


### Merge and Process Data
  
  setTasImpGeno <- reactive(input$setGenoImpTas) 
  
### Check for which genotype matrix to set   
  
  GenoPre <- reactive({
    
    if( setTasGenoFilt1() == FALSE  && setTasGenoFilt2() == FALSE && setTasImpGeno()== FALSE ){        
      Geno_DF()
    }else if(setTasGenoFilt1() == TRUE  && setTasGenoFilt2() == FALSE && setTasImpGeno()== FALSE){        
      GenoFilt1_DF()
    }else if(setTasGenoFilt2() == TRUE && setTasImpGeno()== FALSE){
      GenoFilt2_DF()
    }else if(setTasImpGeno()== TRUE){
      GenoImp_DF()
    }
    
  })
 

  
  
###### 
  
  #Pheno 
  ## PhenoSE
  
  PhenoSE <- reactive({

    phenoFile <- input$infileBLUEsSE
    req(phenoFile)
    ext <- tools::file_ext(phenoFile$datapath)
    if (ext != "csv") {
      showNotification("Please upload a .csv file", type = "error", duration = 5)
      req(FALSE)
    }

    read.csv(phenoFile$datapath, header = input$header)

  })
  
###
  
  observeEvent(input$infileBLUEsSE, {
    if (tools::file_ext(input$infileBLUEsSE$datapath) != "csv") return()
    updateSelectInput(inputId="trait",choices = colnames(PhenoSE())[2:ncol(PhenoSE())])})

  observeEvent(input$infileBLUEsSE, {
    if (tools::file_ext(input$infileBLUEsSE$datapath) != "csv") return()
    updateSelectInput(inputId="fixed",choices = c("NULL",colnames(PhenoSE())[2:ncol(PhenoSE())]),selected="NULL")})

###


  observeEvent(input$infileBLUEsSE, {
    if (tools::file_ext(input$infileBLUEsSE$datapath) != "csv") return()
    shinyWidgets::updateNumericRangeInput(inputId ="traitColsNum",value= c(2,ncol(PhenoSE())))})

  observeEvent(input$infileBLUEsSE, {
    if (tools::file_ext(input$infileBLUEsSE$datapath) != "csv") return()
    updateSelectInput(inputId="IDColSE",choices=colnames(PhenoSE()))})

  observeEvent(input$infileBLUEsSE, {
    if (tools::file_ext(input$infileBLUEsSE$datapath) != "csv") return()
    updateSelectInput(inputId="strainSE",choices=colnames(PhenoSE()))})
 
##
  observeEvent(input$iPh,{
    showModal(modalDialog(
      title = "Information",
      "Format:",
      tags$ul(
        tags$li("The pheno file should have the following format: 'GermplasmId','Trait 1',Trait 2',...")
      ),
      easyClose = TRUE,
      footer = NULL
    ))
  })
  
  
  observeEvent(input$iPhME,{
    showModal(modalDialog(
      title = "Information",
      "Format:",
      tags$ul(
        tags$li("The pheno file from METs should have the following format: 'uniqID','Strain','Loc','Year','Test/Other factors','Trait 1','Trait 2',...")
      ),
      easyClose = TRUE,
      footer = NULL
    ))
  })
  
  #
  
 
###
  
 
  IDColSE <- reactive(input$IDColSE)
  StrainSE <- reactive(input$strainSE)
  
 
  TraitColsSE <- reactiveVal(NULL) #(c(input$traitColsNum[1]:input$traitColsNum[2]))
  TraitsPhSE <- reactiveVal(NULL) # (colnames(PhenoSE())[TraitColsSE()])
  TraitsPhSEVec <- reactiveVal(NULL) # (paste(TraitsPhSE()," ",sep="",collapse=","))
 
  
  # TraitsPhSEVec(paste(TraitsPhSE()," ",sep="",collapse=","))
  
####  
  
  # ── Phenotype summaries ────────────────────────────────────────────────────
  # One reactiveVal per workflow and per kind. They used to be two shared vals
  # that SE and ME both wrote, so whichever tab rendered last won and the log
  # could describe the other workflow's file.
  #
  # They are also published from the eager observers rather than assigned as a
  # side effect of renderText(), for the reason publishStatsFile() exists:
  # Shiny suspends a hidden output, so a summary computed while the user was on
  # another tab was never recorded. That is why the assistant could not see an
  # uploaded phenotype file — nothing outside the visible tab ever held it.
  mssgPhenoSEStatsOut  <- reactiveVal(NULL)
  mssgTraitsSEStatsOut <- reactiveVal(NULL)
  mssgPhenoMEStatsOut  <- reactiveVal(NULL)
  mssgTraitsMEStatsOut <- reactiveVal(NULL)

  # What the session log asks for: whichever workflow is actually loaded.
  mssgPhenoStatsOut <- reactive(
    if (isTRUE(isPhenoME())) mssgPhenoMEStatsOut() else mssgPhenoSEStatsOut())
  mssgTraitsStatsOut <- reactive(
    if (isTRUE(isPhenoME())) mssgTraitsMEStatsOut() else mssgTraitsSEStatsOut())

  temp_file3d <- reactiveVal('none')

  observeEvent(input$traitColsNum,{
    if (is.null(input$infileBLUEsSE) ||
        tools::file_ext(input$infileBLUEsSE$datapath) != "csv") return()

    TraitColsSE(c(input$traitColsNum[1]:input$traitColsNum[2]))
    TraitsPhSE(colnames(PhenoSE())[TraitColsSE()])
    TraitsPhSEVec(paste(TraitsPhSE()," ",sep="",collapse=","))
    
    # Path for the temporary file
    temp_file3d(tempfile())
    
    if(length(IDColSE())>0 & !is.null(PhenoSE())){
      sink(temp_file3d())
      lenIDColSE <- reactive(length(unique(PhenoSE()[,IDColSE()])))
      if(lenIDColSE()== nrow(PhenoSE())){
        cat(paste("The Unique ID column has ",lenIDColSE()," unique number of entries and matches the total number of entries in the data table",sep=""))
        cat("\n")
        cat(paste("The phenotypes data table has data for ",length(TraitColsSE())," including ",TraitsPhSEVec(),"\n",sep=""))
        cat("\n")
      }else{
        cat(paste("The Unique ID column has ",lenIDColSE()," unique number of entries, which doesn't match the total number of entries in the data table",sep=""))
        cat("\n")
        cat(paste("The phenotypes data table has data for ",length(TraitColsSE())," including ",TraitsPhSEVec(),"\n",sep=""))
        cat("\n")
      }
      sink()
      publishStatsFile(temp_file3d(), mssgPhenoSEStatsOut)
      if (lenIDColSE() == nrow(PhenoSE())) {
        showNotification(
          paste0("Unique ID OK: ", lenIDColSE(), " unique entries match ", nrow(PhenoSE()), " total rows."),
          type = "message", duration = 5, session = session
        )
      } else {
        showNotification(
          paste0("Warning: Unique ID has ", lenIDColSE(), " unique entries but ",
                 nrow(PhenoSE()), " total rows — duplicates detected."),
          type = "warning", duration = NULL, session = session
        )
      }
    }
  })  
  
  ### Test output 
  # Periodically read the file and update the UI
  
  # Pure reader; the observer above published the text.
  output$messagePhSE <- renderStatsText(mssgPhenoSEStatsOut)
  
  # 
  # phenoHead <- eventReactive(input$infileBLUEsSE,{ paste("Table with ",nrow(PhenoSE())," lines and ",ncol(PhenoSE())-1," traits",sep="")})
  # output$PhenoHeader <- renderText({phenoHead()})
  # output$PhenoTable <- renderTable({as.data.frame((PhenoSE())[1:5,1:3])})

### PhenoME  
  
  PhenoME <- reactive({
   # browser()
    phenoFileME <- input$infileBLUEsME
    req(phenoFileME)
    ext <- tools::file_ext(phenoFileME$datapath)
    if (ext != "csv") {
      showNotification("Please upload a .csv file", type = "error", duration = 5)
      req(FALSE)
    }

    read.csv(phenoFileME$datapath, header = input$headerME)

  })
  
  
  observeEvent(input$infileBLUEsME, {
    if (tools::file_ext(input$infileBLUEsME$datapath) != "csv") return()
    updateSelectInput(inputId = "traitCols",choices = colnames(PhenoME()))
  })

  observeEvent(input$infileBLUEsME, {
    if (tools::file_ext(input$infileBLUEsME$datapath) != "csv") return()
    updateSelectInput(inputId="IDColME",choices = colnames(PhenoME()))
  })

  observeEvent(input$infileBLUEsME, {
    if (tools::file_ext(input$infileBLUEsME$datapath) != "csv") return()
    updateSelectInput(inputId="strainME",choices = colnames(PhenoME()))
  })

  observeEvent(input$infileBLUEsME, {
    if (tools::file_ext(input$infileBLUEsME$datapath) != "csv") return()
    updateSelectInput(inputId="envME",choices = colnames(PhenoME()))
  })

  observeEvent(input$infileBLUEsME, {
    if (tools::file_ext(input$infileBLUEsME$datapath) != "csv") return()
    updateSelectInput(inputId="maskVarID",choices = colnames(PhenoME()))
  })

  observeEvent(input$infileBLUEsME, {
    if (tools::file_ext(input$infileBLUEsME$datapath) != "csv") return()
    updateSelectInput(inputId="locMECol",choices = colnames(PhenoME()))
  })

  observeEvent(input$infileBLUEsME, {
    if (tools::file_ext(input$infileBLUEsME$datapath) != "csv") return()
    updateSelectInput(inputId="yrMECol",choices = colnames(PhenoME()))
  })
  
  
  maskVar <- reactive(input$maskVarID)
  observe({
    if (is.null(input$infileBLUEsME) ||
        tools::file_ext(input$infileBLUEsME$datapath) != "csv") return()
    req(maskVar())
    if(!is.null(maskVar())){
    updateSelectInput(inputId="maskVarLevID",choices = levels(factor(PhenoME()[,maskVar()])))
    }
  })
  
  
 ### 
  
  isPhenoME <- reactiveVal(FALSE)
  
  # input$infileBLUEs had no widget behind it — the SE file input is
  # infileBLUEsSE — so this observer never fired and the flag was a one-way
  # latch: upload an ME file once and the app treated the session as ME for
  # good, including after switching to SE and uploading there. Everything keyed
  # off isPhenoME() then described the wrong workflow: the merge branch, the
  # readiness facts, and the session log's phenotype section.
  observeEvent(input$infileBLUEsSE, {
     isPhenoME(FALSE)
  })

  observeEvent(input$infileBLUEsME,{
     isPhenoME(TRUE)
  })
  
###  
  
  StrainME <- reactive(input$strainME)
  TraitCols <- reactive(input$traitCols)
  
  EnvVarME <- reactive(input$envME)
  LocMEColVar <- reactive(input$locMECol)
  YrMEColVar <- reactive(input$yrMECol)



  observeEvent(input$traitCols, {
    if (is.null(input$infileBLUEsME) ||
        tools::file_ext(input$infileBLUEsME$datapath) != "csv") return()
    updateSelectInput(inputId ="traitME",choices = colnames(PhenoME())[which(colnames(PhenoME()) %in% TraitCols())])
  })
  
  
#### 
   temp_file3 <- reactiveVal('none')
   IDColME <- reactive(input$IDColME)
   
   observeEvent(input$IDColME,{
    if (is.null(input$infileBLUEsME) ||
        tools::file_ext(input$infileBLUEsME$datapath) != "csv") return()

     # Extract necessary input values
     # Path for the temporary file
     temp_file3(tempfile())

     # Start the process in a separate R process

     if(length(IDColME())>0 & !is.null(PhenoME())){
       sink(temp_file3())
       lenIDColME <- reactive(length(unique(PhenoME()[,IDColME()])))
       if(lenIDColME() == nrow(PhenoME())){
         cat(paste("The Unique ID column has ",lenIDColME()," unique number of entries and matches the total number of entries in the data table",sep=""))
       }else{
         cat(paste("The Unique ID column has ",lenIDColME()," unique number of entries, which doesn't match the total number of entries in the data table",sep=""))
       }
       sink()
       publishStatsFile(temp_file3(), mssgPhenoMEStatsOut)
       if (lenIDColME() == nrow(PhenoME())) {
         showNotification(
           paste0("Unique ID OK: ", lenIDColME(), " unique entries match ", nrow(PhenoME()), " total rows."),
           type = "message", duration = 5, session = session
         )
       } else {
         showNotification(
           paste0("Warning: Unique ID has ", lenIDColME(), " unique entries but ",
                  nrow(PhenoME()), " total rows — duplicates detected."),
           type = "warning", duration = NULL, session = session
         )
       }
      }
    })
   
### Test output 
# Periodically read the file and update the UI
     
     output$messagePhME <- renderStatsText(mssgPhenoMEStatsOut)
     
   
   
  
## Trait 
  
  nTraits <- eventReactive(input$infileBLUEsSE,{(ncol(PhenoSE())-1)})
  Trait <- reactive(input$trait)
  
### 
 
#####  
 
  temp_file3a <- reactiveVal('none')
  observeEvent(input$trait,{
    if (is.null(input$infileBLUEsSE) ||
        tools::file_ext(input$infileBLUEsSE$datapath) != "csv") return()
    # Path for the temporary file
    temp_file3a(tempfile())

    if(length(Trait())>0 & !is.null(PhenoSE())){
      sink(temp_file3a())
      cat("Summary of selected trait values : \n")
      cat(paste("Trait",names(round(summary(PhenoSE()[,Trait()[1]]),digits=2)),collapse="\t"))
      cat("\n")
      for(nT in seq_len(length(Trait()))){
        cat(paste(Trait()[nT],paste(round(summary(PhenoSE()[,Trait()[nT]]),digits=2),collapse="\t"),sep="\t"))
        cat("\n")
      }
      sink()
      publishStatsFile(temp_file3a(), mssgTraitsSEStatsOut)
    }
  })
  
  ### Test output 
  # Periodically read the file and update the UI

  
  output$messageTrtSE <- renderStatsText(mssgTraitsSEStatsOut)
  
  nSelTraits <- reactive(length(Trait()))
  
  # output$summaryHeader <- renderText({summaryHead()})
  # SummaryTxt <- eventReactive(input$trait,{ 
  #   do.call(rbind,lapply(Trait(),function(x) round(summary(PhenoSE()[,x]),digits=2)))
  # })
  
  # observeEvent(input$trait,{ 
  #   output$Summary <- renderTable({
  #     trTable <- cbind(unlist(Trait()),SummaryTxt())
  #     print(trTable)
  #   })
  # })
  
  
## Trait ME
  
  TraitMEIn <- reactive({input$traitME})
  TraitME <- reactiveVal(NULL)
  nSelTraitsME <- reactiveVal(NULL)
  # 
  observeEvent(input$traitME,{
   
    TraitME(TraitMEIn())
    if(!is.null(TraitMEIn())) {
      nSelTraitsME(length(TraitMEIn()))
    }
  })
 
  #nSelTraitsME <- reactive(length(TraitME()))
 
  IDColsME <- reactive({
     if (is.null(input$infileBLUEsME) ||
         tools::file_ext(input$infileBLUEsME$datapath) != "csv") return(character(0))
     colnames(PhenoME())[which(!as.character(colnames(PhenoME())) %in% as.character(TraitCols()))]
  })
  

####  
   
  stdVarPhData <- reactive({ 
  
       if(!is.null(PhenoME()) & !is.null(IDColsME()) & !is.null(EnvVarME()) & !is.null(StrainME())){
	         
		  stdizePhVarNames(PhenoME(),IDColsME(),StrainME(),EnvVarME(),LocMEColVar(),YrMEColVar(),IDColME=IDColME())
			 
	   }else{NULL} 
		
	})

###  
  IDColsModME <- reactive({
    if(!is.null(stdVarPhData())){

       stdVarPhData()[[2]]
	}
  })

  PhenoMEMod <- reactive({ 
    if(!is.null(stdVarPhData())){
         stdVarPhData()[[1]]
	}
  })

  EnvVarMEMod <- reactive({ 
    if(!is.null(stdVarPhData())){
         stdVarPhData()[[3]]
	}
  })


##### 
#####  
  
  phenoMEData <- reactive({
    print("phME In")
    #browser()
    if(!is.null(TraitME())){
      getPhenoMEData(PhenoMEMod(),TraitME(),nSelTraitsME(),IDColsModME(),StrainME())
    }else if(is.null(TraitME())){ 
      checkPhDataME("Select trait and merge data")
    }
  })
  
  
  
  
  temp_file3b <- reactiveVal('none')
  IDColME <- reactive(input$IDColME)
  
  observeEvent(input$traitME,{
    if (is.null(input$infileBLUEsME) ||
        tools::file_ext(input$infileBLUEsME$datapath) != "csv") return()
   # browser()
    # Extract necessary input values
    # Path for the temporary file
    temp_file3b(tempfile())

    # Start the process in a separate R process

    if(length(TraitME())>0 & !is.null(PhenoME())){
        sink(temp_file3b())
        cat("Summary of selected trait values across all locations : \n")
        
        if(nSelTraitsME()==1){
         cat(paste(names(summary((PhenoME()[,TraitME()]))),"\t",sep=""))
         cat("\n")
         cat(paste(round(summary(as.numeric(PhenoME()[,TraitME()])),digits = 3),"\t",sep=""))
        }else if(nSelTraitsME()>1){ 
          cat(paste(names(summary((PhenoME()[,TraitME()[1]]))),"\t",sep=""))
          cat("\n")          
          for(nSel in seq_len(nSelTraitsME())){
            cat(paste(round(summary(as.numeric(PhenoME()[,TraitME()[nSel]])),digits = 3),"\t",sep=""))
            cat("\n")
          }
        }
        sink()
        publishStatsFile(temp_file3b(), mssgTraitsMEStatsOut)
    }
  })

  output$messageTrtME <- renderStatsText(mssgTraitsMEStatsOut)

   
#   
# ### Merge geno and pheno data    

 # MergeOR <- reactive({input$MergeGP | input$MergeGPME})
  
 

  mergedData <-  reactiveVal(NULL)
  
  # The SE merge itself, callable from the Merge button and from the registry's
  # se_merge executor. Returns list(ok, reason). The sibling MergeGP observers
  # further down only set tab messages and the ST/MT readiness flags; the
  # executor calls flagSEData() for that part.
  mergeSEData <- function() {
    print("mergeIn")
    t_Geno <- if (!is.null(dim(GenoPre()))) GenoPre() else NULL
    if (is.null(t_Geno) || is.null(PhenoSE()))
      return(list(ok = FALSE, reason = "Genotypes or SE phenotypes are not loaded."))
    err <- NULL
    mergeOut <- withProgress(message = 'Merging Pheno and Geno Data', value = 0, {
      tryCatch({
        withCallingHandlers({
          getMergedData(t_Geno, PhenoSE(), TargetIDs())
        }, warning = function(w) {
          print(paste("Warning captured:", conditionMessage(w)))
          invokeRestart("muffleWarning")
        })
      }, error = function(e) {
        print(paste("Error encountered:", e$message))
        err <<- conditionMessage(e)
        NULL
      })
    })
    mergedData(mergeOut)
    list(ok = is.null(err) && !is.null(mergeOut),
         reason = if (!is.null(err)) err else if (is.null(mergeOut)) "The merge returned nothing." else NULL)
  }

  observeEvent(input$MergeGP, { mergeSEData() })

  # What the other MergeGP observers do after a merge: the ST / MT readiness
  # flags and their tab messages, and the training-set size widgets. Called by
  # the se_merge executor; the button path still runs the observers themselves.
  flagSEData <- function() {
    n <- nSelTraits()
    if (isPhenoME() || is.null(n) || n == 0) {
      checkSTData(FALSE); checkMTData(FALSE)
      return(invisible(FALSE))
    }
    checkSTData(TRUE)
    Mssg1CVR(NULL); Mssg1GP(NULL); Mssg1MergeOK("")
    if (n == 1) {
      Mssg1CVROK("Data OK for single trait CV")
      Mssg1GPOK("Data OK for single trait GP")
      Mssg2CVR("Warning! Select more than one trait for cross validation of multi-trait models.\n")
      Mssg2GP("Warning! Select more than one trait for genomic prediction of multi-trait GP models.\n")
      Mssg2CVROK(NULL); Mssg2GPOK(NULL)
      checkMTData(FALSE)
    } else {
      Mssg1CVROK("Data OK for cross validation of single trait GP models for multiple traits.\n")
      Mssg1GPOK("Data OK for single trait genomic prediction of multiple traits.\n")
      Mssg2CVR(NULL); Mssg2GP(NULL)
      Mssg2CVROK("Data OK for Multi-trait CV")
      Mssg2GPOK("Data OK for Multi-trait GP")
      checkMTData(TRUE)
    }
    pd <- tryCatch(processedData(), error = function(e) NULL)
    if (!is.null(pd) && length(pd) && !is.null(nrow(pd[[1]]))) {
      updateNumericInput(inputId = "noCandidates", value = nrow(pd[[1]]), min = 2, max = nrow(pd[[1]]))
      updateNumericInput(inputId = "noToSelect",   value = 100,           min = 2, max = nrow(pd[[1]]))
    }
    invisible(TRUE)
  }
      
#####   
  checkPhDataME <- reactiveVal(NULL)

  temp_file003a <- reactiveVal('none')
  
  # The ME merge itself, callable from the Merge button and from the action
  # registry (so a plan can run it). Returns list(ok, reason). The sibling
  # observers on MergeGPME below only update tab messages and checkMEData();
  # the registry executor does that part itself.
  mergeMEData <- function() {
    print("mergeIn")
    print(paste("MEData", isPhenoME(), sep = "-"))
    if (is.null(TraitME())) {
      checkPhDataME("Select trait and merge data")
      return(list(ok = FALSE, reason = "No ME trait is selected."))
    }
    t_Geno <- if (!is.null(dim(GenoPre()))) GenoPre() else NULL
    errorMessages3 <- NULL
    mergeOutME     <- NULL
    withProgress(message = 'Merging Pheno and Geno Data', value = 0, {
      if (isPhenoME()) {
        mergeOutME <- tryCatch({
          withCallingHandlers({
            getMergedDataME(phenoMEData(), t_Geno, TargetIDs())
          }, warning = function(w) {
            print(paste("Warning captured:", conditionMessage(w)))
            invokeRestart("muffleWarning")
          })
        }, error = function(e) {
          errorMessage <- conditionMessage(e)
          print(paste("Error encountered:", e$message))
          if (errorMessage != " ") errorMessages3 <<- errorMessage
          NULL
        })
      }
    })
    mergedData(mergeOutME)
    sink(temp_file003a())
    cat(dim(mergeOutME))
    if (length(mergeOutME) == 1) cat(mergeOutME)
    sink()
    # getMergedDataME() returns a one-element character on a data problem.
    bad <- !is.null(errorMessages3) || is.null(mergeOutME) ||
           (length(mergeOutME) == 1 && is.character(mergeOutME))
    list(ok = !bad,
         reason = if (!is.null(errorMessages3)) errorMessages3
                  else if (length(mergeOutME) == 1 && is.character(mergeOutME)) as.character(mergeOutME)
                  else if (is.null(mergeOutME)) "No ME phenotype data to merge." else NULL)
  }

  observeEvent(input$MergeGPME, { mergeMEData() })
  
  output$MssgTrait <- renderText({
    checkPhDataME()
  })

###


####

  output$ReadResult <- renderPrint({
    ReadReslt <- mergedData()
    print(paste("Class of ReadReslt:", class(ReadReslt)))  # Debugging line
    if (!is.null(ReadReslt)) {
      if (is.character(ReadReslt)) {
        return(paste("Error:", ReadReslt))
      } else {
        return(paste("Merged Data Dim:", paste(dim(ReadReslt[[1]]), collapse = " x ")))
      }
    } else {
      return("No data available.")
    }
  })

  
  
###   
 
  processedData <- reactive({
    print("prIn")
    if(!isPhenoME()){
      getProcessedData(mergedData(),Trait())
    }else if(isPhenoME()){
      mergedData()
    }
  })


  DT_Filt_List <- reactive({
    print("prIn2")
    if(isPhenoME() && class(processedData())=="list"){
      processedData()[[1]]
    }
  })
  
  genoDat_List <- reactive({ 
    if(isPhenoME() && class(processedData())=="list"){
      processedData()[[2]]
    }
  })

  
  
###  ME Plot Distribution of Pheno val ax Env 
  
  plotData <- reactiveVal(NULL)
    
  observe({ 
     
    req(nSelTraitsME())
    req(DT_Filt_List())
    req(TraitME())
    
	print("in")
    if(nSelTraitsME()==1 && !is.null(TraitME())){
      print("in1")
      plt <- tryCatch({
        withCallingHandlers({
          getPhenoDistbnPlots(DT_Filt_List(),TraitME(),1,EnvVarME(),outResults_Dir())
         }, warning = function(w){
          
		  # This function will execute if a warning is issued
          # Capture the warning message
          warningMessage <- conditionMessage(w)
          print(paste("Warning captured:", warningMessage))
          
          # Invoke the default warning handler (optional)
          invokeRestart("muffleWarning")
         })
		}, error=function(e) {
          print(paste("Error encountered:", e$message))
      })
        
	  if(is_ggplot(plt)){	  
	    plotData(plt)
	  }else{plotData(NULL)}
      
    }else if(nSelTraitsME()>1 & !is.null(DT_Filt_List()) & !is.null(TraitME())){
       
         plotList <- lapply(1:nSelTraitsME(),function(loc_i){
           
         tryCatch({
             withCallingHandlers({
               getPhenoDistbnPlots(DT_Filt_List(),TraitME()[loc_i],loc_i,EnvVarME(),outResults_Dir())
             }, warning = function(w){
               # This function will execute if a warning is issued
               # Capture the warning message
               warningMessage <- conditionMessage(w)
               print(paste("Warning captured:", warningMessage))
               
               # Invoke the default warning handler (optional)
               invokeRestart("muffleWarning")
             })
			 }, error=function(e) {
               print(paste("Error encountered:", e$message))
             })
          })
        				
        plotData(plotList)
    }else if(is.null(TraitME())){ 
        plotData(NULL)
    }
  })
    
   
#Render the main plot

 output$distPlots <- renderPlot({ 
    if(nSelTraitsME()==1 & !is.null(plotData())){
     print("plLD")
     return(plotData())
    }
 })
 
 # Define a reactive expression to generate renderPlot functions for each trait
 plotRenderList <- reactive({
   if(nSelTraitsME() > 1){
     print("plLD_Mult")
     lapply(1:nSelTraitsME(), function(i) {
       renderPlot({
         plotData()[[i]]
       })
     })
   }
  })
 
 
# Render individual plots for each trait using renderPlot functions generated in plotRenderList
 
 outputListPhME <- reactiveVal(list())
 
 dummyPlt <- reactive({ 
  
   if(nSelTraitsME()>1){
     outputListPhME(lapply(1:nSelTraitsME(), function(i) {
       plotOutput(noquote(paste("'","distPlot",i,"'",sep="")))}))
   }
 })
 

#### Link plotRenderList and outputList
   
 observe({
   req(nSelTraitsME())
   req(TraitME())
   req(dummyPlt())
   
   if(!is.null(TraitME()) &  nSelTraitsME()>1){
     if(nSelTraitsME()>1 & length(plotRenderList()) >1 & length(outputListPhME()) >1){
           tempList <-  plotRenderList()
           outputListPhME(tempList) 
     }else{print(paste("The Render plot list with length", length(plotRenderList())," or outputPlot list with length",length(outputListPhME()),
          "do not meet the requirements",sep=""))
     }
   }
 })
     
#### 

output$LocDistributionME <- renderUI({
   print("outLD")
   if(!is.null(TraitME())){
     if (nSelTraitsME() == 1) {
       plotOutput("distPlots")
     }else if (nSelTraitsME() > 1) { 
       plotOutList <- outputListPhME()
       do.call(tagList,plotOutList)
     }
   }
 })

# 

#### 3

temp_file3e <- reactiveVal('none')
observeEvent(input$trait,{
  if (is.null(input$infileBLUEsSE) ||
      tools::file_ext(input$infileBLUEsSE$datapath) != "csv") return()
  # Path for the temporary file
  temp_file3e(tempfile())

  if(length(Trait())>0 & !is.null(PhenoSE())){
    sink(temp_file3e())
    cat("Summary of selected trait values : \n")
    cat(paste("Trait",paste(names(summary(PhenoSE()[,Trait()[1]])),collapse="\t"),sep="\t"))
    cat("\n")
    for(nT in c(1:length(Trait()))){
      cat(paste(Trait()[nT],paste(round(summary(PhenoSE()[,Trait()[nT]]),digits=2),collapse="\t"),sep="\t"))
      cat("\n")
    }
    sink()
    publishStatsFile(temp_file3e(), mssgMergedPhenoStatsOut)
  }
})

### Test output 
# Periodically read the file and update the UI

mssgMergedPhenoStatsOut <- reactiveVal(NULL)

output$messageMergeTrtSE <- renderStatsText(mssgMergedPhenoStatsOut)

####

temp_file3g <- reactiveVal('none')
observeEvent(input$traitME,{
  if (is.null(input$infileBLUEsME) ||
      tools::file_ext(input$infileBLUEsME$datapath) != "csv") return()
  # Path for the temporary file
  temp_file3g(tempfile())

  # Start the process in a separate R process

  if(length(TraitME())>0 & !is.null(PhenoME())){
    sink(temp_file3g())
    cat("Summary of selected trait values across all locations : \n")
    
    if(nSelTraitsME()==1){
      cat(paste("Trait",paste(names(summary((PhenoME()[,TraitME()]))),"\t",sep=""),sep="\t"))
      cat("\n")
      cat(paste(TraitME(),paste(round(summary(as.numeric(PhenoME()[,TraitME()])),digits = 3),"\t",sep=""),sep="\t"))
    }else if(nSelTraitsME()>1){ 
      cat(paste("Trait",paste(names(summary((PhenoME()[,TraitME()[1]]))),"\t",sep=""),sep="\t"))
      cat("\n")
      
      for(nSel in c(1:nSelTraitsME())){
        
        cat(paste(TraitME()[nSel],paste(round(summary(as.numeric(PhenoME()[,TraitME()[nSel]])),digits = 3),"\t",sep=""),sep="\t"))
        cat("\n")
      }
    }
    sink()
    publishStatsFile(temp_file3g(), mssgMergedPhenoStatsOut)
  }
})

### Test output 
# Periodically read the file and update the UI

output$messageMergeTrtME <- renderStatsText(mssgMergedPhenoStatsOut)


#################################################################
#### Enviromics 
 
LocCoords <- reactive({
   locCoordsTab <- input$inFileLocCoord
   req(locCoordsTab)
   ext <- tools::file_ext(locCoordsTab$datapath)
   if (ext != "csv") {
     showNotification("Please upload a .csv file", type = "error", duration = 5)
     req(FALSE)
   }
   read.csv(locCoordsTab$datapath, header = input$header)
})

startDate <- reactive(input$startDate)
endDate <- reactive(input$endDate) 


temp_file4 <- reactiveVal('none')
envData <- reactiveVal(NULL)


# Clicked by the agent's ec_fetch executor. Every exit from this body is an
# early return() — a missing coordinates file, a download that errored — so the
# signal goes in on.exit and carries the reason the ticket should fail with.
observeEvent(input$getEnvData,{
  fail <- "no weather data was returned"
  on.exit(uiStepDone("ec_fetch", is.null(fail), fail), add = TRUE)
  if (is.null(input$inFileLocCoord) ||
      tools::file_ext(input$inFileLocCoord$datapath) != "csv") {
    fail <- "no location-coordinates CSV has been uploaded"
    return()
  }
  # Path for the temporary file
# browser()
  temp_file4(tempfile())
  # Read the coordinates once, and survive a malformed CSV: LocCoords() calls
  # read.csv(), which throws, and an unhandled error in an observer ends the
  # whole Shiny session. The agent clicks this button now, so that path is
  # reachable from a plan rather than only from a hand-picked bad file.
  # shiny.silent.error first: it inherits from error, so listing it second would
  # let the error handler claim an unmet req() and notify with an empty message.
  coords <- tryCatch(LocCoords(),
                     shiny.silent.error = function(e) NULL,
                     error = function(e) {
                       showNotification(
                         paste0("Could not read the coordinates file: ",
                                conditionMessage(e)),
                         type = "error", duration = 15)
                       NULL
                     })
  if(is.null(coords)) fail <- "the coordinates file could not be read"
  if(!is.null(coords)){
    sink(temp_file4())
    envDat <- tryCatch({
      withProgress(message = 'Collecting Weather Data', value = 0, {
        getEnvData(coords, startDate(), endDate())
      })
    }, error = function(e) {
      showNotification(
        paste0("Weather data error: ", conditionMessage(e)),
        type = "error", duration = 15
      )
      NULL
    }, finally = {
      sink()
    })

    if (is.null(envDat)) return()
    envData(envDat)
    fail <- NULL   # from here on the fetch succeeded; the summary below is cosmetic
    tryCatch({
      ec      <- envDat
      envs    <- unique(as.character(ec[["env"]]))
      meta_c  <- c("env","loc","LON","LAT","ALT","YYYYMMDD","Date","date","year",
                   "country","state","continent","plant.date","harv.date","daysFromStart")
      wx_vars <- setdiff(names(ec), meta_c)
      date_col <- intersect(names(ec), c("YYYYMMDD","Date","date"))
      date_rng <- if (length(date_col) > 0) {
        d <- sort(unique(ec[[date_col[1]]]))
        paste0(head(d,1), " to ", tail(d,1))
      } else "N/A"
      obs_env  <- table(ec[["env"]])
      ps$ec_data_summary <- paste(c(
        paste0("Environments: ", length(envs), " — ", paste(envs, collapse=", ")),
        paste0("Date range: ", date_rng),
        paste0("Observations per environment: ",
               paste(paste0(names(obs_env), "=", as.integer(obs_env)), collapse=", ")),
        paste0("Climate variables (", length(wx_vars), "): ", paste(wx_vars, collapse=", "))
      ), collapse="\n")
    }, error = function(e) NULL)
  }
})

### Test output 
# Periodically read the file and update the UI
envDatStatus <- reactive({
  invalidateLater(1000, session)
  if(file.exists(temp_file4())){
    lines <- readLines(temp_file4(), warn = FALSE)
    return(paste(lines, collapse = "\n"))
  }else {
    return("...")
  }
})

output$messageEnvDat <- renderText({
 envDatStatus()  

})

output$EnvTab <- renderDataTable({
  if(!is.null(envData())){
   envData()[1:250,]
  }
})

processWthDat <- reactive(input$processWth)



### EnvK 

 
 gaussVar <- reactive(input$GaussKE)

 
 EnvK <- reactiveVal(NULL)
 # Clicked by the agent's env_kernel executor; the body already decides `ok`
 # for itself, so the signal only has to be registered for both exits.
 observeEvent(input$getEnvK,{
   #browser()
   ok <- FALSE
   on.exit(uiStepDone("env_kernel", ok,
                      if (isTRUE(ok)) NULL else
                        "the environmental kernel could not be estimated"), add = TRUE)
   ok <- tryCatch({
     withProgress(message='Estimating Environmental Relationships',value=0,{
       EnvK(getEnvKernel(envData(), varSelect = processWthDat(), Gaussian = gaussVar()))
     })
     TRUE
   }, error = function(e) {
     showNotification(paste0("EnvK error: ", conditionMessage(e)), type="error", duration=15)
     FALSE
   })
   if (!ok) return()
   tryCatch({
      KW  <- EnvK()[["W"]]
      n   <- nrow(KW)
      dg  <- diag(KW)
      od  <- KW[upper.tri(KW)]
      env_nms <- rownames(KW)
      lbl <- if (!is.null(env_nms)) env_nms else seq_len(n)
      mat_lines <- capture.output(print(round(KW, 4)))
      ps$envk_results <- paste(c(
        paste0("Kernel type: ", if (gaussVar()) "Gaussian" else "Linear (default)"),
        paste0("EC variables: ", switch(processWthDat(),
          raw       = "Raw only (18 NASA POWER variables)",
          processed = "Processed only (8 derived variables)",
          both      = paste0("Raw and processed (",
                             length(setdiff(names(envData()),
                               c("env","LON","LAT","DOY","YYYYMMDD","daysFromStart",
                                 "YEAR","MM","DD","loc","ALT","country","state",
                                 "continent","plant.date","harv.date"))), " variables)"))),
        paste0("Environments (", n, "): ", paste(lbl, collapse=", ")),
        paste0("Diagonal — mean: ", round(mean(dg),3),
               ", range: [", round(min(dg),3), ", ", round(max(dg),3), "]"),
        paste0("Off-diagonal — mean: ", round(mean(od),3),
               ", range: [", round(min(od),3), ", ", round(max(od),3), "]"),
        "",
        "KE matrix (values rounded to 4 decimal places):",
        mat_lines
      ), collapse="\n")
    }, error = function(e) NULL)
 })



 EnvK_Mod <- reactiveVal(NULL)

 observeEvent(input$OtherLoc,withStepError("Syncing environmental and phenotypic data", {
   if (is.null(input$inFileLocCoord) ||
       tools::file_ext(input$inFileLocCoord$datapath) != "csv") return()
   EnvK_Mod(syncEnvPhenoDat(EnvK(),LocCoords(),OtherLoc()))
 }))


OtherLoc <- reactive(input$OtherLoc)

# Render the main plot

output$envPlot <- renderPlot({ 
  print("envPl")
  if(!is.null(EnvK())){ 
   if(OtherLoc()==FALSE){
     tryCatch({
       withCallingHandlers({
         plotEnvRel(EnvK(),outResults_Dir())
       }, warning = function(w){
         # This function will execute if a warning is issued
         # Capture the warning message
         warningMessage <- conditionMessage(w)
         print(paste("Warning captured:", warningMessage))
         
         # Invoke the default warning handler (optional)
         invokeRestart("muffleWarning")
       }, error=function(e) {
         print(paste("Error encountered:", e$message))
       })
     })
   }else if(OtherLoc()==TRUE){
     tryCatch({
       withCallingHandlers({
         plotEnvRel(EnvK_Mod(),outResults_Dir())
       }, warning = function(w){
         # This function will execute if a warning is issued
         # Capture the warning message
         warningMessage <- conditionMessage(w)
         print(paste("Warning captured:", warningMessage))
         
         # Invoke the default warning handler (optional)
         invokeRestart("muffleWarning")
       }, error=function(e) {
         print(paste("Error encountered:", e$message))
       })
     })
     EnvK(EnvK_Mod())
   }
  }
})


#####  Merge Geno Pheno Data

######## 

temp_file3f <- reactiveVal('none')


# Start the process in a separate R process
# 
   

observe({
    
  if(!isPhenoME()){ 
   
   req(mergedData())
   mergeStatus <- reactive(mergedData()[[4]])
 
   #missingStatus <- reactive(mergedData()[[3]])
  
   missingStatus <- reactive({
    # Get the third element from mergedData() which is a list with two elements
    data <- mergedData()[[3]]
    return(data)
   })
 
####
  
  temp_file3f(tempfile())

    sink(temp_file3f())

    if(mergeStatus()==TRUE){
        cat(paste("Data merge succeeded.\n"))
        cat("\n")
        #cat(paste("The merged data table has data for ",nrow(processedData()[[1]])," genotypes and ", ,ncol(processedData()[[1]])," and markers \n",sep=""))
        cat(paste("The merged data table has training data for ",nrow(mergedData()[[1]])," genotypes and ",ncol(mergedData()[[1]])-(nTraits()+2)," markers \n",sep=""))
  	    cat("\n")
	      if(!is.null(mergedData()[[2]])){
	       cat(paste("The merged data table has target data for ",nrow(mergedData()[[2]])," genotypes and ",ncol(mergedData()[[2]])," markers \n",sep=""))
	       cat("\n")

	      }else{
	       cat(paste("Target data is not defined. Please upload target data or target line IDs.\n"))
	        cat("\n")
	      }

  	
      cat(paste("The following IDs were missing in geno table, but were present in pheno table: ",paste(missingStatus()[[1]],collapse=","),"\n"))
      cat(paste("The following IDs were missing in pheno table, but were present in geno table: ",paste(missingStatus()[[2]],collapse=","),"\n"))
    }else if(mergeStatus()==FALSE){
      cat(paste("Data merge failed.Examine the input files for id match. \n"))
    }

    sink()
    publishStatsFile(temp_file3f(), mssgMergedGenoStatsOut)

  }

})


  
  
### Test output 
## Periodically read the file and update the UI

mssgMergedGenoStatsOut <- reactiveVal(NULL)

output$messageMergedGeno <- renderStatsText(mssgMergedGenoStatsOut)



#### Merge Geno Pheno Data for ME 

temp_file3h <- reactiveVal('none')

# Start the process in a separate R process
observe({
  if(isPhenoME()){
   req(mergedData())
   mergeStatus <- reactive(mergedData()$`mergeSuccess`)
   missingStatus <- reactive(mergedData()$`mergeStatus`)
  
   temp_file3h(tempfile())
   sink(temp_file3h())
  
   if(mergeStatus()==TRUE){
      cat(paste("Data merge succeeded.\n"))
      cat("\n")
      #cat(paste("The merged data table has data for ",nrow(processedData()[[1]])," genotypes and ", ,ncol(processedData()[[1]])," and markers \n",sep=""))
      #cat(paste("The merged data table has training data for ",nrow(mergedData()[[1]])," genotypes and ",ncol(mergedData()[[1]])," markers \n",sep=""))
      #cat("\n")
      if(!is.null(mergedData()[[2]])){
        cat(paste("The merged data table contains data for ",nrow(mergedData()[[2]][[1]])," genotypes and ",ncol(mergedData()[[2]][[1]])," markers \n",sep=""))
        cat("\n")
        
      }else{cat(paste("The merged data table does not contain genotypic data. Please check your input data and try again.\n"))}
      
      cat(paste("The following IDs were missing in geno table, but were present in pheno table: ",paste(unlist(missingStatus()[[1]]),collapse=", "),"\n",sep=""))
      cat(paste("The following IDs were missing in pheno table, but were present in geno table: ",paste(unlist(missingStatus()[[2]]),collapse=", "),"\n"),sep="")
    }else if(mergeStatus()==FALSE){
      cat(paste("Data merge failed.Examine the input files for id match. \n"))
    }

    sink()
    publishStatsFile(temp_file3h(), mssgMergedGenoStatsOut)
  }
})


output$messageMergedGenoME <- renderStatsText(mssgMergedGenoStatsOut)


#########
  
 observeEvent(input$MergeGP, {
    updateNumericInput(inputId ="noCandidates",value= nrow(processedData()[[1]]),min =2, max=nrow(processedData()[[1]]))}) 
  
 observeEvent(input$MergeGP,{
    updateNumericInput(inputId ="noToSelect",value= 100,min =2, max=nrow(processedData()[[1]]))})
  
  
# TS Optimization
  
  noCandidates <- reactive(input$noCandidates)
  nTrainToSelect <- reactive(input$noToSelect)
  optimCriteria <- reactive(input$optCriteria)
  
  predictionData <- reactive({getPredictionData(processedData(),noCandidates())}) 
  
  GAParameters <- reactiveValues(npop=100,nelite=10,mutprob=0.5,mutintensity=1,niterations=100,minitbefstop=50,tabu=TRUE,tabumemsize=1,plotiters=FALSE,errorstat="PEVMEAN2",lambda=1e-6,mc.cores=1)
  
  
  
  checkSEData <- reactiveVal(NULL) 
  
  observe({ 
    
    if(!is.null(checkSTData()) && !is.null(checkMTData())){
      checkSEData(checkSTData() || checkMTData())
     }
    
  })
  
###
 
  temp_file4b <- reactiveVal(NULL)

  # Launch training-population optimisation through the action registry, as the
  # SE and ME steps already do. Was an eventReactive paired with a per-second
  # processStatus4b() poller that *also* assigned the result reactiveVals as a
  # side effect, so the run only registered while its status text was on screen,
  # and checkSEData() == FALSE produced one sentence sink()-ed into a temp file:
  # no notification, no state, indistinguishable from a run that did nothing.
  observeEvent(input$Optimize, {
    res <- run_step("ts_optim", step_ctx_obj, source = "ui", registry = app_registry)
    if (!isTRUE(res$ok)) reportStepRefusal("ts_optim", temp_file4b(), result = res)
  })

  launchTSOptim <- function(params) {
    temp_file4b(tempfile())
    processComplete4b(FALSE)
    callr::r_bg(function(getOptimalTS,getRandomTS,getTSComparisons,getTSComparisonsMT,predictionData,Trait,nTraits,noCandidates,nTrainToSelect,GAParameters,nSelTraits,TargetIDs,temp_file4b_path){
        
        library(bWGR)
        library(NAM)
        library(STPGA)
        library(BGLR)
        
        sink(temp_file4b_path)
        
        cat(paste("Running optimizations for selection of training sets"))    
        
        #GAParams <- isolate(reactiveValuesToList(GAParameters))
        ## Removed isolate to avoid path.expand invalid error
        GAParams <- (GAParameters)
       
        Train_STPGA <- tryCatch({
          withCallingHandlers({
           getOptimalTS(predictionData,unlist(Trait),nTraits,noCandidates,nTrainToSelect,GAParams)
          }, warning = function(w){
            # This function will execute if a warning is issued
            # Capture the warning message
            warningMessage <- conditionMessage(w)
            print(paste("Warning captured:", warningMessage))
            # Invoke the default warning handler (optional)
            invokeRestart("muffleWarning")
          }, error=function(e) {
            print(paste("Error encountered:", e$message))
          })
        })
        
        
        cat(paste("Running random selection of training sets"))
        
        Train_Random <- tryCatch({
          withCallingHandlers({
            getRandomTS(predictionData,unlist(Trait),nTraits,noCandidates,nTrainToSelect)
            
          }, warning = function(w){
            # This function will execute if a warning is issued
            # Capture the warning message
            warningMessage <- conditionMessage(w)
            print(paste("Warning captured:", warningMessage))
            
            # Invoke the default warning handler (optional)
            invokeRestart("muffleWarning")
          }, error=function(e) {
            print(paste("Error encountered:", e$message))
          })
        })
          
       ####   
        cat(paste("Running crossvalidations for TS set comparisons"))
        if (!is.null(Train_STPGA) && !is.null(Train_Random) &&
            length(Train_STPGA) > 0 && length(Train_Random) > 0) {

          TSOptOutputList <- if (nSelTraits == 1) {
            getTSComparisons(
              predictionData, Train_STPGA, Train_Random,
              unlist(Trait), nTraits, TargetIDs
            )
          } else if (nSelTraits > 1){
            getTSComparisonsMT(
              predictionData, Train_STPGA, Train_Random,
              unlist(Trait), nTraits, TargetIDs
            )
          }

         # Optional debugging or status confirmation
          cat("TSOptOutputList updated successfully.\n")
         
         # Return the final TSOptOutputList
          return(list(TSOptOutputList,Train_STPGA,Train_Random))
          cat("\n")
        }else{return(NULL)}
        
       sink()
        
      }, args = list(
        getOptimalTS = getOptimalTS,
        getRandomTS = getRandomTS,
        getTSComparisons = getTSComparisons,
        getTSComparisonsMT=getTSComparisonsMT,
        predictionData = predictionData(),
        Trait=unlist(Trait()),
        nTraits= nTraits(),
        noCandidates= params$noCandidates,
        nTrainToSelect = params$noToSelect,
        # The tab's optimisation-criteria dropdown was read into a reactive and
        # then never used: GAParameters$errorstat stayed at its hard-coded
        # "PEVMEAN2" whatever the user chose, and the registry's optCriteria
        # parameter would have been just as inert. errorstat is scalar, so the
        # first selection wins. The default is PEVMEAN2 on both sides, so this
        # changes nothing unless someone actually picked another criterion.
        GAParameters = local({
          ga <- reactiveValuesToList(GAParameters)
          if (!is.null(params$optCriteria) && length(params$optCriteria))
            ga$errorstat <- as.character(params$optCriteria)[1]
          ga
        }),
        nSelTraits=nSelTraits(),
        TargetIDs=TargetIDs(),
        temp_file4b_path = temp_file4b()
       ), stdout = temp_file4b(), stderr = temp_file4b())
  }


  SEOptTSMssg <- reactiveVal(NULL)
  TSOptOutputTab <- reactiveVal(NULL)
  Train_STPGA <- reactiveVal(NULL)
  Train_Random <- reactiveVal(NULL)
  processComplete4b <- reactiveVal(FALSE)
  
  # Pure reader: the job settles in the job manager's own poller, so the three
  # result reactiveVals are set whether or not this tab is on screen. That also
  # retires the suspendWhenHidden workaround this output needed, and one
  # per-second timer per session.
  output$messageOptTS <- renderJobStatus("ts_optim")

  # Training-population optimisation → AI state.
  #
  # The comparison table is the point of this stage: it reports predictive
  # ability for the optimised training set against a random set of the same
  # size, for three models. Without it the assistant could not say whether
  # optimising helped, or by how much — nor which lines the user should
  # actually phenotype.
  observe({
    req(TSOptOutputTab())
    tab <- TSOptOutputTab()
    ps$ts_opt_results <- tryCatch({
      t2 <- as.data.frame(tab)
      colnames(t2) <- c("Ridge Regression", "BayesB", "Bayes LASSO")
      rownames(t2) <- c("Optimal Set", "Random Set")
      c("Predictive ability by model (cross-validation):",
        capture.output(print(round(t2, 3))),
        "",
        paste0("Read row-wise: 'Optimal Set' is the training population chosen by ",
               "the optimisation, 'Random Set' is a random sample of the same size. ",
               "The difference is what optimisation bought."))
    }, error = function(e) capture.output(print(tab)))

    # ranWith(), not the widgets: the run that produced this table is the one to
    # describe, and the tab may have been retuned since it was launched.
    ps$ts_opt_params <- tryCatch({
      ga  <- GAParameters
      crit <- ranWith("ts_optim", "optCriteria",
                      tryCatch(optimCriteria(), error = function(e) NULL))
      c(paste0("Candidate population size: ",
               ranWith("ts_optim", "noCandidates", noCandidates())),
        paste0("Training population size selected: ",
               ranWith("ts_optim", "noToSelect", nTrainToSelect())),
        paste0("Optimisation criterion: ",
               if (is.null(crit) || !length(crit)) "not recorded"
               else paste(crit, collapse = ", ")),
        paste0("GA: npop=", ga$npop, ", nelite=", ga$nelite,
               ", mutprob=", ga$mutprob, ", niterations=", ga$niterations,
               ", errorstat=",
               if (is.null(crit) || !length(crit)) ga$errorstat
               else as.character(crit)[1]))
    }, error = function(e) NULL)

    if (!is.null(SEOptTSMssg())) ps$ts_opt_status <- SEOptTSMssg()
    ps$current_stage <- "ts_optimised"
    ps$last_updated  <- Sys.time()
  })
  
  outputTS_CV_Tab <- reactive({
    if(!is.null(TSOptOutputTab())){
	
	 TSOptOutputTab()
    }
  })

  
  
  tsOptHead <- eventReactive(input$Optimize,{paste("Cross Validation Accuracies")})
  output$tsOptHeader <- renderText({tsOptHead()}) 
  
  output$PredAccuracyTable <- renderTable({ 
    if(!is.null(TSOptOutputTab())){
      TSTable <- TSOptOutputTab()
      colnames(TSTable) <- c("Ridge Regression","BayesB","Bayes LASSO")
      rownames(TSTable) <- c("Optimal Set","Random Set")
      TSTable
    }
  }, colnames=TRUE,rownames=TRUE,digits=2)
  
  
  Mssg1optTS <- reactiveVal(NULL)
  Mssg1optTSOK <- reactiveVal(NULL)
  
  #observeEvent(input$MergeGP,{
    
    observe({ 
    
    okMssgTS <- "	Data OK for optimization of training set.\n"
    MssgTS <- "	 Data not suitable for optimizaiton of training set using the current method"
    
    if(!is.null(checkSEData())){
      if(checkSEData()){ 
        Mssg1optTSOK(okMssgTS)
        Mssg1optTS(NULL)
        
      }else{
        Mssg1optTSOK(NULL)
        Mssg1optTS(MssgTS)
        
      }
    }
  })

########  
  
  output$MssgOptTS <- renderText({
    Mssg1optTS()
  })
  
  output$MssgOptTSOK <- renderText({
    Mssg1optTSOK()
  })
  
######  MssgOptTS
  
## CVR
  
  k <- reactive(input$k)
  nIter <- reactive(input$nIter)
  
### Conflicting statement messages for ST CV and GP pages 
  
  
  Mssg1CVR <- reactiveVal(NULL)
  Mssg1GP <- reactiveVal(NULL)
  
  Mssg1CVROK <- reactiveVal(NULL)
  Mssg1GPOK <- reactiveVal(NULL)
  
  Mssg1MergeOK <- reactiveVal(NULL)
  
  checkSTData <- reactiveVal(NULL)
  
  observeEvent(input$MergeGP,{
  
    okMTraitMssg <- "Data OK for cross validation of single trait GP models for multiple traits.\n"
    okMssg <- "Data OK for single trait CV"
   
    okMTraitMssgGP <- "Data OK for single trait genomic prediction of multiple traits.\n"
    okMssgGP <- "Data OK for single trait GP"
    
  
    # Update the reactive values based on conditions
    if(input$MergeGP){
      if(nSelTraits()==1 && !isPhenoME()){
        Mssg1CVROK(okMssg)
        Mssg1GPOK(okMssgGP)
        Mssg1CVR(NULL)
        Mssg1GP(NULL)
        checkSTData(TRUE)
        Mssg1MergeOK("")
      }else if(nSelTraits() > 1 && !isPhenoME()){
        Mssg1CVROK(okMTraitMssg)
        Mssg1GPOK(okMTraitMssgGP)
        Mssg1CVR(NULL)
        Mssg1GP(NULL)
        checkSTData(TRUE)
        Mssg1MergeOK("")
      }else if(nSelTraits() == 0 && !isPhenoME()){
        Mssg1MergeOK("You have not selected any trait. Please select a trait and merge.")
      }
    }
   
    print(Mssg1CVR())
  })
 
  
  
  observeEvent(input$MergeGPME,{
    
    meTraitMssg <- "Warning! You've loaded pheno data from multiple environments.\n Try CV for multi-environmental models. \n"
    meTraitMssgGP <- "Warning! You've loaded pheno data from multiple environments.\n Try genomic prediction for multi-environmental data. \n"
    
    
    if(nSelTraitsME()>=1 && isPhenoME()){
      Mssg1CVROK(NULL)
      Mssg1GPOK(NULL)
      Mssg1CVR(meTraitMssg)
      Mssg1GP(meTraitMssgGP)
      checkSTData(FALSE)
      Mssg1MergeOK("")
    }else if(nSelTraitsME()==0 && isPhenoME()){
      Mssg1MergeOK("You have not selected any trait. Please select a trait and merge.")
    }
    
  })
  
### Render messages 
   
  
  output$MssgST <- renderText({
      Mssg1CVR()
  })
  
  output$MssgSTGP <- renderText({
    Mssg1GP()
  })
  
  output$MssgSTOK <- renderText({
    Mssg1CVROK()
  })
  
  output$MssgSTGPOK <- renderText({
    Mssg1GPOK()
  })
  
  output$MssgMergedData <- renderText({ 
    Mssg1MergeOK()
  })
  
 ##  Messages for MT CV and GP pages 
  
   
   Mssg2CVR <- reactiveVal(NULL)
   Mssg2GP <- reactiveVal(NULL)
   Mssg2CVROK <- reactiveVal(NULL)
   Mssg2GPOK <- reactiveVal(NULL)
   
   checkMTData <- reactiveVal(NULL)
   
  observeEvent(input$MergeGP,{
  
     # Define the messages
     
     mTraitMssg <- "Warning! Select more than one trait for cross validation of multi-trait models.\n"
     okMssg <- "Data OK for Multi-trait CV"
     

     mTraitMssgGP <- "Warning! Select more than one trait for genomic prediction of multi-trait GP models.\n"
     okMssgGP <- "Data OK for Multi-trait GP"
     
     if(nSelTraits()==1 && !isPhenoME()){
       
       Mssg2CVR(mTraitMssg)
       Mssg2GP(mTraitMssgGP)
       Mssg2CVROK(NULL)
       Mssg2GPOK(NULL)
       
       checkMTData(FALSE)
     }else if(nSelTraits() > 1 && !isPhenoME()){
       
       Mssg2CVR(NULL)
       Mssg2GP(NULL)
       Mssg2CVROK(okMssg)
       Mssg2GPOK(okMssgGP)
       
       checkMTData(TRUE)
     }
     
     print(Mssg2CVR())
   })
   
    
  observeEvent(input$MergeGPME,{ 
    mTraitMssg <- "Warning! Select more than one trait for cross validation of multi-trait models.\n"
    mTraitMssgGP <- "Warning! Select more than one trait for genomic prediction of multi-trait GP models.\n"
  
    meTraitMssg <- "Warning! You've loaded pheno data from multiple environments. Try CV for multi-environmental models. \n"
    meTraitMssgGP <- "Warning! You've loaded pheno data from multiple environments. Try GP for multi-environmental models. \n"
    
   
    # Update the reactive values based on conditions
      if(nSelTraitsME()==1 && isPhenoME()){
        
        Mssg2CVR(paste(mTraitMssg, meTraitMssg, sep = " "))
        Mssg2GP(paste(mTraitMssgGP, meTraitMssgGP, sep = " "))
        Mssg2CVROK(NULL)
        Mssg2GPOK(NULL)
        
        checkMTData(FALSE)
      }else if(nSelTraitsME()>1 && isPhenoME()){
        
        Mssg2CVR(meTraitMssg)
        Mssg2GP(meTraitMssgGP)
        Mssg2CVROK(NULL)
        Mssg2GPOK(NULL)
        
        checkMTData(FALSE)
      }
  })
  
## Render messages to MT pages 
  
  output$MssgMT <- renderText({
      Mssg2CVR()
  })
 
   output$MssgMTGP <- renderText({
     Mssg2GP()
  })
   
   output$MssgMTOK <- renderText({
   
     Mssg2CVROK()
   })
   
   output$MssgMTGPOK <- renderText({
     
     Mssg2GPOK()
   })
  
#####
###
   
   temp_file5a <- reactiveVal('none')
   processComplete5a <- reactiveVal(FALSE)
   cvrOutputListST <- reactiveVal(NULL)
   
   # Launch SE:ST cross-validation through the action registry (validation +
   # preconditions + job manager). Replaces the eventReactive/poller pair,
   # which only ran while its status text was visible.
   observeEvent(input$CrossValidationST, {
     res <- run_step("se_cv", step_ctx_obj, source = "ui", registry = app_registry)
     if (!isTRUE(res$ok)) reportStepRefusal("se_cv", temp_file5a(), result = res)
   })

   launchSECV <- function(params) {
     temp_file5a(tempfile())
     processComplete5a(FALSE)
       callr::r_bg(function(getemCVR, predictionData, Trait, nTraits, k, nIter,nSelTraits,temp_file5a_path){
         library(bWGR)
         library(rrBLUP)
         library(NAM)
         sink(temp_file5a_path)
         
         if(nSelTraits==1){
           cat(paste("Running Cross Validation for ",unlist(Trait),"\n",sep=""))    
           PATab <- getemCVR(predictionData,unlist(Trait),nTraits,k,nIter)
           PATable <- round(PATab[c("emRR","emBB","emBL")],digits=2) 
           names(PATable)<- c("Ridge Regression","BayesB","Bayes LASSO")
           PATable <- rbind.data.frame(names(PATable),PATable)
           colnames(PATable) <- c("Ridge Regression","BayesB","Bayes LASSO")
           rownames(PATable) <- c("Model","Accuracy")
           return(PATable[2,])
         }
         
         if(nSelTraits >1){
           PATableComb <- c()
           for(nSelT in c(1:nSelTraits)){
             cat(paste("Running Cross Validation for ",unlist(Trait)[nSelT],"\n",sep=""))    
             PATab <- getemCVR(predictionData,unlist(Trait)[nSelT],nTraits,k,nIter)
             PATable <- round(PATab[c("emRR","emBB","emBL")],digits=2)
             PATableComb <- rbind.data.frame(PATableComb,PATable)
             cat("\n")
           }
           colnames(PATableComb) <- c("Ridge Regression","BayesB","Bayes LASSO")
           rownames(PATableComb) <- unlist(Trait)
           return(PATableComb)
         }
         
          sink()
         
       }, args = list(
         getemCVR = getemCVR,
         predictionData = predictionData(),
         Trait = unlist(Trait()),
         nTraits = nTraits(),
         k = params$k,
         nIter = params$nIter,
         nSelTraits=nSelTraits(),
         temp_file5a_path = temp_file5a()
       ), stdout = temp_file5a(), stderr = temp_file5a())
   }

   STCVMssg <- reactiveVal(NULL)

   # Pure reader: the job runs whether or not this output is visible.
   output$messageST5 <- renderJobStatus("se_cv")
   
   
######
  
  kMT <- reactive(input$kMT)
  nIterMT <- reactive(input$nIterMT)
  mtCVMet <- reactive(input$mtCVMet)
  b_Iter_MTCV   <- reactive(input$b_Iter_MTCV)
  b_Burnin_MTCV <- reactive(input$b_Burnin_MTCV)
  b_Thin_MTCV   <- reactive(input$b_Thin_MTCV)
  b_R2_MTCV     <- reactive(input$b_R2_MTCV)
  b_Digits_MTCV <- reactive(input$b_Digits_MTCV)

  temp_file5b <- reactiveVal('none')
  processComplete5b <- reactiveVal(FALSE)
  cvrOutputListMT <- reactiveVal(NULL)
  
  observeEvent(input$CrossValidationMT, {
    res <- run_step("mt_cv", step_ctx_obj, source = "ui", registry = app_registry)
    if (!isTRUE(res$ok)) reportStepRefusal("mt_cv", temp_file5b(), result = res)
  })

  launchMTCV <- function(params) {
    temp_file5b(tempfile())
    processComplete5b(FALSE)
    callr::r_bg(function(getMTCVR, predictionData, Trait, nTraits, k, nIter, mtCVMet, b_Iter, b_Burnin, b_Thin, b_R2, b_Digits, A_ext, temp_file5b_path){
      library(BGLR)
      library(rrBLUP)
      library(NAM)
      library(doParallel)
      library(foreach)

      sink(temp_file5b_path)
      result <- getMTCVR(predictionData, Trait, nTraits, k, nIter, mtCVMet, b_iter=b_Iter, b_burnin=b_Burnin, b_thin=b_Thin, b_R2=b_R2, b_digits=b_Digits, A_ext=A_ext)
      sink()
      result
    }, args = list(
      getMTCVR = getMTCVR,
      predictionData = predictionData(),
      Trait = unlist(Trait()),
      nTraits = nSelTraits(),
      k = params$k,
      nIter = params$nIter,
      mtCVMet = params$mtCVMet,
      b_Iter   = params$b_iter,
      b_Burnin = params$b_burnin,
      b_Thin   = params$b_thin,
      b_R2     = params$b_R2,
      b_Digits = params$b_digits,
      A_ext    = if (identical(params$kinSource, "gmat")) mt_kin_matrix() else NULL,
      temp_file5b_path = temp_file5b()
    ), stdout = temp_file5b(), stderr = temp_file5b())
  }

  MTCVMssg <- reactiveVal(NULL)
  output$messageMT5 <- renderJobStatus("mt_cv")

###
  
 

##### CVR ME Version 
  
  
  observeEvent(input$infileBLUEsME, {
    #if (tools::file_ext(input$infileBLUEsME$datapath) != "csv") return()
    updateSelectizeInput(inputId ="YearMECV",choices = c("All",YearsME()),selected="All")
    YearMECV("All")
  })

  observeEvent(input$infileBLUEsME, {
    #if (tools::file_ext(input$infileBLUEsME$datapath) != "csv") return()
    updateSelectizeInput(inputId ="LocationMECV",choices = c("All",LocationsME()),selected="All")
    LocationMECV("All")
  })
  
##  
  # observeEvent(input$infileBLUEsME, {
    # updateSelectInput(inputId ="fixed_MECV",choices = IDColsME())
  # })
## 
  # observeEvent(input$infileBLUEsME, {
    # updateSelectInput(inputId ="EnvVarID_MECV",choices = IDColsME(),selected=(EnvVarME()))
  # })
  
##
  # observeEvent(input$infileBLUEsME, {
  # updateSelectInput(inputId ="fixed_MECV",choices = IDColsME())
  # })
##
  # observeEvent(input$infileBLUEsME, {
  # updateSelectInput(inputId ="EnvVarID_MECV",choices = IDColsME(),selected=(EnvVarME()))
  # })

  observe({
    req(EnvVarME())
	req(IDColsME())
	updateSelectInput(inputId ="fixed_MECV",choices = IDColsME(),selected=EnvVarME())
  })


  observe({
    req(EnvVarME())
	req(IDColsME())
    updateSelectInput(inputId ="EnvVarID_MECV",choices = IDColsME(),selected=(EnvVarME()))
  })
  
  kCV <- reactive(input$kME)
  nIterCV <- reactive(input$nIterME)

  LocationMECV <- reactiveVal(NULL)
  YearMECV <- reactiveVal(NULL)
  fix_MECV   <- reactive({ v <- input$fixed_MECV;    if (isTruthy(v)) v else EnvVarME() })
  varEnv_MECV <- reactive({ v <- input$EnvVarID_MECV; if (isTruthy(v)) v else EnvVarME() })
  
###  
  processComplete6 <- reactiveVal(FALSE)
  MECV_Out <- reactiveVal(NULL)
  
  MECV_Out_SwitchTab <- reactiveVal(NULL)
  
###  
  
  CV_Switch <- reactiveVal(0)
  CV_run_Tab <- reactiveVal(0)
  CV_out_Tab <- reactiveVal(0)
   
  temp_file6 <- reactiveVal('none')
  CVMet <- reactive(input$CVMet)
  factVar_MECV <- reactive(input$MECVFactor)
 
### 
   
  observeEvent(input$CrossValidationME,{
    
    processComplete6(FALSE)
    MECV_Out(NULL)
    temp_file6('none')
   
    if(CVMet()!= "CV_LOFO"){
      LocationMECV("All")
      YearMECV("All")
    }else if(CVMet() == "CV_LOFO"){
      YearMECV(if (!is.null(input$YearMECV)     && nchar(input$YearMECV)     > 0) input$YearMECV     else YearMECV())
      LocationMECV(if (!is.null(input$LocationMECV) && nchar(input$LocationMECV) > 0) input$LocationMECV else LocationMECV())
    }
    
     CV_run_Tab(CV_run_Tab()+1)
  })
  
 
#### 
 observeEvent(input$CVMet,{
#   
    if(!is.null(MECV_Out()) & CV_Switch()>0){
        MECV_Out_SwitchTab(MECV_Out())
        MECV_Out(NULL)
        CV_Switch(CV_Switch()+1)
      }else if(is.null(MECV_Out()) & CV_Switch()>0){
        MECV_Out_SwitchTab(MECV_Out())
      }
     
 })
  
#### 
 
  # observeEvent(input$infileBLUEsME, {
   # updateSelectInput(inputId ="MECVFactor",choices = IDColsME(),selected= EnvVarME())
  # })

  observe({
   req(EnvVarME())
   req(IDColsME())

   updateSelectInput(session,inputId ="MECVFactor",choices = IDColsME(),selected= EnvVarME())

  })


### 
  
  
  checkMEData <- reactiveVal(FALSE)
  Mssg3CVR <- reactiveVal(NULL)
  Mssg3GP <- reactiveVal(NULL)
  
  Mssg3CVROK <- reactiveVal(NULL)
  Mssg3GPOK <- reactiveVal(NULL)
  
  observeEvent(input$MergeGP,{
    
    
    noMETraitMssg <- "Warning! You've not loaded pheno data from multiple environments. Try CV for single environmental models. \n "
    
    noMETraitMssgGP <- "Warning! You've not loaded pheno data from multiple environments. Try GP for single environmental models. \n "
 
    
    
    if(!isPhenoME() && input$MergeGP){
      Mssg3CVROK(NULL)
      Mssg3GPOK(NULL)
      
      Mssg3CVR(noMETraitMssg)
      Mssg3GP(noMETraitMssgGP)
      
      checkMEData(FALSE)
    }
    print(Mssg3CVR())
    
  })
  
  observeEvent(input$MergeGPME,{
  
    okMssgME <- "Data OK for Multi-environmental CV"
    okMssgMEGP <- "Data OK for Multi-environmental GP"
  
    if(isPhenoME()){
      checkMEData(TRUE)
      
      Mssg3CVROK(okMssgME)
      Mssg3GPOK(okMssgMEGP) 
      
      Mssg3CVR(NULL)
      Mssg3GP(NULL)
    }
  
  })
  
  
 
  
  
  output$MssgMEOK <- renderText({
    Mssg3CVROK()
  })
  
  output$MssgME <- renderText({
    Mssg3CVR()
  })
  
  output$MssgMEGP <- renderText({
    Mssg3GP()
  })
  
  output$MssgMEGPOK <- renderText({
    Mssg3GPOK()
  })
  
 
 ### Model params  
  
 reaction_MECV <- reactive({
   if (isTruthy(CVMet()) && CVMet() == "CV_LOFO") input$reaction_MECV_lofo else input$reaction_MECV
 })
 fitEnvCovs_MECV <- reactive({
   if (isTruthy(CVMet()) && CVMet() == "CV_LOFO") input$fitEnvCovs_MECV_lofo else input$fitEnvCovs_MECV
 })
 
 GenK_CV <- reactiveVal(NULL) 
  
 KGMethod_MECV <- reactive({
    if(input$GKernelMet_MECV =="Linear"){"GB"}else if(input$GKernelMet_MECV =="Gaussian"){"GK"}
 })
 
 ### Kernel params MECV 
 dim_KE_MECV <- reactive(input$dimn_KE_MECV)
 bandWdth_MECV <- reactive(input$bandWidth_MECV)
 prQntile_MECV <- reactive(input$quantile_MECV)
  
 ### MCMC params MECV
 b_Iter_MECV <- reactive(input$b_Iter_MECV) 
 b_Burnin_MECV <- reactive(input$b_Burnin_MECV)  
 b_Thin_MECV <- reactive(input$b_Thin_MECV) 
 b_Tol_MECV <- reactive(input$b_Tol_MECV) 
 b_R2_MECV <- reactive(input$b_R2_MECV) 
 b_Digits_MECV <- reactive(input$b_Digits_MECV) 
 
 stdCVNames <- reactive({ 
  	  if(!is.null(IDColsME()) & !is.null(StrainME()) & !is.null(EnvVarME()) & !is.null(varEnv_MECV()) & !is.null(fix_MECV())){ 
	  	stdizeCVCovarNames(IDColsME(),StrainME(),EnvVarME(),varEnv_MECV(),fix_MECV(),factVar_MECV())
	  }
 })
      
   
 varEnv_MECV_Mod <- reactive({ 
    if(!is.null(stdCVNames())){ 
      stdCVNames()[[1]]
	}
 })	
	
 fix_MECV_Mod <- reactive({
     if(!is.null(stdCVNames())){
         stdCVNames()[[2]]
	  }
 })

 factVar_MECV_Mod <- reactive({
     if(!is.null(stdCVNames())){
         stdCVNames()[[3]]
	  }
 })



# Launch ME cross-validation.
#
# This was `rProcess6 <- eventReactive(input$CrossValidationME, ...)`, evaluated
# only when processStatus6() was pulled by a renderText bound to the MECV tab —
# so the job did not actually start unless the user was looking at that tab. It
# is now an eager observer that dispatches through the action registry, which
# also validates the parameters and checks the preconditions before a 12-minute
# job is spawned.
 observeEvent(input$CrossValidationME, {
   res <- run_step("me_cv", step_ctx_obj, source = "ui", registry = app_registry)
   if (!isTRUE(res$ok)) reportStepRefusal("me_cv", temp_file6(), result = res)
 })

 MECVMssg <- reactiveVal(NULL)
  
# Reactive expression to check process status and read temp file

  # Pure reader: the job runs whether or not this output is visible.
  output$messageME6 <- renderJobStatus("me_cv")

  MECV_Out_List_Init <- reactive({ 
    a <- list() 
    nCVMet <- length(c("CV1","CV2","CV0","CV00","CV_LOFO"))
    for(i in seq_len(nCVMet)){a[[i]] <- 0}
    names(a) <- c("CV1","CV2","CV0","CV00","CV_LOFO")
    a
  })
  
  MECV_Out_List <- reactiveVal(NULL)
  
  # Initialize the reactive value within an observe or observeEvent
  observeEvent(input$infileBLUEsME,{
    MECV_Out_List(MECV_Out_List_Init())
  })
  
######
  
  output$emCVRST <- renderTable({
     cvrOutputListST()
  },colnames=TRUE,rownames=TRUE)
  
  
  observe(withStepError("Writing cross-validation output", { 
    req(cvrOutputListST())
    #browser()
    if(!is.null(cvrOutputListST())){
      writeCVOutTable(cvrOutputListST(),"ST",outResults_Dir())
      
    }
  }))
  
  observe(withStepError("Writing cross-validation output", { 
    req(cvrOutputListMT())
    if(!is.null(cvrOutputListMT())){
      writeCVOutTable(cvrOutputListMT(),"MT",outResults_Dir())
    
    }
  }))
  
 
  
  output$emCVRMT <- renderTable({
    if(nSelTraits()>1){
      PATable <- cvrOutputListMT()
      #colnames(PATable) <- rep("",ncol(PATable))
      print.data.frame(as.data.frame(PATable))
    }
   },colnames=TRUE,rownames=TRUE) 
  
  
  
  observe(withStepError("Writing GP output", { 
    req(gpOutputListST())
    
    if(!is.null(gpOutputListST())){
      writeGPOutTable(gpOutputListST(),"ST",outResults_Dir())
      
    }
  }))
    

  observe(withStepError("Writing GP output", { 
    req(gpOutputListMT())
    
    if(!is.null(gpOutputListMT())){
      writeGPOutTable(gpOutputListMT(),"MT",outResults_Dir())
      
    }
  })) 
  
  
  observe(withStepError("Writing output tables", { 
    req(outputListMETab())
    
    if(!is.null(outputListMETab())){
      
      oFNME <-  paste(outResults_Dir(),"/MultiEnv_GP_Ouput.txt",sep="") 
      write.table(as.data.frame(outputListMETab()),oFNME, row.names = FALSE,sep="\t")
      
    }
  })) 
  

## & CV_run_Tab()==CV_out_Tab() & CV_run_Tab()==CV_out_Tab()
  
  
  # cvrOutputListME <- reactive({
    # if(!is.null(MECV_Out())){
      # getOutTab_ME_CV(MECV_Out(),CVMet(),TraitME())
    # }else{NULL}
  # })
  
  
 
# dummyOut <- reactive({ 
   # if(!is.null(cvrOutputListME())){
      # b <- MECV_Out_List()
      # cvmetVar <- CVMet()
      # cvmetVarInd <- which(names(b) %in% cvmetVar)
      # b[[cvmetVarInd]] <-  cvrOutputListME()
      # MECV_Out_List(b) 
      # write.csv(as.data.frame(cvrOutputListME()),paste(outResults_Dir(),"/","ME_",cvmetVar,"_OutTable.csv",sep=""))
   # }
# })
 
# observe({
  # MECV_Out_List()
  # dummyOut()
# })


cvrOutputListME <- reactive({

    if(!is.null(MECV_Out())){
	   fit <- MECV_Out()$results[[1]]
	   CVMET <- CVMet()
	   summarize_ME_CV_fits(fit,cvMet=CVMET)
    }else{NULL}
})
  
 
 observeEvent(cvrOutputListME(), withStepError("Writing output tables", {
   summ <- cvrOutputListME()
   if (is.null(summ)) return()
   b <- MECV_Out_List()
   if (is.null(b)) b <- MECV_Out_List_Init()
   cvmetVar <- CVMet()
   cvmetVarInd <- which(names(b) %in% cvmetVar)
   if (!length(cvmetVarInd)) return()
   b[[cvmetVarInd]] <- summ$metrics_summary
   MECV_Out_List(b)
   if (!is.null(outResults_Dir()) && nzchar(trimws(outResults_Dir()))) {
     write.csv(as.data.frame(summ$metrics_summary), paste0(outResults_Dir(), "/ME_", cvmetVar, "_OutTable.csv"), quote=FALSE)
     if (!is.null(summ$metrics_long))
       write.csv(as.data.frame(summ$metrics_long), paste0(outResults_Dir(), "/ME_", cvmetVar, "_OutTable_LongFmt.csv"), quote=FALSE)
     if (!is.null(summ$var_long))
       write.csv(as.data.frame(summ$var_long), paste0(outResults_Dir(), "/ME_", cvmetVar, "_Variance_OutTable_LongFmt.csv"), quote=FALSE)
   }
 }))


####

output$emCVRME <- renderTable({
    
    current_cvmet <- CVMet()
    mec_list <- MECV_Out_List()
    current_cvmet_ind <- which(c("CV1","CV2","CV0","CV00","CV_LOFO") %in% current_cvmet)
    req(isPhenoME(), !is.null(mec_list), length(current_cvmet_ind) > 0)
    tbl <- mec_list[[current_cvmet_ind]]
    req(!is.null(tbl), is.data.frame(tbl), nrow(tbl) > 0)
    as.data.frame(tbl)
  },colnames=TRUE,rownames=TRUE)
  
###  
  
  observeEvent(input$CrossValidationST, {
    updateTextInput(session,"CVEventST", value = "ST")
  })
  
  observeEvent(input$CrossValidationMT,{
    updateTextInput(session,"CVEventMT", value = "MT")
  })
  
  observeEvent(input$CrossValidationME,{
    updateTextInput(session,"CVEventME", value = "ME")
  })
  

  
#### Optimized Training Sets
  
  TS <- reactive(input$TrainSet) 

  optTS <-  reactive({ 
    if(TS() == "Complete Input Genotype Set"){
      optimTS <- NULL
      	  
    }else if(TS() == "Optimal Train Set from Step 3"){
      
      optimTS <- Train_STPGA()[[2]]
    }else if(TS() == "Random Train Set from Step 3"){
    
        optimTS <- Train_Random()[[1]]
    }
    (optimTS)
  })
  
   
  ## GP  Models   
  
  completeTSSize <- reactive({ 
        if(is.null(optTS())){ 
		    nrow(processedData()[[1]])
		}
  })
  
  predictionData <- reactive({  
        if(is.null(optTS())){ 
		   getPredictionData(processedData(),completeTSSize())
	    }else if(!is.null(optTS())){ 
		    getPredictionData(processedData(),noCandidates())
		}
  })  
  
  ### /// & Fixed()!= "NULL" ///| Fixed()== "NULL"
  
  TSName <-  reactive({ 
    if(TS() == "Complete Input Genotype Set"){
      tsName <- "CompleteTS"
      	  
    }else if(TS() == "Optimal Train Set from Step 3"){
      
      tsName <- "STPGA_TS"
    }else if(TS() == "Random Train Set from Step 3"){
      tsName <- "Random_TS"
    }
    tsName
  })
  
  
  
  GPModelST <- reactive(input$GPModelST)
  Fixed <- reactive(input$fixed)
  
  fixedData_List <- reactive({ 
    
    if(!is.null(Fixed()) & Fixed()!="NULL"){
      getFixedData_List(predictionData(),Trait(),Fixed(),TargetIDs())
    }else if(is.null(Fixed()) | Fixed() == "NULL"){ 
      "NULL" 
    } 
  })
  
  
 ###############
  
  
  temp_file7a <- reactiveVal('none')
  processComplete7a <- reactiveVal(FALSE)
  gpOutputListST <- reactiveVal(NULL)
  
  observeEvent(input$RunPredictionsST, {
    res <- run_step("se_gebv", step_ctx_obj, source = "ui", registry = app_registry)
    if (!isTRUE(res$ok)) reportStepRefusal("se_gebv", temp_file7a(), result = res)
  })

  launchSEGP <- function(params) {
    temp_file7a(tempfile())
    processComplete7a(FALSE)
      callr::r_bg(function(getRankedPredictedValues, predictionData, nTraits, Trait, GPModelST,Fixed,fixedData_List,optTS,temp_file7a_path,nSelTraits,cleanREPV2){
        library(bWGR)
        library(rrBLUP)
        library(NAM)
        sink(temp_file7a_path)
        
        if(nSelTraits==1){
          cat(paste("Running Computations for ",unlist(Trait),"\n",sep=""))    
          outputDFList <-   getRankedPredictedValues(predictionData, nTraits, unlist(Trait), GPModelST, fixedX = Fixed, fixedData = fixedData_List, optTS)
          return(outputDFList)
        }
        
        if(nSelTraits >1){
        
          trOutputDFComb <- NULL
          tstOutputDFComb <- NULL
          
          for(nSelT in seq_len(nSelTraits)){
            cat(paste("Running Computations for ",unlist(Trait)[nSelT],"\n",sep=""))    
            outDF_List <- getRankedPredictedValues(predictionData, nTraits, unlist(Trait)[nSelT], GPModelST, fixedX = Fixed, fixedData = fixedData_List, optTS)
           
            if (is.null(trOutputDFComb)) {
              trOutputDFComb <- outDF_List[[1]]
              tstOutputDFComb <- outDF_List[[2]]
            }else {
              trOutputDFComb <- merge(trOutputDFComb,outDF_List[[1]],by="LineID")  # Append the trait-specific predicted values and UB reliability
             
              if(class(outDF_List[[2]])=="data.frame"){
                tstOutputDFComb <- merge(tstOutputDFComb,outDF_List[[2]],by="LineID")
              }
              
            }
          }
          
           cNamestrOut <- colnames(trOutputDFComb)
           colIndTr <- c(grep("LineID",cNamestrOut),grep("Predicted",cNamestrOut))
          
           cNameststOut <- colnames(tstOutputDFComb)
           colIndTst <- c(grep("LineID",cNameststOut),grep("Predicted",cNameststOut),grep("Reliability",cNameststOut)[1])
           
           outputDFList <- list(trOutputDFComb[,colIndTr],tstOutputDFComb[,colIndTst])
           cat("\n")
           return(outputDFList)
        }
        
        sink()
        
      }, args = list(
        getRankedPredictedValues = getRankedPredictedValues,
        predictionData = predictionData(),
        nTraits = nTraits(),
        Trait = unlist(Trait()),
        GPModelST=params$GPModelST,
        Fixed=Fixed(),
        fixedData_List=fixedData_List(),
        optTS=optTS(),
        temp_file7a_path = temp_file7a(),
        nSelTraits=nSelTraits(),
        cleanREPV2=cleanREPV2
      ), stdout = temp_file7a(), stderr = temp_file7a())
  }

####

  STGPMssg <- reactiveVal(NULL)
  output$messageSTGPRun <- renderJobStatus("se_gebv")
  
  
 #########################################################################

  ### GPModel MT
  
  GPModelMT <- reactive(input$GPModelMT)
  
  ## 
  # outputListMT <- eventReactive(input$RunPredictionsMT,{ 
  #   
  #   withProgress(message = 'Running Computations', value = 0, {
  #     getRankedPredictedValuesMT(predictionData(),nTraits(),unlist(Trait()),GPModelMT(),optTS())
  #   })
  # })
    
  b_Iter_MTGP   <- reactive(input$b_Iter_MTGP)
  b_Burnin_MTGP <- reactive(input$b_Burnin_MTGP)
  b_Thin_MTGP   <- reactive(input$b_Thin_MTGP)
  b_R2_MTGP     <- reactive(input$b_R2_MTGP)
  b_Digits_MTGP <- reactive(input$b_Digits_MTGP)

  temp_file7b <- reactiveVal('none')
  processComplete7b <- reactiveVal(FALSE)
  gpOutputListMT <- reactiveVal(NULL)
  
  observeEvent(input$RunPredictionsMT, {
    res <- run_step("mt_gebv", step_ctx_obj, source = "ui", registry = app_registry)
    if (!isTRUE(res$ok)) reportStepRefusal("mt_gebv", temp_file7b(), result = res)
  })

  launchMTGP <- function(params) {
    temp_file7b(tempfile())
    processComplete7b(FALSE)
      callr::r_bg(function(getRankedPredictedValuesMT, predictionData, nTraits, Trait, GPModelMT, optTS, temp_file7b_path, nSelTraits, cleanREPV2, b_Iter, b_Burnin, b_Thin, b_R2, b_Digits, A_ext){

        library(BGLR)
        library(rrBLUP)
        library(NAM)
        library(sommer)
        sink(temp_file7b_path)

       #a <-  getRankedPredictedValuesMT(predictionData(),nTraits(),unlist(Trait()),GPModelMT(),optTS())

        if(nSelTraits>1){
          cat(paste("Running computations for multi-trait genomic prediction of ",paste(unlist(Trait),collapse=", "),"\n",sep=""))
          outputDFList <- getRankedPredictedValuesMT(predictionData, nTraits, unlist(Trait), GPModelMT, optTS, b_iter=b_Iter, b_burnin=b_Burnin, b_thin=b_Thin, b_R2=b_R2, b_digits=b_Digits, A_ext=A_ext)
          cat("\n")
          return(outputDFList)
        }

        sink()

      }, args = list(
        getRankedPredictedValuesMT = getRankedPredictedValuesMT,
        predictionData = predictionData(),
        nTraits = nTraits(),
        Trait = unlist(Trait()),
        GPModelMT = params$GPModelMT,
        optTS = optTS(),
        temp_file7b_path = temp_file7b(),
        nSelTraits = nSelTraits(),
        cleanREPV2 = cleanREPV2,
        b_Iter   = params$b_iter,
        b_Burnin = params$b_burnin,
        b_Thin   = params$b_thin,
        b_R2     = params$b_R2,
        b_Digits = params$b_digits,
        A_ext    = if (identical(params$kinSource, "gmat")) mt_kin_matrix() else NULL
      ), stdout = temp_file7b(), stderr = temp_file7b())
  }


  MTGPMssg <- reactiveVal(NULL)
  output$messageMTGPRun <- renderJobStatus("mt_gebv")
  

###### GPModel ME #YearME,LocationME,fixedME
  
  yrCol <- reactive({
    if (is.null(input$infileBLUEsME) ||
        tools::file_ext(input$infileBLUEsME$datapath) != "csv") return(integer(0))
    which(colnames(PhenoME()) %in% "Year")
  })
  locCol <- reactive({
    if (is.null(input$infileBLUEsME) ||
        tools::file_ext(input$infileBLUEsME$datapath) != "csv") return(integer(0))
    which(colnames(PhenoME()) %in% "Loc")
  })
 
 
 
  YearsME <- reactive({
    if(length(yrCol()) >0){
      levels(factor(PhenoME()[,yrCol()]))
    }
  })
  
  LocationsME <- reactive({
    if(length(locCol()) >0){
     levels(factor(PhenoME()[,locCol()]))
    }
  })
 
##  
  observeEvent(input$infileBLUEsME, {
    if (tools::file_ext(input$infileBLUEsME$datapath) != "csv") return()
    updateSelectInput(inputId ="YearMEGP",choices = c("All",YearsME()),selected="All")
  })

  observeEvent(input$infileBLUEsME, {
    if (tools::file_ext(input$infileBLUEsME$datapath) != "csv") return()
    updateSelectInput(inputId ="LocationMEGP",choices = c("All",LocationsME()),selected="All")
  })
  
  
  YearMEGP <- reactive(input$YearMEGP)
  LocationMEGP <- reactive(input$LocationMEGP)
  
 ## Covar update 
  
  # observeEvent(input$infileBLUEsME, {
    # if (tools::file_ext(input$infileBLUEsME$datapath) != "csv") return()
    # updateSelectInput(inputId ="fixed_MEGP",choices = IDColsME())
  # })


  observe({
    req(EnvVarME())
	req(IDColsME())
	updateSelectInput(inputId ="fixed_MEGP",choices = IDColsME(),selected=EnvVarME())
  })

  # observeEvent(input$infileBLUEsME, {
     # updateSelectInput(inputId ="EnvVarID_MEGP",choices = IDColsME(),selected=EnvVarME())
  # })

 observe({
    req(EnvVarME())
	req(IDColsME())
    updateSelectInput(inputId ="EnvVarID_MEGP",choices = IDColsME(),selected=EnvVarME())
 })


 ## Mask Factors update

  #observeEvent(input$infileBLUEsME, {

  observe({
    req(EnvVarME())
	req(IDColsME())
    updateSelectInput(inputId ="mskFactrVar",choices = IDColsME(),selected=EnvVarME())
  })

  mskFactorVar <- reactive(input$mskFactrVar)
 
  mskFctrCol <- reactive({ 
	  if(!is.null(PhenoME())){
	   which(colnames(PhenoME()) %in% mskFactorVar())
	  }
  })
  
  mskFactorLevsME <- reactive({
    if(length(mskFctrCol()) > 0){
     levels(factor(PhenoME()[,mskFctrCol()]))
    }
  })
  
  
  observeEvent(input$mskFactrVar,{
   updateSelectInput(inputId ="mskFactrLev",choices = mskFactorLevsME())
  }) 
  
  mskFactorLevelME <- reactive(input$mskFactrLev)
  mskFactorProp <- reactive(input$mskProp)
  mskNsampleReps <- reactive(input$nMskSampReps)
  
  
### ME GP Params 
 
 ## Model params for MEGP
 fitEnvCovs_MEGP <- reactive(input$fitEnvCov_MEGP)
 reaction_MEGP <- reactive(input$reaction_MEGP)
   
 ## Kernel params for MEGP 
  
 dim_KE_MEGP <- reactive(input$dimn_KE_MEGP)
 bandWdth_MEGP <- reactive(input$bandWidth_MEGP)
 prQntile_MEGP <- reactive(input$quantile_MEGP)
  
 ## MCMC params for MEGP 
 
 b_Iter_MEGP <- reactive(input$b_Iter_MEGP) 
 b_Burnin_MEGP <- reactive(input$b_Burnin_MEGP)  
 b_Thin_MEGP <- reactive(input$b_Thin_MEGP) 
 b_Tol_MEGP <- reactive(input$b_Tol_MEGP) 
 b_R2_MEGP <- reactive(input$b_R2_MEGP) 
 b_Digits_MEGP <- reactive(input$b_Digits_MEGP) 
  
 ## Covariates for MEGP 
 fix_MEGP <- reactive({
   v <- input$fixed_MEGP
   if (!is.null(v) && nchar(v) > 0) v else EnvVarME()
 })
 varEnv_MEGP <- reactive({
   v <- input$EnvVarID_MEGP
   if (!is.null(v) && nchar(v) > 0) v else EnvVarME()
 })

 ## 
 
 GPModel_MEGP <- reactive(input$MEModelEnvR)

 ## Dropdown labels are built from the same getMEModelLabels() the prediction
 ## table and the plots use, so the model the user picks is named identically
 ## everywhere. The descriptive prefix stays -- it says what the model does,
 ## the notation says what is in it.
 meGPModelChoices <- reactive({
   paste0(c("Main Effect", "Homogeneous Variance", "Heterogeneous Variance"),
          " (", getMEModelLabels(fitEnvCovs_MEGP(), reaction_MEGP()), ")")
 })

 ## Which of the three models is selected, by position rather than by matching
 ## full label text -- so the labels can change without silently breaking the
 ## table/plot selection. Only the descriptive prefix is matched, because that
 ## part is the same whichever covariate variant is active.
 meGPModelIndex <- reactive({
   sel <- GPModel_MEGP()
   if (is.null(sel) || !nzchar(sel)) return(1L)
   i <- match(sub(" \\(.*$", "", sel),
              c("Main Effect", "Homogeneous Variance", "Heterogeneous Variance"))
   if (is.na(i)) 1L else i
 })

 observeEvent(c(input$fitEnvCov_MEGP, input$reaction_MEGP), {
   ch <- meGPModelChoices()
   ## Keep the user's current choice (same position) instead of resetting to
   ## the first model every time a checkbox is toggled.
   updateSelectInput(session, "MEModelEnvR", choices = ch, selected = ch[meGPModelIndex()])
 }, ignoreNULL = FALSE, ignoreInit = FALSE)

 GenK_GP <- reactiveVal(NULL)
  
 KGMethod_MEGP <- reactive({
    if(input$GKernelMet_MEGP =="Linear"){"GB"}else if(input$GKernelMet_MEGP =="Gaussian"){"GK"}
 })
  
 
 ### 
  
  stdGPNames <- reactive({ 
  	  if(!is.null(IDColsME()) & !is.null(StrainME()) & !is.null(EnvVarME()) & !is.null(varEnv_MEGP()) & !is.null(fix_MEGP())){ 
	  
		   stdizeGPCovarNames(IDColsME(),StrainME(),EnvVarME(),varEnv_MEGP(),fix_MEGP(),mskFactorVar())
	  }
  })
      
   
   varEnv_MEGP_Mod <- reactive({ 
    if(!is.null(stdGPNames())){ 
      stdGPNames()[[1]]
	}
   })	
	
   fixMEGP_Mod <- reactive({
     if(!is.null(stdGPNames())){
         stdGPNames()[[2]]
	  }
	})

   mskFactorVar_Mod <- reactive({
     if(!is.null(stdGPNames())){
         stdGPNames()[[3]]
	  }
	})


####
  
  temp_file7c <- reactiveVal('none')
  processComplete7c <- reactiveVal(FALSE)
  gpOutputListSTME <- reactiveVal(NULL)
 
  
  # Start the background process and return rProcess
  
  # Launch ME genomic prediction. Was an eventReactive pulled by a
  # renderText on the MEGP tab, so the job only started while that tab
  # was rendering; now an eager observer dispatching through the registry.
  observeEvent(input$RunPredictionsME, {
    res <- run_step("me_gebv", step_ctx_obj, source = "ui", registry = app_registry)
    if (!isTRUE(res$ok)) reportStepRefusal("me_gebv", temp_file7c(), result = res)
  })

  STMEGPMssg <- reactiveVal(NULL)
  # Reactive expression to check process status and read temp file
  output$messageMEGPRun <- renderJobStatus("me_gebv")

  outputListMETab <- reactive({
    if(!is.null(gpOutputListSTME())){
	 #browser()
     getCombinedTab(gpOutputListSTME(),TraitME(),IDColsME(),IDColME(),varEnv_MEGP(),fitEnvCovs_MEGP(),reaction_MEGP())
    }
  })

  

## Render Table for ST  
  
  
  STGPOut <- reactive(input$STGPOut)
  
  outputListST <- reactiveVal(NULL)
  
  output$Ranked_Lines_for_SelectionST <- renderDataTable({ 
    if(STGPOut()=="Target"){
      if(class(gpOutputListST()[[2]])=="data.frame"){ 
        outputListST(gpOutputListST()[[2]])
        return(gpOutputListST()[[2]][1:10,])
        
      }else if(class(gpOutputListST()[[2]])=="character"){
        gpOutputListST()[[2]]
      }
    }else if(STGPOut()=="Training"){
      outputListST(gpOutputListST()[[1]])
        return(gpOutputListST()[[1]][1:15,])
       
    }
  })
  
  
  
## Render Table for MT
  
  MTGPOut <- reactive(input$MTGPOut)
  outputListMT <- reactiveVal(NULL)
  
  output$Ranked_Lines_for_SelectionMT <- renderDataTable({ 
    
  if(nSelTraits()>1){
    
    if(MTGPOut()=="Target"){
      if(class(gpOutputListMT()[[2]])=="data.frame"){ 
        outputListMT(gpOutputListMT()[[2]])
        return(gpOutputListMT()[[2]][1:20,])
      }else if(class(gpOutputListMT()[[2]])=="character"){
        gpOutputListMT()[[2]]
      }
    }else if(MTGPOut()=="Training"){
      outputListMT(gpOutputListMT()[[1]])
      return(gpOutputListMT()[[1]][1:20,])
      
    }
  }else{NULL}
})
  

### 
  
 ## Render Table for ME
 # "Homogeneous Variance (G+E+GxE)","Heterogeneous Variance (G+E+GxEi)")
  
 output$Ranked_Lines_for_SelectionSTME <- renderTable({
    gpOutputListSTME()$preds[[1]][[meGPModelIndex()]][1:15,]
  })

#######
  
  library(plotly)
  library(shiny)
  
# Inside the server function of your Shiny app

 observe({
    req(gpOutputListST())  # Ensure gpOutputListST() exists before proceeding
   
    # browser()
    
    output$plots <- renderPlotly({  # Use renderPlotly for plotly plots
      if(nSelTraits() == 1 && STGPOut() == "Target" && !is.null(gpOutputListST()[[2]])){
        indX <- grep("Predicted Value", colnames(gpOutputListST()[[2]]))
        indY <- grep("Reliability", colnames(gpOutputListST()[[2]]))

        # Extract values from the data
        predicted_values <- gpOutputListST()[[2]][,indX]
        upper_bound_reliability <- gpOutputListST()[[2]][, indY]
        id <- gpOutputListST()[[2]][, "LineID"]  # Assuming "LineID" exists in the data

        # Create a data frame for plotly
        df <- data.frame(Predicted_Value = predicted_values,
                         Upper_Bound_of_Reliability = upper_bound_reliability,
                         ID = id)

        # Create the plot using plotly
        p <- plot_ly(data = df,
                     x = ~Predicted_Value,
                     y = ~Upper_Bound_of_Reliability,
                     type = 'scatter',
                     mode = 'markers',
                     text = ~paste("ID:", ID),  # Text to display on hover
                     hoverinfo = 'text')

        # Customize layout
        p <- p %>%
          layout(
                  #title = paste("Upper Bound of Reliability vs Predicted Values for", Trait()),
            title = list(
              text = paste("Upper Bound of Reliability vs Predicted Values for", Trait()), 
              y = 0.95,  # Adjust the vertical placement of the title (closer to top = 1)
              x = 0.5,  # Center the title horizontally
              xanchor = 'center',
              yanchor = 'top'
            ),
            margin = list(t = 100), 
            xaxis = list(title = "Predicted Value"),
            yaxis = list(title = "Upper Bound of Reliability"),
            font = list(size = 16))

       # Return the plotly object
        
        outFile_path <- paste(outResults_Dir(),"/","SingleTrait_GP_Plot_for_",Trait(),"_",TSName(),".html",sep="")
        
        # Save the plot as an HTML file
        saveWidget(p, file = outFile_path)
        
        p  
        
      }else {
        return(NULL)  # Return NULL if the condition is not met
      }
    })
    
  })

###  
  
 observe({
    req(gpOutputListST()) 
    req(STGPOut())
    req(nSelTraits())
    print(Trait())
    nPlots <- nSelTraits()  # Get the number of selected traits
    req(nPlots)  # Ensure nPlots is available
    
    # Hide all plotly outputs initially
    
	lapply(1:10, function(i) {
      shinyjs::hide(paste0("plot", i))  # Hides plots that are not needed
    })
    
    # Render only the required number of plots based on nSelTraits()

    if(nSelTraits()>1 && STGPOut()=="Target" && class(gpOutputListST()[[2]])=="data.frame"){
      
      indX <- grep("Predicted", colnames(gpOutputListST()[[2]]))
      indY <- grep("Reliability", colnames(gpOutputListST()[[2]]))
      
      lapply(1:nPlots, function(loc_i) { 
       
      
        shinyjs::show(paste0("plot", loc_i))  # Show only necessary plots
     
        #output[[noquote(paste("'","plot",loc_i,"'",sep=""))]]
        
        output[[paste0("plot",loc_i)]] <- renderPlotly({
       
        # Extract values from the data
        predicted_values <- gpOutputListST()[[2]][,indX[loc_i]]
        upper_bound_reliability <- gpOutputListST()[[2]][,indY[1]]
        id <- gpOutputListST()[[2]][, "LineID"]  # Assuming "LineID" exists in the data
        
        # Create a data frame for plotly
        df <- data.frame(Predicted_Value = predicted_values,
                       Upper_Bound_of_Reliability = upper_bound_reliability,
                       ID = id)
      
      # Create the plot using plotly
        p <- plot_ly(data = df,
                   x = ~Predicted_Value,
                   y = ~Upper_Bound_of_Reliability,
                   type = 'scatter',
                   mode = 'markers',
                   text = ~paste("ID:", ID),  # Text to display on hover
                   hoverinfo = 'text')
      
      # Customize layout
        p <- p %>% 
             layout(
               title = paste("Upper Bound of Reliability vs Predicted Values for ", unlist(Trait())[loc_i],sep=""),
               margin = list(t = 100),
               xaxis = list(title = "Predicted Value"),
               yaxis = list(title = "Upper Bound of Reliability"),
               font = list(size = 14))
    
      outFile_path <- paste(outResults_Dir(),"/","SingleTrait_GP_Plot_for_",unlist(Trait())[loc_i],"_",TSName(),".html",sep="")
      
      # Save the plot as an HTML file
      saveWidget(p, file = outFile_path)
      
      p
      
      
     })
    
    })
   } 
})
 
 
 
 # 
 # indX <- grep("Predicted",colnames(gpOutputListMT()[[2]]))
 # indY <- grep("Reliability",colnames(gpOutputListMT()[[2]]))
 
 # lapply(1:nSelTraits(),function(loc_i){
 #  
 #  output[[noquote(paste("'","plot",loc_i,"'",sep=""))]] <- renderPlot({
 #    plot.default(gpOutputListMT()[[2]][,indX[loc_i]],gpOutputListMT()[[2]][,indY[1]],type="p",xlab="Predicted Value",ylab="Upper Bound of Reliability",main=paste("Upper bound of Reliability vs Predicted Values for ",Trait()[loc_i()],sep=""),font.lab=2,cex.lab=1.25)
 #  })
 #  
 #     })
  
### 
 
    
  observe({
    req(gpOutputListMT()) 
    req(MTGPOut())
    req(nSelTraits())
    print(Trait())
    nPlots <- nSelTraits()  # Get the number of selected traits
    req(nPlots)  # Ensure nPlots is available
    
    # Hide all plotly outputs initially
    lapply(1:10, function(i) {
      shinyjs::hide(paste0("plotMT", i))  # Hides plots that are not needed
    })
    
    if(nSelTraits()>1 && MTGPOut()=="Target" && !is.null(gpOutputListMT()[[2]])){
     
     indX <- grep("Predicted", colnames(gpOutputListMT()[[2]]))
     indY <- grep("Reliability", colnames(gpOutputListMT()[[2]]))
    
     lapply(1:nPlots,function(loc_i){
    
       shinyjs::show(paste0("plotMT", loc_i))  # Show only necessary plots
       output[[paste0("plotMT",loc_i)]] <- renderPlotly({
        
       # Extract values from the data
       predicted_values <- gpOutputListMT()[[2]][,indX[loc_i]]
       upper_bound_reliability <- gpOutputListMT()[[2]][,indY[1]]
       id <- gpOutputListMT()[[2]][,"LineID"]  # Assuming "LineID" exists in the data
        
       # Create a data frame for plotly
       df <- data.frame(Predicted_Value = predicted_values,
                         Upper_Bound_of_Reliability = upper_bound_reliability,
                         ID = id)
        
       # Create the plot using plotly
        p <- plot_ly(data = df,
                     x = ~Predicted_Value,
                     y = ~Upper_Bound_of_Reliability,
                     type = 'scatter',
                     mode = 'markers',
                     text = ~paste("ID:", ID),  # Text to display on hover
                     hoverinfo = 'text')
        
        # Customize layout
        p <- p %>% 
          layout(
            title = paste("Upper Bound of Reliability vs Predicted Values for ", unlist(Trait())[loc_i],sep=""),
            margin = list(t = 100),
            xaxis = list(title = "Predicted Value"),
            yaxis = list(title = "Upper Bound of Reliability"),
            font = list(size = 14))
        
        outFile_path <- paste(outResults_Dir(),"/","Multitrait_GP_Plot_for_",unlist(Trait())[loc_i],".html",sep="")
        
        # Save the plot as an HTML file
        saveWidget(p, file = outFile_path)
        
        p
        
        
      })
      
     })
  
    }
    
  })
  
### 

  observe(withStepError("ME GP plots", {
    req(gpOutputListSTME())

    print("PlotCall_In")

    output$plotMESelected <- renderPlot({
      ii <- meGPModelIndex()
      getModelPredictiveAbilityPlots(gpOutputListSTME(), TraitME(), IDColsME(), IDColME(),
                                     fitEnvCovs_MEGP(), ii, outResults_Dir(),
                                     reaction = reaction_MEGP())
    })
  }))
  
   # observe({
    # req(nModels())
    
    # lapply(seq_len(nModels()), function(i) {
      # local({
        # ii <- i   # capture loop variable
        # output[[paste0("plotME", ii)]] <- renderPlot({
          # getModelPredictiveAbilityPlots(outputListME,TraitME,IDColsME,IDColME,fitEnvCov,ii,outResults_Dir)
        # })
      # })
    # })
  # })
  
  
  # outputListME <- gpOutputListSTME()
  # TraitME <- TraitME()
  # IDColsME <- IDColsME()
  # IDColME <- IDColME()
  # fitEnvCov <- fitEnvCovs()
  # nModel <- 3
  # outDirPath <- outResults_Dir()
  
  # save(outputListME,TraitME,IDColsME,IDColME,fitEnvCov,nModel,outDirPath,file="ModPlot_Test.RData")

  
  
### 
  
######## Table Export Handlers

  output$ExportPCScores <- downloadHandler(
    filename = function() paste0("PC_Scores_", Sys.Date(), ".csv"),
    content  = function(file) write.csv(pcaDF(), file, row.names=FALSE)
  )

  ### ── Genomic Kinship Server ────────────────────────────────────────────────

  # ReactiveVals
  kinQCResult    <- reactiveVal(NULL)
  kinGmatResult  <- reactiveVal(NULL)
  kinDiagResult  <- reactiveVal(NULL)
  kinDedupResult <- reactiveVal(NULL)
  kinTuneResult  <- reactiveVal(NULL)
  kinPCAResult   <- reactiveVal(NULL)

  # Source reactive — same genotype tables as PC Analysis
  kinGenoTable <- reactive({
    switch(input$kinGenoSel,
      "Raw"        = Geno_DF(),
      "Filtered 1" = GenoFilt1_DF(),
      "Filtered 2" = GenoFilt2_DF(),
      "Imputed"    = GenoImp_DF()
    )
  })

  # Step 1: QC Filtering
  # Clicked by the agent's kin_qc executor; see the note on RunPCA above.
  observeEvent(input$RunKinQC, {
    ok <- FALSE
    on.exit(uiStepDone("kin_qc", ok,
                       if (isTRUE(ok)) NULL else
                         "QC filtering produced no marker matrix"), add = TRUE)
    ok <- isTRUE(withStepError("Kinship QC filtering", {
      req(kinGenoTable())
      withProgress(message = "Running QC Filtering...", value = 0, {
        kinQCResult(getQCFilteredM(
          kinGenoTable(),
          maf              = input$kinMAF,
          marker.callrate  = input$kinMarkerCR,
          ind.callrate     = input$kinIndCR,
          heterozygosity   = input$kinHetero,
          Fis              = input$kinFis,
          impute           = input$kinImpute
        ))
      })
      !is.null(kinQCResult()) && !is.null(kinQCResult()$M.clean)
    }))
  })

  output$kinQCMsg    <- renderText({ req(kinQCResult()); kinQCResult()$msg })
  output$kinQCHeteroz <- renderPlot({ req(kinQCResult()); print(kinQCResult()$plot.heteroz) },   bg="white")
  output$kinQCMaf     <- renderPlot({ req(kinQCResult()); print(kinQCResult()$plot.maf) },        bg="white")
  output$kinQCMissInd <- renderPlot({ req(kinQCResult()); print(kinQCResult()$plot.missing.ind) }, bg="white")
  output$kinQCMissSNP <- renderPlot({ req(kinQCResult()); print(kinQCResult()$plot.missing.SNP) }, bg="white")
  output$kinQCFis     <- renderPlot({ req(kinQCResult()); print(kinQCResult()$plot.Fis) },        bg="white")

  output$DownloadMclean <- downloadHandler(
    filename = function() paste0("Mclean_", Sys.Date(), ".txt"),
    content  = function(file) write.table(kinQCResult()$M.clean, file)
  )

  # Step 2: G Matrix Estimation
  # Clicked by the agent's gmat executor; see the note on RunPCA above.
  observeEvent(input$RunGmat, {
    ok <- FALSE
    on.exit(uiStepDone("gmat", ok,
                       if (isTRUE(ok)) NULL else
                         "G matrix estimation produced no matrix"), add = TRUE)
    ok <- isTRUE(withStepError("G matrix estimation", {
      req(kinQCResult())
      kinDedupResult(NULL)   # reset dedup when G is re-estimated
      withProgress(message = "Estimating G Matrix...", value = 0, {
        kinGmatResult(getGmat(kinQCResult()$M.clean, method = input$kinGmethod))
      })
      G   <- kinGmatResult()$G
      n   <- nrow(G)
      d_g <- diag(G)
      od  <- G[upper.tri(G)]
      ps$gmat_results <- paste(
        c(paste0("Method: ", input$kinGmethod),
          paste0("Individuals in G: ", n),
          paste0("Diagonal — mean: ", round(mean(d_g), 3),
                 ", range: [", round(min(d_g), 3), ", ", round(max(d_g), 3), "]"),
          paste0("Off-diagonal — mean: ", round(mean(od), 3),
                 ", range: [", round(min(od), 3), ", ", round(max(od), 3), "]"),
          kinGmatResult()$msg
        ), collapse="\n")
      !is.null(G) && n > 0
    }))
  })

  output$kinGmatMsg <- renderText({ req(kinGmatResult()); kinGmatResult()$msg })

  # Resolve which G matrix to pass to SE:MT CV/GP (NULL = use A.mat inside function)
  # Priority: tuned G > deduplicated G > raw G > NULL
  mt_kin_matrix <- reactive({
    if (!is.null(kinTuneResult()))  kinTuneResult()$Gb
    else if (!is.null(kinDedupResult())) kinDedupResult()$G_clean
    else if (!is.null(kinGmatResult())) kinGmatResult()$G
    else NULL
  })

  output$DownloadGmat <- downloadHandler(
    filename = function() paste0("Gmat_", Sys.Date(), ".csv"),
    content  = function(file) write.csv(kinGmatResult()$G, file)
  )

  # Step 3a: Kinship Diagnostics
  observeEvent(input$RunKinDiag, withStepError("Kinship diagnostics", {
    req(kinGmatResult())
    kinDedupResult(NULL)   # reset dedup when diagnostics are re-run
    withProgress(message = "Running Kinship Diagnostics...", value = 0, {
      kinDiagResult(getKinshipDiag(kinGmatResult()$G, duplicate.thr = input$kinDupThr))
    })
    gs4pb_save_plot(kinDiagResult()$plot.diag,    "Kinship_Diagonal.png")
    gs4pb_save_plot(kinDiagResult()$plot.offdiag, "Kinship_OffDiagonal.png")
  }))

  output$kinDiagMsg     <- renderText({ req(kinDiagResult()); kinDiagResult()$msg })
  output$kinDiagPlot    <- renderPlot({ req(kinDiagResult()); print(kinDiagResult()$plot.diag) },    bg="white")
  output$kinOffdiagPlot <- renderPlot({ req(kinDiagResult()); print(kinDiagResult()$plot.offdiag) }, bg="white")

  # Duplicate pairs table — shown only when duplicates exist
  output$kinHasDuplicates <- reactive({
    d <- kinDiagResult()
    !is.null(d) && !is.null(d$list.duplicate) && nrow(d$list.duplicate) > 0
  })
  outputOptions(output, "kinHasDuplicates", suspendWhenHidden = FALSE)

  output$kinDupTable <- renderTable({
    req(kinDiagResult())
    dup <- kinDiagResult()$list.duplicate
    req(!is.null(dup) && nrow(dup) > 0)
    dup
  }, striped = TRUE, hover = TRUE, bordered = TRUE)

  # Step 3a-extra: Remove Duplicates from G
  observeEvent(input$RemoveDuplicates, withStepError("Duplicate removal", {
    req(kinDiagResult())
    dup <- kinDiagResult()$list.duplicate
    G   <- kinGmatResult()$G
    withProgress(message = "Removing duplicate individuals from G...", value = 0, {
      kinDedupResult(removeDuplicatesFromG(G, dup))
    })
    # Append dedup summary to AI pipeline state
    res <- kinDedupResult()
    if (!is.null(ps$gmat_results)) {
      ps$gmat_results <- paste(ps$gmat_results, "\n--- Duplicate Removal ---\n", res$msg, sep="")
    }
  }))

  output$kinDedupMsg <- renderText({
    req(kinDedupResult())
    kinDedupResult()$msg
  })

  output$DownloadGdedup <- downloadHandler(
    filename = function() paste0("Gmat_dedup_", Sys.Date(), ".csv"),
    content  = function(file) {
      req(kinDedupResult())
      write.csv(kinDedupResult()$G_clean, file)
    }
  )

  # Step 3b: Fine-tune G
  observeEvent(input$RunKinTune, withStepError("G matrix tuning", {
    req(kinGmatResult())
    req(input$kinTuneMethod != "none")
    withProgress(message = "Fine-tuning G Matrix...", value = 0, {
      kinTuneResult(getTunedG(
        kinGmatResult()$G,
        method = input$kinTuneMethod,
        pblend = input$kinPblend
      ))
    })
    Gb   <- kinTuneResult()$Gb
    d_gb <- diag(Gb)
    od_b <- Gb[upper.tri(Gb)]
    method_lbl <- if (input$kinTuneMethod == "blend")
      paste0("Blend (pblend=", input$kinPblend, ")")
    else
      "Bend (nearest PD)"
    ps$gmat_tune_results <- paste(
      c(paste0("Fine-tuning method: ", method_lbl),
        paste0("Tuned G diagonal — mean: ", round(mean(d_gb), 3),
               ", range: [", round(min(d_gb), 3), ", ", round(max(d_gb), 3), "]"),
        paste0("Tuned G off-diagonal — mean: ", round(mean(od_b), 3),
               ", range: [", round(min(od_b), 3), ", ", round(max(od_b), 3), "]"),
        "--- Diagnostic output for tuned G ---",
        kinTuneResult()$check_msg
      ), collapse="\n")
  }))

  output$kinTuneMsg         <- renderText({
    req(kinTuneResult())
    paste(kinTuneResult()$msg, kinTuneResult()$check_msg, sep = "\n")
  })
  output$kinTuneDiagPlot    <- renderPlot({ req(kinTuneResult()); print(kinTuneResult()$check$plot.diag) },    bg="white")
  output$kinTuneOffdiagPlot <- renderPlot({ req(kinTuneResult()); print(kinTuneResult()$check$plot.offdiag) }, bg="white")

  output$DownloadGtuned <- downloadHandler(
    filename = function() paste0("G_tuned_", Sys.Date(), ".csv"),
    content  = function(file) write.csv(kinTuneResult()$Gb, file)
  )

  # Heatmap — triggered by button; uses tuned G if available, else raw Gmat
  kinHeatmapResult <- reactiveVal(NULL)

  observeEvent(input$RunKinHeatmap, {
    G <- if (!is.null(kinTuneResult())) kinTuneResult()$Gb else {
      req(kinGmatResult()); kinGmatResult()$G
    }
    withProgress(message = "Generating Kinship Heatmap...", value = 0, {
      kinHeatmapResult(G)
    })
    # A function, not an object: kinship.heatmap() draws to the device and
    # returns nothing useful to print.
    gs4pb_save_plot(function() ASRgenomics::kinship.heatmap(G),
                    "Kinship_Heatmap.png", width = 1600, height = 1500)
  })

  output$kinHeatmap <- renderPlot({
    req(kinHeatmapResult())
    ASRgenomics::kinship.heatmap(kinHeatmapResult())
  }, bg="white")

  # Step 3c: Kinship PCA
  observeEvent(input$RunKinPCA, withStepError("Kinship PCA", {
    G <- if (!is.null(kinTuneResult())) kinTuneResult()$Gb else {
      req(kinGmatResult()); kinGmatResult()$G
    }
    withProgress(message = "Running Kinship PCA...", value = 0, {
      kinPCAResult(getKinshipPCA(G, ncp = input$kinNcp))
    })
    r <- kinPCAResult()
    gs4pb_save_plot(r$plot.scree, "Kinship_PCA_Scree.png")
    gs4pb_save_plot(r$plot.pca %||% r$plot.ind, "Kinship_PCA.png")
  }))

  output$kinPCAScree <- renderPlot({
    req(kinPCAResult())
    p <- kinPCAResult()$plot.scree
    if (!is.null(p)) print(p) else plot.new()
  }, bg="white")

  output$kinPCAPlot <- renderPlot({
    req(kinPCAResult())
    # try $plot.pca first (documented name), fall back to $plot.ind
    p <- if (!is.null(kinPCAResult()$plot.pca)) kinPCAResult()$plot.pca else kinPCAResult()$plot.ind
    if (!is.null(p)) print(p) else plot.new()
  }, bg="white")

  ### ── End Genomic Kinship Server ────────────────────────────────────────────

  output$ExportImpGenoDF <- downloadHandler(
    filename = function() {
      "ImputedGenotypesDF.txt"
    },
    content = function(file) {

      write.table(as.data.frame(GenoImp_DF()), file, row.names = FALSE)
    }
  )

  # Export the AlphaPlantImpute output as a VCF, reusing the header of the VCF
  # the user uploaded. Rebuilt from the files the imputation leaves behind
  # (imputed_out.genotypes + currentVCFIDTab.txt) rather than from GenoImp_DF(),
  # so the marker order the two share is preserved exactly.
  output$ExportImpGenoVCF <- downloadHandler(
    filename = function() {
      paste0("ImputedGenotypes_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".vcf")
    },
    content = function(file) {
      req(input$infileVCF)
      res <- tryCatch(
        exportImputedVCF(infileVCF = input$infileVCF$datapath, outFile = file,
                         outDir = apiWorkDir()),
        error = function(e) {
          showNotification(paste("VCF export failed:", conditionMessage(e)),
                           type = "error", duration = 12)
          req(FALSE)
        })
      e <- attr(res, "export")
      msg <- sprintf("Imputed VCF written: %d markers x %d samples (%d header lines carried over)",
                     e$n_markers_written, e$n_samples, e$header_lines)
      if (e$n_multiallelic_dropped > 0)
        msg <- paste0(msg, sprintf(". %d multi-allelic marker(s) omitted — a 0/1/2 dosage cannot say which alternate allele a call refers to.",
                                   e$n_multiallelic_dropped))
      if (e$n_id_from_chrompos > 0)
        msg <- paste0(msg, sprintf(". %d marker(s) had no SNP ID; CHROM-POS used instead.",
                                   e$n_id_from_chrompos))
      if (e$n_unknown_ref > 0)
        msg <- paste0(msg, sprintf(". %d marker(s) have an unknown reference allele (REF not A/C/G/T); their genotypes will not read back correctly.",
                                   e$n_unknown_ref))
      if (e$n_contigs_recased > 0)
        msg <- paste0(msg, sprintf(". %d marker(s) re-cased to match the contig IDs declared in the source header.",
                                   e$n_contigs_recased))
      showNotification(msg, type = "message", duration = 12)
    }
  )
  
  output$ExportMergedDFSETrn <- downloadHandler(
    filename = function() {
      "Merged_Training_Data.txt"
    },
    content = function(file) {
      
     write.table(as.data.frame(processedData()[[1]]), file, row.names = FALSE)
	}
  ) 
  
  output$ExportMergedDFSETgt <- downloadHandler(
    filename = function() {
      "Merged_Target_Data.txt"
    },
    content = function(file) {
      
     write.table(as.data.frame(processedData()[[2]]), file, row.names = FALSE)
	}
  ) 
  
  output$ExportMergedDFMEPh <- downloadHandler(
    filename = function() {
      "Merged_ME_Pheno_Data.txt"
    },
    content = function(file){
      
      write.table(as.data.frame(processedData()[[1]]), file, row.names = FALSE)
	  
    }
  ) 
  
  output$ExportMergedDFMEGeno <- downloadHandler(
    filename = function() {
      "Merged_ME_Geno_Data.txt"
    },
    content = function(file){
      
      write.table(as.data.frame(processedData()[[2]]), file, row.names = TRUE)
	  
    }
  )
  
  
  
  
  
  output$DownloadEnvK <- downloadHandler(
    filename = function() paste0("EnvK_", Sys.Date(), ".csv"),
    content  = function(file) write.csv(EnvK()$W, file)
  )

  output$ExportEnvData <- downloadHandler(
    filename = function() {
      "EnviromicsData.csv"
    },
    content = function(file) {
      
      write.csv(as.data.frame((envData())), file, row.names = FALSE)
    }
  )
  
  
  output$ExportOptTS <- downloadHandler(
    filename = function() {
      "OptimalTS.csv"
    },
    content = function(file) {
      
      write.csv(as.data.frame((Train_STPGA()[[2]])), file, row.names = FALSE)
    }
  )
  
  
  output$ExportOptTSCV <- downloadHandler(
    filename = function() {
      "OptimalTS_CV_Output.csv"
    },
    content = function(file) {
      
      write.csv(as.data.frame(outputTS_CV_Tab()), file, row.names = FALSE)
    }
  )
  
  
  
  
  
  output$ExportOut <- downloadHandler(
    filename = function() {
      "PredictionsST.csv"
    },
    content = function(file) {
      
      write.csv(as.data.frame(outputListST()), file, row.names = FALSE)
    }
  )
  
  output$ExportOutMT <- downloadHandler(
    filename = function() {
      "PredictionsMT.csv"
    },
    content = function(file) {
      
      write.csv(as.data.frame(outputListMT()), file, row.names = FALSE)
    }
  )
  
### Export ME output
  
  output$ExportOutME <- downloadHandler(
    
    filename = function() {
      "PredictionsME.csv"
    },
    content = function(file) {
      write.csv(as.data.frame(outputListMETab()), file, row.names = FALSE)
    }
  )
  
 
##### Documentation  
  
  outResults_Dir <- reactiveVal(NULL)
  
  observe(withStepError("Writing the session log", {
    
   
    sessionID <- substring(session$token,1,10)
    
    log_file <- paste("GS4PB_App_log-", Sys.Date(),"-",sessionID,".txt",sep="")
    
    req(selected_dir())
    # Use the selected output directory
    output_dir <- selected_dir()
    
    # Create the "Results" folder inside the selected directory if it doesn't exist
    results_dir <- file.path(output_dir, "Results")
    if (!dir.exists(results_dir)) {
      dir.create(results_dir, recursive = TRUE)
    }
    req(results_dir)
    
    outResults_Dir(results_dir)
    ps$output_dir   <- results_dir
    ps$last_updated <- Sys.time()

    print(outResults_Dir())
    
    # Define the path to save the file in the Results folder
    output_path <- file.path(results_dir,log_file)
    
    print(output_path)
    
####  Doc parameters for geno data
    
    if(impMethod() == "LDKNNI"){ 
      
      impDocOut <-  c( 
        paste("Imputed geno data using default method : ",impMethod()," with parameters including number of high LD sites : ", l()," and # neighboring samples : ",kImputeVal(),sep=""),
        paste(mssgImpGeno1StatsOut(),"\n",sep="")
      )
    }else if (impMethod() == "Numeric"){
      impDocOut <-  c( 
        paste("Imputed geno data using method : ",impMethod()," with parameters including number of nearest neighbors : ",nN()," and distance metric : ", Dist(),sep=""),  
        paste(mssgImpGeno1StatsOut(),"\n",sep="")
      )
      
    }else if (impMethod() == "AlphaPlantImpute") {
      
      impDocOut <- c(
        paste("Imputed geno data using method : ",impMethod(),"\n",sep=""),
        paste("Built library using the following parameters including nHaplotypes : ",nHap()," nSampleRounds : ", nSampRnds(), " hd Threshold : ",HDthresh(),sep=""),
        #paste(mssgAPIBuildOut(),"\n",sep=""),
        paste("Imputed using founder file ",as.character(founder()),sep=""),       
        paste(mssgAPIImputeOut(),"\n",sep="") 
      )
    }
    
    
    ##*(ncol(Geno())-5)
    
    docmnGeno <- c(
      
      paste("GS4PB App Log on : ", date(), "\n",sep=""),
      "###### Impute Geno Data ########" ,
      paste("Loaded genodata from file : ", input$infileVCF$name,"\n",sep=""),
      paste(mssgGenoStatsOut(), "\n",sep=""),
      "###### Filter Geno Data ########",
      paste("Filtered sites using 'Min Site Count': ",siteMinCnt()," and 'Min Allele Freq' : ", MAF() ,sep=""),  
      paste(mssgGenoFilt1StatsOut(),"\n",sep=""),    
      "########",
      paste("Filtered taxa using 'Min Not Missing' : ",minNotMissing() ,sep=""),
      paste(mssgGenoFilt2StatsOut(),"\n",sep=""),
      "###### Impute Geno Data ########",
      impDocOut,
      "###### Target Genotypes ########",
      paste("Loaded target lines from file : ", input$infileTargetTable$name,"\n",sep=""),
      paste(mssgTargetStatsOut(), "\n",sep="")
      
    )
    
    
    
    ### Set doc parameters for pheno data 
    if(isPhenoME()){ 
      PhFile <- input$infileBLUEsME$name
      PhData <- paste("Pheno data for multi-environmental trials loaded from file ",PhFile,"\n",sep="")
      IDCols <- IDColME() 
      strainCol <- StrainME()
      traitCols <- TraitCols()
      traits <- TraitME()
      
    }else if(!isPhenoME()){ 
      
      PhFile <- input$infileBLUEsSE$name
      PhData <- paste("Pheno data from single environment loaded from file ",PhFile,"\n",sep="")
      IDCols <- IDColSE() 
      strainCol <- StrainSE()
      traitCols <- TraitsPhSEVec()
      traits <- Trait()
    }
    
    
    docmnPh <- c(
      "###### Pheno Data ########" ,
      as.character(PhData),
      paste("Unique ID column was set to ",IDCols,sep=""),
      paste("Strain column was set to ",strainCol,sep=""),
      paste("The following trait(s) were selected : ",traitCols,sep=""),
      "\n",
      paste(mssgPhenoStatsOut(),"\n",sep=""),
      "\n",
      "##### Traits Data ######",
      paste("The following trait(s) were selected : ",traits,sep=""),
            paste(mssgTraitsStatsOut(),"\n",sep="")
            
    )
      
    if(gaussVar()){
        kern <- "Gaussian"
    }else if( !gaussVar()){
        kern <- "Linear"
    }
      
      docmnEnv <-  c(   
        paste("Environmental coordinates were uploaded from file : " ,input$inFileLocCoord$name,"\n",sep=""),
        "######\n", 
        paste("Enviromics variable collection was set for the period starting from ", input$startDate, "to ", input$endDate," ","\n",sep=""),
        paste("Use processed weather variables is set to : ",input$processWth,"\n",sep=""),
        paste(kern," kernel was used for estimating environmental relationship matrix",sep=""),"\n"
      ) 
      
      
      
      docmnGPMerge <- c( 
        "##### Geno Data in Merged Table ######",
        paste(mssgMergedGenoStatsOut(),"\n",sep=""),
        "##### Pheno Data in Merged Table ######",
        paste(mssgMergedPhenoStatsOut(),"\n",sep="")
      )
      
      ####
      
      docmnOTP <- c("")
      
      ####
      docmnCV <- c(
        paste("Single Trait CV was performed for ",STCVMssg(),sep=""),"\n",
        paste("Multi trait CV was performed for ",MTCVMssg(),sep=""),"\n",
        paste("Multi-environmental CV was performed for ",MECVMssg(),sep=""),"\n")
      
      ####
      docmnGP <- c(
        paste("Single Trait GP was performed for ",STGPMssg(),sep=""),"\n",
        paste("Multi trait GP was performed for ",MTGPMssg(),sep=""),"\n")
        #paste("Multi-environmental GP was performed for ",MEGPMssg(),sep=""),"\n")
      
      #### 
      
      documentation <- c(docmnGeno,docmnPh,docmnEnv,docmnGPMerge,docmnOTP,docmnCV,docmnGP)    
      
     
      
      writeLines(paste(documentation,collapse="\n"),output_path)

      # Copy the processed file to the "Results" directory
      # file.copy(log_file, output_path, overwrite = TRUE)


  }))


  # ── AI Pipeline State Observers ─────────────────────────────────────────────

  # VCF loaded — or failed to load
  observe({
    msg <- genoLoadMsg()
    if (is.null(msg) || grepl("^Waiting|^Loading", msg)) return()

    # genoLoadMsg drives the "Genotype QC Stats" panel and carries BOTH
    # outcomes: the statistics on success, the failure text on a VCF that could
    # not be read or a QC step that threw. Recording a failure verbatim told the
    # assistant the genotypes were loaded and handed it an error message as if
    # it were the statistics — the same way a founders-less imputation was once
    # reported as pedigree-based. Say plainly which one this is.
    if (grepl("^Could not read the VCF|^Error computing QC stats", msg)) {
      ps$vcf_stats <- paste(
        "VCF LOAD FAILED — there is no genotype data in this session.",
        "Do not describe markers, taxa or QC statistics; none were computed.",
        msg, sep = "\n")
      ps$current_stage <- "vcf_failed"
    } else {
      ps$vcf_stats     <- msg
      ps$current_stage <- "vcf_loaded"
    }
    ps$last_updated <- Sys.time()
  })

  # Filter 1 (marker-level)
  observe({
    req(mssgGenoFilt1StatsOut())
    ps$filt1_stats   <- mssgGenoFilt1StatsOut()
    ps$maf_threshold <- input$MAF
    ps$current_stage <- "filtered"
    ps$last_updated  <- Sys.time()
  })

  # Filter 2 (individual-level)
  observe({
    req(mssgGenoFilt2StatsOut())
    ps$filt2_stats     <- mssgGenoFilt2StatsOut()
    ps$min_not_missing <- input$minNotMissing
    ps$current_stage   <- "filtered_2"
    ps$last_updated    <- Sys.time()
  })

  # Imputation
  #
  # Two imputation routes write their stats to different reactiveVals:
  # LDKNNI/Numeric -> mssgImpGeno1StatsOut(), AlphaPlantImpute ->
  # mssgImpGeno2StatsOut(). This observer previously read only the first, so a
  # user who imputed with AlphaPlantImpute left ps$impute_stats NULL — the
  # assistant saw no imputation at all, and because req() never passed,
  # current_stage never advanced to "imputed" either. Take whichever belongs to
  # the method actually selected, falling back to the other so a stale
  # selection cannot blank the state.
  observe({
    method <- tryCatch(input$imputeMet, error = function(e) NULL)
    api    <- identical(method, "AlphaPlantImpute")
    primary   <- if (api) mssgImpGeno2StatsOut() else mssgImpGeno1StatsOut()
    secondary <- if (api) mssgImpGeno1StatsOut() else mssgImpGeno2StatsOut()
    stats <- if (!is.null(primary) && nzchar(primary)) primary else secondary
    req(stats)
    ps$impute_stats  <- stats
    ps$impute_method <- method
    ps$current_stage <- "imputed"
    ps$last_updated  <- Sys.time()
  })

  # ── AlphaPlantImpute → AI state ─────────────────────────────────────────────
  #
  # These record the run AS IT HAPPENS, not only once it finishes. The earlier
  # version keyed off mssgAPIBuildOut()/mssgAPIImputeOut(), which are written
  # only inside the "process has completed" branch of processStatus(), so for
  # the whole duration of a build — minutes on a real panel — the assistant
  # could not see that anything was running. Asked mid-run it would say no
  # imputation had been done.
  #
  # Three separate triggers, because they answer different questions:
  #   - method chosen        -> the moment the dropdown changes
  #   - run started + params -> the moment the button is clicked
  #   - live log + finished  -> polled from processStatus()/processStatus2()

  # The chosen method should be visible even before anything is run.
  observeEvent(input$imputeMet, {
    ps$impute_method <- input$imputeMet
    ps$last_updated  <- Sys.time()
  }, ignoreInit = FALSE)

  # An uploaded .phase library replaces the build step entirely.
  observeEvent(input$inHapLib, {
    req(input$inHapLib)
    ps$api_lib_source <- paste0(
      "Uploaded prebuilt haplotype library (.phase): '", input$inHapLib$name,
      "'. The in-app build step was skipped, so no build settings apply.")
    ps$last_updated <- Sys.time()
  })

  # Build clicked: settings are known now, so record them now.
  observeEvent(input$build_library, {
    ps$impute_method  <- "AlphaPlantImpute"
    ps$api_lib_source <- "Haplotype library built in-app from the filtered genotypes."
    ps$api_build_params <- tryCatch(c(
      paste0("Non-missing threshold for high-density genotypes: ", HDthresh()),
      paste0("Number of haplotypes: ", nHap()),
      paste0("Number of sample rounds: ", nSampRnds()),
      # Report the flags actually handed to AlphaPlantImpute rather than a
      # description of them, so the assistant cannot drift from the real run.
      paste0("Command-line options passed to -createlib: ",
             if (length(apiBuildArgs())) paste(apiBuildArgs(), collapse = " ")
             else "none beyond those above (all other parameters at AlphaPlantImpute defaults)")
    ), error = function(e) NULL)
    ps$api_build_status <- "RUNNING — haplotype library build started; no output yet."
    ps$current_stage    <- "api_build_running"
    ps$last_updated     <- Sys.time()
  }, ignoreInit = TRUE)

  # Live build log. processStatus() re-evaluates every second while the build
  # runs and returns the partial AlphaPlantImpute2 output, so the assistant can
  # report progress rather than only the end state.
  observe({
    st <- tryCatch(processStatus(), error = function(e) NULL)
    req(!is.null(st), nzchar(st))
    done <- grepl("Build Completed", st, fixed = TRUE)
    ps$api_build_status <- if (done) st else paste0("RUNNING — build in progress.\n", st)
    ps$current_stage    <- if (done) "api_build_done" else "api_build_running"
    ps$last_updated     <- Sys.time()
  })

  # Impute clicked. Whether this is population- or pedigree-based is decided
  # here, by whether a founders file exists — the worker passes '-founders'
  # only when founder() is non-NULL. Recording it at click time means the
  # assistant has the right answer while the run is still going, instead of
  # inferring one from the method's documentation.
  observeEvent(input$impute_APIdata, {
    fnd <- tryCatch(founder(), error = function(e) NULL)
    ps$api_impute_mode <- if (is.null(fnd) || !nzchar(as.character(fnd))) {
      paste0("Population-based imputation. No founders file was uploaded, so the ",
             "'-founders' argument was NOT passed to AlphaPlantImpute2. This run ",
             "was NOT pedigree-based.")
    } else {
      paste0("Pedigree-based imputation. A founders file was uploaded and passed ",
             "via '-founders', which AlphaPlantImpute2 uses for the faster ",
             "pedigree-based path.")
    }
    ps$api_impute_params <- tryCatch({
      args <- apiImputeArgs()
      c(paste0("Command-line options passed to -impute: ",
               if (length(args)) paste(args, collapse = " ") else "none (all defaults)"),
        if (any(args == "-overwrite"))
          paste0("'-overwrite' IS set: observed (non-missing) genotypes are kept as ",
                 "scored and only missing calls are imputed.")
        else
          paste0("'-overwrite' is NOT set. This is AlphaPlantImpute's own default and ",
                 "it replaces EVERY genotype with the model's call, including calls ",
                 "that were directly observed. Alleles absent from the haplotype ",
                 "library are lost, which can make a polymorphic marker monomorphic. ",
                 "Treat differences from the input genotypes as expected for this run."))
    }, error = function(e) NULL)
    ps$api_impute_status <- "RUNNING — imputation started; no output yet."
    ps$current_stage     <- "api_impute_running"
    ps$last_updated      <- Sys.time()
  }, ignoreInit = TRUE)

  # Live imputation log.
  observe({
    st <- tryCatch(processStatus2(), error = function(e) NULL)
    req(!is.null(st), nzchar(st))
    done <- grepl("Imputation Completed", st, fixed = TRUE)
    ps$api_impute_status <- if (done) st else paste0("RUNNING — imputation in progress.\n", st)
    ps$current_stage     <- if (done) "api_impute_done" else "api_impute_running"
    ps$last_updated      <- Sys.time()
  })

  # ── Phenotype upload → AI state ────────────────────────────────────────────
  # The assistant was told about the genotypes and nothing whatever about the
  # phenotypes: there was no ps field for them, and traits_selected was only
  # filled in once SE:ST CV had finished. So it reported that no phenotype data
  # had been loaded while the registry was happily reporting se_merge runnable.
  #
  # Facts first, summary second, and each piece guarded on its own: a trait
  # column that cannot be summarised must not cost us the file name and size.
  .phFact <- function(expr) tryCatch(expr, error = function(e) NULL)

  observe({
    f <- input$infileBLUEsSE
    req(f)
    req(!isTRUE(isPhenoME()))
    tab    <- .phFact(PhenoSE())
    traits <- .phFact(Trait())
    ps$pheno_se_stats <- c(
      paste0("File: ", f$name),
      if (!is.null(tab))
        paste0("Rows: ", nrow(tab), "   Columns: ", ncol(tab)),
      if (!is.null(.phFact(IDColSE())) && length(IDColSE()))
        paste0("Unique ID column: ", IDColSE()),
      if (!is.null(.phFact(StrainSE())) && length(StrainSE()))
        paste0("Strain column: ", StrainSE()),
      if (!is.null(.phFact(TraitsPhSE())) && length(TraitsPhSE()))
        paste0("Trait columns available: ", paste(TraitsPhSE(), collapse = ", ")),
      if (!is.null(traits) && length(traits))
        paste0("Traits selected: ", paste(traits, collapse = ", "))
      else "Traits selected: none yet",
      if (!is.null(mssgPhenoSEStatsOut())) mssgPhenoSEStatsOut()
    )
    ps$traits_se_stats <- mssgTraitsSEStatsOut()
    # Named here rather than only after cross-validation, which is where this
    # used to be set and far too late to be of any use.
    if (!is.null(traits) && length(traits)) ps$traits_selected <- traits
    ps$last_updated <- Sys.time()
  })

  observe({
    f <- input$infileBLUEsME
    req(f)
    req(isTRUE(isPhenoME()))
    tab    <- .phFact(PhenoME())
    traits <- .phFact(TraitME())
    ps$pheno_me_stats <- c(
      paste0("File: ", f$name),
      if (!is.null(tab))
        paste0("Rows: ", nrow(tab), "   Columns: ", ncol(tab)),
      if (!is.null(.phFact(IDColME())) && length(IDColME()))
        paste0("Unique ID column: ", IDColME()),
      if (!is.null(.phFact(StrainME())) && length(StrainME()))
        paste0("Strain column: ", StrainME()),
      if (!is.null(.phFact(TraitCols())) && length(TraitCols()))
        paste0("Trait columns available: ", paste(TraitCols(), collapse = ", ")),
      if (!is.null(traits) && length(traits))
        paste0("Traits selected: ", paste(traits, collapse = ", "))
      else "Traits selected: none yet",
      if (!is.null(mssgPhenoMEStatsOut())) mssgPhenoMEStatsOut()
    )
    ps$traits_me_stats <- mssgTraitsMEStatsOut()
    if (!is.null(traits) && length(traits)) ps$traits_selected <- traits
    ps$last_updated <- Sys.time()
  })

  # SE Merge (geno + pheno)
  observe({
    req(mssgMergedGenoStatsOut())
    req(mssgMergedPhenoStatsOut())
    if (!isPhenoME()) {
      ps$se_merge_stats <- paste0(
        mssgMergedGenoStatsOut(), "\n", mssgMergedPhenoStatsOut()
      )
      ps$current_stage <- "se_merged"
      ps$last_updated  <- Sys.time()
    }
  })

  # ME Merge (geno + pheno)
  observe({
    req(mssgMergedGenoStatsOut())
    if (isPhenoME()) {
      ps$me_merge_stats <- mssgMergedGenoStatsOut()
      ps$current_stage  <- "me_merged"
      ps$last_updated   <- Sys.time()
    }
  })

  # Single Trait CV done
  observe({
    req(cvrOutputListST())
    ps$se_cv_results  <- tryCatch(
      capture.output(print(as.data.frame(cvrOutputListST()))),
      error = function(e) "(ST CV results could not be formatted)"
    )
    ps$traits_selected <- tryCatch(unlist(Trait()), error = function(e) NULL)
    ps$cv_k            <- ranWith("se_cv", "k",     input$k)
    ps$cv_niter        <- ranWith("se_cv", "nIter", input$nIter)
    # gp_model is deliberately NOT set here: SE:ST CV evaluates every bWGR model
    # at once and no prediction model has been chosen yet. It is recorded by the
    # GP observers below, from the model that actually produced the GEBVs.
    # se_cv_scheme is likewise left NULL — SE:ST CV has no scheme selector.
    ps$current_stage   <- "cv_done"
    ps$last_updated    <- Sys.time()
  })

  # ME CV done
  observe({
    req(cvrOutputListME())
    ps$me_cv_results <- tryCatch(
      capture.output(print(as.data.frame(cvrOutputListME()$metrics_summary))),
      error = function(e) "(ME CV results could not be formatted)"
    )
    # Variance component summary: mean component value + % of total per model
    # GxE_Env* rows (MDe heterogeneous) are compacted: mean% [min%–max%]
    ps$me_cv_var_long <- tryCatch({
      vl <- cvrOutputListME()$var_long
      if (!is.null(vl) && nrow(vl) > 0) {
        vc_mean <- aggregate(value ~ model + component, data = vl, mean, na.rm = TRUE)
        vc_tot  <- aggregate(value ~ model, data = vc_mean, sum)
        names(vc_tot)[2] <- "total"
        vc_s <- merge(vc_mean, vc_tot, by = "model")
        vc_s$pct <- vc_s$value / vc_s$total * 100
        # Split env-specific GxE rows (GxE_Env*) from the rest
        is_gxei <- grepl("^GxE_", vc_s$component)
        non_gxei <- vc_s[!is_gxei, ]
        non_gxei$display <- paste0(round(non_gxei$pct, 1), "%")
        gxei <- vc_s[is_gxei, ]
        if (nrow(gxei)) {
          gxei_compact <- do.call(rbind, lapply(split(gxei, gxei$model), function(d) {
            data.frame(model = as.character(d$model[1]),
                       component = "GxE (env-specific)",
                       mean_value = round(mean(d$value), 5),
                       display = if (nrow(d) > 1)
                         sprintf("%.1f%% [%.1f\u2013%.1f%%]", mean(d$pct), min(d$pct), max(d$pct))
                       else
                         paste0(round(d$pct, 1), "%"),
                       stringsAsFactors = FALSE)
          }))
        } else {
          gxei_compact <- data.frame(model=character(), component=character(),
                                     mean_value=numeric(), display=character(),
                                     stringsAsFactors=FALSE)
        }
        non_gxei$mean_value <- round(non_gxei$value, 5)
        non_gxei <- non_gxei[, c("model","component","mean_value","display")]
        out <- rbind(non_gxei, gxei_compact)
        out <- out[order(out$model, out$component), ]
        capture.output(print(out, row.names = FALSE))
      } else NULL
    }, error = function(e) "(ME CV variance components could not be formatted)")
    ps$me_cv_scheme  <- ranWith("me_cv", "CVMet", tryCatch(CVMet(), error = function(e) NULL))
    # Record the folds/reps that produced THIS run — the ME workflow shares the
    # cv_k/cv_niter fields with SE, and without these the assistant reports an
    # ME CV whose parameters it cannot name.
    ps$cv_k          <- ranWith("me_cv", "k",     input$kME)
    ps$cv_niter      <- ranWith("me_cv", "nIter", input$nIterME)
    ps$current_stage <- "me_cv_done"
    ps$last_updated  <- Sys.time()
  })

  # Multi-Trait CV done
  observe({
    req(cvrOutputListMT())
    ps$mt_cv_results <- tryCatch(
      capture.output(print(as.data.frame(cvrOutputListMT()))),
      error = function(e) "(MT CV results could not be formatted)"
    )
    ps$mt_cv_scheme  <- ranWith("mt_cv", "mtCVMet", tryCatch(mtCVMet(), error = function(e) NULL))
    ps$current_stage <- "mt_cv_done"
    ps$last_updated  <- Sys.time()
  })

  # SE:ST GP done
  observe({
    req(gpOutputListST())
    ps$se_gebv_results <- tryCatch({
      res <- gpOutputListST()
      df  <- if (is.data.frame(res[[2]])) res[[2]] else res[[1]]
      capture.output(print(head(df, 20)))
    }, error = function(e) "(SE:ST GEBV results could not be formatted)")
    ps$gp_model      <- ranWith("se_gebv", "GPModelST", input$GPModelST)
    ps$current_stage <- "gebv_done"
    ps$last_updated  <- Sys.time()
  })

  # SE:MT GP done
  observe({
    req(gpOutputListMT())
    ps$se_mt_gebv_results <- tryCatch({
      res <- gpOutputListMT()
      df  <- if (is.data.frame(res[[2]])) res[[2]] else res[[1]]
      capture.output(print(head(df, 20)))
    }, error = function(e) "(SE:MT GEBV results could not be formatted)")
    ps$gp_model      <- ranWith("mt_gebv", "GPModelMT", input$GPModelMT)
    ps$current_stage <- "se_mt_gebv_done"
    ps$last_updated  <- Sys.time()
  })

  # ME GP done — persist the prediction outputs and record what produced them.
  #
  # Previously this stored gpOutputListSTME()$preds[[1]][[1]] truncated to 20
  # rows: a single model's predictions, with no record of the settings used.
  # The AI then saw those rows next to the ME CV results and had no way to tell
  # that CV and GP can be run with different parameters (*_MECV vs *_MEGP), so
  # it attributed the CV accuracy to the prediction run.
  observe({
    req(gpOutputListSTME())

    fec <- isTRUE(fitEnvCovs_MEGP())
    rxn <- isTRUE(reaction_MEGP())
    # Canonical labels — the same helper getCombinedTab() and
    # getModelPredictiveAbilityPlots() use, so table, plots and AI context can
    # never disagree about what a model is called.
    mdl_labels <- getMEModelLabels(fec, rxn)
    ps$me_gp_models <- mdl_labels

    # ---- Complete prediction table (all models side by side) ----------------
    # outputListMETab() is the exact table rendered to the user: getCombinedTab()
    # merges every model's Obs/Pred columns on UniqID. Store it whole.
    me_tab <- tryCatch(outputListMETab(), error = function(e) NULL)
    ps$me_gebv_results <- tryCatch({
      if (is.null(me_tab)) "(ME prediction table unavailable)"
      else capture.output(print(as.data.frame(me_tab)))
    }, error = function(e) "(ME GEBV results could not be formatted)")

    # ---- Persist the table: ME was the only workflow not writing its GP -----
    # output (SE:ST and SE:MT both call writeGPOutTable), so ME predictions were
    # lost when the session ended.
    ps$me_gp_table_path <- tryCatch({
      if (is.null(me_tab) || is.null(outResults_Dir())) NULL else {
        fp <- file.path(outResults_Dir(), "ME_GP_Combined_PredTable.csv")
        write.csv(as.data.frame(me_tab), fp, row.names = FALSE, quote = FALSE)
        fp
      }
    }, error = function(e) NULL)

    # ---- One predictive-ability plot per model, in a per-run subfolder ------
    # The UI renders only the model the user selected, so the other models'
    # PNGs would never exist. Generate all of them. A timestamped subfolder
    # keeps each run's plots separate, so a previous run's files can never be
    # mistaken for this one's.
    res <- tryCatch({
      if (is.null(outResults_Dir())) NULL else {
        pdir <- file.path(outResults_Dir(),
                          paste0("ME_GP_Plots_", format(Sys.time(), "%Y%m%d_%H%M%S")))
        dir.create(pdir, showWarnings = FALSE, recursive = TRUE)
        for (ii in seq_along(mdl_labels)) {
          try(getModelPredictiveAbilityPlots(gpOutputListSTME(), TraitME(),
                                             IDColsME(), IDColME(),
                                             fec, ii, pdir, reaction = rxn), silent = TRUE)
        }
        # Build the paths from the labels rather than list.files(), so entry i
        # is always model i. list.files() sorts alphabetically, which would put
        # the plots out of step with mdl_labels.
        fp <- file.path(pdir, paste0(mdl_labels, "_Model_PredAbility_PercentileGrid.png"))
        fp[!file.exists(fp)] <- NA_character_
        list(dir = pdir, files = fp)
      }
    }, error = function(e) NULL)
    ps$me_gp_plot_dir <- if (!is.null(res)) res$dir   else NULL
    ps$me_gp_plots    <- if (!is.null(res)) res$files else NULL

    # ---- The settings that actually produced these predictions -------------
    ps$me_gp_scenario <- tryCatch(c(
      paste0("Model displayed in the app: ", GPModel_MEGP()),
      paste0("Models fitted this run: ", paste(mdl_labels, collapse = ", ")),
      paste0("Genomic kinship kernel method: ", KGMethod_MEGP()),
      paste0("Environmental covariates fitted: ", fec),
      paste0("Reaction-norm model: ", rxn),
      paste0("Environmental factor: ", paste(varEnv_MEGP(), collapse = ", ")),
      paste0("Fixed effect: ", paste(fixMEGP_Mod(), collapse = ", ")),
      paste0("Locations predicted: ", paste(LocationMEGP(), collapse = ", ")),
      paste0("Years predicted: ", paste(YearMEGP(), collapse = ", ")),
      paste0("KE dimension: ", paste(dim_KE_MEGP(), collapse = ", ")),
      paste0("Gaussian kernel bandwidth: ", bandWdth_MEGP()),
      paste0("Percentile/quantile: ", prQntile_MEGP()),
      paste0("Masking factor: ", paste(mskFactorVar_Mod(), collapse = ", ")),
      paste0("Masked level(s): ", paste(mskFactorLevelME(), collapse = ", ")),
      paste0("Masking proportion: ", mskFactorProp()),
      paste0("Sampling replicates: ", mskNsampleReps())
    ), error = function(e) "(ME GP scenario could not be captured)")

    ps$current_stage <- "me_gebv_done"
    ps$last_updated  <- Sys.time()
  })

  # Track the ME GP plot the user is actually looking at, so the chat can attach
  # that exact image. Separate from the observer above because the user can
  # switch models without re-running the prediction.
  observe({
    plots <- ps$me_gp_plots
    if (is.null(plots) || !length(plots)) {
      ps$me_gp_current_plot  <- NULL
      ps$me_gp_current_model <- NULL
      return()
    }
    ii <- meGPModelIndex()
    p  <- if (ii <= length(plots)) plots[[ii]] else NA_character_
    ps$me_gp_current_plot  <- if (!is.na(p) && file.exists(p)) p else NULL
    ps$me_gp_current_model <- if (!is.null(ps$me_gp_models) &&
                                  ii <= length(ps$me_gp_models)) ps$me_gp_models[[ii]] else NULL
  })

}
# 
# profvis({
#   Sys.sleep(10)
 
shinyApp(server=server,ui=ui) 
 
# })




