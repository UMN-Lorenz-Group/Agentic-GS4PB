# mcp_server.R — MCP server for GS4PB pipeline state (HTTP+SSE via plumber fallback)
# Read-only. Exposes the pipeline state the app writes to GS4PB_STATE_JSON —
# QC statistics, results tables, parameters — and, since the agentic layer,
# the assistant's own state: autonomy level, the current plan, proposals
# awaiting approval, the run log, and which steps could run right now.
#
# Deliberately read-only: this process has no access to the app's reactives,
# and a second, out-of-band way to start pipeline steps would bypass the
# governor that the in-app assistant is bound by. Anything that acts goes
# through the app's chat tools.

library(jsonlite)

# Path to pipeline state JSON — set via GS4PB_STATE_JSON env var
state_json_path <- Sys.getenv("GS4PB_STATE_JSON", unset = "")

read_state <- function() {
  if (!nchar(state_json_path) || !file.exists(state_json_path)) {
    return(list(current_stage = "not_started", error = "State file not found"))
  }
  tryCatch(
    jsonlite::read_json(state_json_path, simplifyVector = FALSE),
    error = function(e) list(current_stage = "unknown", error = conditionMessage(e))
  )
}

# --- MCP Tool implementations ---

tool_get_pipeline_state <- function() {
  s <- read_state()
  list(
    current_stage   = s$current_stage %||% "unknown",
    last_updated    = s$last_updated  %||% "unknown",
    vcf_stats       = s$vcf_stats     %||% "not_available",
    filt1_stats     = s$filt1_stats   %||% "not_available",
    filt2_stats     = s$filt2_stats   %||% "not_available",
    impute_stats    = s$impute_stats  %||% "not_available",
    pheno_stats     = s$pheno_stats   %||% "not_available",
    merge_stats     = s$merge_stats   %||% "not_available"
  )
}

# The state file names results per workflow (se_cv_results, mt_cv_results,
# me_cv_results, ...). These used to read `cv_results` / `gebv_results`, fields
# the app never wrote, so they always answered not_available.
tool_get_cv_results <- function() {
  s <- read_state()
  out <- list(
    se_st = s$se_cv_results, se_mt = s$mt_cv_results, me = s$me_cv_results,
    me_variance_components = s$me_cv_var_long,
    schemes = list(se_st = s$se_cv_scheme, se_mt = s$mt_cv_scheme, me = s$me_cv_scheme))
  avail <- names(Filter(Negate(is.null), out[c("se_st", "se_mt", "me")]))
  if (!length(avail)) return(list(status = "not_available"))
  c(list(status = "available", available = avail), out)
}

tool_get_gebv_predictions <- function(top_n = 20L) {
  s <- read_state()
  head_lines <- function(x) {
    if (is.null(x)) return(NULL)
    ln <- strsplit(x, "\n", fixed = TRUE)[[1]]
    paste(utils::head(ln, top_n + 1L), collapse = "\n")   # header + top_n rows
  }
  out <- list(se_st = head_lines(s$se_gebv_results), se_mt = head_lines(s$se_mt_gebv_results),
              me = head_lines(s$me_gebv_results))
  avail <- names(Filter(Negate(is.null), out))
  if (!length(avail)) return(list(status = "not_available"))
  c(list(status = "available", available = avail, top_n = top_n), out)
}

# --- Agentic layer (read-only) ---

tool_get_agent_status <- function() {
  s <- read_state()
  a <- s$agent
  if (is.null(a)) return(list(status = "not_available",
                              note = "The app has not started its AI assistant."))
  list(
    autonomy_level       = a$autonomy_level %||% "unknown",
    plan                 = a$plan,
    pending_proposals    = a$pending_proposals %||% list(),
    compute_minutes_used = a$compute_minutes_used %||% 0,
    last_step_error      = s$last_step_error
  )
}

tool_get_run_log <- function(n = 40L) {
  s <- read_state()
  log <- s$agent$run_log %||% list()
  if (length(log) > n) log <- utils::tail(log, n)
  list(entries = log, count = length(log))
}

tool_list_pipeline_steps <- function() {
  s <- read_state()
  st <- s$agent$steps
  if (is.null(st)) return(list(status = "not_available",
                               note = "Step readiness is published once the app's registry is live."))
  list(status = "available", steps = st)
}

tool_get_pipeline_parameters <- function() {
  s <- read_state()
  list(
    maf_threshold    = s$maf_threshold    %||% "not_set",
    min_not_missing  = s$min_not_missing  %||% "not_set",
    impute_method    = s$impute_method    %||% "not_set",
    cv_k             = s$cv_k             %||% "not_set",
    cv_niter         = s$cv_niter         %||% "not_set",
    gp_model         = s$gp_model         %||% "not_set",
    traits_selected  = s$traits_selected  %||% "not_set"
  )
}

# NULL-coalescing helper
`%||%` <- function(a, b) if (!is.null(a)) a else b

# Resource: plain-text status document
resource_pipeline_status <- function() {
  s <- read_state()
  lines <- c(
    "GS4PB Pipeline Status",
    paste0("Stage: ", s$current_stage %||% "unknown"),
    paste0("Updated: ", s$last_updated %||% "unknown"),
    "",
    if (!is.null(s$vcf_stats))   c("VCF Stats:", s$vcf_stats, ""),
    if (!is.null(s$filt1_stats)) c("Filter 1:",  s$filt1_stats, ""),
    if (!is.null(s$filt2_stats)) c("Filter 2:",  s$filt2_stats, ""),
    if (!is.null(s$impute_stats)) c("Imputation:", s$impute_stats, "")
  )
  paste(lines, collapse = "\n")
}

# Resource: the run log as a plain-text audit trail
resource_run_log <- function() {
  s <- read_state()
  log <- s$agent$run_log %||% list()
  if (!length(log)) return("GS4PB run log: empty")
  paste(c("GS4PB run log (most recent last)",
          vapply(log, function(e) paste0(e$at, "  ", e$kind, "  ", e$what), character(1))),
        collapse = "\n")
}

# --- Plumber-based MCP JSON-RPC 2.0 server (fallback; avoids mcpr dependency) ---

#* @apiTitle GS4PB MCP Server
#* @apiDescription MCP server for GS4PB genomic selection pipeline

#* Health check
#* @get /health
#* @serializer unboxedJSON
function() list(status = "ok", server = "gs4pb-genomic-selection")

#* MCP JSON-RPC endpoint
#* @post /mcp
#* @serializer unboxedJSON
#* @param req The request object
function(req) {
  # plumber >= 1.0 parses a JSON body before the handler runs: req$body is
  # then already a list and the raw bytes are in req$bodyRaw. Older plumber
  # handed over raw bytes in req$body. Accept both.
  body <- tryCatch({
    if (is.list(req$body) && length(req$body)) req$body
    else {
      raw <- if (!is.null(req$bodyRaw)) req$bodyRaw else req$body
      txt <- if (is.raw(raw)) rawToChar(raw) else as.character(raw)
      jsonlite::fromJSON(txt, simplifyVector = FALSE)
    }
  }, error = function(e) NULL)
  if (is.null(body)) {
    return(list(jsonrpc = "2.0", error = list(code = -32700L, message = "Parse error"), id = NULL))
  }

  id     <- body$id
  method <- body$method %||% ""
  params <- body$params %||% list()

  result <- tryCatch({
    switch(method,
      "initialize" = list(
        protocolVersion = "2024-11-05",
        capabilities    = list(tools = list(), resources = list()),
        serverInfo      = list(name = "gs4pb-genomic-selection", version = "1.0.0")
      ),
      "tools/list" = list(tools = list(
        list(name = "get_pipeline_state",      description = "Returns current stage + all QC stat strings"),
        list(name = "get_cv_results",          description = "Returns cross-validation predictive ability table"),
        list(name = "get_gebv_predictions",    description = "Returns top-N GEBV rows with reliability scores"),
        list(name = "get_pipeline_parameters", description = "Returns MAF, missing thresholds, CV params, model used"),
        list(name = "get_agent_status",        description = "Autonomy level, the current multi-step plan, proposals awaiting approval, compute minutes used"),
        list(name = "get_run_log",             description = "The session's run log: tool verdicts, proposals, plan steps, job outcomes (last n entries)",
             inputSchema = list(type = "object", properties = list(n = list(type = "integer", description = "Entries to return (default 40)")))),
        list(name = "list_pipeline_steps",     description = "Every pipeline step, whether it could run right now, and why not if blocked")
      )),
      "tools/call" = {
        tool_name <- params$name %||% ""
        tool_args <- params$arguments %||% list()
        tool_result <- switch(tool_name,
          "get_pipeline_state"      = tool_get_pipeline_state(),
          "get_cv_results"          = tool_get_cv_results(),
          "get_gebv_predictions"    = tool_get_gebv_predictions(as.integer(tool_args$top_n %||% 20L)),
          "get_pipeline_parameters" = tool_get_pipeline_parameters(),
          "get_agent_status"        = tool_get_agent_status(),
          "get_run_log"             = tool_get_run_log(as.integer(tool_args$n %||% 40L)),
          "list_pipeline_steps"     = tool_list_pipeline_steps(),
          stop(paste("Unknown tool:", tool_name))
        )
        list(content = list(list(type = "text", text = jsonlite::toJSON(tool_result, auto_unbox = TRUE, pretty = TRUE))))
      },
      "resources/list" = list(resources = list(
        list(uri = "gs4pb://pipeline/status", name = "Pipeline Status", description = "Live plain-text pipeline status", mimeType = "text/plain"),
        list(uri = "gs4pb://agent/run-log",   name = "Run Log",         description = "What the assistant and the user did this session", mimeType = "text/plain")
      )),
      "resources/read" = {
        uri <- params$uri %||% ""
        if (uri == "gs4pb://pipeline/status") {
          list(contents = list(list(uri = uri, mimeType = "text/plain", text = resource_pipeline_status())))
        } else if (uri == "gs4pb://agent/run-log") {
          list(contents = list(list(uri = uri, mimeType = "text/plain", text = resource_run_log())))
        } else {
          stop(paste("Unknown resource:", uri))
        }
      },
      stop(paste("Unknown method:", method))
    )
  }, error = function(e) {
    list(`__error__` = TRUE, code = -32603L, message = conditionMessage(e))
  })

  if (!is.null(result$`__error__`)) {
    list(jsonrpc = "2.0", error = list(code = result$code, message = result$message), id = id)
  } else {
    list(jsonrpc = "2.0", result = result, id = id)
  }
}
