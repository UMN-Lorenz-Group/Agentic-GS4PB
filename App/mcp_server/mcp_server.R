# mcp_server.R — MCP server for GS4PB pipeline state (HTTP+SSE via plumber fallback)
# Provides 4 tools and 1 resource readable by Claude Desktop or any MCP client.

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

tool_get_cv_results <- function() {
  s <- read_state()
  if (is.null(s$cv_results)) return(list(status = "not_available"))
  list(status = "available", cv_results = s$cv_results)
}

tool_get_gebv_predictions <- function(top_n = 20L) {
  s <- read_state()
  if (is.null(s$gebv_results)) return(list(status = "not_available"))
  gebv <- s$gebv_results
  list(status = "available", top_n = top_n, gebv_predictions = gebv)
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

# --- Plumber-based MCP JSON-RPC 2.0 server (fallback; avoids mcpr dependency) ---

#* @apiTitle GS4PB MCP Server
#* @apiDescription MCP server for GS4PB genomic selection pipeline

#* Health check
#* @get /health
function() list(status = "ok", server = "gs4pb-genomic-selection")

#* MCP JSON-RPC endpoint
#* @post /mcp
#* @param req The request object
function(req) {
  body <- tryCatch(
    jsonlite::fromJSON(rawToChar(req$body), simplifyVector = FALSE),
    error = function(e) NULL
  )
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
        list(name = "get_pipeline_parameters", description = "Returns MAF, missing thresholds, CV params, model used")
      )),
      "tools/call" = {
        tool_name <- params$name %||% ""
        tool_args <- params$arguments %||% list()
        tool_result <- switch(tool_name,
          "get_pipeline_state"      = tool_get_pipeline_state(),
          "get_cv_results"          = tool_get_cv_results(),
          "get_gebv_predictions"    = tool_get_gebv_predictions(as.integer(tool_args$top_n %||% 20L)),
          "get_pipeline_parameters" = tool_get_pipeline_parameters(),
          stop(paste("Unknown tool:", tool_name))
        )
        list(content = list(list(type = "text", text = jsonlite::toJSON(tool_result, auto_unbox = TRUE, pretty = TRUE))))
      },
      "resources/list" = list(resources = list(
        list(uri = "gs4pb://pipeline/status", name = "Pipeline Status", description = "Live plain-text pipeline status", mimeType = "text/plain")
      )),
      "resources/read" = {
        uri <- params$uri %||% ""
        if (uri == "gs4pb://pipeline/status") {
          list(contents = list(list(uri = uri, mimeType = "text/plain", text = resource_pipeline_status())))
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
