# start_mcp.R — MCP server launcher; called by callr::r_bg from app.R

library(plumber)

# The state JSON path is passed via environment variable from app.R
state_json <- Sys.getenv("GS4PB_STATE_JSON", unset = "")
if (!nchar(state_json)) stop("GS4PB_STATE_JSON environment variable not set")

# Where mcp_server.R lives. app.R passes it explicitly (GS4PB_MCP_DIR): inside
# a callr child `sys.frame(1)$ofile` is NULL — the frame belongs to callr's
# wrapper, not to source() — so the previous dirname() call errored and the
# server died on every app start without anything visible in the app.
script_dir <- Sys.getenv("GS4PB_MCP_DIR", unset = "")
if (!nzchar(script_dir)) {
  script_dir <- tryCatch(dirname(normalizePath(sys.frame(1)$ofile)), error = function(e) "")
}
if (!nzchar(script_dir) || !file.exists(file.path(script_dir, "mcp_server.R"))) {
  for (cand in c("mcp_server", ".", file.path(getwd(), "mcp_server")))
    if (file.exists(file.path(cand, "mcp_server.R"))) { script_dir <- cand; break }
}
if (!file.exists(file.path(script_dir, "mcp_server.R")))
  stop("mcp_server.R not found; set GS4PB_MCP_DIR")

# 127.0.0.1 by default: the state is the user's data summary. In a container
# the port is only useful if published, so set GS4PB_MCP_HOST=0.0.0.0 there.
host <- Sys.getenv("GS4PB_MCP_HOST", unset = "127.0.0.1")
port <- as.integer(Sys.getenv("GS4PB_MCP_PORT", unset = "8081"))

pr <- plumber::plumb(file.path(script_dir, "mcp_server.R"))
pr$run(host = host, port = port, quiet = TRUE)
