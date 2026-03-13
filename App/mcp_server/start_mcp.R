# start_mcp.R — MCP server launcher; called by callr::r_bg from app.R

library(plumber)

# The state JSON path is passed via environment variable from app.R
state_json <- Sys.getenv("GS4PB_STATE_JSON", unset = "")
if (!nchar(state_json)) stop("GS4PB_STATE_JSON environment variable not set")

script_dir <- dirname(sys.frame(1)$ofile)
if (!nchar(script_dir)) script_dir <- "."

pr <- plumber::plumb(file.path(script_dir, "mcp_server.R"))
pr$run(host = "127.0.0.1", port = 8081L, quiet = TRUE)
