# GS4PB — Claude Code Instructions

## Project Overview
GS4PB (Genomic Selection for Plant Breeders) is an R Shiny app for genomic prediction
in plant breeding. It supports Single-Environment (SE) and Multi-Environment (ME)
workflows, multi-trait models (BGLR/sommer), and an AI chat assistant (ai-integration branch).

---

## Repository Layout

| Path | Purpose |
|------|---------|
| `App/` | Main app — master branch (pipeline only, no AI) |
| `App/app.R` | Shiny UI + server |
| `App/GS_Pipeline_Jan_2026_FnsApp.R` | All pipeline functions |
| `App/ai_module/` | AI module (ai-integration branch only) |
| `App/mcp_server/` | MCP server (ai-integration branch only) |
| `Dockerfile` | Base pipeline Docker image |
| `.claude/worktrees/determined-hertz/App/` | Branch: `claude/determined-hertz` — updated pipeline |
| `.claude/worktrees/ai-integration/App/` | Branch: `feature/ai-mcp-integration` — AI chat on top of pipeline |

**Rule: Pipeline-only changes go to master `App/`. AI module changes go to the `ai-integration` worktree.**

---

## Branching Rules

- **Master branch `App/`** — pipeline features (CV, GP, filters, imputation, UI). No AI module files here.
- **`ai-integration` worktree** — all AI/chat changes. Already contains the full pipeline from `determined-hertz` merged in.
- After making pipeline changes to master, propagate to `ai-integration` by re-applying or merging.
- Do NOT modify `summarize_MT_Fits` Multitrait calls (lines ~2632-2643 in `GS_Pipeline_Jan_2026_FnsApp.R`) — out of scope.

---

## Workflow / Naming Conventions

| Label | Meaning | Key reactiveVals / stages |
|-------|---------|--------------------------|
| `SE:ST` | Single-Environment / Single-Trait | `se_cv_results`, `se_gebv_results`, stage `gebv_done` |
| `SE:MT` | Single-Environment / Multi-Trait | `mt_cv_results`, `se_mt_gebv_results`, stage `se_mt_gebv_done` |
| `ME` | Multi-Environment | `me_cv_results`, `me_gebv_results`, stage `me_gebv_done` |

---

## Key Architectural Rules

### validate() vs req() with promises
- **Never use `validate(need(...))` inside reactive expressions that feed async pipelines.**
- `validate()` adds `"shiny.output.error"` class → promises intercepts and re-raises as real error.
- Use `req(FALSE)` instead — it has only `"shiny.silent.error"` and propagates cleanly.
- Applies to: `PhenoSE`, `PhenoME`, `TargetTab`, `buildLib`, `LocCoords`, `founder`.

### VCF Loading (async pattern)
- Step 1 (sync, main process): `getTasObj` + `getGenoTas_to_DF` → stored in `genoTasObj` reactiveVal.
- Step 2 (async, worker): only `getGenoQCStats(dfmt)` offloaded — pure-R on DF, no Java refs.
- Never move Java-dependent calls (rTASSEL) into async workers.

### callr::r_bg background processes
- All long-running pipeline steps use `callr::r_bg` with explicit `args = list(...)`.
- Functions passed via args (e.g. `getMTCVR`) must be self-contained — no closure over session vars.
- doParallel inside workers: use `makeCluster` → `registerDoParallel(cl)` → `on.exit(stopCluster(cl))`.

### Pheno naming
- SE phenotype reactive is `PhenoSE` (renamed from `Pheno` in 2026-03-14 session).
- ME phenotype reactive is `PhenoME` — do not rename.

### shinychat / streaming
- Use `chat_async` (non-streaming) not `stream_async` — shinychat streaming bug:
  `if (chunk$delta$type == "citations_delta")` crashes when `chunk$delta` is NULL.
- When shinychat is updated from `posit-dev/shinychat`, can revert to `stream_async`.

### chat_module.R message helpers
- `append_msg(turn)` — uses `shiny-chat-append-message`. For sync observers and replay. Works on empty widget.
- `fill_placeholder(turn)` — uses `shiny-chat-append-message-chunk`. Only for async send_message callback.
- All shortcut buttons → `shinychat::update_chat_user_input("chat", value=..., submit=TRUE)` so browser creates placeholder first.

---

## Docker

### Base pipeline image (master branch)
- Dockerfile at repo root.
- Port: `8080`.
- **Does NOT use `renv::restore()`.** The Dockerfile calls `renv::deactivate()` and installs the
  latest R 4.5.x-compatible CRAN versions of the lockfile's package *names* (`Dockerfile:46-61`).
  Compiled/GitHub/binary deps are handled specially: bWGR + ps/processx/callr from prebuilt
  binaries (`bWGR_compiled.tar.gz`, `missing_pkgs.tar.gz`), rTASSEL/EnvRtype from GitHub, Bioc via
  `BiocManager`, and an R 4.5.x C-API shim for the removed `Calloc/Realloc/Free` macros.

### AI version image (ai-integration worktree)
- Dockerfile at `.claude/worktrees/ai-integration/Dockerfile`.
- Port: `8080` (app) + `8081` (MCP server).
- **Pre-build step required**: copy AlphaPlantImpute wheel into `App/` before building:
  ```
  cp .../AlphaPlantImpute2/alphaplantimpute2-1.5.3-py3-none-any.whl App/
  ```
- Python 3.12 venv at `renv/python/virtualenvs/renv-python-3.12` (exact path reticulate expects).
- `ANTHROPIC_API_KEY` is **never baked into the image** — always passed at runtime:
  ```
  docker run -e ANTHROPIC_API_KEY=sk-ant-... -p 8080:8080 gs4pb-ai:latest
  ```
- Push target: `umnlorenzgroup/gs4pb:ai-latest`
- CyVerse Harbor: `harbor.cyverse.org/vice/gs4pbcyv:ai-1.0.0`

### Singularity (HPC)
- Must use `--writable-tmpfs` or callr child processes fail.
- Set `APPTAINERENV_ANTHROPIC_API_KEY` for AI version.
- Working singularity command pattern documented in `GS4PB_Docker_CyV.txt`.

---

## Pipeline Functions — Do Not Touch

- `summarize_MT_Fits` in `GS_Pipeline_Jan_2026_FnsApp.R` (~line 2034): contains bare `Multitrait()` calls at lines ~2632-2643 — **intentionally not updated**, out of scope.

---

## AI Module (ai-integration only)

### Files
| File | Purpose |
|------|---------|
| `ai_module/pipeline_state.R` | `makePipelineState()` + `writePipelineStateJSON()` |
| `ai_module/system_prompt.R` | `gs4pb_system_prompt()` — expert GS assistant instructions |
| `ai_module/context_builder.R` | Builds context string from `ps$` state for each chat turn |
| `ai_module/chat_module.R` | Shiny module UI + server for full-page and floating chat |
| `mcp_server/mcp_server.R` | Plumber API exposing pipeline state JSON |
| `mcp_server/start_mcp.R` | Launched via `callr::r_bg`, port 8081 |

### Pipeline state fields (`ps$`)
`current_stage`, `workflow_selected`, `output_dir`, `vcf_stats`, `filt1_stats`, `filt2_stats`,
`impute_stats`, `se_merge_stats`, `se_cv_results`, `se_gebv_results`, `me_merge_stats`,
`me_cv_results`, `me_cv_var_long`, `me_gebv_results`, `mt_cv_results`, `mt_cv_scheme`,
`se_mt_gebv_results`, `maf_threshold`, `min_not_missing`, `impute_method`, `cv_k`, `cv_niter`,
`gp_model`, `se_cv_scheme`, `me_cv_scheme`, `traits_selected`, `last_updated`

### Model used
Runtime-configurable via the `GS4PB_CHAT_MODEL` env var (set in `.Renviron` for local dev, or
`-e GS4PB_CHAT_MODEL=...` for Docker). Default is `claude-opus-4-8`:
`model = Sys.getenv("GS4PB_CHAT_MODEL", unset = "claude-opus-4-8")` in `ai_module/chat_module.R`.
No code change or rebuild needed to swap models.

---

## renv

- renv.lock includes: ellmer, shinychat, plumber, callr, promises, future, reticulate (**267 packages total**; the older "204" count is stale).
- Python virtualenv (local dev): Windows junction from worktree `renv/python/virtualenvs` → main App's virtualenvs.
- Docker: venv created fresh in Dockerfile at the correct path.

---

## Notifications Style
- `.shiny-notification` CSS: `color: darkgreen !important; font-size: 125%`
- Notification sequence per step: "Loading X..." → "X loaded" → "Computing stats..." → "Stats ready"
