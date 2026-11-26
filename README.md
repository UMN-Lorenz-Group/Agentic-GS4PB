# Agentic GS4PB

Genomic Selection for Plant Breeders, with an AI assistant that can drive the
pipeline rather than only describe it.

GS4PB is an R Shiny application for genomic prediction in plant breeding:
VCF loading and marker/taxa filtering, imputation, PCA and genomic kinship,
environmental covariates, and cross-validation and prediction for
single-environment (single- and multi-trait) and multi-environment workflows.

The agentic layer adds an assistant that reads the pipeline's state, proposes
work, and — at the autonomy levels the user chooses — runs it. **The pipeline
works with no AI configuration at all.** If no provider is configured the
assistant reports itself unavailable and nothing else changes.

---

## Quick start

```bash
docker build -t gs4pb-ai .                       # ~1 hour: bWGR from source, JDK, Python venv
cp .env.example .env                             # then edit .env
docker run --env-file .env -p 3838:3838 gs4pb-ai
```

Open <http://localhost:3838>. Results are written inside the container under
`/root/Results`; bind-mount it if you want to keep them:

```bash
docker run --env-file .env -p 3838:3838 -v "$PWD/results:/root/Results" gs4pb-ai
```

There are three Dockerfiles:

| File | Purpose |
|---|---|
| `Dockerfile` | The full build. Serves `3838`. This is the one to ship. |
| `Dockerfile.agentic` | A fast overlay that replaces only `App/` on an existing full image. Seconds to build; serves `8080`. For iterating on app code. |
| `Dockerfile.bwgr` | Builds the bWGR binary only. Not an app image. |

---

## Configuring the model provider

**Bring your own provider, model and key.** One variable chooses the provider;
everything else follows from it.

| Variable | Default | What it does |
|---|---|---|
| `GS4PB_CHAT_PROVIDER` | `anthropic` | The provider. It is the suffix of an [ellmer](https://ellmer.tidyverse.org) constructor, so `openai` means `ellmer::chat_openai()`. |
| `GS4PB_CHAT_MODEL` | `claude-opus-4-8` for Anthropic only | A model id, passed through verbatim. Required for every other provider. |
| *the provider's own key variable* | — | `ANTHROPIC_API_KEY`, `OPENAI_API_KEY`, `GOOGLE_API_KEY`, … Read by ellmer, exactly as that provider documents. |
| `GS4PB_CHAT_API_KEY` | unset | Optional override, if you would rather not use the conventional name. |
| `GS4PB_CHAT_BASE_URL` | unset | The endpoint. Required for `openai_compatible`. |
| `GS4PB_CHAT_CACHE` | `5m` | Prompt-cache TTL. Only Anthropic and Bedrock support it; ignored elsewhere, and the app says so. |
| `GS4PB_CHAT_TEMPERATURE`, `GS4PB_CHAT_MAX_TOKENS` | unset | Optional sampling parameters. |
| `GS4PB_CHAT_TIMEOUT_SEC` | `180` | Per-request timeout. |

`.env.example` lists these with a worked block per provider. A few examples:

```bash
# Anthropic — the default. Nothing but the key is needed.
ANTHROPIC_API_KEY=sk-ant-...

# OpenAI
GS4PB_CHAT_PROVIDER=openai
GS4PB_CHAT_MODEL=gpt-4o
OPENAI_API_KEY=sk-...

# Google Gemini
GS4PB_CHAT_PROVIDER=google_gemini
GS4PB_CHAT_MODEL=gemini-2.5-pro
GOOGLE_API_KEY=...

# Any OpenAI-compatible endpoint: an institutional LiteLLM gateway,
# OpenRouter, vLLM, a self-hosted model.
GS4PB_CHAT_PROVIDER=openai_compatible
GS4PB_CHAT_MODEL=gemini-4-argon
GS4PB_CHAT_BASE_URL=https://api.aigateway.example.edu
GS4PB_CHAT_API_KEY=...

# A model on your own machine. No key, and nothing leaves your network.
GS4PB_CHAT_PROVIDER=ollama
GS4PB_CHAT_MODEL=llama3.1
GS4PB_CHAT_BASE_URL=http://host.docker.internal:11434
```

The **Assistant Model** panel on the assistant page reports the provider,
model, endpoint, which credential variable was read and whether it was found,
and any setting that will have no effect. It never displays a key, a prefix of
one, or its length. Check it first if the assistant says it is unavailable.

### Which providers work in the shipped image

Every provider your installed ellmer exports is reachable — 22 in ellmer 0.4.1.
Two of them need an R package that is **not** in `renv.lock` and so is not in
the image:

| Provider | Also needs |
|---|---|
| `aws_bedrock` | `paws.common` |
| `google_vertex` | `gargle` (for application-default credentials) |

Install those yourself if you need them. Providers that authenticate through an
SDK or credential chain rather than a single key (`databricks`, `snowflake`,
`aws_bedrock`, `google_vertex`) are not checked for a key at startup; a
credential problem surfaces on the first request instead.

### Tool-schema dialects

Four of the agent's tools take an open-ended parameter bag, because the
parameter set belongs to a pipeline step and is resolved at runtime while a
tool schema is fixed at registration. **ellmer 0.4.1 cannot serialise that for
the OpenAI schema** — it aborts with ``.additional_properties` not supported
for OpenAI.` before any request is sent, so *every* tool call fails.

The app detects this per provider and sends the same bag as a JSON string
instead. It is probed, not guessed from a provider name, and costs nothing.
`GS4PB_CHAT_PARAM_STYLE` forces `object` or `json` if you need to; the default
`auto` is right in every case we know of.

### What has actually been validated

| | Validated |
|---|---|
| **Anthropic / Claude** | Everything, including full L3/L4 pipeline runs ending in a completed ME cross-validation. |
| **`gemini-4-argon` via an OpenAI-compatible gateway** | The tool-calling contract, measured 2026-11-26: 19 tool calls across L1/L2/L3, a correct single proposal at L2, a well-formed 2-step plan at L3, and **no retry of any refusal**. Not yet a full pipeline run. |
| **Everything else** | Connects; unvalidated. |

The autonomy ladder depends on the model honouring a contract — stop when a
call is refused, wait rather than retry when work goes to the user for
approval, emit a well-formed plan. The guardrails below exist so that a model
which breaks that contract fails visibly instead of looping.

---

## Autonomy levels

The user sets the level in the app; `GS4PB_AUTONOMY_LEVEL` only chooses where a
session starts.

| Level | The assistant may |
|---|---|
| **L0** | Advise only. Read state and answer questions. |
| **L1** | Also navigate between tabs and fill in parameters. *(default)* |
| **L2** | Also propose one step at a time — each becomes a card the user approves. |
| **L3** | Also propose a multi-step plan. The user approves the plan once and the app runs every step itself. |
| **L4** | As L3, plus one retry of a failed step with adjusted parameters. |

No level lets the assistant upload files, and a refusal is never something it
can work around. Loading a VCF or a phenotype file is always the user's action.

---

## Guardrails

These enforce in R what the system prompt asks for in prose. They matter most
with a model that has not been validated here.

| Variable | Default | Effect when exceeded |
|---|---|---|
| `GS4PB_CHAT_MAX_TOOL_CALLS` | `24` | Per request. Further tool calls are refused with `TOOL_BUDGET_EXCEEDED` and the model is told to summarise and stop. |
| `GS4PB_CHAT_MAX_REPEAT_REFUSALS` | `3` | Same tool refused for the same reason in one request → `REFUSAL_LOOP`, terminal. |
| `GS4PB_CHAT_MAX_AUTO_TURNS` | `12` | App-generated follow-ups in a row. Beyond it, automatic follow-ups pause until the user types something. Running plans and jobs are unaffected. |

Every refusal the model receives carries a machine-readable tag:

```
[GS4PB refused code=LEVEL_TOO_LOW retry=never]
[GS4PB pending code=PROPOSED id=P3 retry=after_approval]
[GS4PB invalid code=TOOL_BUDGET_EXCEEDED retry=fix_and_retry]
```

`retry=` is the part that matters. `never` means the answer will not change.
`after_approval` means the work **succeeded** and is on screen for a human —
delivered as a tool error, which is the one genuinely confusing thing in this
design for a model inclined to treat errors as transient. `fix_and_retry` means
the arguments were wrong and name what to change.

Every gate decision, cap included, is written to the session's run log, which
the user can export.

**One honest limit**: once a cap trips, further tool calls are refused
immediately, so the model's loop ends as soon as it emits text. A model that
emits tool calls indefinitely is still bounded only by
`GS4PB_CHAT_TIMEOUT_SEC`. Interrupting mid-request would need an abort handle
ellmer 0.4.1 does not expose.

---

## Data privacy

Uploaded files — VCF, phenotype, coordinates — **never leave the app**. Each
turn sends the configured provider: pipeline summary statistics (sample counts,
marker counts, CV accuracy and the like), the chat messages, the assistant's
own instructions and tool definitions, and, if the user asks about a plot or
has one open, that plot as an image. Nothing else.

What the provider then does with it is governed by that provider's terms. This
application makes no claim on their behalf. If data must not leave your
network, configure a local provider (`ollama`, `vllm`, or `openai_compatible`
pointed at your own endpoint) and the privacy notice in the app will say so.

Credentials are never baked into an image. `.dockerignore` excludes
`.Renviron`, `.env` and `.Env` for that reason; pass them at run time.

---

## Ports

| Port | What |
|---|---|
| `3838` | The app, in the full image. `GS4PB_APP_PORT` overrides it. |
| `8080` | The app, in the `Dockerfile.agentic` overlay — a historical difference, not a design choice. Same variable overrides it. |
| `8081` | The MCP server: a read-only view of pipeline state. It binds `127.0.0.1` and is therefore **unused by default** even though the port is exposed. It has no authentication, so only publish it on a trusted network: `-e GS4PB_MCP_HOST=0.0.0.0 -p 8081:8081`. |

---

## HPC (Singularity / Apptainer)

Use `--writable-tmpfs`, or the `callr` child processes the pipeline relies on
will fail. Environment variables cross the boundary with an `APPTAINERENV_`
prefix:

```bash
export APPTAINERENV_ANTHROPIC_API_KEY=sk-ant-...
export APPTAINERENV_XDG_CACHE_HOME=/root/.cache
```

A compute node with no outbound internet runs the pipeline normally; only the
assistant is unavailable, and the Assistant Model panel says which endpoint
could not be reached.

---

## Development

```bash
cd App
Rscript tests/run_tests.R                      # fast unit suite
GS4PB_FULL_TESTS=true Rscript tests/run_tests.R  # plus integration (~10-15 min)
```

The suite runs with no network and no API key. `App/harness_agent.R` is a
separate manual harness that *does* make real API calls, for exercising the
tool round trip against a live model.

`ellmer` is pinned to 0.4.1 and `shinychat` to 0.3.0, enforced by a `stopifnot`
in the Dockerfile. The tool gate's behaviour depends on `on_tool_request`
firing before the tool function runs, which was verified against that version.

Layout of the AI module:

| File | Purpose |
|---|---|
| `ai_module/provider.R` | Provider, model, credential and endpoint resolution. The only file that names a provider. |
| `ai_module/action_registry.R` | The 18 pipeline steps, their parameters and preconditions. |
| `ai_module/autonomy.R` | The governor: level × action class → allow / confirm / deny. |
| `ai_module/agent_tools.R` | The 12 tools, the gate, and the guardrails. |
| `ai_module/plans.R`, `plan_runner.R` | Multi-step plans and their execution. |
| `ai_module/approvals.R` | L2 proposal cards. |
| `ai_module/chat_module.R` | The chat UI and the request queue. |
| `ai_module/system_prompt.R` | The genomic-selection domain prompt. |
| `mcp_server/` | The read-only state server on 8081. |
