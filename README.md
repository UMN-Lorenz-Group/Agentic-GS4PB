## Welcome to the Agentic GS4PB wiki!

### Agentic GS4PB adds an AI assistant to the GS4PB genomic selection pipeline — one that reads the pipeline's state, drafts the steps for the analysis you describe, and, at the autonomy level you choose, runs them and reports each result. The pipeline as in the previous version includes genotyping, phenotyping and envirotyping data, single- and multi-trait GS across single and multiple environments [(GS4PB Manuscript)](https://acsess.onlinelibrary.wiley.com/doi/10.1002/tpg2.70150).

![GS4PB_Intro](https://github.com/user-attachments/assets/6fb38883-0348-4fbc-a70f-e2130a6b148c)

**The pipeline works with no AI configuration at all.** If no model provider is
configured, the assistant reports itself unavailable and every tab behaves
exactly as it does in [GS4PB](https://github.com/UMN-Lorenz-Group/GS4PB).

## Table of Contents

| # | Section | Description |
|---|---------|-------------|
| [I](#i-running-the-application) | **Running the Application** | Build and run the container — the one supported path |
| [II](#ii-choosing-your-model-provider) | **Model Provider** | Bring your own provider, model and API key |
| [III](#iii-autonomy-levels) | **Autonomy Levels** | What the assistant may do at L0–L4 |
| [IV](#iv-guardrails) | **Guardrails** | The limits enforced in code, not asked for in prose |
| [V](#v-data-privacy) | **Data Privacy** | What leaves the app, and what does not |
| — | [**Trial Data**](#trial-data) | Download example SE and ME datasets |
| [VI](#vi-detailed-documentation) | **Detailed Documentation** | Full wiki and function reference |

---

## Recommended Method to Run the Application

### I. Running the Application

1. **Install Docker Engine**
   - Download and install the Docker engine for your operating system from [here](https://docs.docker.com/engine/install/).
   - Ensure the Docker engine is running when executing Docker commands.
   - For a quick introduction, see [Docker Desktop Introduction](https://docs.docker.com/get-started/introduction/get-docker-desktop/).

2. **Build the Image**

   The build takes roughly an hour: bWGR is compiled from source, and the image
   includes JDK 11 for rTASSEL and a Python 3.12 virtualenv for AlphaPlantImpute.
   ```bash
   docker build -t gs4pb-agentic .
   ```

3. **Set Your Configuration**

   Copy the template and fill in your provider and key. Nothing is baked into
   the image; credentials are passed at run time.
   ```bash
   cp .env.example .env
   ```

4. **Run the Container**

   a) **On Git Bash (Windows)**
   ```bash
   winpty docker run --mount type=bind,source=$HOME/Downloads/,target=/root/Results \
     --env-file .env -it -p 3838:3838 gs4pb-agentic
   ```

   b) **On Other Systems**
   ```bash
   docker run --mount type=bind,source=$HOME/Downloads/,target=/root/Results \
     --env-file .env -it -p 3838:3838 gs4pb-agentic
   ```

   Without a bind mount, copy the results out afterwards:
   ```bash
   docker cp <container_id>:/root/Results/ $HOME/Downloads/
   ```

5. **Access the Application**

   Open your browser and navigate to [http://localhost:3838/](http://localhost:3838/).

6. **Work Through the App**

   The assistant page tells you the same steps:

   | Step | Where |
   |---|---|
   | 1. Set the autonomy level | **Agentic AI Assistant** (side panel) |
   | 2. Select a workflow | **Agentic AI Assistant** (side panel) |
   | 3. Set the output directory | **Agentic AI Assistant** (side panel) |
   | 4. Upload your VCF and phenotype file | **Upload Data** |
   | 5. Describe the analysis and approve the plan | **Agentic AI Assistant** |

   The uploads are always yours to do — the file chooser belongs to the browser,
   so the assistant cannot operate it. Everything after that it can run.

> **Ports.** The app serves `3838`; set `GS4PB_APP_PORT` to change it. The image
> also exposes `8081` for a read-only view of pipeline state, but that server
> binds `127.0.0.1` and has no authentication, so the port is unused unless you
> opt in with `-e GS4PB_MCP_HOST=0.0.0.0 -p 8081:8081` on a trusted network.

---

### II. Choosing Your Model Provider

**Bring your own provider, model and key.** One variable chooses the provider;
everything else follows from it.

| Variable | Default | What it does |
|---|---|---|
| `GS4PB_CHAT_PROVIDER` | `anthropic` | The provider. It is the suffix of an [ellmer](https://ellmer.tidyverse.org) constructor, so `openai` means `ellmer::chat_openai()`. |
| `GS4PB_CHAT_MODEL` | `claude-opus-4-8` for Anthropic only | A model id, passed through verbatim. Required for every other provider. |
| *the provider's own key variable* | — | `ANTHROPIC_API_KEY`, `OPENAI_API_KEY`, `GOOGLE_API_KEY`, … Read by ellmer, exactly as that provider documents. |
| `GS4PB_CHAT_API_KEY` | unset | Optional override, if you would rather not use the conventional name. |
| `GS4PB_CHAT_BASE_URL` | unset | The endpoint. Required for `openai_compatible`. |
| `GS4PB_CHAT_CACHE` | `5m` | Prompt-cache TTL. Supported by Anthropic and Bedrock; ignored elsewhere, and the app says so. |
| `GS4PB_CHAT_TEMPERATURE`, `GS4PB_CHAT_MAX_TOKENS` | unset | Optional sampling parameters. |
| `GS4PB_CHAT_TIMEOUT_SEC` | `180` | Per-request timeout. |

`.env.example` lists every variable with a worked block per provider. In short:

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

# Any OpenAI-compatible endpoint: an institutional gateway, OpenRouter,
# a vLLM server, a self-hosted model.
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
and any setting that will have no effect. It never shows a key, a prefix of
one, or its length. Check it first if the assistant says it is unavailable.

#### What has been validated

| Provider | Validated |
|---|---|
| **Anthropic / Claude** | Everything, including full L3/L4 runs ending in a completed ME cross-validation. |
| **`gemini-4-argon` via an OpenAI-compatible gateway** | Drove the app end to end: proposed the same five-step plan Claude did and produced identical filtering, imputation and merge results (1007 × 996). Cross-validation itself was not re-run. |
| **Everything else** | Connects; unvalidated. |

---

### III. Autonomy Levels

You set the level in the app; `GS4PB_AUTONOMY_LEVEL` only chooses where a
session starts.

| Level | The assistant may |
|---|---|
| **L0** | Advise only. Read state and answer questions. |
| **L1** | Also navigate between tabs and fill in parameters. *(default)* |
| **L2** | Also propose one step at a time — each becomes a card you approve. |
| **L3** | Also propose a multi-step plan. You approve it once and the app runs every step itself, pausing at checkpoints. |
| **L4** | As L3, plus one retry of a failed step with adjusted parameters. |

At L3 and L4 the pipeline tabs move under **Troubleshooting** in the sidebar.
They remain fully available — you simply do not need them to get the work done,
only to look at what was done. No level lets the assistant upload files, and a
refusal is never something it can work around.

---

### IV. Guardrails

These enforce in code what the assistant's instructions ask for in prose. They
matter most with a model that has not been validated here.

| Variable | Default | Effect when exceeded |
|---|---|---|
| `GS4PB_CHAT_MAX_TOOL_CALLS` | `24` | Per request. Further tool calls are refused and the model is told to summarise and stop. |
| `GS4PB_CHAT_MAX_REPEAT_REFUSALS` | `3` | The same tool refused for the same reason in one request becomes terminal. |
| `GS4PB_CHAT_MAX_AUTO_TURNS` | `12` | Automatic follow-ups pause until you type something. Running plans and jobs are unaffected. |

Every refusal the model receives carries a machine-readable tag:

```
[GS4PB refused code=LEVEL_TOO_LOW retry=never]
[GS4PB pending code=PROPOSED id=P3 retry=after_approval]
[GS4PB invalid code=BAD_PARAMS_JSON retry=fix_and_retry]
```

`retry=` is the part that matters. `never` means the answer will not change.
`after_approval` means the work **succeeded** and is on screen for you — it is
delivered as a tool error, which is the one genuinely confusing thing in this
design for a model inclined to treat errors as transient. `fix_and_retry` means
the arguments were wrong and names what to change.

Every gate decision, including a tripped limit, is written to the session's run
log, which you can export from the assistant page.

> **One honest limit.** Once a cap trips, further calls are refused immediately,
> so the model's loop ends as soon as it emits text. A model that emits tool
> calls indefinitely is still bounded only by `GS4PB_CHAT_TIMEOUT_SEC`.
> Interrupting mid-request would require an abort handle ellmer does not expose.

---

### V. Data Privacy

Your uploaded files — VCF, phenotype, coordinates — **never leave the app**.

Each turn sends the configured provider: pipeline summary statistics (sample
counts, marker counts, CV accuracy and the like), your chat messages, the
assistant's own instructions and tool definitions, and, if you ask about a plot
or have one open, that plot as an image. Nothing else.

What the provider then does with it is governed by that provider's own terms.
This application makes no claim on their behalf. If your data must not leave
your network, configure a local provider (`ollama`, `vllm`, or
`openai_compatible` pointed at your own endpoint) and the privacy notice in the
app will say so.

Credentials are never baked into an image. `.dockerignore` excludes `.Renviron`,
`.env` and `.env.*` for that reason; pass them at run time.

---

### Trial Data

1. Trial data for single environmental trial can be found here:

   https://data.cyverse.org/dav-anon/iplant/home/umnlorenzgroup/SingleEnv_Trial_Data.zip

   This folder contains three files: genotypic data file in VCF format, a '.csv' file
   containing target line IDs and a phenotypic data file in '.csv' format.

2. Trial data for multi-environmental trials can be found here:

   https://data.cyverse.org/dav-anon/iplant/home/umnlorenzgroup/MultiEnv_Trial_Data.zip

   The multi-environmental trial data folder contains three files: a genotypic data file in VCF format, a phenotypic data file in '.csv' format and
   location coordinates file for retrieving enviromics (weather) data

---

### VI. Detailed Documentation

For the pipeline itself — methods, models, function reference — refer to the
GS4PB wiki:
[GS4PB Wiki Documentation](https://github.com/UMN-Lorenz-Group/GS4PB/wiki)
