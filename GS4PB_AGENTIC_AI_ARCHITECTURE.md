# GS4PB Agentic AI — Architecture, Rationale and Current Features

**Status:** merged to `master` (commit `63806c8`), verified end-to-end on real data in Docker.
**Document date:** 2026-10-30
**Audience:** collaborators, reviewers, breeding programmes evaluating the system, and anyone
considering a similar design for their own analysis platform.

---

## 1. What this is

GS4PB is an R Shiny application for genomic prediction in plant breeding, supporting
single-environment single-trait (SE:ST), single-environment multi-trait (SE:MT) and
multi-environment (ME) workflows over rrBLUP, BayesB, Bayes LASSO, BGLR multi-trait and BGGE
multi-environment models.

The **agentic layer** adds an AI assistant that can *operate* the pipeline, not merely describe
it — under an explicit, user-selected autonomy level. The assistant can read pipeline state,
navigate the interface, fill in parameters, propose individual steps for approval, draft
multi-step plans, and — once a plan is approved — run that plan unattended, pausing at
checkpoints the plan declares and halting on anything it did not expect.

The design question that shaped everything below is not *can an LLM drive a genomics pipeline*
— it demonstrably can — but **what has to be true for a breeder to let it, and to trust what
comes out.** The answer this system implements is that the model is never the thing that
guarantees correctness. Every action the assistant can take is declared in advance as a
contract, checked by a permission layer the model cannot reach around, executed by the
application's own code, and recorded.

### At a glance

| | |
|---|---|
| **Autonomy levels** | 5 (L0 advise-only → L4 autonomous with recovery), user-selectable at any time, default L1 |
| **Pipeline steps under contract** | 17, of which 11 are executable by the assistant |
| **Action classes** | 10, each with its own permission per level |
| **Agent tools** | 12 (5 read, 1 navigate, 1 prefill, 1 run, 4 plan/retry) |
| **Hard stops** | 5 actions denied at every level, including L4 |
| **Budget ceilings** | concurrent heavy jobs, total compute minutes, wall-clock deadline |
| **Read-only external interface** | MCP server, 7 tools + 2 resources (JSON-RPC 2.0 over HTTP) |
| **Audit** | session run log, 23 event kinds, exportable as Markdown |
| **Implementation** | ~5,500 lines across 12 modules, Shiny-free and unit-testable where it matters |

---

## 2. Why: the problems this solves

### 2.1 The guards were silent

The pipeline's own safety checks failed quietly. A false `checkMEData()` wrote its complaint
into a temporary file via `sink()` — no notification, no state change, nothing in the interface.
From any caller's point of view that was indistinguishable from a step that ran successfully and
happened to produce nothing. A user could sit through a "finished" merge and only discover much
later that no merge had occurred.

This is the single most important motivation, and it predates the AI work. Any agent built on
top of a pipeline whose failures are invisible will confidently report success. The registry's
preconditions exist first and foremost to turn every refusal into a structured
`{code, reason, fix}` triple — a machine-readable reason and a concrete remedy — rather than a
silence.

### 2.2 The work is long, and the interface cannot wait

A real multi-environment cross-validation on a modest dataset (1,183 genotypes × 494 markers,
k=2, 2 replicates, three BGGE models at 10,000 MCMC iterations) takes **52 minutes**. Genomic
prediction on the same data takes **26 minutes**. A conversational assistant that blocks for an
hour is useless, and one that fires off such a job without being asked is worse than useless.

Everything heavy therefore runs as a `callr` background process under a job manager with
tickets, and the assistant's ability to start one is governed by cost: the step's expected
minutes are checked against a session budget and, on HPC, against the scheduler's wall-clock
deadline *before* the job is permitted.

### 2.3 The users are breeders, not programmers

GS4PB's users are plant breeders and quantitative geneticists. They know what CV2 means and why
a predictive ability of 0.59 is respectable for yield; they are not necessarily able to debug an
R traceback, and should not have to. The assistant's value is in closing that gap — but the gap
is also exactly why free-form code generation is the wrong tool. A user who cannot read the
generated script cannot audit it, and an assistant that writes its own analysis code transfers
responsibility to the person least able to check it.

### 2.4 Trust has to be structural, not promised

"The model has been instructed not to do that" is not a safety property. An autonomy level that
the model could talk its way past would be theatre. The enforcement point was therefore chosen
to make denied actions *unreachable*: the governor runs in ellmer's `on_tool_request()` callback,
which fires **before** the tool function is invoked. A refused call never executes. The model
learns about the refusal the same way it learns about any tool error — as a result it must
explain to the user — and there is no code path from a refused request to a running job.

---

## 3. Design principles

| Principle | What it means here | Why |
|---|---|---|
| **Declare, don't generate** | Every action is a pre-written contract in a registry. The assistant chooses *which* step and *with what parameters*; it never writes the code that runs. | The analysis code is the part a breeder cannot audit. Keeping it fixed and reviewed moves correctness out of the model and into the application. |
| **Permission before validity** | The governor asks "is this permitted at this autonomy level?" The registry separately asks "is this valid right now?" Two different questions, two different layers, in that order. | A permission failure and a precondition failure need different messages and different remedies. Conflating them produces refusals that tell the user nothing actionable. |
| **Freeze what was approved** | Parameters are resolved (override → on-screen value → default) and *frozen into* the proposal or plan at approval time. | What the user approved is what runs, even if they change a widget while a job is queued. Nothing is re-read from the interface at dispatch. |
| **Halt, do not improvise** | The plan runner stops on any unexpected verdict or failure. At L4 it may retry a failed step **once**, with adjusted parameters, and only then. | Repair loops are where agentic systems cause real damage: a fix that clears an error while leaving invalid data in place lets every later step run on bad input. |
| **Record everything** | Every tool verdict, proposal, approval, decline, dispatch, job outcome, checkpoint and halt goes into a session run log with its parameters. | "What just ran, with what settings, and who authorised it" must be answerable without scrolling a chat transcript. |
| **Read-only outward** | The external MCP interface exposes state and never starts anything. A test asserts that no MCP handler calls `run_step`, `jm_submit`, `propose_plan` or `pr_start`. | An interface another program can drive is an interface that can be driven without a user present. |
| **Degrade, don't fail** | The pipeline runs normally with no API key, no network, or the assistant disabled. The agentic layer is additive. | Field and HPC deployments cannot depend on reaching an external API. |

---

## 4. Architecture

### 4.1 Layers

```
┌───────────────────────────────────────────────────────────────────────────┐
│  Shiny UI — pipeline tabs │ AI Assistant tab │ floating chat widget       │
│                           │ autonomy selector │ approval cards │ run log  │
└───────────────────────────────────────────────────────────────────────────┘
                  │                                      ▲
      user question / approval click                      │ cards, events, status
                  ▼                                      │
┌───────────────────────────────────────────────────────────────────────────┐
│  chat_module.R — one ellmer client, serial dispatch queue, event          │
│                  coalescing, two-tier model routing, approval/plan cards  │
└───────────────────────────────────────────────────────────────────────────┘
                  │ tool request
                  ▼
╔═══════════════════════════════════════════════════════════════════════════╗
║  autonomy.R — THE GOVERNOR  (ellmer on_tool_request, pre-invocation)      ║
║  hard stops → level × class matrix → budget → deadline                    ║
║  verdict: auto │ confirm │ deny                                           ║
╚═══════════════════════════════════════════════════════════════════════════╝
         │ auto              │ confirm                │ deny
         ▼                   ▼                        ▼
┌─────────────────┐  ┌──────────────────┐   tool_reject() — the model is told
│  agent_tools.R  │  │  approvals.R     │   why, in the user's terms, and
│  12 tools       │  │  proposal card   │   explains it rather than retrying
└─────────────────┘  │  → user clicks   │
         │           └──────────────────┘
         ▼                   │
┌───────────────────────────────────────────────────────────────────────────┐
│  action_registry.R — 17 step contracts                                    │
│  params (+ real Shiny input ids) │ preconditions {code, reason, fix}      │
│  class │ cost_minutes │ executor │ on_result                              │
└───────────────────────────────────────────────────────────────────────────┘
         │                                   ▲
         ▼                                   │ settle hook
┌─────────────────────────┐      ┌───────────────────────────────────────────┐
│  plans.R + plan_runner  │◄────►│  job_manager.R — callr::r_bg, tickets,    │
│  L3 plan, L4 retry      │      │  real cancel, completion-once, polling    │
└─────────────────────────┘      └───────────────────────────────────────────┘
         │                                   │
         ▼                                   ▼
┌───────────────────────────────────────────────────────────────────────────┐
│  run_log.R (audit) │ pipeline_state.R (ps$ + state JSON)                  │
└───────────────────────────────────────────────────────────────────────────┘
                                             │
                                             ▼
                        ┌──────────────────────────────────────┐
                        │  mcp_server/ — read-only, JSON-RPC   │
                        │  7 tools + 2 resources, port 8081    │
                        └──────────────────────────────────────┘
```

### 4.2 Action registry — the step contract

`ai_module/action_registry.R` (874 lines) holds one declaration per pipeline step. Each
declaration is consumed four ways from a single source of truth:

1. runtime parameter validation,
2. machine-readable precondition failures,
3. interface prefill — every parameter knows its real Shiny input id,
4. the ellmer tool schema the model sees.

A step contract carries:

| Field | Purpose |
|---|---|
| `id`, `title` | identity and the human-readable name used in cards and the log |
| `class` | one of the 10 action classes; drives the autonomy decision |
| `tab` | the Shiny tab this step lives on, so a refusal can send the user there |
| `params` | typed specifications (`integer`, `number`, `boolean`, `string`, `enum`) with description, default, range and the **real** Shiny `input_id` |
| `preconditions` | ordered checks, each returning `{code, reason, fix}` on failure |
| `cost_minutes` | expected runtime, used by the budget and deadline ceilings |
| `agent_runnable` | whether the assistant may ever start it |
| `run` | the executor, supplied by the application at startup |
| `on_result` | how the result updates pipeline state |

Two details that matter in practice. First, `input_id` may be a *function* of the parameters
resolved so far, because some widgets depend on another parameter — ME cross-validation swaps to
a different set of widgets when the scheme is leave-one-factor-out. Second, the whole file is
free of any Shiny dependency: everything it needs from the running application arrives through a
`ctx` of accessor functions, so all 17 contracts, every precondition and the full parameter
resolver are unit-testable without a session.

**Parameter resolution precedence** is `override → on-screen value → declared default`.
Resolution happens once, at proposal or plan-validation time, and the result is frozen.

**Precondition codes currently declared:** `NO_FILE`, `NO_SE_TRAITS`, `NO_ME_TRAITS`,
`NO_MASK_FACTOR`, `NO_MASK_LEVEL`, `NO_LOFO_FACTOR`, `NO_ENV_KERNEL`, `K_TOO_LARGE_IDS`,
`K_TOO_LARGE_ENVS`, `PARAMS_ON_SCREEN_ONLY`, `API_MANUAL`.
**Validation codes:** `UNKNOWN_STEP`, `UNKNOWN_PARAM`, `MISSING_PARAM`, `BAD_PARAM`.

`PARAMS_ON_SCREEN_ONLY` and `API_MANUAL` deserve a note, because they encode policy rather than
feasibility. The first refuses an override that differs from what the tab currently shows, for
steps where silently running something other than what the user is looking at would be
misleading. The second blocks the assistant from driving AlphaPlantImpute, which has enough
destructive failure modes — it can overwrite observed genotypes when a flag is wrong — that it
stays manual by design.

### 4.3 The autonomy governor

`ai_module/autonomy.R` (265 lines). Table-driven, pure, and Shiny-free, so every
level × class combination is directly testable.

**The five levels:**

| Level | Label | What it means to the user |
|---|---|---|
| **L0** | Advise only | Answers questions and suggests next steps. Cannot change anything. |
| **L1** | Navigate and prefill | Can move you to the right tab and fill in parameters, but never starts a run. *(default)* |
| **L2** | Propose and confirm each action | Proposes each action with its resolved parameters; nothing runs until you approve it. |
| **L3** | Approve a plan, then run it | Drafts a multi-step plan. You approve once, then it runs the plan, pausing at checkpoints and halting on anything unexpected. |
| **L4** | Autonomous with recovery | As L3, and may retry a failed step with adjusted parameters within its budget. |

**The permission matrix.** Rows are levels, columns are action classes. `auto` runs now,
`confirm` shows the user a card and waits, `deny` refuses, and `auto_in_plan` means automatic
while executing a plan the user already approved and `confirm` otherwise.

| | read | navigate | prefill | compute_cheap | compute_heavy | external | destructive | plan | plan_control | retry |
|---|---|---|---|---|---|---|---|---|---|---|
| **L0** | auto | deny | deny | deny | deny | deny | deny | deny | deny | deny |
| **L1** | auto | auto | auto | deny | deny | deny | deny | deny | deny | deny |
| **L2** | auto | auto | auto | confirm | confirm | confirm | deny | deny | deny | deny |
| **L3** | auto | auto | auto | auto | auto_in_plan | confirm | deny | confirm | auto | deny |
| **L4** | auto | auto | auto | auto | auto_in_plan | confirm | deny | confirm | auto | auto |

Several of these cells are deliberate and worth stating explicitly:

- **`compute_heavy` is never plain `auto`.** A 45-minute job started outside an approved plan
  always warrants a prompt. That is the difference between an assistant following a plan you
  signed off on and one that decided to spend 45 minutes on its own initiative.
- **`plan` is always `confirm`, even at L4.** The single approval that lets a plan's heavy steps
  run unattended is precisely what the user is being asked for; it cannot itself be automatic.
- **`plan_control` (cancel, inspect) is `auto` from L3.** Stopping a plan must never require a
  card.
- **`external` stays `confirm` at every level that permits it.** Fetching NASA POWER covariates
  leaves the machine; that decision stays with the user.
- **`destructive` is `deny` everywhere** — and is additionally covered by the hard stops below.
- **`retry` exists only at L4.** It is the only thing that distinguishes L4 from L3.

**Hard stops** are denied at every level including L4. These are not policy knobs; raising the
autonomy level must never make one reachable:

| Code | What it prevents |
|---|---|
| `CHANGE_OUTPUT_DIR` | relocating results out from under the user |
| `DELETE_RESULTS` | deleting or overwriting existing result files |
| `EXPORT_OUTSIDE_DIR` | writing anywhere but the chosen output directory |
| `SEND_USER_DATA` | transmitting genotype or phenotype data anywhere |
| `UNREGISTERED_ACTION` | anything with no contract in the registry |

**Budget ceilings** — three independent limits, checked in order after the matrix:

| Ceiling | Default | Refusal code |
|---|---|---|
| Concurrent heavy jobs | 2 | `TOO_MANY_JOBS` |
| Total compute minutes per session | 240 (`GS4PB_COMPUTE_BUDGET_MIN`) | `BUDGET_EXCEEDED` |
| Wall-clock deadline | none | `DEADLINE_PASSED`, `DEADLINE_TOO_CLOSE` |

The deadline is the ceiling HPC forces on us: a Singularity job under a scheduler has a
wall-clock limit, and an agent that starts a 45-minute run five minutes before the allocation is
killed has produced nothing but waste. Note that budgets are checked for `confirm` verdicts too
— otherwise the user approves something that is refused a moment later, which is worse than
refusing up front. The governor **refuses; it never kills** a job already running.

`user_id` and `token_budget` are recorded and reported but not enforced. They are the hooks
multi-user deployment needs, present now so that enforcement is a configuration change rather
than a refactor.

Every refusal carries a `fix`. `LEVEL_TOO_LOW` names the lowest level at which the class is
permitted, so the message is "raise autonomy to L2 or higher to allow this" rather than a flat
no. The assistant is also told its own current permissions in its system prompt, so it reasons
within its limits instead of discovering them by being refused.

### 4.4 Approvals — level L2

`ai_module/approvals.R` (220 lines). At L2 every consequential action becomes a card.

The lifecycle is: the governor returns `confirm` → the resolved parameters are handed to the
interface as a **proposal** → the model's tool call is *rejected* with the proposal id, so it
stops, explains to the user what it has proposed, and waits → the user clicks Approve or
Decline → on approval the governor re-runs `autonomy_check` and the step is dispatched.

Three details:

- **The rejection is the mechanism, not a failure.** ellmer's own documentation shows blocking
  on a console prompt inside the tool-request callback; that must not be copied into Shiny,
  where blocking stalls the reactive loop. Rejecting-and-proposing is what lets the user's click,
  rather than the model, be the thing that executes.
- **Re-checking at approval time** matters because the world may have moved: a job may have
  started, the budget may have been consumed, the autonomy level may have been lowered.
- **`proposal_changes()`** renders what would actually change — parameter by parameter, override
  against the current screen value — so the card shows the diff, not just the final numbers.
  Superseded proposals for the same step are retired automatically.

### 4.5 Plans — level L3

`ai_module/plans.R` (286 lines, pure) and `ai_module/plan_runner.R` (321 lines, the only part
that touches jobs).

A plan is an ordered list of at most **6** steps, each with its overrides and an optional
`checkpoint_after` flag. The assistant drafts it; the user approves the whole thing once; the
runner then executes it step by step.

**`plan_validate()` is the gate, and it is strict.** Everything knowable before the first step
runs is checked, so a plan that would stop at step 1 never becomes a card:

| Code | Refuses |
|---|---|
| `EMPTY_PLAN` | no steps |
| `TOO_MANY_STEPS` | more than 6 |
| `UNKNOWN_STEP` | a step id not in the registry (the message lists the valid ones) |
| `NOT_AGENT_RUNNABLE` | a step the assistant may never start |
| `NOT_WIRED` | a step with no executor in this version |
| `DUPLICATE_HEAVY` | the same long-running step twice in one plan |
| `UNKNOWN_PARAM` / `MISSING_PARAM` / `BAD_PARAM` | per-step parameter validation |
| `FIRST_STEP_BLOCKED` | step 1's preconditions do not pass right now |
| `OVER_BUDGET` | total expected minutes exceed the remaining session budget |
| `DEADLINE_TOO_CLOSE` | total expected minutes exceed the time left before the deadline |

Only step 1's preconditions are checked up front, by design: later steps' preconditions depend
on earlier steps' outputs, which do not exist yet. Those are checked by the runner when each
step's turn comes — and that is what halting is for.

Resolved parameters are written into the plan during validation, which is the only route to a
proposable plan. The plan the user sees is the plan that runs.

**Plan states:** `pending`, `declined`, `running`, `paused` (at a checkpoint), `retry_pending`
(L4), `done`, `halted`, `cancelled`, `abandoned` (the session ended while it was live; jobs may
still finish). **Step states:** `pending`, `running`, `done`, `failed`, `skipped`.

**The runner** dispatches the current step, waits for the job manager's settle hook, then either
pauses at a checkpoint, advances, or finishes. It requires a verdict of `auto` to proceed —
anything else is a `NEEDS_CONFIRM` halt rather than a prompt mid-plan. Cancellation forgets the
ticket *before* killing the process, so a cancelled job cannot be mistaken for a failure. When
the session ends with a plan live the runner abandons it explicitly rather than leaving it
`running` forever.

**Checkpoints** are the feature that makes L3 usable on real analyses. A plan can declare that
after, say, cross-validation it should pause; the assistant then interprets the results and the
user decides whether to continue. In the verification run described in §7, exactly this caught a
parameter mismatch between what the plan intended and what the state reported.

### 4.6 Retry — level L4

L4 adds one capability and one only: when a plan step fails, the assistant may retry it **once**
with adjusted parameters (`r$max_retries <- 1L`). The plan enters `retry_pending`, the failure
and its code are recorded, and either the assistant calls `retry_step` with new overrides or the
user retries as-is or abandons the plan from the card.

The deliberate narrowness is the point. The failure mode that unbounded repair loops produce —
a fix that satisfies the error check while leaving the underlying data invalid, so every
downstream step runs on garbage — is the single most dangerous behaviour reported in the
published evaluations of agentic bioinformatics systems. Halting is the default; one bounded,
logged, parameter-level retry is the exception.

### 4.7 Job manager

`ai_module/job_manager.R` (287 lines). Long steps run as `callr::r_bg` background processes.
Each submission returns a **ticket**. The manager polls, classifies outcomes, fires a settle
hook exactly once per job, supports real cancellation, keeps a log tail per job, and reports
running jobs so the governor's concurrency ceiling has something to count.

Two inherited lessons are built in: a dead worker is not a successful one, so outcomes are
classified from the exit status rather than from liveness; and Shiny suspends hidden outputs, so
anything that must be captured when a job finishes on another tab cannot live in a
`render*()`-driven reactive.

### 4.8 Run log

`ai_module/run_log.R` (218 lines). The session's audit trail, with **23 event kinds**:

`tool_call` (with the governor's verdict), `proposal`, `approved`, `declined`, `step_start`
(source: `ui` or `agent`), `step_refused`, `job_done`, `job_failed`, `job_cancelled`,
`level_change`, `plan_proposed`, `plan_approved`, `plan_step`, `plan_checkpoint`,
`plan_continued`, `plan_halted`, `plan_done`, `plan_cancelled`, `plan_abandoned`,
`plan_declined`, `plan_step_failed`, `plan_retry`, `note`.

It renders three ways: a compact table in the interface, a Markdown export for the record, and a
short tail injected into the model's context so the assistant knows what has already happened
this session without being told.

Critically, `step_start` records the parameters the step **actually ran with**, not the widget
values at the time results arrived. This distinction was not theoretical: before it was fixed,
the system labelled a CV2 run as CV1, because the state observers read the interface when
results landed rather than recording what was dispatched.

### 4.9 MCP server — read-only by design

`App/mcp_server/` exposes pipeline and agent state over JSON-RPC 2.0 (plumber, port 8081) so
external tools — a notebook, a lab dashboard, another assistant — can read what is happening.

**Tools (7):** `get_pipeline_state`, `get_cv_results`, `get_gebv_predictions`,
`get_pipeline_parameters`, `get_agent_status`, `get_run_log`, `list_pipeline_steps`.
**Resources (2):** `gs4pb://pipeline/status`, `gs4pb://agent/run-log`.

`get_agent_status` reports the autonomy level, the current plan with per-step status and tickets,
proposals awaiting approval, and compute minutes used. `list_pipeline_steps` reports every step,
whether it could run right now, and — if not — why not and how to fix it.

The read-only property is enforced by test, not by intention: a test asserts that no handler in
`mcp_server.R` calls `run_step`, `jm_submit`, `propose_plan` or `pr_start`.

### 4.10 Chat layer

`ai_module/chat_module.R` (1,462 lines) runs a single ellmer client shared by a full-page tab and
a floating widget, behind a **serial dispatch queue** — one request in flight at a time, because
an ellmer `Chat` is not re-entrant and two concurrent turns corrupt the conversation.

**The trampoline.** Job completions, plan transitions and approval decisions are not user
messages, but the assistant needs to know about them and often needs to act on them. They are
turned into synthetic turns (`send_event(display, model_text, to_model)`) that resume the model
with what just happened — which is what lets a plan's checkpoint produce an interpretation of
the results rather than a bare status line. Bursts of events are coalesced so a flurry of job
completions becomes one turn, not five.

**Two-tier model routing.** Interpreting a status line is routine; drafting a multi-step plan or
reading cross-validation output is not. `GS4PB_CHAT_MODEL` sets the primary model (default
`claude-opus-4-8`) and remains the single knob for anyone who does not want the split;
`GS4PB_CHAT_MODEL_ROUTINE` opts into routing routine turns to a cheaper model.

**Prompt caching** is set explicitly to `5m`. The ~8k-token system prompt and the tool schemas
are a stable prefix read back at a fraction of input price on every turn after the first. The
`1h` TTL is *not* a free upgrade — cache writes are billed at a premium that only pays off when
sessions reliably have gaps longer than five minutes — so it is configurable
(`GS4PB_CHAT_CACHE`) rather than assumed.

**Availability is reported, not assumed.** A missing API key and an unreachable endpoint are
different problems needing different messages; the reachability probe is deliberately
unauthenticated, so an HTTP 401 counts as *reachable* — only a connection-level failure means
the endpoint is down. This matters on HPC compute nodes without outbound access, and it is the
check that lets the system refuse to *start* a plan it cannot supervise.

---

## 5. Current features

### 5.1 Pipeline steps under contract (17)

| Step | Title | Class | Tab | Est. min | Assistant can run |
|---|---|---|---|---|---|
| `load_vcf` | Load genotype VCF | compute_cheap | loadGeno | 2 | **No** — needs the file chooser |
| `filter_sites` | Filter markers (site count + MAF) | compute_cheap | filterGeno | 1 | Yes |
| `filter_taxa` | Filter taxa (minimum not missing) | compute_cheap | filterGeno | 1 | Yes |
| `impute` | Impute genotypes | compute_cheap | imputeGeno | 5 | Yes |
| `se_merge` | Merge genotypes with SE phenotypes | compute_cheap | geno_pheno_merge_se | 1 | Yes |
| `se_cv` | SE single-trait cross-validation | compute_heavy | STCV | 6 | Yes |
| `se_gebv` | SE single-trait genomic prediction | compute_heavy | STGP | 6 | Yes |
| `mt_cv` | SE multi-trait cross-validation | compute_heavy | MTCV | 10 | Yes |
| `mt_gebv` | SE multi-trait genomic prediction | compute_heavy | MTGP | 8 | Yes |
| `me_merge` | Merge genotypes with ME phenotypes | compute_cheap | geno_pheno_merge_me | 2 | Yes |
| `me_cv` | ME cross-validation | compute_heavy | MECV | 45 | Yes |
| `me_gebv` | ME genomic prediction | compute_heavy | MEGP | 25 | Yes |
| `ts_optim` | Optimise the training population (STPGA) | compute_heavy | optimize_training | 10 | Contract only |
| `pc_analysis` | Principal component analysis | compute_cheap | pcaGeno | 2 | Contract only |
| `gmat` | Estimate the genomic relationship matrix | compute_cheap | genoKinship | 2 | Contract only |
| `ec_fetch` | Fetch environmental covariates (NASA POWER) | **external** | EnvrData | 3 | Contract only |
| `env_kernel` | Build the environmental kinship (KE) matrix | compute_cheap | EnvK | 1 | Contract only |

"Contract only" means the step is declared — parameters, preconditions, cost, tab — so the
assistant can describe it, prefill it, report whether it could run and explain what is blocking
it, but has no executor and will refuse to start it with `NOT_WIRED` and a pointer to the tab.
Eleven steps are fully executable.

The ME cost figures are calibrated from a real run rather than estimated: `me_cv` at 45 minutes
and `me_gebv` at 25 reflect observed times of 52 and 26 minutes. The original guesses of 12 and
15 made plan budgets meaningless, which is precisely how the miscalibration was discovered.

### 5.2 Agent tools (12)

| Tool | Class | Purpose |
|---|---|---|
| `get_pipeline_state` | read | current stage, QC statistics, what is loaded |
| `list_available_steps` | read | every step, runnable or not, with the reason |
| `describe_step` | read | a step's parameters, current values and preconditions |
| `get_results` | read | CV and GEBV tables |
| `get_autonomy` | read | the assistant's own current permissions and budget |
| `navigate_to` | navigate | switch the interface to a tab |
| `set_parameters` | prefill | fill parameter widgets, run nothing |
| `run_step` | *resolved per call* | run one pipeline step |
| `propose_plan` | plan | draft a multi-step plan for approval |
| `get_plan_status` | read | the live plan with per-step status |
| `cancel_plan` | plan_control | stop a running plan |
| `retry_step` | retry | L4 — retry a failed plan step with new parameters |

`run_step` is the one tool whose action class is not fixed: it resolves to the class of the step
being requested, so `run_step("pc_analysis")` is judged as `compute_cheap` while
`run_step("me_cv")` is judged as `compute_heavy` with a 45-minute cost. Two refusals are
checked *before* the governor, because they would otherwise reach the user as a card they could
approve to no effect: a step the assistant may never start (`NOT_AGENT_RUNNABLE`) and a step
with no executor (`NOT_WIRED`). Both refusals tell the model to navigate there and ask the user
instead.

### 5.3 Interface

- **Autonomy selector** on the AI Assistant tab, with the level's label and a plain-language
  description of what it permits. Changing it takes effect on the next tool call and is recorded
  as a `level_change` event.
- **Approval cards** rendered inline beneath the chat, in both the full-page tab and the
  floating widget. Proposal cards show the step, its resolved parameters and the diff against
  the current screen. Plan cards have three faces — pending (approve/decline, with per-step
  checkpoint toggles), live (per-step status, current step highlighted, cancel), and final — plus
  a `retry_pending` face offering "Retry as-is".
- **Run log panel** with a compact table and a one-click Markdown export.
- **Pipeline status card** summarising stage and readiness.
- **Shortcut buttons** grouped by workflow (SE:ST, SE:MT, ME) for the common interpretation
  questions, plus "What next?".
- **Image attachment** for multimodal questions (a plot the user wants explained).
- **Transcript export** as Markdown or HTML.

### 5.4 What a session actually looks like

The verification run (§7) went: load a VCF → filter markers → filter taxa → impute → the
assistant proposes `me_merge`, the user approves the card, the merge runs → the assistant drafts
a three-step plan (ME CV with a checkpoint, then ME GP), the user approves it once → the runner
dispatches a 52-minute cross-validation → at the checkpoint the assistant reads the results,
interprets them and flags a parameter inconsistency → the user continues → the governor refuses
the next step with `BUDGET_EXCEEDED`, correctly, because the real run had consumed the session's
45-minute default → the user raises the budget and runs genomic prediction from its tab.

That refusal is worth dwelling on as an illustration of intended behaviour: the governor did not
crash, did not improvise, and did not quietly proceed. It stopped, said which ceiling had been
hit and by how much, and said what to do about it.

---

## 6. Safety properties

Stated as things that cannot happen, with the mechanism rather than the intention:

| Property | Mechanism |
|---|---|
| A denied action cannot execute | The governor runs in `on_tool_request()`, before tool invocation. There is no code path from a rejected request to an executor. |
| The assistant cannot write analysis code | It has no code-execution tool. Every executor is application code written and reviewed in advance. |
| The assistant cannot send data anywhere | `SEND_USER_DATA` is a hard stop; no tool transmits genotype or phenotype data; the MCP interface is read-only and local by default. |
| The assistant cannot delete or overwrite results | `DELETE_RESULTS` and `EXPORT_OUTSIDE_DIR` are hard stops; the `destructive` class is denied at every level. |
| The assistant cannot act outside the registry | `UNREGISTERED_ACTION` is a hard stop; an unrecognised tool name is rejected before anything else. |
| Raising autonomy cannot unlock a hard stop | Hard stops are checked *before* the level × class matrix is consulted. |
| Approved parameters cannot drift | Parameters are resolved and frozen at approval or validation time, never re-read at dispatch. |
| A heavy job cannot start unattended outside a plan | `compute_heavy` is `auto_in_plan`, never plain `auto`. |
| A plan cannot exceed its budget or the session deadline | Checked at validation against remaining headroom, and again per step by the governor. |
| A failure cannot be repaired away | The runner halts by default; L4 allows exactly one logged, parameter-level retry. |
| An external program cannot start work | Enforced by a test asserting the MCP handlers call no dispatch function. |
| The pipeline cannot be blocked by the assistant | Every step remains runnable from its own tab; the agentic layer is additive and degrades to nothing without an API key. |

**Data handling.** Genotype and phenotype files stay on the machine running the application.
What reaches the model is the conversation, the system prompt, and a context snapshot — summary
statistics, stage, result tables, run-log tail. The `ANTHROPIC_API_KEY` is never baked into a
Docker image; it is passed at runtime. On HPC the same holds via `APPTAINERENV_ANTHROPIC_API_KEY`.
`GS4PB_AI_SystemPrompt_DataPrivacy.md` in this repository documents the prompt and privacy
posture in detail.

---

## 7. Verification status

**Unit tests — 12 files, 248 tests, 1,270 expectations, all passing** (run 2026-10-30 under
R 4.6.0; 0 failures, 0 errors, 0 skips). Nine of the twelve files cover the agentic layer:
`test_action_registry`, `test_agent_tools`, `test_approvals`, `test_autonomy`, `test_chat_core`,
`test_job_manager`, `test_mcp_state`, `test_plans`, `test_run_log`. The modules were written
Shiny-free specifically so that the governor's matrix, the registry's contracts and
preconditions, plan validation, the runner's state machine and the state JSON can all be driven
directly, without a session or a live model.

**Live verification in Docker, on real data.** The branch was built into an image and run end to
end on a real PYT23 soybean dataset (VCF 1,271 × 610 after subsetting). Exercised and confirmed:

| Path | Result |
|---|---|
| VCF → filter sites → filter taxa → LDKNNI imputation | 1,183 taxa × 494 markers |
| **L2**: `me_merge` proposed → card → approved → executor | ME merged |
| **L3**: plan approved once → real ME cross-validation | **52 min**, checkpoint reached, results interpreted |
| Continue past checkpoint → next step | **`BUDGET_EXCEEDED`** — the governor refused correctly |
| ME genomic prediction from its tab | 26 min |
| SE merge → SE:ST CV through the job manager | predictive ability 0.59 (Yield), 0.54 (Oil) |
| **`mt_cv` via the assistant at L2** | completed |
| MCP from the host: health, tool list, live plan, 17 steps, CV tables | all served correctly |

The run was not a formality — it surfaced three real defects that only a real run could have
found, all since fixed:

1. **The MCP server had never started from the application.**
   `dirname(sys.frame(1)$ofile)` is `NULL` inside a `callr` child, because the frame belongs to
   callr's wrapper. The launcher died silently every session. The directory is now passed in
   explicitly, the handler accepts plumber ≥1.0's pre-parsed request bodies, and both routes
   serve unboxed JSON.
2. **State labelled a CV2 run as CV1.** The state observers read widget values when results
   arrived. Each job's resolved parameters are now recorded at dispatch and reported from there.
3. **Budget and cost miscalibration.** The 45-minute default against a 52-minute real run; costs
   are now calibrated from observation and the ceiling is configurable.

**Known pre-existing defects, documented but deliberately not fixed** (they predate this work
and are out of its scope): the SE:ST genomic prediction worker errors in its multi-trait branch
when two or more traits are selected without a target set, and the SE:ST "Ranked Lines" table
expects a target-set prediction table and renders an htmlwidgets error without one. The job
manager now surfaces the first as a proper `job_failed` event rather than a bare "Error".

---

## 8. Deployment and configuration

### 8.1 Configuration

| Variable | Default | Effect |
|---|---|---|
| `ANTHROPIC_API_KEY` | — | Required for the assistant. Never baked into an image. Without it the pipeline runs normally and the assistant reports itself unavailable with the reason. |
| `GS4PB_AUTONOMY_LEVEL` | `L1` | Starting autonomy level; invalid values fall back to `L1`. |
| `GS4PB_COMPUTE_BUDGET_MIN` | `240` | Session compute budget in minutes. |
| `GS4PB_CHAT_MODEL` | `claude-opus-4-8` | Primary model. Swappable with no code change or rebuild. |
| `GS4PB_CHAT_MODEL_ROUTINE` | *(unset)* | Opts into two-tier routing; routine turns go to this model. |
| `GS4PB_CHAT_CACHE` | `5m` | Prompt-cache TTL. |
| `GS4PB_MCP_HOST` | `127.0.0.1` | MCP bind address. Set to `0.0.0.0` to reach it from outside a container. |
| `GS4PB_MCP_PORT` | `8081` | MCP port. |
| `GS4PB_MCP_DIR` | *(set by the app)* | Where the launcher finds its scripts — the fix for the callr `sys.frame` problem. |
| `GS4PB_STATE_JSON` | *(set by the app)* | Path to the state JSON the MCP server reads. |

### 8.2 Docker

The full image (`Dockerfile`, from `rocker/shiny:4.6.0`) builds the complete stack: JDK 11 and
rTASSEL, bWGR from source, a Python 3.12 virtualenv for AlphaPlantImpute with `setuptools`
pinned below 81, and **ellmer 0.4.1 + shinychat 0.3.0 pinned by assertion** — shinychat ≥ 0.4.0
requires Bootstrap 5 and this application is Bootstrap 3. The build takes the better part of an
hour. It serves the app on **3838** and the MCP server on **8081**.

```bash
docker run -e ANTHROPIC_API_KEY=sk-ant-... -p 3838:3838 -p 8081:8081 gs4pb-ai:latest
```

`Dockerfile.agentic` is an **overlay**: it starts `FROM` the most recent complete image and
replaces only the application files. Nothing below the R library changes between commits, so a
build is seconds instead of an hour, and the result is a real taggable, pushable, rollback-able
image rather than a bind mount. This is the mechanism that made iterating on the agentic layer
practical.

### 8.3 HPC (Singularity / Apptainer)

Requires `--writable-tmpfs`, or the `callr` child processes that every long step depends on
cannot start. Set `APPTAINERENV_ANTHROPIC_API_KEY` for the assistant and
`APPTAINERENV_XDG_CACHE_HOME=/root/.cache`. The session deadline ceiling exists for exactly this
environment: give the governor the allocation's end time and it will refuse to start work that
cannot finish.

---

## 9. Limitations

Stated plainly, because an architecture document that only lists strengths is not useful to
anyone evaluating it.

- **Six steps have contracts but no executors** — `ts_optim`, `pc_analysis`, `gmat`, `ec_fetch`,
  `env_kernel`, and `load_vcf` by design. The assistant can describe and prefill them but must
  hand off to the user.
- **Procedural success is not scientific correctness.** The system guarantees that a step ran
  with the parameters the user approved and that failures are reported. It does not and cannot
  verify that a model choice was appropriate or that a predictive ability is meaningful. Every
  interpretation the assistant offers is a draft for an expert to judge.
- **Cost estimates are coarse.** `cost_minutes` is a constant per step, calibrated from one real
  run for the two ME steps and estimated for the rest. It does not scale with dataset size,
  marker count, fold count or MCMC iterations, all of which dominate actual runtime. A plan
  budget is therefore an order-of-magnitude guard, not a forecast.
- **Plans are linear and capped at six steps.** No branching, no conditionals, no loops.
- **One retry, parameters only.** L4 cannot change the plan, substitute a step or reorder.
- **No multi-user enforcement yet.** `user_id` and `token_budget` are recorded, not enforced.
  Per-user budgets and institutional sign-on are the next phase.
- **No published benchmark.** The system has unit tests and one thorough real-data run. It has
  not been evaluated against a public reference dataset with confidence intervals, nor
  independently reproduced. On the validation tiers proposed in the agentic-genomics literature
  this is *research grade* — as is, at the time of writing, every comparable published system.
- **Single-session scope.** The run log, budget and plan are per session. Nothing persists across
  restarts.
- **The assistant depends on an external API.** The pipeline does not. On an air-gapped node the
  assistant is simply unavailable, and says so.

---

## 10. Roadmap

| Phase | Content |
|---|---|
| **Next** | Cloud and institutional sign-on (ShinyProxy + OIDC); per-user compute and token budgets using the hooks already in place. |
| | Executors for the five remaining contract-only steps. |
| | Plan "recipe" export — save an approved plan as a reusable, reviewable artifact. |
| | Adversarial precondition tests: empty VCF, zero-row phenotype file, phenotype taxa that do not intersect the genotype set. The literature's characteristic failure is a plausible report generated from an empty input; this is the gap worth closing first. |
| | Benchmark against a public reference dataset, with published metrics. |

---

## 11. Relation to published work

A companion review in this repository, `AGENTIC_BIOINFORMATICS_LIT_REVIEW.md`, surveys twelve
primary sources on agentic AI for bioinformatics pipelines, GWAS and genomic prediction, and maps
each component above to the evidence for it. In brief:

- The central design choice — constrained execution of declared contracts rather than code
  generation — is the one the literature's strongest empirical result supports: in a
  44,550-evaluation pharmacogenomics benchmark, constraining the model to a validated skill
  raised accuracy from 80.6% to 95.5%, cut lethal-class errors from 24.6% to 8.5%, and collapsed
  a 27.9-point spread *between models* to single digits. Trustworthiness was a property of the
  pipeline architecture, not of the model.
- **Halting rather than repairing** matches the explicit recommendation of the only third-party
  benchmark that separates fault recovery from planning, which found 15–50% of attempted repairs
  to be unsafe depending on the backbone model, with reasoning-tier models no safer.
- **Validating plan structure before execution** is supported by the same benchmark's ablation,
  where removing an enforced dependency schema dropped plan completeness to zero.
- **Graded autonomy and compute budgeting appear nowhere** in the surveyed work. A CIMMYT
  perspective in *Frontiers in Genetics* asks for exactly this kind of graded, human-supervised
  orchestration layer for breeding — and names GS4PB among the existing tools that could serve as
  a component — while stating that no agentic AI application has yet been performed in plant
  breeding.
- The nearest published system, **BOLE**, independently arrived at the same contract-based
  design for GWAS and genomic selection, but reports no quantitative evaluation, no autonomy
  model, no approval gate and no budget.

---

## 12. File map

| File | Lines | Role |
|---|---|---|
| `App/ai_module/action_registry.R` | 874 | 17 step contracts, parameter resolution and validation, preconditions, dispatcher |
| `App/ai_module/agent_tools.R` | 712 | 12 ellmer tools, the `on_tool_request` gate, the agent system-prompt section |
| `App/ai_module/autonomy.R` | 265 | levels, action classes, permission matrix, hard stops, budgets, verdicts |
| `App/ai_module/approvals.R` | 220 | L2 proposal lifecycle and parameter diffing |
| `App/ai_module/plans.R` | 286 | plan object, validation, state transitions, rendered text |
| `App/ai_module/plan_runner.R` | 321 | deterministic step-by-step execution, checkpoints, halt, cancel, retry |
| `App/ai_module/job_manager.R` | 287 | `callr` background jobs, tickets, polling, settle hooks, cancellation |
| `App/ai_module/run_log.R` | 218 | session audit trail, 23 event kinds, Markdown export |
| `App/ai_module/chat_module.R` | 1,462 | chat UI (tab + floating), serial dispatch queue, trampoline, cards, model routing |
| `App/ai_module/system_prompt.R` | 407 | genomic-selection expertise, interpretation guidance, scope rules |
| `App/ai_module/context_builder.R` | 287 | per-turn state snapshot with table capping |
| `App/ai_module/pipeline_state.R` | 178 | `ps$` state object, state JSON, the agent section for MCP |
| `App/mcp_server/mcp_server.R` | 235 | 7 read-only tools, 2 resources, JSON-RPC handler |
| `App/mcp_server/start_mcp.R` | 30 | plumber launcher (runs under `callr`) |
| `App/harness_agent.R` | 322 | agentic layer against a stub pipeline — wiring smoke test with no rTASSEL, Java or data |

---

*GS4PB is developed at the University of Minnesota. This document describes the state of the
agentic layer as merged to `master` at commit `63806c8`.*
