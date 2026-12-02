# agent_tools.R — ellmer tools built from the action registry
#
# The registry's parameter specs are compiled into ellmer type_* schemas, so a
# step's parameters are declared exactly once (in action_registry.R) and the
# tool schema is generated rather than hand-written. A parameter added there
# appears here automatically, and cannot drift out of sync.
#
# Phase 3 shipped the L0/L1 surface: reading state, describing steps, navigating,
# and prefilling parameters. Phase 4 adds run_step: the one tool that can start a
# pipeline step. Whether it does so directly, posts a proposal for the user to
# approve, or is refused is the governor's call (autonomy.R), enforced in the
# gate below — the tool body itself only ever runs after that verdict.
#
# Two deliberate constraints:
#
#   1. No Shiny. Navigation and prefill are recorded as *intents* through the
#      context's request_* callbacks; app.R observes them and performs the real
#      widget update with its own session handle. That keeps this file testable
#      and avoids threading a parent session into the chat module.
#
#   2. The governor is enforced in Chat$on_tool_request(), not inside the tool
#      bodies. ellmer runs that callback before the tool function is invoked, so
#      a denied action never executes — it is not left to each tool to police
#      itself, and the model cannot route around it.

# ── Parameter spec -> ellmer type ────────────────────────────────────────────
# `required = FALSE` throughout: every registry parameter has a default or is
# resolved from the live UI, so the model should supply only what it wants to
# change. Forcing it to restate all 18 ME CV parameters to alter one would be
# both wasteful and a rich source of transcription errors.
param_to_ellmer_type <- function(spec) {
  desc <- spec$description
  # Fold the bounds into the description: ellmer's type_* constructors carry no
  # min/max, and validate_step_params() enforces them anyway — but the model
  # picks better values when it can see the range.
  if (!is.null(spec$min) || !is.null(spec$max)) {
    rng <- paste0(
      if (!is.null(spec$min)) paste0("min ", spec$min) else "",
      if (!is.null(spec$min) && !is.null(spec$max)) ", " else "",
      if (!is.null(spec$max)) paste0("max ", spec$max) else ""
    )
    desc <- paste0(desc, " (", rng, ")")
  }
  if (!is.null(spec$default))
    desc <- paste0(desc, " Default: ", paste(spec$default, collapse = ", "), ".")

  switch(spec$type,
    integer = ellmer::type_integer(desc, required = FALSE),
    number  = ellmer::type_number(desc,  required = FALSE),
    boolean = ellmer::type_boolean(desc, required = FALSE),
    enum    = ellmer::type_enum(spec$choices, desc, required = FALSE),
    string  = ellmer::type_string(desc,  required = FALSE),
    ellmer::type_string(desc, required = FALSE)
  )
}

# Full schema for a step, as a named list of ellmer types.
step_tool_schema <- function(step) {
  lapply(step$params, param_to_ellmer_type)
}

# ── Action class -> MCP-style tool annotations ───────────────────────────────
# One declaration drives both the governor and what the model is told about the
# tool, instead of a parallel hand-maintained table.
class_annotations <- function(class, title) {
  ellmer::tool_annotations(
    title            = title,
    read_only_hint   = class %in% c("read", "navigate"),
    open_world_hint  = identical(class, "external"),
    destructive_hint = identical(class, "destructive"),
    idempotent_hint  = class %in% c("read", "navigate", "prefill")
  )
}

# ── Agent context ────────────────────────────────────────────────────────────
# Everything the tools need from the running app. Tests pass fakes.
#   step_ctx        — the action-registry ctx (input/get accessors)
#   registry        — the executor-bearing registry from app.R
#   policy          — autonomy_policy(); read fresh each call so a level change
#                     mid-conversation takes effect immediately
#   world           — function() -> list(plan_active, running_heavy,
#                     minutes_used, now); the governor's view of right now
#   request_navigate(tab)            — record a navigation intent
#   request_prefill(step_id, params) — record a prefill intent
#   propose(proposal)                — hand a pending proposal to the UI; must
#                                      return it with an id assigned
#   plan_store                       — list(get, set) for the one current plan
#                                      (plans.R); the chat module backs it with
#                                      a reactiveVal
#   propose_plan(plan)               — hand a validated plan to the UI for
#                                      approval; returns it with an id
#   runner                           — makePlanRunner(), for cancel_plan
#   cancel_job(ticket)               — kill a job by ticket (jm_cancel bound
#                                      to the app's job manager)
#   log(entry)                       — tool-gate decisions (verdict, code, level)
#   run_log                          — a makeRunLog() the step dispatcher and
#                                      approvals append to (optional)
agent_ctx <- function(step_ctx,
                      registry,
                      policy           = autonomy_policy(),
                      world            = function() list(),
                      request_navigate = function(tab) invisible(NULL),
                      request_prefill  = function(step_id, params) invisible(NULL),
                      propose          = function(p) { if (is.null(p$id)) p$id <- "P?"; p },
                      log              = function(entry) invisible(NULL),
                      run_log          = NULL,
                      plan_store       = NULL,
                      propose_plan     = function(p) { if (is.null(p$id)) p$id <- "PL?"; p },
                      runner           = NULL,
                      cancel_job       = function(ticket) invisible(NULL),
                      # Reports whether the agent rules reached the system
                      # prompt, so a silent failure becomes a visible one.
                      set_prompt_status = function(s) invisible(NULL),
                      # Per-request guardrail counters (gate_turn_*). An
                      # environment, not a reactiveVal: the gate runs inside
                      # ellmer's tool loop, which is not a reactive context,
                      # and these must be writable from there. Defaulted so
                      # every existing caller keeps working untouched.
                      turn             = new.env(parent = emptyenv())) {
  force(step_ctx); force(registry)
  if (is.null(plan_store)) {
    .p <- NULL
    plan_store <- list(get = function() .p, set = function(p) .p <<- p)
  }
  list(step_ctx = step_ctx, registry = registry,
       policy = if (is.function(policy)) policy else function() policy,
       world = world,
       request_navigate = request_navigate,
       request_prefill = request_prefill,
       propose = propose,
       log = log,
       run_log = run_log,
       plan_store = plan_store,
       propose_plan = propose_plan,
       runner = runner,
       cancel_job = cancel_job,
       set_prompt_status = set_prompt_status,
       turn = turn)
}

# ── Open-ended parameter bags ────────────────────────────────────────────────
# Four tools take "whatever parameters this step has", which cannot be a closed
# schema: the parameter set comes from the registry per step, while a tool
# schema is fixed when the tool is registered. One tool per step would mean a
# dozen near-identical tools for the model to choose between — a worse trade.
#
# Two wire forms, chosen by gs4pb_param_style() in provider.R:
#
#   "object" — type_object(.additional_properties = TRUE). The natural form,
#              and the only one Anthropic's schema needs.
#   "json"   — the same bag as a JSON string, because ellmer 0.4.1 refuses to
#              serialise an open object for the OpenAI schema at all.
#
# Both arrive under the same argument name, so every body and the plan
# normaliser read one key regardless of form.
gs4pb_param_arg <- function(style, description, required = TRUE) {
  if (identical(style, "json"))
    ellmer::type_string(
      paste0(description,
             " Give it as a JSON object, for example {\"k\": 5, \"CVMet\": \"CV2\"}."),
      required = required)
  else
    ellmer::type_object(.description = description,
                        .additional_properties = TRUE, .required = required)
}

# Normalise whichever form arrived into a named list.
#
# jsonlite::fromJSON(simplifyVector = FALSE), not a name/value-pair format:
# validate_step_params() in action_registry.R checks is.numeric() and
# is.logical() and does NOT coerce, so a wire format that delivered everything
# as a string would see every numeric parameter refused as BAD_PARAM. fromJSON
# yields real numerics and logicals and needs no coercion layer.
gs4pb_params_from_arg <- function(x) {
  if (is.null(x)) return(list(ok = TRUE, params = list()))
  if (is.list(x))  return(list(ok = TRUE, params = as.list(x)))
  if (!is.character(x) || length(x) != 1L)
    return(list(ok = FALSE, code = "BAD_PARAMS",
                reason = "parameters must be a JSON object or a set of names and values."))
  s <- trimws(x)
  if (!nzchar(s) || identical(s, "{}")) return(list(ok = TRUE, params = list()))
  parsed <- tryCatch(jsonlite::fromJSON(s, simplifyVector = FALSE),
                     error = function(e) e)
  if (inherits(parsed, "error"))
    return(list(ok = FALSE, code = "BAD_PARAMS_JSON",
                reason = paste0("parameters was not valid JSON (",
                                conditionMessage(parsed),
                                "). Send a JSON object like {\"k\": 5}.")))
  if (!is.list(parsed) || (length(parsed) && is.null(names(parsed))))
    return(list(ok = FALSE, code = "BAD_PARAMS_JSON",
                reason = "parameters must be a JSON object, not an array or a bare value."))
  list(ok = TRUE, params = parsed)
}

# Map a tool name to the action class the governor should judge it by. run_step
# is the exception: its class is whatever the registry declares for the step it
# names (compute_cheap for a filter, compute_heavy for CV), so it is resolved
# per call in tool_action_class() rather than fixed here.
GS4PB_TOOL_CLASSES <- c(
  get_pipeline_state   = "read",
  list_available_steps = "read",
  describe_step        = "read",
  get_results          = "read",
  get_autonomy         = "read",
  navigate_to          = "navigate",
  set_parameters       = "prefill",
  run_step             = "(step)",
  propose_plan         = "plan",
  get_plan_status      = "read",
  cancel_plan          = "plan_control",
  retry_step           = "retry"
)

# The class a tool request should be judged by, given its arguments. Returns
# NULL for an unknown tool (fail closed) and, for run_step on an unknown step,
# "read" — run_step then returns the registry's UNKNOWN_STEP error to the model
# with the list of real ids, which is more useful than an opaque refusal and has
# no side effects.
tool_action_class <- function(name, args, registry) {
  if (!name %in% names(GS4PB_TOOL_CLASSES)) return(NULL)
  if (!identical(name, "run_step")) return(GS4PB_TOOL_CLASSES[[name]])
  step <- registry[[args$step_id %||% ""]]
  if (is.null(step)) "read" else step$class
}

# ── The tools ────────────────────────────────────────────────────────────────
gs4pb_agent_tools <- function(actx, param_style = "object") {

  reg <- function() actx$registry

  # -- read -------------------------------------------------------------------

  t_state <- ellmer::tool(
    function() {
      ps <- actx$step_ctx$ps
      list(
        current_stage     = ps$current_stage,
        workflow_selected = ps$workflow_selected %||% "not selected",
        output_dir        = ps$output_dir %||% "not set",
        traits_selected   = ps$traits_selected,
        cv_scheme         = ps$me_cv_scheme %||% ps$se_cv_scheme,
        cv_k              = ps$cv_k,
        cv_niter          = ps$cv_niter,
        gp_model          = ps$gp_model,
        last_step_error   = ps$last_step_error
      )
    },
    description = paste(
      "Current pipeline stage, chosen workflow, output directory and the",
      "parameters that produced the most recent results. Also reports the last",
      "step that was refused, if any. Call this before advising on next steps."),
    name = "get_pipeline_state",
    annotations = class_annotations("read", "Read pipeline state")
  )

  t_steps <- ellmer::tool(
    function() {
      st <- steps_status(actx$step_ctx, registry = reg())
      lapply(unname(st), function(s) {
        list(id = s$id, title = s$title, tab = s$tab,
             estimated_minutes = s$cost_minutes,
             runnable = s$runnable,
             blocked_because = s$reason,
             how_to_unblock = s$fix)
      })
    },
    description = paste(
      "Every pipeline step, whether it could run right now, and for those that",
      "cannot, the specific reason and how to unblock it. Use this instead of",
      "guessing what the user should do next."),
    name = "list_available_steps",
    annotations = class_annotations("read", "List pipeline steps")
  )

  t_describe <- ellmer::tool(
    function(step_id) {
      step <- reg()[[step_id]]
      if (is.null(step))
        return(list(error = paste0("No step '", step_id, "'. Known steps: ",
                                   paste(names(reg()), collapse = ", "), ".")))
      tbl <- step_param_table(step_id, actx$step_ctx, registry = reg())
      list(
        id = step$id, title = step$title, class = step$class, tab = step$tab,
        estimated_minutes = step$cost_minutes,
        agent_runnable = step$agent_runnable,
        notes = step$notes,
        parameters = if (is.null(tbl)) list() else
          lapply(seq_len(nrow(tbl)), function(i) as.list(tbl[i, ]))
      )
    },
    description = paste(
      "Full detail for one step: its parameters with declared defaults, the",
      "values currently in the UI, and the values that would actually be used.",
      "Call this before proposing parameter changes."),
    name = "describe_step",
    arguments = list(step_id = ellmer::type_string(
      "Registry id of the step, e.g. 'me_cv'.")),
    annotations = class_annotations("read", "Describe a step")
  )

  t_results <- ellmer::tool(
    function(which, max_rows = 40L) {
      ps <- actx$step_ctx$ps
      val <- switch(which,
        me_cv        = ps$me_cv_results,
        me_cv_var    = ps$me_cv_var_long,
        me_gebv      = ps$me_gebv_results,
        se_cv        = ps$se_cv_results,
        mt_cv        = ps$mt_cv_results,
        se_gebv      = ps$se_gebv_results,
        se_mt_gebv   = ps$se_mt_gebv_results,
        NULL)
      if (is.null(val))
        return(list(available = FALSE,
                    note = paste0("No ", which, " results yet.")))
      txt <- if (is.character(val)) val else
        tryCatch(utils::capture.output(print(as.data.frame(val))),
                 error = function(e) "(results could not be formatted)")
      n <- max(1L, as.integer(max_rows))
      list(available = TRUE,
           truncated = length(txt) > n,
           total_lines = length(txt),
           rows = utils::head(txt, n))
    },
    description = paste(
      "Pull one results table on demand rather than carrying every table in",
      "context. Ask for more rows only when you actually need them."),
    name = "get_results",
    arguments = list(
      which = ellmer::type_enum(
        c("me_cv", "me_cv_var", "me_gebv", "se_cv", "mt_cv",
          "se_gebv", "se_mt_gebv"),
        "Which results table to read."),
      max_rows = ellmer::type_integer(
        "Maximum lines to return. Default 40.", required = FALSE)
    ),
    annotations = class_annotations("read", "Read a results table")
  )

  t_autonomy <- ellmer::tool(
    function() {
      s <- autonomy_summary(actx$policy(), actx$world())
      list(level = s$level, label = s$label, description = s$description,
           permissions = s$permissions,
           compute_budget_minutes = s$budget$max_total_minutes,
           max_concurrent_jobs = s$budget$max_concurrent_heavy)
    },
    description = paste(
      "What you are currently permitted to do. Check this before offering to",
      "run something, so you do not promise an action that will be refused."),
    name = "get_autonomy",
    annotations = class_annotations("read", "Read autonomy level")
  )

  # -- navigate / prefill -----------------------------------------------------

  t_navigate <- ellmer::tool(
    function(tab) {
      tabs <- unique(unlist(lapply(reg(), function(s) s$tab)))
      tabs <- tabs[!vapply(tabs, is.null, logical(1))]
      if (!tab %in% tabs)
        return(list(ok = FALSE,
                    error = paste0("Unknown tab '", tab, "'. Known tabs: ",
                                   paste(tabs, collapse = ", "), ".")))
      actx$request_navigate(tab)
      list(ok = TRUE, tab = tab,
           note = "The user has been taken to that tab.")
    },
    description = "Move the user to a pipeline tab.",
    name = "navigate_to",
    arguments = list(tab = ellmer::type_string(
      "Tab name, e.g. 'MECV'. Use describe_step to find a step's tab.")),
    annotations = class_annotations("navigate", "Go to a tab")
  )

  # set_parameters validates through the same path a real run would take, so a
  # value the pipeline would reject is refused here rather than sitting in the
  # widget until the user presses Run.
  t_prefill <- ellmer::tool(
    function(step_id, parameters) {
      step <- reg()[[step_id]]
      if (is.null(step))
        return(list(ok = FALSE,
                    error = paste0("No step '", step_id, "'.")))
      pr <- gs4pb_params_from_arg(parameters)
      if (!isTRUE(pr$ok)) return(list(ok = FALSE, code = pr$code, error = pr$reason))
      params <- pr$params
      chk <- check_step(step_id, actx$step_ctx, overrides = params,
                        registry = reg())
      # A precondition failure is fine here — the point of prefilling is often
      # to get ready for a step that is not runnable yet. A bad *value* is not.
      if (!isTRUE(chk$ok) &&
          chk$code %in% c("UNKNOWN_PARAM", "BAD_PARAM", "PARAM_OUT_OF_RANGE"))
        return(list(ok = FALSE, error = chk$reason, fix = chk$fix))

      actx$request_prefill(step_id, params)
      list(ok = TRUE, step = step_id, applied = params,
           note = paste0("Those values are now filled in on the ", step$tab,
                         " tab. The user still has to start the run."),
           still_blocked = if (!isTRUE(chk$ok)) chk$reason else NULL)
    },
    description = paste(
      "Fill in parameters for a step without starting it. Values are validated",
      "against the step's schema first. The user still presses Run."),
    name = "set_parameters",
    arguments = list(
      step_id = ellmer::type_string("Registry id of the step."),
      parameters = gs4pb_param_arg(param_style,
        "Parameter names and values to set.")
    ),
    annotations = class_annotations("prefill", "Fill in parameters")
  )

  # -- run ------------------------------------------------------------------
  # The only tool that starts anything. By the time this body runs the gate has
  # already returned an `auto` verdict for this step's class (L3+ for cheap
  # steps, or inside an approved plan); a `confirm` verdict never reaches here —
  # the gate turns it into a proposal and rejects the call. So this is simply
  # the registry dispatcher with source = "agent", and its structured result
  # (a ticket for a background job, or a code + fix for a refusal) goes straight
  # back to the model.
  t_run <- ellmer::tool(
    function(step_id, parameters = NULL) {
      pr <- gs4pb_params_from_arg(parameters)
      if (!isTRUE(pr$ok)) return(list(ok = FALSE, code = pr$code, error = pr$reason))
      params <- pr$params
      res <- run_step(step_id, actx$step_ctx, overrides = params,
                      source = "agent", registry = reg())
      if (isTRUE(res$ok)) {
        list(ok = TRUE, step = step_id, kind = res$kind,
             ticket = res$ticket, message = res$message,
             parameters_used = res$params,
             note = if (identical(res$kind, "job"))
               "Runs in the background. Results appear in the pipeline state when it finishes; do not poll."
             else NULL)
      } else {
        list(ok = FALSE, step = step_id, code = res$code,
             error = res$reason, fix = res$fix)
      }
    },
    description = paste(
      "Start a pipeline step with the given parameter overrides (unspecified",
      "parameters take the values on screen, then the defaults). Depending on",
      "the autonomy level this either runs immediately or is shown to the user",
      "as a proposal they must approve first; in the latter case the call is",
      "rejected with a proposal id and you must NOT call it again for the same",
      "step — tell the user what you proposed and wait for their decision.",
      "Always call describe_step first so you propose sensible values."),
    name = "run_step",
    arguments = list(
      step_id = ellmer::type_string("Registry id of the step, e.g. 'me_cv'."),
      parameters = gs4pb_param_arg(param_style,
        "Parameter names and values to override. Omit to run with what is on screen.",
        required = FALSE)
    ),
    # Annotated as the heaviest class it can carry: the annotation is static
    # per tool, the real class is judged per call by the gate.
    annotations = class_annotations("compute_heavy", "Run a pipeline step")
  )

  # -- plans (L3) -------------------------------------------------------------
  # propose_plan is always intercepted by the gate: the `plan` class confirms
  # at L3/L4 and is denied below, so this body runs only if a future level ever
  # makes plans `auto`. It then does what the gate does, minus the card.
  t_plan <- ellmer::tool(
    function(goal, steps) {
      out <- propose_plan_from_args(list(goal = goal, steps = steps), actx)
      if (!isTRUE(out$ok)) return(list(ok = FALSE, code = out$code, error = out$reason, fix = out$fix))
      p <- actx$propose_plan(out$plan)
      list(ok = TRUE, plan_id = p$id, note = "Plan posted for approval.")
    },
    description = paste(
      "Propose an ordered multi-step plan for the user to approve ONCE; after",
      "approval the app runs the steps itself, pausing where checkpoint_after is",
      "set and halting on any failure. Only available at autonomy L3 or higher.",
      "Call describe_step for each step first so the parameters are sensible.",
      "The call is rejected with a plan id once the plan is shown to the user;",
      "do not call it again for the same goal — summarise the plan and wait.",
      "Prefer a checkpoint after a cross-validation step so the user can review",
      "results before prediction runs."),
    name = "propose_plan",
    arguments = list(
      goal  = ellmer::type_string("One sentence: what the plan achieves."),
      steps = ellmer::type_array(
        ellmer::type_object(
          step_id          = ellmer::type_string("Registry id of the step, e.g. 'me_cv'."),
          parameters       = gs4pb_param_arg(param_style,
            "Parameter overrides for this step. Omit to use what is on screen.",
            required = FALSE),
          checkpoint_after = ellmer::type_boolean(
            "Pause for the user's review after this step. Default FALSE.", required = FALSE)
        ),
        paste("The steps, in execution order (at most",
              GS4PB_PLAN_MAX_STEPS, "- the whole pipeline).")
      )
    ),
    annotations = class_annotations("compute_heavy", "Propose a multi-step plan")
  )

  t_plan_status <- ellmer::tool(
    function() {
      p <- actx$plan_store$get()
      if (is.null(p)) return(list(active = FALSE, note = "No plan has been proposed this session."))
      list(active = plan_is_live(p), id = p$id, status = p$status, goal = p$goal,
           current_step = p$current, n_steps = length(p$steps),
           steps = lapply(p$steps, function(s) list(
             index = s$index, step = s$step_id, status = s$status,
             checkpoint_after = s$checkpoint_after, ticket = s$ticket, message = s$message)),
           halted_because = if (identical(p$status, "halted")) p$reason else NULL,
           code = p$code)
    },
    description = "Where the current plan stands: status, current step, per-step outcomes.",
    name = "get_plan_status",
    annotations = class_annotations("read", "Read plan status")
  )

  t_plan_cancel <- ellmer::tool(
    function(reason = NULL) {
      if (is.null(actx$runner))
        return(list(ok = FALSE, error = "No plan runner in this session."))
      res <- pr_cancel(actx$runner, reason, cancel_job = actx$cancel_job)
      if (isTRUE(res$ok)) list(ok = TRUE, plan_id = res$plan$id, status = res$plan$status)
      else list(ok = FALSE, code = res$code, error = res$message)
    },
    description = paste(
      "Cancel the running plan (and the job it is waiting on). Use when the user",
      "asks to stop, or when you learn something that makes the remaining steps",
      "pointless. Never needs approval."),
    name = "cancel_plan",
    arguments = list(reason = ellmer::type_string("Why, in a few words.", required = FALSE)),
    annotations = class_annotations("plan_control", "Cancel the running plan")
  )

  # -- L4: retry a failed plan step --------------------------------------------
  # Judged by the `retry` class: auto at L4, denied everywhere else, so the
  # body is only ever reached at L4. One retry per step; the runner enforces
  # it and re-asks the governor (budget, deadline) before re-dispatching.
  t_retry <- ellmer::tool(
    function(parameters = NULL, reason = NULL) {
      if (is.null(actx$runner))
        return(list(ok = FALSE, error = "No plan runner in this session."))
      pa <- gs4pb_params_from_arg(parameters)
      if (!isTRUE(pa$ok)) return(list(ok = FALSE, code = pa$code, error = pa$reason))
      overrides <- pa$params
      res <- pr_retry(actx$runner, overrides, by = "agent")
      if (isTRUE(res$ok))
        list(ok = TRUE, plan_id = res$plan$id, status = res$plan$status,
             step = plan_current_step(res$plan)$step_id, adjusted = overrides,
             note = "Retry dispatched; you will receive a plan event with the outcome.")
      else list(ok = FALSE, code = res$code, error = res$message)
    },
    description = paste(
      "Retry the plan step that just failed, once, optionally with adjusted",
      "parameters merged over the approved ones. Only meaningful while a plan is",
      "waiting after a failure (you will have been told). Give parameters only",
      "when you can name a specific change likely to fix the cause; omit them to",
      "retry unchanged after what looks like a transient worker failure."),
    name = "retry_step",
    arguments = list(
      parameters = gs4pb_param_arg(param_style,
        "Parameter overrides for the retry. Omit to retry unchanged.",
        required = FALSE),
      reason = ellmer::type_string("Why this retry should succeed, in a few words.",
                                   required = FALSE)),
    annotations = class_annotations("compute_heavy", "Retry a failed plan step")
  )

  list(t_state, t_steps, t_describe, t_results, t_autonomy,
       t_navigate, t_prefill, t_run, t_plan, t_plan_status, t_plan_cancel, t_retry)
}

# Build and validate a plan from propose_plan's arguments. Shared by the gate
# (the normal path) and the tool body. Budget and deadline headroom come from
# the governor's policy and world, the same numbers autonomy_check() uses.
propose_plan_from_args <- function(args, actx) {
  steps <- args$steps
  if (is.null(steps) || !length(steps))
    return(plan_fail("EMPTY_PLAN", "The plan has no steps."))
  # Each step's bag may arrive as an object or as a JSON string, depending on
  # the provider's schema dialect; a malformed one is a refusal the model can
  # act on rather than a silently empty override set.
  bad <- NULL
  steps <- lapply(steps, function(s) {
    pr <- gs4pb_params_from_arg(s$parameters)
    if (!isTRUE(pr$ok) && is.null(bad)) bad <<- pr
    list(step_id          = s$step_id,
         overrides        = if (isTRUE(pr$ok)) pr$params else list(),
         checkpoint_after = isTRUE(s$checkpoint_after))
  })
  if (!is.null(bad))
    return(plan_fail(bad$code, bad$reason))

  cur <- actx$plan_store$get()
  if (plan_is_live(cur))
    return(plan_fail("PLAN_ACTIVE",
                     paste0("Plan ", cur$id, " is still ", cur$status, "."),
                     "Cancel it (cancel_plan) or wait for it to finish before proposing another."))

  pol   <- actx$policy()
  world <- tryCatch(actx$world(), error = function(e) list())
  budget_left <- if (!is.null(pol$budget$max_total_minutes))
    pol$budget$max_total_minutes - (world$minutes_used %||% 0) else NULL
  deadline_left <- if (!is.null(pol$budget$deadline))
    as.numeric(difftime(pol$budget$deadline, world$now %||% Sys.time(), units = "mins")) else NULL

  plan_validate(new_plan(NULL, args$goal %||% "", steps),
                actx$step_ctx, actx$registry,
                budget_left = budget_left, deadline_left = deadline_left,
                # So a step whose class always needs its own approval is
                # refused here rather than halting the plan it is inside.
                policy = pol)
}

# ── Refusal grammar and per-request guardrails ───────────────────────────────
# Everything the model learned about a refusal used to be one prose string; the
# structured code went to actx$log() and stopped there. Claude infers the right
# behaviour from the prose. A weaker model does not, and the three cases look
# alike in English while needing opposite responses:
#
#   never          — final at this level. Explain it and stop.
#   after_approval — it WORKED. A card is on screen and a human decides. The
#                    tool "error" is how a success is delivered, which is the
#                    most confusing thing in this design for a model that
#                    treats an error as transient and retries.
#   fix_and_retry  — the arguments were wrong. Fix what is named, call again.
#
# So every refusal now carries a tag the model can read mechanically, with the
# original prose kept verbatim after it. id= removes the "parse PL1 out of a
# sentence" dependency.
gate_refusal_text <- function(code, text, retry = "never", id = NULL) {
  kind <- switch(retry,
                 after_approval = "pending",
                 fix_and_retry  = "invalid",
                 "refused")
  paste0("[GS4PB ", kind, " code=", code,
         if (!is.null(id)) paste0(" id=", id) else "",
         " retry=", retry, "] ", text)
}

# Per-request ceilings. Generous by default: a real multi-step turn legitimately
# reads state, describes several steps and then proposes, which is a dozen calls
# before anything goes wrong.
gs4pb_turn_limits <- function() {
  n <- function(v, d) {
    x <- suppressWarnings(as.integer(Sys.getenv(v, unset = "")))
    if (is.na(x) || x < 1L) d else x
  }
  list(max_calls   = n("GS4PB_CHAT_MAX_TOOL_CALLS", 24L),
       max_repeats = n("GS4PB_CHAT_MAX_REPEAT_REFUSALS", 3L))
}

gate_turn_reset <- function(actx) {
  tn <- actx$turn
  if (is.null(tn)) return(invisible(NULL))
  tn$calls    <- 0L
  tn$refusals <- list()
  invisible(NULL)
}

# Counts the call and raises if the request has had enough. Deliberately called
# before the action class is resolved, so a model inventing tool names also
# burns budget instead of spinning for free.
gate_turn_tick <- function(actx, tool) {
  tn <- actx$turn
  if (is.null(tn)) return(invisible(NULL))
  lim <- gs4pb_turn_limits()
  tn$calls <- (tn$calls %||% 0L) + 1L
  if (tn$calls > lim$max_calls) {
    if (is.function(actx$log))
      actx$log(list(tool = tool, verdict = "deny", code = "TOOL_BUDGET_EXCEEDED"))
    if (!is.null(actx$run_log))
      rl_append(actx$run_log, "tool_call", tool = tool, verdict = "deny",
                code = "TOOL_BUDGET_EXCEEDED")
    ellmer::tool_reject(gate_refusal_text("TOOL_BUDGET_EXCEEDED", paste0(
      "This turn has used its ", lim$max_calls, " tool calls, so no further ",
      "tool call will run in it. Summarise what you established, say what you ",
      "still need, and stop. The user can ask you to continue.")))
  }
  invisible(NULL)
}

# Same tool refused for the same reason, over and over. The cap is what turns a
# model that ignores "do not retry" into one that fails honestly instead of
# posting duplicate proposals.
gate_turn_refusal_count <- function(actx, tool, code) {
  tn <- actx$turn
  if (is.null(tn)) return(1L)
  key <- paste0(tool, "::", code)
  n   <- (tn$refusals[[key]] %||% 0L) + 1L
  tn$refusals[[key]] <- n
  n
}

# The single exit for every refusal. Tags it, counts the repeat, and escalates
# to a terminal message once the same tool has been refused for the same reason
# too many times in one request.
gate_reject <- function(actx, code, text, retry = "never", id = NULL,
                        tool = NULL) {
  n   <- gate_turn_refusal_count(actx, tool %||% "?", code)
  lim <- gs4pb_turn_limits()
  if (n > lim$max_repeats) {
    if (is.function(actx$log))
      actx$log(list(tool = tool, verdict = "deny", code = "REFUSAL_LOOP"))
    if (!is.null(actx$run_log))
      rl_append(actx$run_log, "tool_call", tool = tool, verdict = "deny",
                code = "REFUSAL_LOOP")
    ellmer::tool_reject(gate_refusal_text("REFUSAL_LOOP", paste0(
      "You have called ", tool %||% "this tool", " ", n, " times in this turn ",
      "and been refused each time for the same reason (", code, "). Calling it ",
      "again will be refused again. Explain the refusal to the user in plain ",
      "language and stop.")))
  }
  ellmer::tool_reject(gate_refusal_text(code, text, retry, id))
}

# ── Registration + governor enforcement ──────────────────────────────────────
# The on_tool_request callback is the hard gate. tool_reject() throws, which
# ellmer turns into a tool error the model sees and can respond to — so a
# refusal becomes something it explains to the user rather than a crash.
#
# Note it rejects; it does not suspend. ellmer's own example blocks on
# utils::askYesNo(), which must not be copied here: blocking inside this
# callback would stall the Shiny reactive loop. A `confirm` verdict therefore
# does two things: it hands a fully-resolved proposal to the UI through
# actx$propose(), and it rejects the call with the proposal id so the model
# stops, explains, and waits. The user's click on the card — not the model —
# is what eventually executes it (approve_proposal() in approvals.R).
register_gs4pb_tools <- function(chat, actx, tools = NULL) {
  # The schema dialect is a property of the client, so it is decided here and
  # not by the caller. gs4pb_param_style() probes this provider rather than
  # matching its name; with provider.R absent (a test sourcing only this file)
  # the open-object form is kept, which is what every existing caller got.
  style <- if (exists("gs4pb_param_style", mode = "function"))
    gs4pb_param_style(chat) else "object"
  tools <- tools %||% gs4pb_agent_tools(actx, param_style = style)
  for (tl in tools) chat$register_tool(tl)

  # The model should know the rules of engagement up front rather than discover
  # them by being refused. Appended, not replaced: the GS expertise prompt
  # stays as it is.
  #
  # This used to end in `error = function(e) NULL`. On a client whose Chat
  # lacked the accessors, or whose setter threw, the tools registered and the
  # autonomy rules silently vanished — every "do not retry", every "wait for
  # approval", gone, with a fully armed tool set still in place. That is the
  # worst of the possible outcomes and it was invisible. Now the outcome is
  # recorded, logged and shown in the Assistant Model panel, and it is verified
  # after writing rather than assumed, because a wrapper could accept the
  # setter and ignore it.
  prompt_status <- local({
    if (!is.function(chat$get_system_prompt) || !is.function(chat$set_system_prompt))
      return(list(ok = FALSE, reason = paste(
        "this client has no system-prompt accessors, so the agent rules could",
        "not be installed")))
    tryCatch({
      cur <- chat$get_system_prompt()
      if (!is.null(cur) && grepl("=== AGENT ACTIONS ===", cur, fixed = TRUE))
        return(list(ok = TRUE, reason = NULL))
      chat$set_system_prompt(
        paste(cur %||% "", gs4pb_agent_prompt_section(), sep = "\n\n"))
      now <- tryCatch(chat$get_system_prompt(), error = function(e) NULL)
      if (is.null(now) || !grepl("=== AGENT ACTIONS ===", now, fixed = TRUE))
        list(ok = FALSE, reason = paste(
          "the agent rules were written to the system prompt but did not take",
          "effect"))
      else list(ok = TRUE, reason = NULL)
    }, error = function(e)
      list(ok = FALSE,
           reason = paste("installing the agent rules failed:", conditionMessage(e))))
  })

  if (!isTRUE(prompt_status$ok)) {
    message("AI Assistant: ", prompt_status$reason)
    if (!is.null(actx$run_log))
      rl_append(actx$run_log, "agent_prompt_missing", reason = prompt_status$reason)
  }
  if (is.function(actx$set_prompt_status)) actx$set_prompt_status(prompt_status)

  chat$on_tool_request(function(request) {
    nm   <- tool_request_name(request)
    args <- tool_request_args(request)
    reg  <- actx$registry

    # Before anything else, including resolving the action class: a model
    # inventing tool names must burn budget too, or it spins for free.
    gate_turn_tick(actx, nm)

    cls  <- tool_action_class(nm, args, reg)

    if (is.null(cls)) {
      actx$log(list(tool = nm, verdict = "deny", code = "UNREGISTERED_ACTION"))
      gate_reject(actx, "UNREGISTERED_ACTION", paste0(
        "'", nm, "' is not a recognised GS4PB action, so it was not run."),
        tool = nm)
    }

    # run_step carries per-step facts the governor needs (its cost) and two
    # refusals that belong before the governor: a step the assistant is not
    # allowed to start at any level, and one with no executor yet. Both would
    # otherwise reach the user as a card they can approve to no effect.
    step <- if (identical(nm, "run_step")) reg[[args$step_id %||% ""]] else NULL
    cost <- if (!is.null(step)) step$cost_minutes %||% 0 else 0
    if (!is.null(step)) {
      if (!isTRUE(step$agent_runnable)) {
        actx$log(list(tool = nm, class = cls, verdict = "deny",
                      code = "NOT_AGENT_RUNNABLE", step = step$id))
        gate_reject(actx, "NOT_AGENT_RUNNABLE", paste0(
          "'", step$id, "' (", step$title, ") must be started by the user — it ",
          "needs their file chooser or a manual input. Use navigate_to('",
          step$tab, "') and tell them what to do there."), tool = nm)
      }
      if (is.null(step$run)) {
        actx$log(list(tool = nm, class = cls, verdict = "deny",
                      code = "NOT_WIRED", step = step$id))
        gate_reject(actx, "NOT_WIRED", paste0(
          "'", step$id, "' cannot be started by the assistant in this version. ",
          "Use navigate_to('", step$tab, "') and set_parameters, then ask the ",
          "user to press Run."), tool = nm)
      }
    }

    v <- autonomy_check(actx$policy(), cls, cost, actx$world())
    actx$log(list(tool = nm, class = cls, verdict = v$verdict,
                  code = v$code, level = v$level, step = step$id))
    # A governor refusal is final for the level in force, so retry=never.
    if (!isTRUE(v$allowed))
      gate_reject(actx, v$code %||% "REFUSED", format(v), tool = nm)

    if (identical(v$verdict, "confirm") && identical(nm, "propose_plan")) {
      out <- propose_plan_from_args(args, actx)
      if (!isTRUE(out$ok)) {
        actx$log(list(tool = nm, class = cls, verdict = "deny", code = out$code,
                      reason = out$reason, level = v$level))
        # A malformed plan is the one case the model genuinely can fix, so it
        # is the only disposition that invites another call.
        gate_reject(actx, out$code %||% "PLAN_INVALID",
          paste0("Plan not proposed: ", out$reason,
                 if (!is.null(out$fix)) paste0(" ", out$fix) else ""),
          retry = "fix_and_retry", tool = nm)
      }
      p <- actx$propose_plan(out$plan)
      if (!is.null(actx$run_log))
        rl_append(actx$run_log, "plan_proposed", plan_id = p$id, goal = p$goal,
                  n_steps = length(p$steps), minutes = out$total_minutes,
                  source = "agent", level = v$level)
      actx$log(list(tool = nm, class = cls, verdict = "confirm", code = "PROPOSED",
                    level = v$level, plan_id = p$id))
      # This is a SUCCESS being delivered as a tool error — the card is on
      # screen. retry=after_approval and id= say so mechanically, so a model
      # that would otherwise read "error" as "transient" has something better
      # than prose to go on.
      gate_reject(actx, "PLAN_PROPOSED", paste0(
        "Plan ", p$id, " (", length(p$steps), " steps, ~", out$total_minutes,
        " min) has been shown to the user for approval; it runs only if they ",
        "approve, and then the app runs every step itself. Do NOT call ",
        "propose_plan or run_step for these steps. Summarise the plan in a few ",
        "lines — say which step pauses for review — and wait."),
        retry = "after_approval", id = p$id, tool = nm)
    }

    if (identical(v$verdict, "confirm")) {
      # Only run_step can draw `confirm` here (the matrix confirms compute and
      # external classes; plans were handled above). Guard anyway.
      if (is.null(step))
        gate_reject(actx, "NO_APPROVAL_FLOW", paste0(
          format(v), " This action needs the user's approval, but no approval ",
          "flow exists for '", nm, "'."), tool = nm)

      # Resolve + validate + preconditions NOW, so the user is never shown a
      # card for something that would be refused the moment they approve it.
      pr <- gs4pb_params_from_arg(args$parameters)
      if (!isTRUE(pr$ok)) {
        actx$log(list(tool = nm, class = cls, verdict = "deny", code = pr$code,
                      step = step$id, reason = pr$reason))
        gate_reject(actx, pr$code, pr$reason, retry = "fix_and_retry", tool = nm)
      }
      overrides <- pr$params
      chk <- check_step(step$id, actx$step_ctx, overrides = overrides, registry = reg)
      if (!isTRUE(chk$ok)) {
        actx$log(list(tool = nm, class = cls, verdict = "deny", code = chk$code,
                      step = step$id, reason = chk$reason))
        gate_reject(actx, chk$code %||% "STEP_INVALID",
                    paste0("Not proposed: ", format(chk)),
                    retry = "fix_and_retry", tool = nm)
      }

      p <- actx$propose(new_proposal(NULL, step, params = chk$params,
                                     overrides = overrides, class = cls,
                                     tool = nm, verdict = v))
      if (!is.null(actx$run_log))
        rl_append(actx$run_log, "proposal", proposal_id = p$id, step = step$id,
                  params = overrides, source = "agent", level = v$level)
      actx$log(list(tool = nm, class = cls, verdict = "confirm", code = "PROPOSED",
                    level = v$level, step = step$id, proposal_id = p$id))

      gate_reject(actx, "PROPOSED", paste0(
        "Proposal ", p$id, " (run ", step$id,
        if (length(overrides)) paste0(" with ", rl_format_params(overrides)) else "",
        ") has been shown to the user for approval; it runs only if they approve. ",
        "Do NOT call run_step again for this step. Briefly tell the user what ",
        "you proposed and why, then wait for their decision."),
        retry = "after_approval", id = p$id, tool = nm)
    }
    invisible(NULL)
  })

  invisible(chat)
}

# What the model is told about acting, appended to the system prompt once the
# tools exist. Kept short: the tool descriptions carry the per-tool detail.
gs4pb_agent_prompt_section <- function() {
  paste(
    "=== AGENT ACTIONS ===",
    "You have tools that read pipeline state, move the user between tabs, fill in",
    "parameters, and (run_step) start pipeline steps. What you may do is governed",
    "by an autonomy level the user controls (get_autonomy). Rules:",
    "- Prefer reading state with tools over asking the user for facts you can look up.",
    "- Before proposing or starting a step, call describe_step and check",
    "  list_available_steps so you never propose something that is blocked.",
    "- At L2 a run_step call becomes a PROPOSAL the user must approve. When a call",
    "  is rejected with a proposal id, do not retry it: summarise what you proposed",
    "  in one or two sentences and stop. You will receive an '[Approval event]'",
    "  message with the outcome; respond to it briefly.",
    "- At L3 or higher, for work spanning several steps use propose_plan ONCE: the",
    "  user approves the whole plan and the app then runs every step itself. You",
    "  will receive '[Plan event]' messages as steps finish, at checkpoints, and if",
    "  it halts; respond briefly and never call run_step for a step the plan owns.",
    "  Recommend a checkpoint after cross-validation so results are reviewed before",
    "  prediction. cancel_plan stops a running plan and needs no approval.",
    "- At L4 only: when a plan step fails you receive the failure and may call",
    "  retry_step ONCE, with adjusted parameters if you can name a specific fix.",
    "  Never retry a governor refusal (budget, deadline, level); explain it instead.",
    "- A refusal from the governor is final for that level. Explain it plainly and",
    "  tell the user which level would allow it, if any. Never suggest workarounds.",
    "- Never restate every parameter; name only the ones you are changing and why.",
    "- Long steps run in the background and their results appear in the pipeline",
    "  state later. Do not poll; say what to expect and when.",
    "",
    "Every tool refusal carries a tag you can read mechanically:",
    "  [GS4PB <kind> code=<CODE> id=<ID> retry=<never|after_approval|fix_and_retry>]",
    "- retry=never          The answer will not change this turn. Explain it to",
    "                       the user and stop. Do not call that tool again.",
    "- retry=after_approval The work SUCCEEDED and is on screen for the user to",
    "                       approve; the tag's id is the proposal or plan id. Call",
    "                       no further tools. Summarise what you proposed and wait",
    "                       for the '[Approval event]' or '[Plan event]' message.",
    "- retry=fix_and_retry  Your arguments were wrong. Fix exactly what the",
    "                       message names, then call once more.",
    "A turn has a tool-call budget. code=TOOL_BUDGET_EXCEEDED or code=REFUSAL_LOOP",
    "means you have run out: stop calling tools, summarise, and let the user",
    "decide what to do next.",
    sep = "\n")
}

# ellmer's ContentToolRequest carries the tool name; read it defensively so a
# field rename in a future version degrades to a refusal rather than an error.
tool_request_name <- function(request) {
  nm <- tryCatch(request@name, error = function(e) NULL)
  if (is.null(nm)) nm <- tryCatch(request$name, error = function(e) NULL)
  if (is.null(nm))
    nm <- tryCatch(request@tool@name, error = function(e) NULL)
  if (is.null(nm)) "" else as.character(nm)[1]
}

# Same for the arguments (a named list, possibly empty).
tool_request_args <- function(request) {
  a <- tryCatch(request@arguments, error = function(e) NULL)
  if (is.null(a)) a <- tryCatch(request$arguments, error = function(e) NULL)
  if (is.null(a) || !is.list(a)) list() else a
}

`%||%` <- function(a, b) if (is.null(a)) b else a
