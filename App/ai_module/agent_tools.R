# agent_tools.R — ellmer tools built from the action registry
#
# The registry's parameter specs are compiled into ellmer type_* schemas, so a
# step's parameters are declared exactly once (in action_registry.R) and the
# tool schema is generated rather than hand-written. A parameter added there
# appears here automatically, and cannot drift out of sync.
#
# Phase 3 ships the L0/L1 surface: reading state, describing steps, navigating,
# and prefilling parameters. Nothing here starts a pipeline run — run_step and
# the approval flow arrive in Phase 4.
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
#   log(entry)                       — run log
agent_ctx <- function(step_ctx,
                      registry,
                      policy           = autonomy_policy(),
                      world            = function() list(),
                      request_navigate = function(tab) invisible(NULL),
                      request_prefill  = function(step_id, params) invisible(NULL),
                      log              = function(entry) invisible(NULL)) {
  force(step_ctx); force(registry)
  list(step_ctx = step_ctx, registry = registry,
       policy = if (is.function(policy)) policy else function() policy,
       world = world,
       request_navigate = request_navigate,
       request_prefill = request_prefill,
       log = log)
}

# Map a tool name to the action class the governor should judge it by.
GS4PB_TOOL_CLASSES <- c(
  get_pipeline_state   = "read",
  list_available_steps = "read",
  describe_step        = "read",
  get_results          = "read",
  get_autonomy         = "read",
  navigate_to          = "navigate",
  set_parameters       = "prefill"
)

# ── The tools ────────────────────────────────────────────────────────────────
gs4pb_agent_tools <- function(actx) {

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
      params <- as.list(parameters)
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
      parameters = ellmer::type_object(
        .description = "Parameter names and values to set.",
        .additional_properties = TRUE)
    ),
    annotations = class_annotations("prefill", "Fill in parameters")
  )

  list(t_state, t_steps, t_describe, t_results, t_autonomy,
       t_navigate, t_prefill)
}

# ── Registration + governor enforcement ──────────────────────────────────────
# The on_tool_request callback is the hard gate. tool_reject() throws, which
# ellmer turns into a tool error the model sees and can respond to — so a
# refusal becomes something it explains to the user rather than a crash.
#
# Note it rejects; it does not suspend. ellmer's own example blocks on
# utils::askYesNo(), which must not be copied here: blocking inside this
# callback would stall the Shiny reactive loop. A `confirm` verdict therefore
# rejects with an explanation, and Phase 4 adds the approval card that lets the
# user re-submit the intent.
register_gs4pb_tools <- function(chat, actx, tools = NULL) {
  tools <- tools %||% gs4pb_agent_tools(actx)
  for (tl in tools) chat$register_tool(tl)

  chat$on_tool_request(function(request) {
    nm <- tool_request_name(request)
    # `[[` on a named vector errors for a missing name rather than returning
    # NULL, which would turn the fail-closed path into an opaque R error
    # instead of a proper tool rejection. Check membership first.
    cls <- if (nm %in% names(GS4PB_TOOL_CLASSES))
      GS4PB_TOOL_CLASSES[[nm]] else NULL

    if (is.null(cls)) {
      actx$log(list(tool = nm, verdict = "deny", code = "UNREGISTERED_ACTION"))
      ellmer::tool_reject(paste0(
        "'", nm, "' is not a recognised GS4PB action, so it was not run."))
    }

    v <- autonomy_check(actx$policy(), cls, 0, actx$world())
    actx$log(list(tool = nm, class = cls, verdict = v$verdict,
                  code = v$code, level = v$level))
    if (!isTRUE(v$allowed)) ellmer::tool_reject(format(v))
    if (identical(v$verdict, "confirm"))
      ellmer::tool_reject(paste0(
        format(v), " This action needs the user's approval, which is not yet ",
        "wired up. Tell them what you would do and let them run it."))
    invisible(NULL)
  })

  invisible(chat)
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

`%||%` <- function(a, b) if (is.null(a)) b else a
