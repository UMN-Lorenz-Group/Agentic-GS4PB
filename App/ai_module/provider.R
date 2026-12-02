# ai_module/provider.R — which model answers, on whose account, at which endpoint.
#
# Everything provider-specific in the app lives in this file. Before it there was
# one call to ellmer::chat_anthropic() in chat_module.R and the provider was
# therefore a build-time decision: anyone deploying the container had to bring
# our provider rather than their own.
#
# The whole mechanism is ellmer::chat(), which splits "provider/model" on the
# slash, looks up ellmer::chat_<provider> and calls it. So every provider ellmer
# ships reaches us through one code path, and chat_openai_compatible covers any
# OpenAI-compatible endpoint — an institutional LiteLLM gateway, OpenRouter,
# vLLM, LM Studio, a self-hosted model.
#
# Two rules shape the rest:
#
#   1. A deployment that sets only ANTHROPIC_API_KEY must behave exactly as it
#      did before this file existed. GS4PB_CHAT_MODEL keeps its old meaning (a
#      model id, not a "provider/model" spec) because it is already baked into
#      HPC launch scripts and the architecture doc. GS4PB_CHAT_PROVIDER is the
#      one new knob and defaults to anthropic.
#
#   2. No API key value is ever stored in the config this file returns. The
#      config carries the NAME of the variable a key would come from and a
#      boolean; gs4pb_make_chat() re-reads the value from the environment at the
#      moment it builds the client. That way no amount of rendering, logging or
#      printing a config object can leak a key.

# ── Provider tables ──────────────────────────────────────────────────────────
# Only the facts ellmer does not tell us about itself.

GS4PB_PROVIDER_DEFAULT <- "anthropic"

# Anthropic under both of its ellmer names. Used for the prompt-cache note and
# the one provider-specific sentence in the privacy notice — not for argument
# selection, which is done by inspecting formals (see gs4pb_provider_accepts).
GS4PB_ANTHROPIC_PROVIDERS <- c("anthropic", "claude")

# A model default is only honest where we have actually validated one.
GS4PB_PROVIDER_DEFAULT_MODEL <- list(
  anthropic = "claude-opus-4-8",
  claude    = "claude-opus-4-8"
)

# The environment variable each provider's ellmer constructor reads when no key
# is passed explicitly. Read out of ellmer 0.4.1's own key resolvers; several
# providers accept more than one name, and the chain-credential providers get
# NA because naming a single variable for them would be wrong.
#
# ellmer::has_credentials() cannot stand in for this: it only knows openai,
# claude and snowflake, and aborts on anything else.
GS4PB_PROVIDER_KEYS <- list(
  anthropic         = "ANTHROPIC_API_KEY",
  claude            = "ANTHROPIC_API_KEY",
  openai            = "OPENAI_API_KEY",
  openai_compatible = "OPENAI_API_KEY",
  azure_openai      = "AZURE_OPENAI_API_KEY",
  google_gemini     = c("GOOGLE_API_KEY", "GEMINI_API_KEY"),
  ollama            = "OLLAMA_API_KEY",
  vllm              = "VLLM_API_KEY",
  openrouter        = "OPENROUTER_API_KEY",
  groq              = "GROQ_API_KEY",
  mistral           = "MISTRAL_API_KEY",
  deepseek          = "DEEPSEEK_API_KEY",
  perplexity        = "PERPLEXITY_API_KEY",
  cloudflare        = "CLOUDFLARE_API_KEY",
  huggingface       = "HUGGINGFACE_API_KEY",
  github            = "GITHUB_PAT",
  portkey           = "PORTKEY_API_KEY",
  # Credential chains rather than a single key: profiles, tokens, workspace
  # config files, instance metadata. We decline to guess.
  google_vertex     = NA_character_,
  lmstudio          = NA_character_,
  databricks        = NA_character_,
  snowflake         = NA_character_,
  aws_bedrock       = NA_character_
)

# Default endpoints, for the reachability probe only. Deliberately short: a
# wrong guess here produces a false "unreachable" pointed at a host we never
# contact, which is exactly the bug this replaces.
GS4PB_PROVIDER_ENDPOINTS <- list(
  anthropic     = "https://api.anthropic.com/v1",
  claude        = "https://api.anthropic.com/v1",
  openai        = "https://api.openai.com/v1",
  google_gemini = "https://generativelanguage.googleapis.com/v1beta/"
)

# Providers with no default endpoint of their own: the deployer must say where.
GS4PB_PROVIDER_NEEDS_BASE_URL <- c("openai_compatible")

# Providers that read a key variable but do not require one. A locally served
# model usually has no key at all, so refusing to start without one would make
# the most obvious offline deployment impossible. The variable name is still
# reported, so a gateway in front of Ollama can be given a key if it wants one.
GS4PB_PROVIDER_KEY_OPTIONAL <- c("ollama", "lmstudio", "vllm")

GS4PB_PROVIDER_LABELS <- list(
  anthropic         = "Anthropic",
  claude            = "Anthropic",
  openai            = "OpenAI",
  openai_compatible = "OpenAI-compatible endpoint",
  azure_openai      = "Azure OpenAI",
  google_gemini     = "Google Gemini",
  google_vertex     = "Google Vertex AI",
  aws_bedrock       = "AWS Bedrock",
  ollama            = "Ollama",
  lmstudio          = "LM Studio",
  vllm              = "vLLM",
  openrouter        = "OpenRouter",
  huggingface       = "Hugging Face"
)

# ── ellmer introspection ─────────────────────────────────────────────────────
# Which optional arguments a provider accepts is a question ellmer can answer
# itself, so we ask it rather than keeping a table that would drift. This is
# what keeps `cache` (Anthropic-only) from reaching chat_openai() as an
# unused-argument error, and `api_key` from reaching a constructor that has no
# such parameter.
#
# All of it degrades to "assume yes, refuse nothing" when ellmer is absent, so
# the config functions stay testable in an environment without it.

gs4pb_ellmer_available <- function()
  requireNamespace("ellmer", quietly = TRUE)

gs4pb_provider_fn <- function(provider) {
  if (!gs4pb_ellmer_available()) return(NULL)
  get0(paste0("chat_", provider), envir = asNamespace("ellmer"),
       mode = "function", ifnotfound = NULL)
}

gs4pb_provider_accepts <- function(provider, arg) {
  fn <- gs4pb_provider_fn(provider)
  if (is.null(fn)) return(TRUE)        # unknown or no ellmer: let the call decide
  arg %in% names(formals(fn))
}

# Which argument carries the endpoint. Nearly every constructor calls it
# base_url, but chat_azure_openai calls it `endpoint` — so a single hard-coded
# `base_url` would silently drop GS4PB_CHAT_BASE_URL for Azure, which is the
# exact class of unused-argument bug this file exists to prevent. Asking for
# the name rather than assuming it also means a provider that invents a third
# spelling degrades to "not passed" instead of an error.
gs4pb_provider_url_arg <- function(provider) {
  for (a in c("base_url", "endpoint"))
    if (gs4pb_provider_accepts(provider, a)) return(a)
  NA_character_
}

# Every provider this ellmer build can reach, for the error message when the
# configured one does not exist. Derived from the namespace, so it is correct
# for whatever version is installed.
gs4pb_known_providers <- function() {
  if (!gs4pb_ellmer_available()) return(character(0))
  nm <- grep("^chat_", getNamespaceExports("ellmer"), value = TRUE)
  sort(setdiff(sub("^chat_", "", nm), "openai_compatible_test"))
}

# ── Reading the environment ──────────────────────────────────────────────────

# Accepts "anthropic", "chat_anthropic" and "anthropic/claude-opus-4-8" alike.
# The third form is not documented, but it is what ellmer itself takes and
# someone will inevitably write it here; silently doing the right thing beats a
# puzzling failure.
gs4pb_chat_provider <- function() {
  raw <- tolower(trimws(Sys.getenv("GS4PB_CHAT_PROVIDER", unset = "")))
  if (!nzchar(raw)) return(GS4PB_PROVIDER_DEFAULT)
  sub("^chat_", "", strsplit(raw, "/", fixed = TRUE)[[1]][1])
}

# Kept under its original name and with its original meaning: a model id. Only
# the default changed, from a hard-coded Claude id to one that depends on the
# provider — and it is still that Claude id when the provider is Anthropic.
gs4pb_chat_model <- function() {
  m <- trimws(Sys.getenv("GS4PB_CHAT_MODEL", unset = ""))
  if (nzchar(m)) return(m)

  # "anthropic/claude-opus-4-8" in GS4PB_CHAT_PROVIDER names the model too.
  raw <- trimws(Sys.getenv("GS4PB_CHAT_PROVIDER", unset = ""))
  if (grepl("/", raw, fixed = TRUE)) {
    parts <- strsplit(raw, "/", fixed = TRUE)[[1]]
    tail  <- paste(parts[-1], collapse = "/")
    if (nzchar(tail)) return(tail)
  }

  GS4PB_PROVIDER_DEFAULT_MODEL[[gs4pb_chat_provider()]] %||% ""
}

gs4pb_chat_spec <- function()
  paste0(gs4pb_chat_provider(), "/", gs4pb_chat_model())

# Accepted names for this provider's key, most conventional first.
gs4pb_provider_key_vars <- function(provider)
  GS4PB_PROVIDER_KEYS[[provider]] %||% NA_character_

# Optional sampling parameters, provider-neutral through ellmer::params().
# Worth having here because a weaker model often needs max_tokens raised or
# temperature lowered before it will follow the tool-use contract.
gs4pb_chat_params <- function() {
  temp <- suppressWarnings(as.numeric(
    Sys.getenv("GS4PB_CHAT_TEMPERATURE", unset = "")))
  maxt <- suppressWarnings(as.integer(
    Sys.getenv("GS4PB_CHAT_MAX_TOKENS", unset = "")))
  if (is.na(temp) && is.na(maxt)) return(NULL)
  if (!gs4pb_ellmer_available()) return(NULL)
  ellmer::params(temperature = if (is.na(temp)) NULL else temp,
                 max_tokens  = if (is.na(maxt)) NULL else maxt)
}

# ── The resolved configuration ───────────────────────────────────────────────
# One call answers every question the rest of the app asks about the provider.
# Note what is absent: the key value. See rule 2 at the top of this file.

gs4pb_provider_config <- function() {
  provider <- gs4pb_chat_provider()
  model    <- gs4pb_chat_model()
  base_url <- trimws(Sys.getenv("GS4PB_CHAT_BASE_URL", unset = ""))

  vars      <- gs4pb_provider_key_vars(provider)
  named     <- vars[!is.na(vars)]
  key_known <- length(named) > 0
  override  <- nzchar(Sys.getenv("GS4PB_CHAT_API_KEY", unset = ""))

  # Which variable the key was actually found in, so the status panel can say
  # so without reading the value.
  present <- if (length(named))
    named[vapply(named, function(v) nzchar(Sys.getenv(v, unset = "")),
                 logical(1))] else character(0)
  key_var <- if (override) "GS4PB_CHAT_API_KEY"
             else if (length(present)) present[[1]]
             else NA_character_

  endpoint <- if (nzchar(base_url)) base_url
              else GS4PB_PROVIDER_ENDPOINTS[[provider]] %||% NA_character_

  cfg <- list(
    provider      = provider,
    model         = model,
    spec          = paste0(provider, "/", model),
    label         = GS4PB_PROVIDER_LABELS[[provider]] %||% provider,
    base_url      = base_url,
    endpoint      = endpoint,
    url_arg       = gs4pb_provider_url_arg(provider),
    cache_used    = gs4pb_provider_accepts(provider, "cache"),
    # Whether nothing leaves the user's own network. The privacy notice says
    # something materially different in that case, so it is worth deriving
    # rather than leaving the user to infer it from a URL.
    local_endpoint = provider %in% c("ollama", "lmstudio") ||
      grepl("^https?://(localhost|127\\.0\\.0\\.1|\\[::1\\]|0\\.0\\.0\\.0|host\\.docker\\.internal)([:/]|$)",
            base_url) ||
      grepl("^https?://(10\\.|192\\.168\\.|172\\.(1[6-9]|2[0-9]|3[01])\\.)", base_url),
    key_vars      = vars,
    key_var       = key_var,              # where it was found, or NA
    key_expected  = if (key_known) named[[1]] else NA_character_,
    key_known     = key_known,
    key_required  = key_known && !(provider %in% GS4PB_PROVIDER_KEY_OPTIONAL),
    key_present   = override || length(present) > 0,
    is_anthropic  = provider %in% GS4PB_ANTHROPIC_PROVIDERS,
    cache         = Sys.getenv("GS4PB_CHAT_CACHE", unset = "5m"),
    params        = gs4pb_chat_params(),
    ok            = TRUE,
    code          = "OK",
    reason        = NULL,
    warnings      = character(0)
  )

  # Settings that will have no effect. Silently ignoring a variable the
  # deployer deliberately set is how an afternoon disappears, so they are
  # collected and shown in the status panel rather than dropped.
  if (nzchar(base_url) && is.na(cfg$url_arg))
    cfg$warnings <- c(cfg$warnings, paste0(
      "GS4PB_CHAT_BASE_URL is ignored: provider '", provider, "' has no ",
      "endpoint argument, so its URL is fixed."))
  if (override && !gs4pb_provider_accepts(provider, "credentials") &&
      !gs4pb_provider_accepts(provider, "api_key"))
    cfg$warnings <- c(cfg$warnings, paste0(
      "GS4PB_CHAT_API_KEY is ignored: provider '", provider, "' takes no key ",
      "argument and resolves credentials itself."))
  if (nzchar(cfg$cache) && !isTRUE(cfg$cache_used) &&
      nzchar(Sys.getenv("GS4PB_CHAT_CACHE", unset = "")))
    cfg$warnings <- c(cfg$warnings, paste0(
      "GS4PB_CHAT_CACHE is ignored: provider '", provider,
      "' does not support prompt caching."))

  bad <- function(code, reason) {
    cfg$ok <- FALSE; cfg$code <- code; cfg$reason <- reason; cfg
  }

  # Ordered so the deployer is told the first thing that is actually wrong,
  # rather than a cascade.
  if (gs4pb_ellmer_available() && is.null(gs4pb_provider_fn(provider))) {
    known <- gs4pb_known_providers()
    return(bad("UNKNOWN_PROVIDER", paste0(
      "GS4PB_CHAT_PROVIDER is set to '", provider, "', which this build of ",
      "ellmer has no chat_", provider, "() for. Available providers: ",
      paste(known, collapse = ", "), ".")))
  }

  if (!nzchar(model))
    return(bad("NO_MODEL", paste0(
      "GS4PB_CHAT_MODEL is not set, and there is no default model for ",
      "provider '", provider, "'. Set GS4PB_CHAT_MODEL to a model id that ",
      "provider serves.")))

  if (provider %in% GS4PB_PROVIDER_NEEDS_BASE_URL && !nzchar(base_url) &&
      !nzchar(Sys.getenv("OPENAI_BASE_URL", unset = "")))
    return(bad("NO_BASE_URL", paste0(
      "Provider '", provider, "' has no endpoint of its own. Set ",
      "GS4PB_CHAT_BASE_URL to the base URL of your API (for example ",
      "https://api.example.edu/v1).")))

  # A provider whose credentials we cannot name is not an error: it may be
  # using a profile, an instance role or no key at all. Neither is a locally
  # served model, which is why key_required and key_known differ.
  if (isTRUE(cfg$key_required) && !cfg$key_present)
    return(bad("NO_KEY", paste0(
      cfg$key_expected, " is not set. Pass it at run time — ",
      "docker run -e ", cfg$key_expected, "=... — or set GS4PB_CHAT_API_KEY. ",
      "For local development put it in .Renviron and reload the app.")))

  cfg
}

# "Anthropic · claude-opus-4-8"
gs4pb_provider_label <- function(cfg = gs4pb_provider_config())
  paste0(cfg$label, " · ", if (nzchar(cfg$model)) cfg$model else "(no model set)")

# ── Building the client ──────────────────────────────────────────────────────
# The single construction site in the app. Optional arguments are offered only
# to constructors that declare them, so one call covers every provider.

# Split from gs4pb_make_chat() so the arguments can be inspected with no key
# and no network. The test that matters most — that no provider is ever handed
# an argument its constructor does not declare — runs against this.
#
# include_key defaults to FALSE: the returned list is then safe to print, log
# or assert on. Only gs4pb_make_chat() asks for TRUE.
gs4pb_chat_args <- function(cfg, system_prompt = NULL, include_key = FALSE) {
  # echo = "none" explicitly. ellmer::chat() would default it to "none" anyway,
  # but check_echo(NULL) can resolve to "output" in an interactive session, and
  # the app is sometimes driven from an R console (harness_agent.R). Saying it
  # keeps a Shiny run and a console run identical.
  args <- list(name = cfg$spec, system_prompt = system_prompt, echo = "none")

  url_arg <- gs4pb_provider_url_arg(cfg$provider)
  if (nzchar(cfg$base_url) && !is.na(url_arg))
    args[[url_arg]] <- cfg$base_url

  # Prompt caching. The ~8k-token system prompt and the tool schemas are a
  # stable prefix, read back at roughly 10% of input price on every turn after
  # the first, so it is worth having wherever it exists. "1h" is NOT a free
  # upgrade — Anthropic bills cache writes at 125% for 5m and 200% for 1h, so
  # the longer TTL only pays off when a session reliably has gaps longer than
  # five minutes.
  #
  # Asked of the constructor rather than matched against a provider allowlist:
  # in ellmer 0.4.1 both chat_anthropic and chat_aws_bedrock take `cache`, and
  # an allowlist of "anthropic, claude" would have silently dropped caching on
  # Bedrock. Everyone else never sees the argument, which is what kept it from
  # reaching chat_openai() as an unused-argument error.
  if (nzchar(cfg$cache) && gs4pb_provider_accepts(cfg$provider, "cache"))
    args$cache <- cfg$cache

  if (!is.null(cfg$params)) args$params <- cfg$params

  # Read here, never carried in cfg: the value must not live in an object that
  # anything else can render or log.
  #
  # `credentials` in preference to `api_key`: ellmer deprecated api_key in
  # 0.4.0 and warns about it on every start-up, which a deployer would
  # reasonably read as a misconfiguration. It takes a function returning the
  # key, which also keeps the value out of the Chat object's own fields.
  if (isTRUE(include_key)) {
    key <- Sys.getenv("GS4PB_CHAT_API_KEY", unset = "")
    if (nzchar(key)) {
      if (gs4pb_provider_accepts(cfg$provider, "credentials"))
        args$credentials <- local({ k <- key; function() k })
      else if (gs4pb_provider_accepts(cfg$provider, "api_key"))
        args$api_key <- key
    }
  }

  args
}

gs4pb_make_chat <- function(system_prompt = NULL, cfg = gs4pb_provider_config()) {
  if (!isTRUE(cfg$ok)) stop(cfg$reason, call. = FALSE)
  do.call(ellmer::chat, gs4pb_chat_args(cfg, system_prompt, include_key = TRUE))
}

# ── Endpoint reachability ────────────────────────────────────────────────────
# The pipeline runs fine offline; the assistant does not. This reports; it does
# not gate.
#
# It probes the endpoint we are actually configured to use. The version before
# it always probed api.anthropic.com, so a self-hosted or air-gapped deployment
# was told its assistant was unreachable while naming a host it never contacts.
#
# Three outcomes, and the middle one matters: ok = NA means "we do not know
# this provider's endpoint", which is not the same as unreachable and must not
# be rendered as a failure.
gs4pb_endpoint_reachable <- function(timeout_sec = 5,
                                     cfg = gs4pb_provider_config()) {
  if (isTRUE(cfg$key_required) && !isTRUE(cfg$key_present))
    return(list(ok = FALSE, code = "NO_KEY",
                reason = paste0(cfg$key_expected, " is not set.")))

  ep <- cfg$endpoint
  if (is.null(ep) || is.na(ep) || !nzchar(ep))
    return(list(ok = NA, code = "UNKNOWN", reason = NULL))

  if (!requireNamespace("httr2", quietly = TRUE))
    return(list(ok = NA, code = "UNKNOWN", reason = NULL))

  host <- tryCatch(httr2::url_parse(ep)$hostname, error = function(e) ep)

  # httr2, not url(). A base::url() connection reports failure for reasons that
  # have nothing to do with reachability and can take the R process down with
  # it; httr2 is also what ellmer itself uses, so this tests the same path the
  # real request will take and adds no dependency.
  #
  # ANY HTTP status counts as reachable — including 401 and 404. The probe is
  # deliberately unauthenticated and the path may not exist on a gateway, so an
  # error status is positive proof the endpoint answered. Only a
  # connection-level failure (DNS, refused, timeout) means unreachable.
  res <- tryCatch({
    resp <- httr2::req_perform(
      httr2::req_error(
        httr2::req_timeout(httr2::request(ep), timeout_sec),
        is_error = function(x) FALSE))
    list(reached = TRUE, status = httr2::resp_status(resp))
  }, error = function(e) list(reached = FALSE, msg = conditionMessage(e)))

  if (isTRUE(res$reached))
    return(list(ok = TRUE, code = "OK", status = res$status, reason = NULL))

  list(ok = FALSE, code = "UNREACHABLE",
       reason = paste0(
         host, " could not be reached (", res$msg, "). The pipeline works ",
         "normally; the AI assistant will not. On HPC this usually means the ",
         "compute node has no outbound internet."))
}

# ── Tool-schema dialect ──────────────────────────────────────────────────────
# Four of the agent's tools take an open-ended parameter bag, declared as
# ellmer::type_object(.additional_properties = TRUE), because the parameter set
# is per pipeline step and resolved from the registry at runtime while a tool
# schema is fixed at registration.
#
# ellmer 0.4.1 cannot serialise that for the OpenAI schema. It is not a
# gateway's strictness and not a model's behaviour: ellmer itself aborts with
# "`.additional_properties` not supported for OpenAI." before any request is
# made. Measured against the UMN gateway with gemini-4-argon on 2026-11-26 —
# connectivity was fine and every single tool call failed client-side.
#
# So a provider whose schema rejects the open object gets the same bag as a
# JSON string instead, parsed back on arrival.
#
# The capability is PROBED, not assumed from a provider name. It costs nothing,
# needs no network, and cannot drift the way an allowlist would.
gs4pb_schema_supports_open_object <- function(chat) {
  if (is.null(chat) || !gs4pb_ellmer_available()) return(FALSE)
  tryCatch({
    provider <- if (is.function(chat$get_provider)) chat$get_provider() else chat
    as_json <- get("as_json", envir = asNamespace("ellmer"))
    as_json(provider, ellmer::type_object(.additional_properties = TRUE))
    TRUE
  },
  # Any failure — the provider rejecting it, or a future ellmer renaming the
  # internal — resolves to the JSON form, which works everywhere.
  error = function(e) FALSE)
}

# "object" | "json". GS4PB_CHAT_PARAM_STYLE forces one; "auto" (the default)
# probes. With no client to probe, the answer is the form that always works.
gs4pb_param_style <- function(chat = NULL) {
  forced <- tolower(trimws(Sys.getenv("GS4PB_CHAT_PARAM_STYLE", unset = "auto")))
  if (forced %in% c("object", "json")) return(forced)
  if (isTRUE(gs4pb_schema_supports_open_object(chat))) "object" else "json"
}

# ── What the status panel shows ──────────────────────────────────────────────
# Returns plain data — a list of list(ok, label, value) rows — so this file
# stays Shiny-free and the no-key-leak property is testable without rendering
# anything. The caller turns the rows into HTML.
#
# There is no key value to leak here because there is none in cfg to begin
# with. Nor is there a prefix, a suffix, a length or a hash: "sk-ant-api03-…"
# plus a length identifies an account family, and the last four characters are
# what a support desk accepts as proof of identity. A boolean answers the only
# question a deployer actually has, which is whether the container saw the key.
gs4pb_provider_status <- function(cfg = gs4pb_provider_config(),
                                  probe = NULL,
                                  prompt_ok = NULL) {
  row <- function(ok, label, value) list(ok = ok, label = label, value = value)

  cred <- if (!cfg$key_known)
            "resolved by the provider (profile or SDK credentials)"
          else if (isTRUE(cfg$key_present))
            paste0(cfg$key_var, " — found")
          else if (!isTRUE(cfg$key_required))
            paste0(cfg$key_expected, " — not set (not required here)")
          else
            paste0(cfg$key_expected, " — not set")

  rows <- list(
    row(isTRUE(cfg$ok), "Status",
        if (isTRUE(cfg$ok)) "configured" else paste0("unavailable (", cfg$code, ")")),
    row(TRUE, "Provider", cfg$label),
    row(nzchar(cfg$model), "Model",
        if (nzchar(cfg$model)) cfg$model else "provider default"),
    row(TRUE, "Endpoint",
        if (!is.na(cfg$endpoint)) cfg$endpoint else "provider default"),
    row(isTRUE(cfg$key_present) || !isTRUE(cfg$key_required), "Credential", cred),
    row(isTRUE(cfg$cache_used), "Prompt cache",
        if (isTRUE(cfg$cache_used)) cfg$cache else "not supported by this provider")
  )

  if (!is.null(prompt_ok))
    rows <- c(rows, list(row(isTRUE(prompt_ok), "Agent rules",
      if (isTRUE(prompt_ok)) "installed"
      else "NOT installed — the assistant may ignore the autonomy ladder")))

  # UNKNOWN means we do not know this provider's endpoint, which is not a
  # failure and must not render as one. NO_KEY is already said twice above, so
  # a third copy is just noise.
  if (!is.null(probe) && !is.null(probe$code) &&
      !probe$code %in% c("UNKNOWN", "NO_KEY"))
    rows <- c(rows, list(row(isTRUE(probe$ok), "Endpoint probe",
      if (isTRUE(probe$ok))
        paste0("answered HTTP ", probe$status,
               " (does not prove the key or model work)")
      else probe$reason %||% probe$code)))

  rows
}

`%||%` <- function(a, b) if (is.null(a)) b else a
