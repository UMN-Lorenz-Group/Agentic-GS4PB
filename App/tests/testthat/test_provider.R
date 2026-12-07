# tests/testthat/test_provider.R
# Unit tests for ai_module/provider.R — provider/model/key resolution, the
# argument assembly handed to ellmer, and the guarantee that no API key value
# ever reaches a config or a status row.
#
# No network and no key: every test sets its own environment with
# withr::local_envvar and nothing here performs a request. gs4pb_make_chat() is
# never called, because several ellmer constructors reach the network when a
# model is missing (chat_vllm calls models_vllm() to build its error message),
# and the resolver's job is to refuse before that can happen.

library(testthat)

find_app_root <- function(start = getwd(), max_up = 4) {
  d <- normalizePath(start, winslash = "/", mustWork = FALSE)
  for (i in seq_len(max_up + 1)) {
    if (file.exists(file.path(d, "ai_module", "provider.R"))) return(d)
    parent <- dirname(d)
    if (identical(parent, d)) break
    d <- parent
  }
  NULL
}

APP_ROOT <- find_app_root()
if (!is.null(APP_ROOT)) source(file.path(APP_ROOT, "ai_module", "provider.R"))

# Everything the resolver reads, cleared, so a test never inherits the
# developer's own .Renviron.
#
# GS4PB_CHAT_CACHE is NA, not "": withr treats "" as "set it to empty" and NA
# as "unset it". They differ wherever the resolver has a non-empty default —
# Sys.getenv("GS4PB_CHAT_CACHE", unset = "5m") returns "" for a variable that
# is set-but-empty, so "" asserted the opposite of what this list means. It
# only shows on Linux; Windows drops an empty variable, which is why the
# container caught it and a Windows run did not. Deliberately left as "" for
# the rest: for those, set-empty and unset are the same thing to the resolver.
BLANK <- c(
  GS4PB_CHAT_PROVIDER = "", GS4PB_CHAT_MODEL = "", GS4PB_CHAT_BASE_URL = "",
  GS4PB_CHAT_API_KEY = "", GS4PB_CHAT_CACHE = NA, GS4PB_CHAT_TEMPERATURE = "",
  GS4PB_CHAT_MAX_TOKENS = "", ANTHROPIC_API_KEY = "", OPENAI_API_KEY = "",
  OPENAI_BASE_URL = "", GOOGLE_API_KEY = "", GEMINI_API_KEY = "",
  AZURE_OPENAI_API_KEY = "", OLLAMA_API_KEY = "", OPENROUTER_API_KEY = ""
)
env <- function(...) c(BLANK, c(...))

test_that("provider.R is present", {
  skip_if(is.null(APP_ROOT), "could not locate App/ai_module/provider.R")
  expect_true(is.function(gs4pb_provider_config))
})

# ── Back-compat: the single most important test in this file ─────────────────
# A deployment that sets only ANTHROPIC_API_KEY must behave exactly as it did
# before provider.R existed. The expected argument list below is
# argument-for-argument the old inline chat_anthropic() call.

test_that("a bare Anthropic deployment resolves exactly as it did before", {
  skip_if(is.null(APP_ROOT))
  withr::local_envvar(env(ANTHROPIC_API_KEY = "sk-ant-test"))
  cfg <- gs4pb_provider_config()

  expect_true(cfg$ok)
  expect_identical(cfg$code, "OK")
  expect_identical(cfg$provider, "anthropic")
  expect_identical(cfg$model, "claude-opus-4-8")
  expect_identical(cfg$spec, "anthropic/claude-opus-4-8")
  expect_identical(cfg$key_var, "ANTHROPIC_API_KEY")
  expect_true(cfg$key_present)
  expect_identical(cfg$cache, "5m")
  expect_length(cfg$warnings, 0)

  args <- gs4pb_chat_args(cfg, "PROMPT")
  expect_identical(args$name, "anthropic/claude-opus-4-8")
  expect_identical(args$system_prompt, "PROMPT")
  expect_identical(args$cache, "5m")
  expect_identical(args$echo, "none")
  expect_null(args$base_url)       # no GS4PB_CHAT_BASE_URL set
  expect_null(args$api_key)        # ellmer reads ANTHROPIC_API_KEY itself
  expect_null(args$credentials)
})

test_that("GS4PB_CHAT_MODEL keeps its old meaning: a bare model id", {
  skip_if(is.null(APP_ROOT))
  withr::local_envvar(env(ANTHROPIC_API_KEY = "k",
                          GS4PB_CHAT_MODEL = "claude-sonnet-4-6"))
  cfg <- gs4pb_provider_config()
  expect_identical(cfg$provider, "anthropic")
  expect_identical(cfg$model, "claude-sonnet-4-6")
  expect_true(cfg$ok)
})

# ── Choosing another provider ───────────────────────────────────────────────

test_that("an explicit provider and model resolve", {
  skip_if(is.null(APP_ROOT))
  withr::local_envvar(env(GS4PB_CHAT_PROVIDER = "openai",
                          GS4PB_CHAT_MODEL = "gpt-4o", OPENAI_API_KEY = "k"))
  cfg <- gs4pb_provider_config()
  expect_true(cfg$ok)
  expect_identical(cfg$spec, "openai/gpt-4o")
  expect_identical(cfg$key_var, "OPENAI_API_KEY")
})

test_that("the provider name tolerates a chat_ prefix and a provider/model spec", {
  skip_if(is.null(APP_ROOT))
  withr::local_envvar(env(GS4PB_CHAT_PROVIDER = "CHAT_OpenAI",
                          GS4PB_CHAT_MODEL = "gpt-4o", OPENAI_API_KEY = "k"))
  expect_identical(gs4pb_provider_config()$spec, "openai/gpt-4o")

  withr::local_envvar(env(GS4PB_CHAT_PROVIDER = "anthropic/claude-opus-4-8",
                          ANTHROPIC_API_KEY = "k"))
  cfg <- gs4pb_provider_config()
  expect_identical(cfg$provider, "anthropic")
  expect_identical(cfg$model, "claude-opus-4-8")
})

test_that("a model id containing slashes survives the spec round trip", {
  skip_if(is.null(APP_ROOT))
  # ellmer::chat() rejoins everything after the first slash, so
  # openrouter + anthropic/claude-sonnet-4 must not be misread.
  withr::local_envvar(env(GS4PB_CHAT_PROVIDER = "openrouter",
                          GS4PB_CHAT_MODEL = "anthropic/claude-sonnet-4",
                          OPENROUTER_API_KEY = "k"))
  cfg <- gs4pb_provider_config()
  expect_identical(cfg$spec, "openrouter/anthropic/claude-sonnet-4")
  expect_true(cfg$ok)
})

test_that("the Gemini key is accepted under either of its two names", {
  skip_if(is.null(APP_ROOT))
  base <- env(GS4PB_CHAT_PROVIDER = "google_gemini",
              GS4PB_CHAT_MODEL = "gemini-2.5-pro")

  withr::with_envvar(c(base, GOOGLE_API_KEY = "k"), {
    expect_identical(gs4pb_provider_config()$key_var, "GOOGLE_API_KEY")
  })
  withr::with_envvar(c(base, GEMINI_API_KEY = "k"), {
    cfg <- gs4pb_provider_config()
    expect_true(cfg$ok)
    expect_identical(cfg$key_var, "GEMINI_API_KEY")
    expect_identical(cfg$key_expected, "GOOGLE_API_KEY")  # the one we advise
  })
})

# ── Refusals, each naming the thing to fix ──────────────────────────────────

test_that("a provider with no default model is refused, not guessed at", {
  skip_if(is.null(APP_ROOT))
  withr::local_envvar(env(GS4PB_CHAT_PROVIDER = "openai", OPENAI_API_KEY = "k"))
  cfg <- gs4pb_provider_config()
  expect_false(cfg$ok)
  expect_identical(cfg$code, "NO_MODEL")
  expect_match(cfg$reason, "GS4PB_CHAT_MODEL")
})

test_that("openai_compatible without a base URL is refused", {
  skip_if(is.null(APP_ROOT))
  withr::local_envvar(env(GS4PB_CHAT_PROVIDER = "openai_compatible",
                          GS4PB_CHAT_MODEL = "m", OPENAI_API_KEY = "k"))
  cfg <- gs4pb_provider_config()
  expect_false(cfg$ok)
  expect_identical(cfg$code, "NO_BASE_URL")
  expect_match(cfg$reason, "GS4PB_CHAT_BASE_URL")

  # OPENAI_BASE_URL is ellmer's own fallback, so it satisfies the requirement.
  withr::local_envvar(env(GS4PB_CHAT_PROVIDER = "openai_compatible",
                          GS4PB_CHAT_MODEL = "m", OPENAI_API_KEY = "k",
                          OPENAI_BASE_URL = "https://gw.example.edu/v1"))
  expect_true(gs4pb_provider_config()$ok)
})

test_that("a missing key is refused and names the variable to set", {
  skip_if(is.null(APP_ROOT))
  withr::local_envvar(env())
  cfg <- gs4pb_provider_config()
  expect_false(cfg$ok)
  expect_identical(cfg$code, "NO_KEY")
  expect_match(cfg$reason, "ANTHROPIC_API_KEY")
  expect_false(cfg$key_present)
})

test_that("an unknown provider is refused with the list of real ones", {
  skip_if(is.null(APP_ROOT))
  skip_if_not_installed("ellmer")
  withr::local_envvar(env(GS4PB_CHAT_PROVIDER = "gemini_pro_max",
                          GS4PB_CHAT_MODEL = "m"))
  cfg <- gs4pb_provider_config()
  expect_false(cfg$ok)
  expect_identical(cfg$code, "UNKNOWN_PROVIDER")
  expect_match(cfg$reason, "openai_compatible", fixed = TRUE)
})

test_that("a locally served model needs no key", {
  skip_if(is.null(APP_ROOT))
  withr::local_envvar(env(GS4PB_CHAT_PROVIDER = "ollama",
                          GS4PB_CHAT_MODEL = "llama3.1"))
  cfg <- gs4pb_provider_config()
  expect_true(cfg$ok)                 # refusing here would make Ollama unusable
  expect_true(cfg$key_known)          # the variable exists …
  expect_false(cfg$key_required)      # … but is optional
  expect_true(cfg$local_endpoint)
})

test_that("a provider using an SDK credential chain is not asked for a key", {
  skip_if(is.null(APP_ROOT))
  withr::local_envvar(env(GS4PB_CHAT_PROVIDER = "aws_bedrock",
                          GS4PB_CHAT_MODEL = "anthropic.claude-v2"))
  cfg <- gs4pb_provider_config()
  expect_true(cfg$ok)
  expect_false(cfg$key_known)
  expect_true(is.na(cfg$key_expected))
})

# ── The argument assembly: no provider ever sees an argument it rejects ─────

test_that("every assembled argument is declared by the provider's constructor", {
  skip_if(is.null(APP_ROOT))
  skip_if_not_installed("ellmer")

  for (p in names(GS4PB_PROVIDER_KEYS)) {
    fn <- gs4pb_provider_fn(p)
    skip_if(is.null(fn), paste("no constructor for", p))
    fmls <- names(formals(fn))

    withr::with_envvar(
      env(GS4PB_CHAT_PROVIDER = p, GS4PB_CHAT_MODEL = "some-model",
          GS4PB_CHAT_BASE_URL = "https://endpoint.example.edu/v1",
          GS4PB_CHAT_CACHE = "5m", GS4PB_CHAT_API_KEY = "k",
          GS4PB_CHAT_TEMPERATURE = "0.2"), {
      cfg  <- gs4pb_provider_config()
      args <- gs4pb_chat_args(cfg, "p", include_key = TRUE)
      # `name` is consumed by ellmer::chat() itself; everything else is
      # forwarded to the constructor through `...`.
      passed <- setdiff(names(args), "name")
      expect_true(all(passed %in% fmls),
                  info = paste0(p, " would receive: ",
                                paste(setdiff(passed, fmls), collapse = ", ")))
      # ellmer::chat() refuses a constructor lacking these three.
      expect_true(all(c("model", "system_prompt", "params") %in% fmls), info = p)
    })
  }
})

test_that("cache is offered exactly where the constructor declares it", {
  skip_if(is.null(APP_ROOT))
  skip_if_not_installed("ellmer")
  for (p in names(GS4PB_PROVIDER_KEYS)) {
    fn <- gs4pb_provider_fn(p)
    skip_if(is.null(fn))
    withr::with_envvar(env(GS4PB_CHAT_PROVIDER = p, GS4PB_CHAT_MODEL = "m",
                           GS4PB_CHAT_BASE_URL = "https://e.example/v1",
                           GS4PB_CHAT_CACHE = "5m"), {
      args <- gs4pb_chat_args(gs4pb_provider_config(), "p")
      # Derived from formals, never from a provider allowlist: chat_anthropic
      # and chat_aws_bedrock both take `cache` in ellmer 0.4.1.
      expect_identical(!is.null(args$cache),
                       "cache" %in% names(formals(fn)), info = p)
    })
  }
})

test_that("the endpoint goes to base_url, or to endpoint for Azure", {
  skip_if(is.null(APP_ROOT))
  skip_if_not_installed("ellmer")
  expect_identical(gs4pb_provider_url_arg("anthropic"), "base_url")
  expect_identical(gs4pb_provider_url_arg("azure_openai"), "endpoint")

  withr::local_envvar(env(GS4PB_CHAT_PROVIDER = "azure_openai",
                          GS4PB_CHAT_MODEL = "gpt-4o",
                          GS4PB_CHAT_BASE_URL = "https://mine.openai.azure.com",
                          AZURE_OPENAI_API_KEY = "k"))
  args <- gs4pb_chat_args(gs4pb_provider_config(), "p")
  expect_identical(args$endpoint, "https://mine.openai.azure.com")
  expect_null(args$base_url)
})

test_that("settings that cannot take effect are reported, not dropped silently", {
  skip_if(is.null(APP_ROOT))
  skip_if_not_installed("ellmer")
  withr::local_envvar(env(GS4PB_CHAT_PROVIDER = "openrouter",
                          GS4PB_CHAT_MODEL = "m", OPENROUTER_API_KEY = "k",
                          GS4PB_CHAT_BASE_URL = "https://ignored.example",
                          GS4PB_CHAT_CACHE = "1h"))
  cfg <- gs4pb_provider_config()
  expect_true(cfg$ok)
  expect_match(paste(cfg$warnings, collapse = " "), "GS4PB_CHAT_BASE_URL")
  expect_match(paste(cfg$warnings, collapse = " "), "GS4PB_CHAT_CACHE")
})

# ── The key must never appear in a config, an arg list or a status row ──────

test_that("no API key value reaches the config, the args or the status rows", {
  skip_if(is.null(APP_ROOT))
  secret <- "sk-ant-api03-DEADBEEFCANARY"
  withr::local_envvar(env(ANTHROPIC_API_KEY = secret,
                          GS4PB_CHAT_API_KEY = secret))
  cfg <- gs4pb_provider_config()

  flat <- function(x) paste(unlist(lapply(x, function(e)
    paste(format(e), collapse = " "))), collapse = " ")

  expect_false(grepl("DEADBEEF", flat(cfg), fixed = TRUE))
  expect_false(grepl("DEADBEEF", flat(gs4pb_chat_args(cfg, "p")), fixed = TRUE))
  expect_false(grepl("DEADBEEF",
                     flat(gs4pb_provider_status(cfg)), fixed = TRUE))
  # Not even a prefix or a length: a prefix plus a length identifies an
  # account family, and the last four characters are what a support desk
  # accepts as proof of identity.
  expect_false(grepl("sk-ant", flat(gs4pb_provider_status(cfg)), fixed = TRUE))
  expect_false(grepl(as.character(nchar(secret)),
                     flat(gs4pb_provider_status(cfg)), fixed = TRUE))
})

test_that("the status rows say which variable was read and whether it was found", {
  skip_if(is.null(APP_ROOT))
  withr::local_envvar(env(ANTHROPIC_API_KEY = "k"))
  rows <- gs4pb_provider_status(gs4pb_provider_config())
  txt  <- paste(vapply(rows, function(r) paste(r$label, r$value), character(1)),
                collapse = " | ")
  expect_match(txt, "ANTHROPIC_API_KEY")
  expect_match(txt, "found")
  expect_match(txt, "claude-opus-4-8", fixed = TRUE)

  withr::local_envvar(env())
  txt2 <- paste(vapply(gs4pb_provider_status(gs4pb_provider_config()),
                       function(r) paste(r$label, r$value), character(1)),
                collapse = " | ")
  expect_match(txt2, "not set")
})

# ── Drift guard ─────────────────────────────────────────────────────────────

test_that("the provider table matches the installed ellmer exactly", {
  skip_if(is.null(APP_ROOT))
  skip_if_not_installed("ellmer")
  # Both directions. A provider added by a future ellmer and missing from our
  # table would otherwise produce a confidently wrong status panel; one removed
  # would leave us advertising a constructor that no longer exists.
  expect_setequal(names(GS4PB_PROVIDER_KEYS), gs4pb_known_providers())
})

test_that("every endpoint and label entry names a real provider", {
  skip_if(is.null(APP_ROOT))
  expect_true(all(names(GS4PB_PROVIDER_ENDPOINTS) %in% names(GS4PB_PROVIDER_KEYS)))
  expect_true(all(names(GS4PB_PROVIDER_LABELS) %in% names(GS4PB_PROVIDER_KEYS)))
  expect_true(all(GS4PB_PROVIDER_KEY_OPTIONAL %in% names(GS4PB_PROVIDER_KEYS)))
  expect_true(all(GS4PB_PROVIDER_NEEDS_BASE_URL %in% names(GS4PB_PROVIDER_KEYS)))
  expect_true(all(names(GS4PB_PROVIDER_DEFAULT_MODEL) %in% names(GS4PB_PROVIDER_KEYS)))
})

# ── Sampling parameters ─────────────────────────────────────────────────────

test_that("sampling parameters are built only when asked for", {
  skip_if(is.null(APP_ROOT))
  withr::local_envvar(env(ANTHROPIC_API_KEY = "k"))
  expect_null(gs4pb_chat_params())

  skip_if_not_installed("ellmer")
  withr::local_envvar(env(ANTHROPIC_API_KEY = "k",
                          GS4PB_CHAT_TEMPERATURE = "0.2",
                          GS4PB_CHAT_MAX_TOKENS = "4096"))
  p <- gs4pb_chat_params()
  expect_false(is.null(p))
  expect_equal(p$temperature, 0.2)
  expect_equal(p$max_tokens, 4096L)
})

# ── Tool-schema dialect ─────────────────────────────────────────────────────
# ellmer 0.4.1 cannot serialise type_object(.additional_properties = TRUE) for
# the OpenAI schema. Measured live against the UMN gateway with gemini-4-argon
# on 2026-11-26: connectivity was fine and every tool call failed client-side
# with "`.additional_properties` not supported for OpenAI." before any request
# left the machine. These tests pin the detection and the fallback.

test_that("open-object schema support is detected, not assumed", {
  skip_if(is.null(APP_ROOT))
  skip_if_not_installed("ellmer")

  anth <- ellmer::chat_anthropic(model = "claude-opus-4-8",
                                 credentials = function() "k", echo = "none")
  oai  <- ellmer::chat_openai_compatible(base_url = "https://x.test", model = "m",
                                         credentials = function() "k", echo = "none")

  expect_true(gs4pb_schema_supports_open_object(anth))
  expect_false(gs4pb_schema_supports_open_object(oai))
  # No client at all must not claim support.
  expect_false(gs4pb_schema_supports_open_object(NULL))
})

test_that("the parameter style follows the provider, and can be forced", {
  skip_if(is.null(APP_ROOT))
  skip_if_not_installed("ellmer")
  anth <- ellmer::chat_anthropic(model = "claude-opus-4-8",
                                 credentials = function() "k", echo = "none")
  oai  <- ellmer::chat_openai_compatible(base_url = "https://x.test", model = "m",
                                         credentials = function() "k", echo = "none")

  withr::local_envvar(c(GS4PB_CHAT_PARAM_STYLE = ""))
  expect_identical(gs4pb_param_style(anth), "object")
  expect_identical(gs4pb_param_style(oai),  "json")
  # Nothing to probe resolves to the form that works everywhere.
  expect_identical(gs4pb_param_style(NULL), "json")

  withr::with_envvar(c(GS4PB_CHAT_PARAM_STYLE = "json"),
                     expect_identical(gs4pb_param_style(anth), "json"))
  withr::with_envvar(c(GS4PB_CHAT_PARAM_STYLE = "object"),
                     expect_identical(gs4pb_param_style(oai), "object"))
  withr::with_envvar(c(GS4PB_CHAT_PARAM_STYLE = "nonsense"),
                     expect_identical(gs4pb_param_style(oai), "json"))
})

# ── Reachability: reports, never gates, and never lies ──────────────────────

test_that("reachability reports NO_KEY without touching the network", {
  skip_if(is.null(APP_ROOT))
  withr::local_envvar(env())
  r <- gs4pb_endpoint_reachable(timeout_sec = 1)
  expect_false(r$ok)
  expect_identical(r$code, "NO_KEY")
  expect_match(r$reason, "ANTHROPIC_API_KEY")
})

test_that("an unknown endpoint is UNKNOWN, not unreachable", {
  skip_if(is.null(APP_ROOT))
  # The old probe always asked api.anthropic.com, so a self-hosted or
  # air-gapped deployment was told its assistant was unreachable while naming
  # a host it never contacts. ok = NA keeps the UI from rendering a failure.
  withr::local_envvar(env(GS4PB_CHAT_PROVIDER = "ollama",
                          GS4PB_CHAT_MODEL = "llama3.1"))
  r <- gs4pb_endpoint_reachable(timeout_sec = 1)
  expect_true(is.na(r$ok))
  expect_identical(r$code, "UNKNOWN")
  expect_false(isTRUE(r$ok))
  expect_false(identical(r$ok, FALSE))   # must not read as a failure
})
