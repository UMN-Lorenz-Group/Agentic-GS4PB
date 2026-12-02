# tests/testthat/test_action_registry.R
# Unit tests for ai_module/action_registry.R. Pure R — no Shiny session, no
# pipeline data: the registry talks to the app only through a ctx of accessors,
# so a fake ctx exercises all of it.
#
# Run with: testthat::test_file("tests/testthat/test_action_registry.R")

library(testthat)

# ---- setup -----------------------------------------------------------------

find_app_root <- function(start = getwd(), max_up = 4) {
  d <- normalizePath(start, winslash = "/", mustWork = FALSE)
  for (i in seq_len(max_up + 1)) {
    if (file.exists(file.path(d, "ai_module", "action_registry.R"))) return(d)
    parent <- dirname(d)
    if (identical(parent, d)) break
    d <- parent
  }
  NULL
}

APP_ROOT <- find_app_root()
if (!is.null(APP_ROOT)) source(file.path(APP_ROOT, "ai_module", "action_registry.R"))
skip_unless_registry <- function()
  if (is.null(APP_ROOT)) skip("could not locate App/ai_module/action_registry.R")

# A ctx whose inputs and facts are plain lists.
fake_ctx <- function(inputs = list(), facts = list()) {
  logged <- new.env(); logged$entries <- list()
  ctx <- step_ctx(
    input  = function(id) inputs[[id]],
    get    = function(name) facts[[name]],
    notify = function(msg, type = "message") invisible(NULL),
    log    = function(entry) { logged$entries <- c(logged$entries, list(entry)); invisible(NULL) }
  )
  ctx$logged <- logged
  ctx
}

# Facts that make the whole ME slice runnable, so tests can knock out one at a time.
me_ready_facts <- function(...) {
  utils::modifyList(list(
    vcf_loaded = TRUE, filt1_done = TRUE, filt2_done = TRUE, impute_done = TRUE,
    pheno_me_loaded = TRUE, traits_me_selected = 1L, me_data_ready = TRUE,
    me_n_ids = 700L, me_n_envs = 8L, env_kernel_ready = FALSE
  ), list(...))
}

# ---- absent() --------------------------------------------------------------

test_that("absent() treats Shiny's empty forms as unset", {
  skip_unless_registry()
  expect_true(absent(NULL));  expect_true(absent(""))
  expect_true(absent(NA));    expect_true(absent(character(0)))
  expect_false(absent(0));    expect_false(absent(FALSE))   # 0 and FALSE are real values
  expect_false(absent("All"))
})

# ---- parameter resolution --------------------------------------------------

test_that("params resolve as override > live input > default", {
  skip_unless_registry()
  reg <- gs4pb_registry()

  # Nothing supplied: declared defaults.
  p <- resolve_step_params(reg$filter_sites, fake_ctx())
  expect_equal(p$siteMinCnt, 0.80)
  expect_equal(p$MAF, 0.02)

  # Live UI value beats the default.
  p <- resolve_step_params(reg$filter_sites, fake_ctx(inputs = list(MAF = 0.05)))
  expect_equal(p$MAF, 0.05)

  # An explicit override beats the live UI value.
  p <- resolve_step_params(reg$filter_sites,
                           fake_ctx(inputs = list(MAF = 0.05)),
                           overrides = list(MAF = 0.10))
  expect_equal(p$MAF, 0.10)

  # An empty live value falls through to the default rather than becoming "".
  p <- resolve_step_params(reg$me_cv, fake_ctx(inputs = list(LocationMECV = "")))
  expect_equal(p$LocME, "All")
})

test_that("CV_LOFO reads its own copies of the enviromics widgets", {
  # The MECV tab renders a second set of checkboxes for the LOFO branch; reading
  # the non-LOFO ids there would silently report the wrong setting.
  skip_unless_registry()
  reg <- gs4pb_registry()
  inputs <- list(fitEnvCovs_MECV = FALSE, fitEnvCovs_MECV_lofo = TRUE,
                 reaction_MECV   = FALSE, reaction_MECV_lofo   = TRUE)

  p <- resolve_step_params(reg$me_cv, fake_ctx(inputs = c(inputs, list(CVMet = "CV2"))))
  expect_false(p$fitEnvModels)
  expect_false(p$reaction)

  p <- resolve_step_params(reg$me_cv, fake_ctx(inputs = c(inputs, list(CVMet = "CV_LOFO"))))
  expect_true(p$fitEnvModels)
  expect_true(p$reaction)
})

# ---- validation ------------------------------------------------------------

test_that("validation rejects bad values with an actionable code", {
  skip_unless_registry()
  reg <- gs4pb_registry()
  ctx <- fake_ctx(facts = me_ready_facts())

  bad <- function(over) check_step("me_cv", ctx, overrides = over)

  r <- bad(list(CVMet = "CV9"))
  expect_false(r$ok); expect_equal(r$code, "BAD_PARAM")
  expect_match(r$reason, "CV1")            # lists the permitted values

  r <- bad(list(k = 1))                    # below min
  expect_false(r$ok); expect_equal(r$code, "PARAM_OUT_OF_RANGE")
  expect_match(r$fix, "2")

  r <- bad(list(k = 99))                   # above max
  expect_false(r$ok); expect_equal(r$code, "PARAM_OUT_OF_RANGE")

  r <- bad(list(k = 2.5))                  # non-integer
  expect_false(r$ok); expect_equal(r$code, "BAD_PARAM")
  expect_match(r$reason, "whole number")

  r <- bad(list(k = "two"))                # wrong type
  expect_false(r$ok); expect_equal(r$code, "BAD_PARAM")

  r <- bad(list(nonsense = 1))             # not a parameter of this step
  expect_false(r$ok); expect_equal(r$code, "UNKNOWN_PARAM")
  expect_match(r$fix, "CVMet")             # names what is valid
})

test_that("a valid parameter set passes validation", {
  skip_unless_registry()
  ctx <- fake_ctx(facts = me_ready_facts())
  r <- check_step("me_cv", ctx, overrides = list(CVMet = "CV2", k = 5, nIter = 3))
  expect_true(r$ok)
  expect_equal(r$params$k, 5)
  expect_equal(r$params$CVMet, "CV2")
})

# ---- preconditions ---------------------------------------------------------

test_that("an unmerged ME dataset blocks CV with a fix, not silence", {
  # This is the case the app used to handle by cat()-ing a sentence into a temp
  # file: no notification, no state, indistinguishable from a run that worked.
  skip_unless_registry()
  ctx <- fake_ctx(facts = me_ready_facts(me_data_ready = FALSE))
  r <- check_step("me_cv", ctx)
  expect_false(r$ok)
  expect_equal(r$code, "ME_NOT_MERGED")
  expect_match(r$reason, "have not been merged")
  expect_match(r$fix, "me_merge")
})

test_that("k > available genotypes is caught before a 12-minute job starts", {
  skip_unless_registry()
  ctx <- fake_ctx(facts = me_ready_facts(me_n_ids = 4L))
  r <- check_step("me_cv", ctx, overrides = list(CVMet = "CV1", k = 8))
  expect_false(r$ok)
  expect_equal(r$code, "K_TOO_LARGE_IDS")
  expect_match(r$reason, "only 4")          # dynamic reason names the real number
  expect_match(r$fix, "at most 4")
})

test_that("the genotype-count check only applies to CV1", {
  skip_unless_registry()
  ctx <- fake_ctx(facts = me_ready_facts(me_n_ids = 4L, me_n_envs = 9L))
  expect_true(check_step("me_cv", ctx, overrides = list(CVMet = "CV2", k = 8))$ok)
})

test_that("k > environments is caught for CV0/CV00", {
  skip_unless_registry()
  ctx <- fake_ctx(facts = me_ready_facts(me_n_envs = 3L))
  r <- check_step("me_cv", ctx, overrides = list(CVMet = "CV0", k = 6))
  expect_false(r$ok)
  expect_equal(r$code, "K_TOO_LARGE_ENVS")
  expect_match(r$reason, "CV0")
})

test_that("CV_LOFO without a factor is refused", {
  skip_unless_registry()
  ctx <- fake_ctx(facts = me_ready_facts())
  r <- check_step("me_cv", ctx, overrides = list(CVMet = "CV_LOFO"))
  expect_false(r$ok)
  expect_equal(r$code, "NO_LOFO_FACTOR")

  ctx2 <- fake_ctx(inputs = list(MECVFactor = "LocYear"), facts = me_ready_facts())
  expect_true(check_step("me_cv", ctx2, overrides = list(CVMet = "CV_LOFO"))$ok)
})

test_that("requesting an enviromics kernel without one is refused", {
  skip_unless_registry()
  ctx <- fake_ctx(facts = me_ready_facts(env_kernel_ready = FALSE))
  r <- check_step("me_cv", ctx, overrides = list(fitEnvModels = TRUE))
  expect_false(r$ok)
  expect_equal(r$code, "NO_ENV_KERNEL")

  ok <- fake_ctx(facts = me_ready_facts(env_kernel_ready = TRUE))
  expect_true(check_step("me_cv", ok, overrides = list(fitEnvModels = TRUE))$ok)
})

test_that("me_merge reports which of its three inputs is missing", {
  skip_unless_registry()
  expect_equal(check_step("me_merge", fake_ctx(facts = me_ready_facts(vcf_loaded = FALSE)))$code,
               "NO_GENOTYPES")
  expect_equal(check_step("me_merge", fake_ctx(facts = me_ready_facts(pheno_me_loaded = FALSE)))$code,
               "NO_ME_PHENO")
  expect_equal(check_step("me_merge", fake_ctx(facts = me_ready_facts(traits_me_selected = 0L)))$code,
               "NO_ME_TRAITS")
  expect_true(check_step("me_merge", fake_ctx(facts = me_ready_facts()))$ok)
})

test_that("a precondition that throws is reported, not propagated", {
  skip_unless_registry()
  step <- gs4pb_step("boom", "Boom", "read",
                     preconditions = list(precond("BOOM",
                       function(params, ctx) stop("kaboom"), "should not be used")))
  r <- check_step("boom", fake_ctx(), registry = list(boom = step))
  expect_false(r$ok)
  expect_equal(r$code, "BOOM")
  expect_match(r$reason, "kaboom")
})

test_that("ctx_get refuses an unknown fact name", {
  # Guards against a precondition silently reading NULL because of a typo, which
  # would make the check pass vacuously.
  skip_unless_registry()
  expect_error(ctx_get(fake_ctx(), "me_data_redy"), "unknown ctx fact")
})

# ---- dispatcher ------------------------------------------------------------

test_that("an unknown step id is a structured failure listing real ids", {
  skip_unless_registry()
  r <- check_step("me_cvv", fake_ctx())
  expect_false(r$ok)
  expect_equal(r$code, "UNKNOWN_STEP")
  expect_match(r$fix, "me_cv")
})

test_that("run_step reports NOT_WIRED rather than doing nothing", {
  skip_unless_registry()
  ctx <- fake_ctx(facts = me_ready_facts())
  r <- run_step("me_cv", ctx, overrides = list(CVMet = "CV2", k = 3))
  expect_false(r$ok)
  expect_equal(r$code, "NOT_WIRED")
})

test_that("run_step executes an executor when one is present", {
  skip_unless_registry()
  step <- gs4pb_step("echo", "Echo", "read",
                     params = list(p_int("n", "A number", default = 1)),
                     run = function(params, ctx) step_ok("echo", params, value = params$n * 2))
  r <- run_step("echo", fake_ctx(), overrides = list(n = 21),
                registry = list(echo = step))
  expect_true(r$ok)
  expect_equal(r$value, 42)
})

test_that("run_step logs every attempt, pass or fail", {
  skip_unless_registry()
  ctx <- fake_ctx(facts = me_ready_facts(me_data_ready = FALSE))
  run_step("me_cv", ctx)
  entries <- ctx$logged$entries
  expect_length(entries, 1)
  expect_false(entries[[1]]$ok)
  expect_equal(entries[[1]]$code, "ME_NOT_MERGED")
  expect_equal(entries[[1]]$source, "ui")
})

test_that("format() gives a one-line message fit for a notification", {
  skip_unless_registry()
  ctx <- fake_ctx(facts = me_ready_facts(me_data_ready = FALSE))
  msg <- format(check_step("me_cv", ctx))
  expect_match(msg, "Cannot run me_cv")
  expect_match(msg, "Run the 'me_merge' step first")
})

# ---- registry integrity ----------------------------------------------------

test_that("registry ids are unique and classes are known", {
  skip_unless_registry()
  reg <- gs4pb_registry()
  expect_equal(anyDuplicated(names(reg)), 0L)
  for (s in reg) expect_true(s$class %in% GS4PB_ACTION_CLASSES)
})

test_that("every enum default is one of its own choices", {
  skip_unless_registry()
  for (s in gs4pb_registry()) {
    for (p in s$params) {
      if (identical(p$type, "enum") && !is.null(p$default))
        expect_true(p$default %in% p$choices,
                    info = paste(s$id, p$name))
    }
  }
})

test_that("every declared input_id is a real widget in app.R", {
  # The Phase 0 bug class: ps fields read input ids that never existed
  # (MAFThresh, MinNotMissing, kFold, GPModel) and silently stayed NULL. A
  # registry with the same defect would prefill and report phantom values.
  skip_unless_registry()
  app <- file.path(APP_ROOT, "app.R")
  skip_if_not(file.exists(app), "app.R not found")
  src <- paste(readLines(app, warn = FALSE), collapse = "\n")

  # Dynamic input_ids are functions; evaluate them across each enum's choices so
  # both the plain and the _lofo widget ids get checked.
  ids <- character(0)
  for (s in gs4pb_registry()) {
    for (p in s$params) {
      if (is.function(p$input_id)) {
        cvchoices <- if (!is.null(s$params$CVMet)) s$params$CVMet$choices else NA
        for (cv in cvchoices) ids <- c(ids, p$input_id(list(CVMet = cv)))
      } else if (!is.null(p$input_id)) {
        ids <- c(ids, p$input_id)
      }
    }
  }
  ids <- unique(ids)
  expect_gt(length(ids), 30)

  missing <- ids[!vapply(ids, function(id)
    grepl(paste0('"', id, '"'), src, fixed = TRUE), logical(1))]
  expect_equal(missing, character(0),
               info = paste("input ids not found in app.R:",
                            paste(missing, collapse = ", ")))
})

test_that("app.R's ctx supplies every fact the registry can ask for", {
  # ctx_get() rejects unknown names, but the reverse gap is silent: a fact the
  # registry uses that app.R's switch() does not handle returns NULL, and a
  # precondition reading NULL passes vacuously.
  skip_unless_registry()
  app <- file.path(APP_ROOT, "app.R")
  skip_if_not(file.exists(app), "app.R not found")
  src <- readLines(app, warn = FALSE)

  from <- grep("step_ctx_obj <- step_ctx\\(", src)
  skip_if(length(from) == 0, "step_ctx_obj not wired in app.R yet")
  # Window large enough to hold the whole get = switch(...) body; it grows by a
  # line or two every time a fact is added.
  block <- paste(src[from[1]:min(from[1] + 90L, length(src))], collapse = "\n")

  unhandled <- GS4PB_CTX_FACTS[!vapply(GS4PB_CTX_FACTS,
    function(f) grepl(paste0("\\b", f, "\\b\\s*="), block), logical(1))]
  expect_equal(unhandled, character(0),
               info = paste("facts not handled in app.R ctx:",
                            paste(unhandled, collapse = ", ")))
})

test_that("every step id app.R refuses through the registry actually exists", {
  skip_unless_registry()
  app <- file.path(APP_ROOT, "app.R")
  skip_if_not(file.exists(app), "app.R not found")
  src <- paste(readLines(app, warn = FALSE), collapse = "\n")

  hits <- regmatches(src, gregexpr('reportStepRefusal\\(\\s*"[^"]+"', src))[[1]]
  skip_if(length(hits) == 0, "reportStepRefusal not used yet")
  ids <- gsub('.*"([^"]+)"$', "\\1", hits)
  known <- names(gs4pb_registry())
  expect_equal(setdiff(unique(ids), known), character(0),
               info = paste("unknown step ids in app.R:",
                            paste(setdiff(unique(ids), known), collapse = ", ")))
})

test_that("app.R attaches executors to both heavy ME steps", {
  # Without a run executor these fall back to NOT_WIRED, which would look like a
  # silent no-op from the button. Grep-level because the executors close over
  # server reactives and cannot be built outside a session.
  skip_unless_registry()
  app <- file.path(APP_ROOT, "app.R")
  skip_if_not(file.exists(app), "app.R not found")
  src <- paste(readLines(app, warn = FALSE), collapse = "\n")

  for (id in c("me_cv", "me_gebv")) {
    expect_true(grepl(paste0("reg$", id, "$run <- function"), src, fixed = TRUE),
                info = paste("no executor attached for", id))
    expect_true(grepl(paste0('run_step("', id, '"'), src, fixed = TRUE),
                info = paste("no run_step dispatch for", id))
  }
})

test_that("the superseded eventReactive launchers and pollers are gone", {
  # They started the job only while their tab was rendering. Parsing rather than
  # grepping so the explanatory comments that name them do not count.
  skip_unless_registry()
  app <- file.path(APP_ROOT, "app.R")
  skip_if_not(file.exists(app), "app.R not found")
  code <- paste(deparse(parse(app)), collapse = " ")
  for (sym in c("rProcess6", "rProcess7c", "processStatus6", "processStatus7c"))
    expect_false(grepl(sym, code, fixed = TRUE), info = sym)
})

test_that("heavy steps declare a cost and cheap ones do not pretend to be free", {
  skip_unless_registry()
  for (s in gs4pb_registry()) {
    if (identical(s$class, "compute_heavy"))
      expect_true(s$cost_minutes > 5, info = s$id)
    expect_true(is.numeric(s$cost_minutes) && s$cost_minutes >= 0, info = s$id)
  }
})

# ---- Phase 6 contracts ----------------------------------------------------------

test_that("the registry covers all three workflows", {
  skip_unless_registry()
  ids <- names(gs4pb_registry())
  expect_true(all(c("filter_sites", "filter_taxa", "impute", "se_merge", "se_cv", "se_gebv",
                    "mt_cv", "mt_gebv", "ts_optim", "pc_analysis", "gmat", "ec_fetch",
                    "env_kernel", "me_merge", "me_cv", "me_gebv") %in% ids))
  expect_equal(gs4pb_registry()$ec_fetch$class, "external")
})

test_that("tab-driven steps run with the screen's values and refuse differing overrides", {
  skip_unless_registry()
  facts <- list(vcf_loaded = TRUE)
  ctx <- fake_ctx(inputs = list(siteMinCnt = 0.8, MAF = 0.05), facts = facts)
  expect_true(check_step("filter_sites", ctx)$ok)                       # no overrides
  expect_true(check_step("filter_sites", ctx, overrides = list(MAF = 0.05))$ok)  # same value
  r <- check_step("filter_sites", ctx, overrides = list(MAF = 0.1))
  expect_false(r$ok)
  expect_equal(r$code, "PARAMS_ON_SCREEN_ONLY")
  expect_match(r$reason, "'MAF' is 0.1 here but 0.05 on the tab")
  expect_match(r$fix, "set_parameters")
  # an untouched widget counts as its declared default
  ctx2 <- fake_ctx(inputs = list(), facts = facts)
  expect_true(check_step("filter_sites", ctx2)$ok)
  expect_false(check_step("filter_sites", ctx2, overrides = list(siteMinCnt = 0.5))$ok)
})

test_that("the assistant cannot start AlphaPlantImpute", {
  skip_unless_registry()
  ctx <- fake_ctx(inputs = list(imputeMet = "AlphaPlantImpute"), facts = list(vcf_loaded = TRUE))
  r <- check_step("impute", ctx)
  expect_equal(r$code, "API_MANUAL")
  ctx2 <- fake_ctx(inputs = list(imputeMet = "LDKNNI"), facts = list(vcf_loaded = TRUE))
  expect_true(check_step("impute", ctx2)$ok)
})

test_that("SE and MT steps gate on the merge flags", {
  skip_unless_registry()
  base <- list(vcf_loaded = TRUE, pheno_se_loaded = TRUE, traits_se_selected = 2L)
  ctx <- fake_ctx(facts = c(base, list(se_data_ready = FALSE, mt_data_ready = FALSE)))
  expect_true(check_step("se_merge", ctx)$ok)
  expect_equal(check_step("se_cv", ctx)$code, "SE_NOT_MERGED")
  expect_equal(check_step("mt_cv", ctx)$code, "MT_NOT_READY")
  ctx2 <- fake_ctx(facts = c(base, list(se_data_ready = TRUE, mt_data_ready = TRUE)))
  expect_true(check_step("se_cv", ctx2, overrides = list(k = 5L))$ok)
  expect_true(check_step("mt_cv", ctx2, overrides = list(mtCVMet = "CV2", k = 3L))$ok)
  expect_true(check_step("se_gebv", ctx2, overrides = list(GPModelST = "BayesB (bWGR)"))$ok)
  expect_equal(check_step("se_gebv", ctx2, overrides = list(TrainSet = "Random Train Set from Step 3"))$code,
               "PARAMS_ON_SCREEN_ONLY")
  expect_equal(check_step("se_merge", fake_ctx(facts = utils::modifyList(base, list(traits_se_selected = 0L))))$code,
               "NO_SE_TRAITS")
})

test_that("enviromics steps chain on their facts", {
  skip_unless_registry()
  ctx <- fake_ctx(facts = list(loc_coords_loaded = FALSE, ec_data_ready = FALSE))
  expect_equal(check_step("ec_fetch", ctx)$code, "NO_LOC_COORDS")
  expect_equal(check_step("env_kernel", ctx)$code, "NO_EC_DATA")
  ctx2 <- fake_ctx(facts = list(loc_coords_loaded = TRUE, ec_data_ready = TRUE))
  expect_true(check_step("ec_fetch", ctx2)$ok)
  expect_true(check_step("env_kernel", ctx2)$ok)
})

test_that("app.R attaches an executor to every step except load_vcf", {
  # `reg$typo$run <- f` adds a new list element instead of failing, so a
  # mistyped id leaves the real step unwired and the assistant refuses it with
  # NOT_WIRED. app.R asserts this at server start too; here it fails at test
  # time instead of on the next boot.
  skip_unless_registry()
  app <- file.path(APP_ROOT, "app.R")
  skip_if_not(file.exists(app), "app.R not found")
  src <- paste(readLines(app, warn = FALSE), collapse = "\n")

  wired <- vapply(names(gs4pb_registry()), function(id)
    grepl(paste0("reg$", id, "$run <-"), src, fixed = TRUE), logical(1))

  # load_vcf needs the browser file chooser, which is why it is declared
  # agent_runnable = FALSE rather than left to fail at run time.
  expect_equal(names(wired)[!wired], "load_vcf",
               info = paste("steps with no executor in app.R:",
                            paste(names(wired)[!wired], collapse = ", ")))
})

test_that("every shinyjs::click in app.R is asis, so module namespacing cannot eat it", {
  # The agent reaches the UI-gated executors from inside the chat module: an L2
  # card and an L3 plan are both approved there. shinyjs::click() runs
  # session$ns() on its id whenever the default reactive domain is a
  # session_proxy, so without asis = TRUE the click went to
  # "ai_chat_mod-FilterSites" -- no element, no error, no click, and the step's
  # ticket then waited out its whole deadline. The ids are main-UI ids.
  skip_unless_registry()
  app <- file.path(APP_ROOT, "app.R")
  skip_if_not(file.exists(app), "app.R not found")
  src <- readLines(app, warn = FALSE)

  calls <- grep("shinyjs::click(", src, value = TRUE, fixed = TRUE)
  calls <- calls[!grepl("^[[:space:]]*#", calls)]
  expect_gt(length(calls), 0)
  bad <- calls[!grepl("asis[[:space:]]*=[[:space:]]*TRUE", calls)]
  expect_equal(bad, character(0),
               info = paste("shinyjs::click without asis = TRUE:",
                            paste(trimws(bad), collapse = " | ")))
})
