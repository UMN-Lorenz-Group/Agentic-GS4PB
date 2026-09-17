# tests/testthat/test_approvals.R
# Unit tests for ai_module/approvals.R — the L2 propose -> approve/decline
# lifecycle. Pure R: proposals are plain lists, the executor is a stub, and the
# governor is driven directly.

library(testthat)

find_app_root <- function(start = getwd(), max_up = 4) {
  d <- normalizePath(start, winslash = "/", mustWork = FALSE)
  for (i in seq_len(max_up + 1)) {
    if (file.exists(file.path(d, "ai_module", "approvals.R"))) return(d)
    parent <- dirname(d)
    if (identical(parent, d)) break
    d <- parent
  }
  NULL
}
APP_ROOT <- find_app_root()
READY <- !is.null(APP_ROOT)
if (READY) {
  source(file.path(APP_ROOT, "ai_module", "action_registry.R"))
  source(file.path(APP_ROOT, "ai_module", "run_log.R"))
  source(file.path(APP_ROOT, "ai_module", "autonomy.R"))
  source(file.path(APP_ROOT, "ai_module", "approvals.R"))
}
skip_unless_approvals <- function() if (!READY) skip("needs App/ai_module/approvals.R")

me_ready <- function(...) utils::modifyList(list(
  vcf_loaded = TRUE, filt1_done = TRUE, filt2_done = TRUE, impute_done = TRUE,
  pheno_me_loaded = TRUE, traits_me_selected = 1L, me_data_ready = TRUE,
  me_n_ids = 700L, me_n_envs = 8L, env_kernel_ready = FALSE
), list(...))

# An actx-shaped list with a registry whose me_cv executor records its call and
# returns a job-style result. `world` and `level` are mutable so a test can
# move them between propose and approve.
fake_actx <- function(level = "L2", inputs = list(), facts = me_ready(),
                      world = list(), wire = TRUE) {
  rec <- new.env(); rec$runs <- list(); rec$log <- list()
  reg <- gs4pb_registry()
  if (wire) {
    reg$me_cv$run <- function(params, ctx) {
      rec$runs <- c(rec$runs, list(params))
      step_ok("me_cv", params, kind = "job", ticket = "job_1",
              message = paste0("ME CV started (k=", params$k, ")."))
    }
  }
  sctx <- step_ctx(input = function(id) inputs[[id]],
                   get   = function(name) facts[[name]],
                   log   = function(e) rec$log <- c(rec$log, list(e)))
  env <- environment()
  list(step_ctx = sctx, registry = reg,
       policy = function() autonomy_policy(env$level),
       world  = function() env$world,
       rec = rec, env = env)
}

mk_prop <- function(actx, overrides = list(k = 5L), id = "P1") {
  step <- actx$registry$me_cv
  chk  <- check_step("me_cv", actx$step_ctx, overrides = overrides, registry = actx$registry)
  expect_true(chk$ok)
  new_proposal(id, step, params = chk$params, overrides = overrides,
               class = "compute_heavy")
}

# ---- store -----------------------------------------------------------------

test_that("a new proposal is pending and carries the step's facts", {
  skip_unless_approvals()
  actx <- fake_actx()
  p <- mk_prop(actx)
  expect_equal(p$status, "pending")
  expect_equal(p$step_id, "me_cv")
  expect_equal(p$class, "compute_heavy")
  expect_equal(p$cost_minutes, gs4pb_registry()$me_cv$cost_minutes)
  expect_equal(p$params$k, 5L)          # override applied in the resolved params
  expect_equal(p$overrides, list(k = 5L))
})

test_that("ids are sequential and prop_add / prop_get / prop_pending agree", {
  skip_unless_approvals()
  actx <- fake_actx()
  store <- list()
  expect_equal(prop_next_id(store), "P1")
  store <- prop_add(store, mk_prop(actx, id = "P1"))
  expect_equal(prop_next_id(store), "P2")
  store <- prop_add(store, mk_prop(actx, id = "P2", overrides = list(k = 3L)))
  expect_length(prop_pending(store), 2)
  expect_equal(prop_get(store, "P2")$params$k, 3L)
  store <- prop_set(store, "P1", status = "declined")
  expect_length(prop_pending(store), 1)
  expect_identical(prop_set(store, "nope", status = "x"), store)  # unknown id: no-op
})

test_that("a new proposal for the same step supersedes the pending one", {
  # Two live "Run ME CV" cards competing for a click is the thing to avoid.
  skip_unless_approvals()
  actx <- fake_actx()
  store <- prop_add(list(), mk_prop(actx, id = "P1"))
  store <- prop_supersede(store, "me_cv")
  store <- prop_add(store, mk_prop(actx, id = "P2", overrides = list(k = 3L)))
  expect_equal(prop_get(store, "P1")$status, "declined")
  expect_match(prop_get(store, "P1")$reason, "superseded")
  expect_equal(names(prop_pending(store)), "P2")
})

test_that("superseding leaves other steps' pending proposals alone", {
  skip_unless_approvals()
  actx <- fake_actx()
  store <- prop_add(list(), mk_prop(actx, id = "P1"))
  other <- new_proposal("P2", actx$registry$me_gebv, params = list(), class = "compute_heavy")
  store <- prop_add(store, other)
  store <- prop_supersede(store, "me_cv")
  expect_equal(prop_get(store, "P2")$status, "pending")
})

# ---- what changes ----------------------------------------------------------

test_that("proposal_changes lists only parameters that differ from the screen", {
  skip_unless_approvals()
  actx <- fake_actx(inputs = list(kME = 2, nIterME = 2, CVMet = "CV1"))
  p <- mk_prop(actx, overrides = list(k = 5L, CVMet = "CV2"))
  ch <- proposal_changes(p, actx$registry$me_cv, actx$step_ctx)
  expect_setequal(ch$param, c("k", "CVMet"))
  expect_equal(ch$current[ch$param == "k"], "2")
  expect_equal(ch$proposed[ch$param == "k"], "5")
})

test_that("a proposal with no overrides shows no changes", {
  skip_unless_approvals()
  actx <- fake_actx(inputs = list(kME = 5, nIterME = 3))
  p <- mk_prop(actx, overrides = list())
  ch <- proposal_changes(p, actx$registry$me_cv, actx$step_ctx)
  expect_equal(nrow(ch), 0)
  expect_match(proposal_summary(p, ch)[2], "no changes")
})

test_that("summaries and context lines name the id, step and overrides", {
  skip_unless_approvals()
  actx <- fake_actx()
  p <- mk_prop(actx, overrides = list(k = 5L))
  s <- proposal_summary(p)
  expect_match(s[1], "^P1: run .*\\(me_cv\\), ~[0-9]+ min")
  expect_match(s[2], "k=5")
  store <- prop_add(list(), p)
  cl <- proposal_context_lines(store)
  expect_length(cl, 1)
  expect_match(cl, "P1 \\(pending user approval\\): run me_cv with k=5")
  expect_length(proposal_context_lines(prop_set(store, "P1", status = "approved")), 0)
})

# ---- approve ---------------------------------------------------------------

test_that("approving runs the step through run_step with the proposal's params", {
  skip_unless_approvals()
  actx <- fake_actx(level = "L2")
  p <- mk_prop(actx, overrides = list(k = 5L))
  d <- approve_proposal(p, actx)
  expect_true(d$ok)
  expect_equal(d$status, "approved")
  expect_equal(d$ticket, "job_1")
  expect_length(actx$rec$runs, 1)
  expect_equal(actx$rec$runs[[1]]$k, 5L)
  # the dispatcher logged it as an agent-sourced start
  starts <- Filter(function(e) identical(e$kind, "step_start"), actx$rec$log)
  expect_length(starts, 1)
  expect_equal(starts[[1]]$source, "agent")
})

test_that("approval re-asks the governor: a level dropped to L1 refuses", {
  # A card left on screen after the user withdrew permission must not run.
  skip_unless_approvals()
  actx <- fake_actx(level = "L2")
  p <- mk_prop(actx)
  actx$env$level <- "L1"
  d <- approve_proposal(p, actx)
  expect_false(d$ok)
  expect_equal(d$status, "refused")
  expect_equal(d$code, "LEVEL_TOO_LOW")
  expect_length(actx$rec$runs, 0)
})

test_that("approval re-checks the budget: too many jobs refuses", {
  skip_unless_approvals()
  actx <- fake_actx(level = "L2")
  p <- mk_prop(actx)
  actx$env$world <- list(running_heavy = 2L)
  d <- approve_proposal(p, actx)
  expect_equal(d$status, "refused")
  expect_equal(d$code, "TOO_MANY_JOBS")
  expect_length(actx$rec$runs, 0)
})

test_that("approval at L3 (auto verdict) still runs", {
  skip_unless_approvals()
  actx <- fake_actx(level = "L3")
  p <- mk_prop(actx)
  expect_true(approve_proposal(p, actx)$ok)
})

test_that("a precondition that broke since proposing fails the approval", {
  skip_unless_approvals()
  actx <- fake_actx(level = "L2")
  p <- mk_prop(actx)
  facts <- me_ready(me_data_ready = FALSE)
  actx$step_ctx$get <- function(name) facts[[name]]
  d <- approve_proposal(p, actx)
  expect_false(d$ok)
  expect_equal(d$status, "failed")
  expect_equal(d$code, "ME_NOT_MERGED")
  expect_length(actx$rec$runs, 0)
})

test_that("a step with no executor fails the approval with NOT_WIRED", {
  skip_unless_approvals()
  actx <- fake_actx(level = "L2", wire = FALSE)
  p <- mk_prop(actx)
  d <- approve_proposal(p, actx)
  expect_equal(d$status, "failed")
  expect_equal(d$code, "NOT_WIRED")
})

test_that("an executor that throws is a failure, not a crash", {
  skip_unless_approvals()
  actx <- fake_actx(level = "L2")
  actx$registry$me_cv$run <- function(params, ctx) stop("callr exploded")
  d <- approve_proposal(mk_prop(actx), actx)
  expect_equal(d$status, "failed")
  expect_equal(d$code, "RUN_ERROR")
  expect_match(d$message, "callr exploded")
})

test_that("only a pending proposal can be decided", {
  skip_unless_approvals()
  actx <- fake_actx()
  p <- mk_prop(actx); p$status <- "approved"
  expect_equal(approve_proposal(p, actx)$code, "NOT_PENDING")
  expect_equal(decline_proposal(p)$code, "NOT_PENDING")
  expect_length(actx$rec$runs, 0)
})

# ---- decline ---------------------------------------------------------------

test_that("declining records the reason and runs nothing", {
  skip_unless_approvals()
  actx <- fake_actx()
  p <- mk_prop(actx)
  d <- decline_proposal(p, "use CV1 instead")
  expect_true(d$ok)
  expect_equal(d$status, "declined")
  expect_match(d$message, "use CV1 instead")
  expect_length(actx$rec$runs, 0)
  expect_equal(decline_proposal(p)$message, "P1 declined.")
})

# ---- what the model is told -----------------------------------------------

test_that("event text tells the model the outcome and how to behave", {
  skip_unless_approvals()
  actx <- fake_actx()
  p <- mk_prop(actx)
  ap <- approve_proposal(p, actx)
  expect_match(proposal_event_text(p, ap), "APPROVED")
  expect_match(proposal_event_text(p, ap), "job_1")
  de <- decline_proposal(p, "later")
  expect_match(proposal_event_text(p, de), "DECLINED")
  expect_match(proposal_event_text(p, de), "later")
  expect_match(proposal_event_text(p, de), "Do not re-propose")
  actx$env$level <- "L1"
  rf <- approve_proposal(p, actx)
  expect_match(proposal_event_text(p, rf), "REFUSED by the governor")
})
