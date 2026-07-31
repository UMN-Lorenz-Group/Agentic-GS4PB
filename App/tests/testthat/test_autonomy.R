# tests/testthat/test_autonomy.R
# Unit tests for ai_module/autonomy.R — the governor.
#
# The whole level x class matrix is covered exhaustively rather than by example,
# because a wrong cell is a silent policy hole: nothing errors, the agent is
# simply allowed to do something it shouldn't.

library(testthat)

find_app_root <- function(start = getwd(), max_up = 4) {
  d <- normalizePath(start, winslash = "/", mustWork = FALSE)
  for (i in seq_len(max_up + 1)) {
    if (file.exists(file.path(d, "ai_module", "autonomy.R"))) return(d)
    parent <- dirname(d)
    if (identical(parent, d)) break
    d <- parent
  }
  NULL
}

APP_ROOT <- find_app_root()
if (!is.null(APP_ROOT)) source(file.path(APP_ROOT, "ai_module", "autonomy.R"))
skip_unless_gov <- function()
  if (is.null(APP_ROOT)) skip("could not locate App/ai_module/autonomy.R")

pol <- function(level, ...) autonomy_policy(level, autonomy_budget(...))

# ---- the matrix, exhaustively ----------------------------------------------

test_that("every level x class cell yields a valid verdict", {
  skip_unless_gov()
  for (lvl in GS4PB_AUTONOMY_LEVELS) {
    for (cl in colnames(GS4PB_AUTONOMY_MATRIX)) {
      v <- autonomy_check(pol(lvl), cl, 0, list(plan_active = FALSE))
      expect_true(v$verdict %in% GS4PB_VERDICTS, info = paste(lvl, cl))
      expect_equal(v$allowed, v$verdict != "deny", info = paste(lvl, cl))
    }
  }
})

test_that("L0 permits reading and nothing else", {
  skip_unless_gov()
  expect_equal(autonomy_check(pol("L0"), "read")$verdict, "auto")
  for (cl in setdiff(colnames(GS4PB_AUTONOMY_MATRIX), "read"))
    expect_equal(autonomy_check(pol("L0"), cl)$verdict, "deny", info = cl)
})

test_that("L1 can navigate and prefill but never starts a run", {
  skip_unless_gov()
  expect_equal(autonomy_check(pol("L1"), "navigate")$verdict, "auto")
  expect_equal(autonomy_check(pol("L1"), "prefill")$verdict, "auto")
  expect_equal(autonomy_check(pol("L1"), "compute_cheap")$verdict, "deny")
  expect_equal(autonomy_check(pol("L1"), "compute_heavy")$verdict, "deny")
})

test_that("L2 confirms compute rather than denying or auto-running it", {
  skip_unless_gov()
  expect_equal(autonomy_check(pol("L2"), "compute_cheap")$verdict, "confirm")
  expect_equal(autonomy_check(pol("L2"), "compute_heavy")$verdict, "confirm")
  expect_equal(autonomy_check(pol("L2"), "external")$verdict, "confirm")
})

test_that("heavy work runs unattended only inside an approved plan", {
  # The distinction between an agent following a plan you signed off on and one
  # that decided on its own to spend twelve minutes.
  skip_unless_gov()
  for (lvl in c("L3", "L4")) {
    expect_equal(
      autonomy_check(pol(lvl), "compute_heavy", 12,
                     list(plan_active = FALSE))$verdict,
      "confirm", info = lvl)
    expect_equal(
      autonomy_check(pol(lvl), "compute_heavy", 12,
                     list(plan_active = TRUE))$verdict,
      "auto", info = lvl)
  }
})

test_that("cheap compute is automatic at L3/L4 regardless of a plan", {
  skip_unless_gov()
  expect_equal(autonomy_check(pol("L3"), "compute_cheap", 1,
                              list(plan_active = FALSE))$verdict, "auto")
})

test_that("external data always needs confirmation, even at L4", {
  # It leaves the machine and its latency is unbounded; nobody should discover
  # after the fact that the agent started a NASA POWER download.
  skip_unless_gov()
  expect_equal(autonomy_check(pol("L4"), "external",
                              ctx = list(plan_active = TRUE))$verdict, "confirm")
})

# ---- hard stops -------------------------------------------------------------

test_that("every hard stop is denied at every level, including L4", {
  skip_unless_gov()
  for (lvl in GS4PB_AUTONOMY_LEVELS) {
    for (hs in GS4PB_HARD_STOPS) {
      v <- autonomy_check(pol(lvl), "read", 0,
                          list(hard_stop = hs, plan_active = TRUE))
      expect_false(v$allowed, info = paste(lvl, hs))
      expect_equal(v$code, hs, info = paste(lvl, hs))
    }
  }
})

test_that("destructive actions are denied at every level", {
  skip_unless_gov()
  for (lvl in GS4PB_AUTONOMY_LEVELS)
    expect_equal(autonomy_check(pol(lvl), "destructive",
                                ctx = list(plan_active = TRUE))$verdict,
                 "deny", info = lvl)
})

test_that("an unrecognised hard stop degrades to UNREGISTERED_ACTION", {
  # Fail closed: an unknown stop code must not fall through to the matrix.
  skip_unless_gov()
  v <- autonomy_check(pol("L4"), "read", 0, list(hard_stop = "SOMETHING_NEW"))
  expect_false(v$allowed)
  expect_equal(v$code, "UNREGISTERED_ACTION")
})

test_that("an unknown action class is denied, not defaulted", {
  skip_unless_gov()
  v <- autonomy_check(pol("L4"), "teleport")
  expect_false(v$allowed)
  expect_equal(v$code, "UNKNOWN_CLASS")
})

# ---- budget -----------------------------------------------------------------

test_that("concurrent heavy jobs are capped", {
  skip_unless_gov()
  p <- pol("L3", max_concurrent_heavy = 2L)
  ok <- autonomy_check(p, "compute_heavy", 5,
                       list(plan_active = TRUE, running_heavy = 1L))
  expect_true(ok$allowed)

  full <- autonomy_check(p, "compute_heavy", 5,
                         list(plan_active = TRUE, running_heavy = 2L))
  expect_false(full$allowed)
  expect_equal(full$code, "TOO_MANY_JOBS")
})

test_that("the compute budget counts the step about to run, not just the past", {
  skip_unless_gov()
  p <- pol("L3", max_total_minutes = 45)
  v <- autonomy_check(p, "compute_heavy", 12,
                      list(plan_active = TRUE, minutes_used = 40))
  expect_false(v$allowed)
  expect_equal(v$code, "BUDGET_EXCEEDED")
  expect_match(v$reason, "12 minutes")
})

test_that("budget ceilings apply to confirm verdicts too", {
  # Otherwise the user approves something that is refused a moment later.
  skip_unless_gov()
  p <- pol("L2", max_total_minutes = 10)
  v <- autonomy_check(p, "compute_heavy", 12, list(minutes_used = 0))
  expect_false(v$allowed)
  expect_equal(v$code, "BUDGET_EXCEEDED")
})

test_that("read and navigate are never blocked by the compute budget", {
  skip_unless_gov()
  p <- pol("L3", max_total_minutes = 1)
  expect_true(autonomy_check(p, "read", 0, list(minutes_used = 999))$allowed)
  expect_true(autonomy_check(p, "navigate", 0, list(minutes_used = 999))$allowed)
})

# ---- session deadline (the HPC constraint) ---------------------------------

test_that("a step that cannot finish before the deadline is refused", {
  # The one constraint HPC actually adds: a scheduler kills the job at its
  # wallclock limit, so starting a 12-minute run with 5 minutes left produces
  # nothing but a wasted allocation.
  skip_unless_gov()
  now <- as.POSIXct("2026-01-01 12:00:00", tz = "UTC")
  p <- pol("L3", deadline = now + 5 * 60)

  v <- autonomy_check(p, "compute_heavy", 12,
                      list(plan_active = TRUE, now = now))
  expect_false(v$allowed)
  expect_equal(v$code, "DEADLINE_TOO_CLOSE")
  expect_match(v$reason, "5")

  ok <- autonomy_check(p, "compute_heavy", 3,
                       list(plan_active = TRUE, now = now))
  expect_true(ok$allowed)
})

test_that("a passed deadline refuses compute outright", {
  skip_unless_gov()
  now <- as.POSIXct("2026-01-01 12:00:00", tz = "UTC")
  p <- pol("L3", deadline = now - 60)
  v <- autonomy_check(p, "compute_heavy", 1, list(plan_active = TRUE, now = now))
  expect_false(v$allowed)
  expect_equal(v$code, "DEADLINE_PASSED")
})

test_that("no deadline means no deadline check", {
  # Budget headroom raised so the compute budget cannot be what refuses it —
  # this asserts the absence of a deadline check, nothing else.
  skip_unless_gov()
  p <- pol("L3", deadline = NULL, max_total_minutes = 10000)
  v <- autonomy_check(p, "compute_heavy", 600, list(plan_active = TRUE))
  expect_true(v$allowed)

  # And with a budget that does bite, the refusal is the budget, not a deadline.
  tight <- pol("L3", deadline = NULL, max_total_minutes = 45)
  expect_equal(autonomy_check(tight, "compute_heavy", 600,
                              list(plan_active = TRUE))$code, "BUDGET_EXCEEDED")
})

# ---- refusal quality --------------------------------------------------------

test_that("a level refusal names the level and the level that would allow it", {
  skip_unless_gov()
  v <- autonomy_check(pol("L1"), "compute_heavy", 12)
  expect_false(v$allowed)
  expect_equal(v$code, "LEVEL_TOO_LOW")
  expect_match(v$reason, "L1")
  # L2, not L3: L2 permits heavy compute *with confirmation*, which is the
  # lowest level at which the user can say yes to it at all.
  expect_match(v$fix, "L2")
  expect_match(format(v), "Raise the autonomy level")
})

test_that("min_level_for reports the lowest permitting level", {
  skip_unless_gov()
  expect_equal(min_level_for("read"), "L0")
  expect_equal(min_level_for("navigate"), "L1")
  expect_equal(min_level_for("compute_cheap"), "L2")
  expect_equal(min_level_for("compute_heavy"), "L2")   # as confirm
  expect_equal(min_level_for("destructive"), "(never)")
})

# ---- policy construction ----------------------------------------------------

test_that("an unknown level is rejected at construction", {
  skip_unless_gov()
  expect_error(autonomy_policy("L9"), "unknown autonomy level")
})

test_that("the default level is conservative", {
  # A fresh session must not start out able to run anything.
  skip_unless_gov()
  p <- autonomy_policy()
  expect_equal(p$level, "L1")
  expect_equal(autonomy_check(p, "compute_heavy", 12)$verdict, "deny")
})

test_that("per-user hooks are carried but not enforced yet", {
  # Phase 7 enforces these; they exist now so that becomes configuration.
  skip_unless_gov()
  b <- autonomy_budget(user_id = "vramasub", token_budget = 1e6)
  expect_equal(b$user_id, "vramasub")
  expect_equal(b$token_budget, 1e6)
  p <- autonomy_policy("L3", b)
  expect_true(autonomy_check(p, "compute_cheap", 1)$allowed)
})

# ---- summary ----------------------------------------------------------------

test_that("the summary reports one verdict per class", {
  skip_unless_gov()
  s <- autonomy_summary(pol("L2"))
  expect_equal(s$level, "L2")
  expect_setequal(names(s$permissions), colnames(GS4PB_AUTONOMY_MATRIX))
  expect_equal(s$permissions$read, "auto")
  expect_equal(s$permissions$compute_heavy, "confirm")
  expect_equal(s$permissions$destructive, "deny")
  expect_match(s$description, "approve")
})

test_that("every level has a label and a description", {
  skip_unless_gov()
  for (lvl in GS4PB_AUTONOMY_LEVELS) {
    expect_true(nzchar(GS4PB_AUTONOMY_LABELS[[lvl]]), info = lvl)
    expect_true(nzchar(GS4PB_AUTONOMY_DESCRIPTIONS[[lvl]]), info = lvl)
  }
})
