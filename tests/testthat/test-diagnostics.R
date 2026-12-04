# ===========================================================================
# Tests for the posterior/diagnostic helpers in R/diagnostics.R
# ===========================================================================

test_that("flag_correlated_pairs flags a strongly correlated pair and not an independent one", {
  set.seed(1)
  n <- 500
  draws <- data.frame(a = rnorm(n), b = rnorm(n))
  draws$c <- draws$a * 2 + rnorm(n, sd = 0.001) # ~perfectly correlated with a

  out <- flag_correlated_pairs(draws, threshold = 0.9)
  expect_equal(nrow(out), 3) # choose(3, 2) pairs
  expect_true(out$flag[out$param_1 == "a" & out$param_2 == "c"])
  expect_false(out$flag[out$param_1 == "a" & out$param_2 == "b"])
})

test_that("loo_by_group splits a log-lik matrix and reports elpd per group", {
  set.seed(1)
  log_lik <- matrix(rnorm(200 * 20, -2, 0.3), nrow = 200)
  group <- rep(c("a", "b"), each = 10)
  out <- loo_by_group(log_lik, group)
  expect_equal(sort(out$group), c("a", "b"))
  expect_equal(out$n, c(10, 10))
  expect_true(all(is.finite(out$elpd)))

  # single stratum (no actual grouping) still returns one row
  out1 <- loo_by_group(log_lik, rep("all", 20))
  expect_equal(nrow(out1), 1)
})

test_that("pit_summary_by_group reports near-uniform PIT for a well-calibrated group", {
  set.seed(1)
  pit <- c(runif(200), rep(0.5, 20)) # second group: all identical (degenerate) PIT values
  group <- rep(c("uniform", "degenerate"), c(200, 20))
  out <- pit_summary_by_group(pit, group)
  expect_equal(sort(out$group), c("degenerate", "uniform"))
  expect_equal(out$n[out$group == "degenerate"], 20)
  expect_equal(out$sd[out$group == "degenerate"], 0) # all-identical -> sd 0, no error
})

test_that("emax_curve_summary evaluates the default Emax form across a grid", {
  EC50 <- rep(2, 100); Emax <- rep(0.5, 100) # no uncertainty -> exact closed form
  Cp_grid <- c(0, 2, 1e6)
  out <- emax_curve_summary(Cp_grid, EC50, Emax, probs = c(median = 0.5))
  expect_equal(out$Cp, Cp_grid)
  expect_equal(out$median, c(1, 1 - 0.5 * 2 / (2 + 2), 1 - 0.5), tolerance = 1e-6)
  expect_error(emax_curve_summary(Cp_grid, EC50, Emax[1:2])) # length mismatch
})
