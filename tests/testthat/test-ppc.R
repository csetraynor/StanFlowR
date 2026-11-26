# ===========================================================================
# Tests for the posterior-predictive-check helpers in R/ppc.R
# ===========================================================================

test_that("thin_draws keeps n rows, preserves order, and is reproducible", {
  post <- data.frame(Chain = rep("1", 1000), x = 1:1000)
  thinned <- thin_draws(post, n = 100, seed = 1)
  expect_equal(nrow(thinned), 100)
  expect_true(all(diff(thinned$x) > 0)) # order preserved (sorted indices)
  expect_identical(thin_draws(post, n = 100, seed = 1), thinned)
  expect_equal(nrow(thin_draws(post, n = 10000)), 1000) # n >= nrow(post)
})

test_that("summarise_indexed_draws summarises indexed columns correctly", {
  post <- data.frame(ipredPK.1 = c(1, 2, 3), ipredPK.2 = c(10, 20, 30))
  out <- summarise_indexed_draws(post, "ipredPK", probs = c(median = 0.5))
  expect_equal(out$idx, c(1, 2))
  expect_equal(out$median, c(2, 20))
  # multi-probability path (the shape this guards against regressing)
  out2 <- summarise_indexed_draws(post, "ipredPK", probs = c(lo = 0, median = 0.5, hi = 1))
  expect_equal(out2$lo, c(1, 10))
  expect_equal(out2$hi, c(3, 30))
})

test_that("pit_values gives 0/0.5/1 for below/equal/above replicate sets", {
  yrep <- matrix(c(1, 2, 3, 1, 2, 3), nrow = 3, ncol = 2)
  y_obs <- c(0, 2)
  pit <- pit_values(y_obs, yrep)
  expect_equal(pit[1], 0)   # below every replicate
  expect_equal(pit[2], 2/3) # at or below 2 of 3 replicates (1,2)
})

test_that("vpc_bin_summary returns one row per bin with observed/sim columns", {
  set.seed(1)
  time <- rep(c(1, 2), each = 20)
  y <- rnorm(40)
  yrep <- matrix(rnorm(40 * 50), nrow = 50)
  out <- vpc_bin_summary(time, y, yrep, bins = 2)
  expect_true(all(c("obs_p50", "sim_p50_lo", "sim_p50_med", "sim_p50_hi") %in% names(out)))
  expect_equal(nrow(out), 2)
})

test_that("pcvpc_correction rescales by typical/individual ratio", {
  expect_equal(pcvpc_correction(y = 10, pred_typical = 5, pred_individual = 2), 25)
})

test_that("paginate_ids splits unique ids into fixed-size pages", {
  pages <- paginate_ids(c(1, 1, 2, 3, 4, 5), per_page = 2)
  expect_equal(length(pages), 3)
  expect_equal(unname(unlist(pages)), c(1, 2, 3, 4, 5))
})

test_that("eta_shrinkage computes 1 - sd(eta_hat)/omega", {
  eta_hat <- data.frame(eta_CL = c(-1, 0, 1)) # sd = 1
  out <- eta_shrinkage(eta_hat, omega = 2)
  expect_equal(out$shrinkage, 1 - 1 / 2)
  expect_equal(out$eta, "eta_CL")
})

test_that("map_draw_to_params applies the supplied mapping function", {
  draw <- list(lCL = log(2))
  out <- map_draw_to_params(draw, function(d) list(CL = exp(d[["lCL"]])))
  expect_equal(out$CL, 2)
  expect_error(map_draw_to_params(draw, "not_a_function"))
})

test_that("ppc_coverage_table reports overall and per-group coverage", {
  y_obs <- c(1, 2, 3, 4)
  lo <- c(0, 0, 0, 10)
  hi <- c(5, 5, 5, 11)
  group <- c("a", "a", "b", "b")
  out <- ppc_coverage_table(y_obs, lo, hi, group = group)
  expect_equal(out$pct_inside[out$group == "overall"], 75)
  expect_equal(out$pct_inside[out$group == "a"], 100)
  expect_equal(out$pct_inside[out$group == "b"], 50)
})

test_that("eta_vs_covariate_plot and prior_posterior_overlay return ggplot objects", {
  skip_if_not_installed("ggplot2")
  p1 <- eta_vs_covariate_plot(rnorm(10), rnorm(10), "eta_CL", "BWT")
  expect_s3_class(p1, "ggplot")
  p2 <- prior_posterior_overlay(rnorm(100), prior_mean = 0, prior_sd = 1, label = "lCL")
  expect_s3_class(p2, "ggplot")
})

test_that("arrange_plots wraps a list of ggplots into one patchwork object", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("patchwork")
  p <- ggplot2::ggplot(data.frame(x = 1, y = 1), ggplot2::aes(x, y)) + ggplot2::geom_point()
  out <- arrange_plots(p, p, ncol = 2)
  expect_s3_class(out, "patchwork")
})
