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

test_that("prior_posterior_contraction reports post_mean, CI and contraction", {
  draws <- rnorm(10000, mean = 1, sd = 0.1) # posterior much tighter than prior
  out <- prior_posterior_contraction(draws, prior_mean = 0, prior_sd = 1, label = "lCL")
  expect_equal(out$param, "lCL")
  expect_equal(out$post_mean, mean(draws))
  expect_true(out$contraction > 0.8) # posterior sd (~0.1) << prior sd (1)
  expect_true(out$ci_lo < out$post_mean && out$post_mean < out$ci_hi)
})

test_that("pct_change_from_baseline handles vectors and matrices", {
  expect_equal(pct_change_from_baseline(12, 10), 20)
  # 2 draws x 2 obs; baseline is per-OBSERVATION (per column, length ncol(y))
  m <- matrix(c(11, 12, 22, 24), nrow = 2)
  out <- pct_change_from_baseline(m, baseline = c(10, 20))
  expect_equal(out[, 1], c(10, 20))
  expect_equal(out[, 2], c(10, 20))
})

test_that("responder_rate_ppc computes observed and ppc rates, overall and by group", {
  set.seed(1)
  y_obs <- c(1, 2, 3, 4)
  yrep <- matrix(c(1, 2, 3, 4), nrow = 100, ncol = 4, byrow = TRUE) # replicates == obs
  out <- responder_rate_ppc(y_obs, yrep, threshold = 2, direction = "below")
  expect_equal(out$observed_rate, 50) # 2/4 obs <= 2
  expect_equal(out$ppc_rate_median, 50)

  group <- c("a", "a", "b", "b")
  out_g <- responder_rate_ppc(y_obs, yrep, threshold = 2, group = group)
  expect_equal(out_g$observed_rate[out_g$group == "a"], 100)
  expect_equal(out_g$observed_rate[out_g$group == "b"], 0)
  expect_error(responder_rate_ppc(y_obs, yrep, threshold = 2, direction = "sideways"))
})

test_that("paginate_ids_by_group pages within each group separately", {
  ids <- 1:6
  group <- c("a", "a", "a", "b", "b", "b")
  out <- paginate_ids_by_group(ids, group, per_page = 2)
  expect_equal(nrow(out), 6)
  expect_equal(sort(unique(out$page)), 1:4) # 2 pages per group x 2 groups
  expect_true(all(out$id[out$group == "a"] %in% 1:3))

  # single group behaves like paginate_ids()
  out1 <- paginate_ids_by_group(1:4, rep("only", 4), per_page = 4)
  expect_equal(nrow(out1), 4)
  expect_equal(length(unique(out1$page)), 1)
})
