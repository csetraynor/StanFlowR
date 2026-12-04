# ===========================================================================
# Tests for the pcVPC helpers in R/vpc.R
# ===========================================================================

test_that("pcvpc_bin_summary prediction-corrects then bins like vpc_bin_summary", {
  set.seed(1)
  time <- rep(c(1, 2), each = 20)
  y <- rep(10, 40)
  yrep <- matrix(rep(10, 40 * 50), nrow = 50)
  pred_typical <- rep(10, 40)
  pred_individual <- rep(5, 40) # every obs corrected by factor 2

  out <- pcvpc_bin_summary(time, y, yrep, pred_typical, pred_individual, bins = 2)
  expect_equal(nrow(out), 2)
  expect_equal(out$obs_p50, c(20, 20)) # 10 * 10/5

  direct <- vpc_bin_summary(time, pcvpc_correction(y, pred_typical, pred_individual),
                            yrep * (pred_typical / pred_individual), bins = 2)
  expect_equal(out, direct)
})

test_that("pcvpc_bin_summary respects group and an empty bin", {
  time <- c(1, 1, 10, 10) # a wide gap leaves a middle bin empty
  y <- c(5, 5, 5, 5)
  yrep <- matrix(5, nrow = 10, ncol = 4)
  group <- c("a", "a", "b", "b")
  out <- pcvpc_bin_summary(time, y, yrep, pred_typical = rep(1, 4),
                           pred_individual = rep(1, 4), bins = 3, group = group)
  expect_true(all(c("a", "b") %in% out$group))
  expect_true(nrow(out) < 2 * 3) # the empty middle bin is dropped, not NA-padded
})
