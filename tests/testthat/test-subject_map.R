# ===========================================================================
# Tests for the sidecar subject-map helpers in R/subject_map.R
# ===========================================================================

test_that("read_subject_map reads back a sidecar CSV written for a model/variant", {
  dataDir <- file.path(tempdir(), "mod_test_data")
  dir.create(dataDir, showWarnings = FALSE)
  on.exit(unlink(dataDir, recursive = TRUE), add = TRUE)

  map <- data.frame(stan_idx = 1:3, group = c("treated", "treated", "placebo"),
                    group_idx = c(1, 2, 1), USUBJID = c("S1", "S2", "S3"),
                    stringsAsFactors = FALSE)
  write.csv(map, file.path(dataDir, "mod10_subject_map_full.csv"), row.names = FALSE)

  out <- read_subject_map("mod10", which = "full", dataDir = dataDir)
  expect_equal(out$USUBJID, map$USUBJID)
  expect_equal(out$group, map$group)
})

test_that("read_subject_map errors clearly when the sidecar file is missing", {
  expect_error(read_subject_map("mod_missing", dataDir = tempdir()), "no sidecar map")
})

test_that("check_numeric_only passes numeric/integer/logical/matrix fields", {
  expect_true(isTRUE(check_numeric_only(list(a = 1:3, b = matrix(1:4, 2), c = TRUE, d = 1.5))))
})

test_that("check_numeric_only stops and names every offending field", {
  expect_error(check_numeric_only(list(a = 1:3, b = "oops")), "b")
  expect_error(check_numeric_only(list(a = 1, b = "x", c = "y")), "b, c")
})
