# ===========================================================================
# Tests for read_post()'s save_warmup-aware row handling (R/read_post.R)
# ===========================================================================

.write_fake_cmdstan_csv <- function(path, save_warmup, num_warmup, num_samples) {
  header_comments <- c(
    "# Draws from ...",
    paste0("#     num_warmup = ", num_warmup, if (num_warmup == 1000) " (Default)" else ""),
    paste0("#     num_samples = ", num_samples),
    paste0("#     save_warmup = ", as.integer(save_warmup), if (!save_warmup) " (Default)" else "")
  )
  n_rows <- if (save_warmup) num_warmup + num_samples else num_samples
  data_rows <- vapply(seq_len(n_rows), function(i) paste0(-100 + i, ",", i), character(1))
  writeLines(c(header_comments, "lp__,mu", data_rows), path)
}

.setup_fake_run <- function(root, mod = "fakemod", tag = "t1", nchains = 2,
                            save_warmup = FALSE, num_warmup = 50, num_samples = 100) {
  dir <- file.path(root, "Models", mod, "model", mod)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  for (ch in seq_len(nchains)) {
    .write_fake_cmdstan_csv(file.path(dir, paste0(mod, "_", tag, "_", ch, ".csv")),
                            save_warmup, num_warmup, num_samples)
  }
  invisible(dir)
}

test_that("read_post is unaffected when save_warmup = 0 (backward compatibility)", {
  root <- tempfile("readpost_"); dir.create(root)
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  .setup_fake_run(root, save_warmup = FALSE, num_samples = 100)

  post <- read_post("fakemod", "t1")
  expect_equal(nrow(post), 200) # 2 chains x 100 samples, nothing dropped
  expect_null(post$is_warmup)
  expect_equal(sort(unique(post$Chain)), c("1", "2"))
})

test_that("read_post drops warmup rows by default when save_warmup = 1", {
  root <- tempfile("readpost_"); dir.create(root)
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  .setup_fake_run(root, save_warmup = TRUE, num_warmup = 50, num_samples = 100)

  post <- read_post("fakemod", "t1")
  expect_equal(nrow(post), 200) # 2 chains x 100 post-warmup samples
  expect_null(post$is_warmup)
  # mu = row index 1..150 per chain; after dropping the first 50 (warmup),
  # only mu in 51..150 should remain.
  expect_true(all(post$mu > 50))
})

test_that("read_post(include_warmup = TRUE) keeps warmup rows with an is_warmup flag", {
  root <- tempfile("readpost_"); dir.create(root)
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  .setup_fake_run(root, save_warmup = TRUE, num_warmup = 50, num_samples = 100)

  post <- read_post("fakemod", "t1", include_warmup = TRUE)
  expect_equal(nrow(post), 300) # 2 chains x 150 rows (50 warmup + 100 samples)
  expect_true(!is.null(post$is_warmup))
  expect_equal(sum(post$is_warmup), 100) # 2 chains x 50 warmup rows
  expect_true(all(post$mu[post$is_warmup] <= 50))
  expect_true(all(post$mu[!post$is_warmup] > 50))
})

test_that("read_post errors if the CSV header has no save_warmup/num_warmup lines", {
  root <- tempfile("readpost_"); dir.create(root)
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  dir <- file.path(root, "Models", "fakemod", "model", "fakemod")
  dir.create(dir, recursive = TRUE)
  writeLines(c("# no warmup info here", "lp__,mu", "-99,1"),
            file.path(dir, "fakemod_t1_1.csv"))

  expect_error(read_post("fakemod", "t1"), "save_warmup.*num_warmup", ignore.case = TRUE)
})

test_that("read_post errors if chains disagree on save_warmup", {
  root <- tempfile("readpost_"); dir.create(root)
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  dir <- file.path(root, "Models", "fakemod", "model", "fakemod")
  dir.create(dir, recursive = TRUE)
  .write_fake_cmdstan_csv(file.path(dir, "fakemod_t1_1.csv"), save_warmup = TRUE, num_warmup = 50, num_samples = 100)
  .write_fake_cmdstan_csv(file.path(dir, "fakemod_t1_2.csv"), save_warmup = FALSE, num_warmup = 50, num_samples = 100)

  expect_error(read_post("fakemod", "t1"), "disagree.*save_warmup", ignore.case = TRUE)
})
