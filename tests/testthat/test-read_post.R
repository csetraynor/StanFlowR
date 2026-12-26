# ===========================================================================
# Tests for read_post()'s structural (not header-text-based) warmup
# detection (R/read_post.R)
# ===========================================================================

# save_warmup_text: "0"/"1" (older CmdStan, e.g. 2.33) or "true"/"false"
# (newer CmdStan, e.g. 2.40) -- the structural parser must not care either way.
.write_fake_cmdstan_csv <- function(path, num_warmup, num_samples,
                                    save_warmup_text = if (num_warmup > 0) "true" else "false",
                                    finished = TRUE, partial_last_row = FALSE) {
  header_comments <- c(
    "# stan_version_major = 2", "# stan_version_minor = 40",
    paste0("#     num_warmup = ", num_warmup),
    paste0("#     save_warmup = ", save_warmup_text)
  )
  warmup_rows <- if (num_warmup > 0) {
    vapply(seq_len(num_warmup), function(i) paste0(-200 + i, ",", i), character(1))
  } else character(0)
  adapt_block <- c("# Adaptation terminated", "# Step size = 0.5", "# Diagonal elements: 0.1, 0.2")
  sample_rows <- vapply(seq_len(num_samples), function(i) paste0(-100 + i, ",", num_warmup + i), character(1))
  if (partial_last_row && length(sample_rows)) sample_rows[length(sample_rows)] <- "-1" # wrong field count
  footer <- c("# ", "#  Elapsed Time: 1 seconds (Warm-up)", "#                1 seconds (Sampling)")

  lines <- c(header_comments, "lp__,mu", warmup_rows, adapt_block, sample_rows)
  if (finished) lines <- c(lines, footer)
  writeLines(lines, path)
}

.setup_fake_run <- function(root, mod = "fakemod", tag = "t1", nchains = 2, ...) {
  dir <- file.path(root, "Models", mod, "model", mod)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  for (ch in seq_len(nchains)) {
    .write_fake_cmdstan_csv(file.path(dir, paste0(mod, "_", tag, "_", ch, ".csv")), ...)
  }
  invisible(dir)
}

test_that("read_post is unaffected when there are no warmup rows (backward compatibility)", {
  root <- tempfile("readpost_"); dir.create(root)
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  .setup_fake_run(root, num_warmup = 0, num_samples = 100)

  post <- read_post("fakemod", "t1")
  expect_equal(nrow(post), 200) # 2 chains x 100 samples, nothing dropped
  expect_null(post$is_warmup)
  expect_equal(sort(unique(post$Chain)), c("1", "2"))
})

test_that("read_post drops warmup rows by default when they're present", {
  root <- tempfile("readpost_"); dir.create(root)
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  .setup_fake_run(root, num_warmup = 50, num_samples = 100)

  post <- read_post("fakemod", "t1")
  expect_equal(nrow(post), 200) # 2 chains x 100 post-warmup samples
  expect_null(post$is_warmup)
  expect_true(all(post$mu > 50)) # mu = 51..150 per chain after dropping warmup (1..50)
})

test_that("read_post(include_warmup = TRUE) keeps warmup rows with an is_warmup flag", {
  root <- tempfile("readpost_"); dir.create(root)
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  .setup_fake_run(root, num_warmup = 50, num_samples = 100)

  post <- read_post("fakemod", "t1", include_warmup = TRUE)
  expect_equal(nrow(post), 300) # 2 chains x 150 rows (50 warmup + 100 samples)
  expect_true(!is.null(post$is_warmup))
  expect_equal(sum(post$is_warmup), 100) # 2 chains x 50 warmup rows
  expect_true(all(post$mu[post$is_warmup] <= 50))
  expect_true(all(post$mu[!post$is_warmup] > 50))
})

test_that("read_post works regardless of save_warmup header text format (0/1 vs true/false)", {
  root <- tempfile("readpost_"); dir.create(root)
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  dir <- file.path(root, "Models", "fakemod", "model", "fakemod")
  dir.create(dir, recursive = TRUE)
  .write_fake_cmdstan_csv(file.path(dir, "fakemod_t1_1.csv"), num_warmup = 20, num_samples = 30, save_warmup_text = "1")
  .write_fake_cmdstan_csv(file.path(dir, "fakemod_t1_2.csv"), num_warmup = 20, num_samples = 30, save_warmup_text = "true")

  post <- read_post("fakemod", "t1")
  expect_equal(nrow(post), 60)
  expect_true(all(post$mu > 20))
})

test_that("read_post errors if the file has no 'Adaptation terminated' marker (killed in warmup)", {
  root <- tempfile("readpost_"); dir.create(root)
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  dir <- file.path(root, "Models", "fakemod", "model", "fakemod")
  dir.create(dir, recursive = TRUE)
  writeLines(c("# num_warmup = 1000", "# save_warmup = false", "lp__,mu", "-99,1"),
            file.path(dir, "fakemod_t1_1.csv"))

  expect_error(read_post("fakemod", "t1"), "Adaptation terminated", ignore.case = TRUE)
})

test_that("read_post warns (not stops) on a save_warmup/num_warmup header mismatch, trusting structure", {
  root <- tempfile("readpost_"); dir.create(root)
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  dir <- file.path(root, "Models", "fakemod", "model", "fakemod")
  dir.create(dir, recursive = TRUE)
  # header claims save_warmup=false but 10 warmup rows structurally exist
  .write_fake_cmdstan_csv(file.path(dir, "fakemod_t1_1.csv"), num_warmup = 10, num_samples = 20, save_warmup_text = "false")

  expect_warning(post <- read_post("fakemod", "t1"), "trusting the structure", ignore.case = TRUE)
  expect_equal(nrow(post), 20) # structure wins: 10 warmup rows dropped, not 0
})

test_that("read_post reads a still-running chain (no footer), dropping a partial trailing row", {
  root <- tempfile("readpost_"); dir.create(root)
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  dir <- file.path(root, "Models", "fakemod", "model", "fakemod")
  dir.create(dir, recursive = TRUE)
  .write_fake_cmdstan_csv(file.path(dir, "fakemod_t1_1.csv"), num_warmup = 0, num_samples = 20,
                          finished = FALSE, partial_last_row = TRUE)

  expect_message(post <- read_post("fakemod", "t1"), "19 draw")
  expect_equal(nrow(post), 19) # 20 sampling rows written, last one partial -> dropped
})

test_that("read_post(allow_unequal = TRUE) warns instead of stopping on mismatched chain lengths", {
  root <- tempfile("readpost_"); dir.create(root)
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  dir <- file.path(root, "Models", "fakemod", "model", "fakemod")
  dir.create(dir, recursive = TRUE)
  .write_fake_cmdstan_csv(file.path(dir, "fakemod_t1_1.csv"), num_warmup = 0, num_samples = 20)
  .write_fake_cmdstan_csv(file.path(dir, "fakemod_t1_2.csv"), num_warmup = 0, num_samples = 15)

  expect_error(read_post("fakemod", "t1"), "Inconsistent draw counts")
  expect_warning(post <- read_post("fakemod", "t1", allow_unequal = TRUE), "Inconsistent draw counts")
  expect_equal(nrow(post), 35)
})

test_that("select_vars_cmdstan reads warmup and sampling rows combined (pre-existing contract, no is_warmup)", {
  root <- tempfile("readpost_"); dir.create(root)
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  dir <- file.path(root, "Models", "fakemod", "model", "fakemod")
  dir.create(dir, recursive = TRUE)
  f <- file.path(dir, "fakemod_t1_1.csv")
  .write_fake_cmdstan_csv(f, num_warmup = 10, num_samples = 20)

  post <- select_vars_cmdstan(f, vars = c("lp__", "mu"))
  expect_equal(nrow(post), 30) # warmup + sampling, no filtering
  expect_null(post$is_warmup)
})

test_that("read_post(vars = ...) selects columns, errors on an unknown name", {
  root <- tempfile("readpost_"); dir.create(root)
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  .setup_fake_run(root, num_warmup = 10, num_samples = 20)

  post <- read_post("fakemod", "t1", vars = "mu")
  expect_equal(names(post), c("mu", "Chain"))
  expect_equal(nrow(post), 40)

  expect_error(read_post("fakemod", "t1", vars = "nope"), "not found")
})

test_that("colnames_cmdstan works on a chain still in warmup (no 'Adaptation terminated' yet)", {
  root <- tempfile("readpost_"); dir.create(root)
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  dir <- file.path(root, "Models", "fakemod", "model", "fakemod")
  dir.create(dir, recursive = TRUE)
  f <- file.path(dir, "fakemod_t1_1.csv")
  writeLines(c("# num_warmup = 1000", "# save_warmup = false", "lp__,mu,sigma", "-99,1,2"), f)

  expect_equal(colnames_cmdstan(f), c("lp__", "mu", "sigma"))
})
