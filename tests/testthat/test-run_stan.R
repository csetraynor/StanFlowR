# ===========================================================================
# Tests for run_cmdstan()'s unknown-argument guard in R/run_stan.R
# ===========================================================================

test_that("run_cmdstan errors on an unknown argument instead of ignoring it", {
  expect_error(
    run_cmdstan(chain = 1, modelName = "mod_doesnt_matter", ncores = 64),
    "unknown argument.*ncores",
    ignore.case = TRUE
  )
})

test_that("run_cmdstan's error mentions mpi/mpi_nprocs as the replacement", {
  expect_error(
    run_cmdstan(chain = 1, modelName = "mod_doesnt_matter", ncores = 64),
    "mpi_nprocs"
  )
})

# ===========================================================================
# Tests for save_warmup (R/run_stan.R: run_cmdstan() validation,
# .build_cmdstan_cmd() command-string assembly)
# ===========================================================================

test_that("run_cmdstan rejects a non-logical save_warmup before touching any file", {
  expect_error(
    run_cmdstan(chain = 1, modelName = "mod_doesnt_matter", save_warmup = "yes"),
    "save_warmup.*TRUE.*FALSE", ignore.case = TRUE
  )
})

test_that("run_cmdstan warns and ignores save_warmup for a non-sample method", {
  # Mock .run_system so the validated-but-fake command is never actually
  # executed via system() -- this test is only about the warning.
  testthat::local_mocked_bindings(.run_system = function(...) invisible(0))
  expect_warning(
    run_cmdstan(chain = 1, modelName = "mod_doesnt_matter", method = "variational", save_warmup = TRUE,
                modelDir = tempdir()),
    "save_warmup.*ignored", ignore.case = TRUE
  )
})

test_that(".build_cmdstan_cmd: save_warmup = FALSE (default) leaves the sample command unchanged", {
  cmd <- .build_cmdstan_cmd(
    exe_path = "mymodel", method = "sample", data_file = "d.json", init_file = NULL,
    output_prefix = "out_", chain = 1, iter = 1000, warmup = 1000, thin = 1, seed = 1,
    adapt_delta = 0.9, max_depth = 10, stepsize = 1, refresh = 100,
    algorithm = "hmc engine=nuts", metric_file = NULL, adapt_args = NULL,
    mpi = FALSE, mpi_nprocs = 1, n_threads = NULL, cuda_modules = NULL
  )
  expect_false(grepl("save_warmup", cmd))
})

test_that(".build_cmdstan_cmd: save_warmup = TRUE adds save_warmup=1 to the sample command", {
  cmd <- .build_cmdstan_cmd(
    exe_path = "mymodel", method = "sample", data_file = "d.json", init_file = NULL,
    output_prefix = "out_", chain = 1, iter = 1000, warmup = 1000, thin = 1, seed = 1,
    adapt_delta = 0.9, max_depth = 10, stepsize = 1, refresh = 100,
    algorithm = "hmc engine=nuts", metric_file = NULL, adapt_args = NULL,
    mpi = FALSE, mpi_nprocs = 1, n_threads = NULL, cuda_modules = NULL,
    save_warmup = TRUE
  )
  expect_true(grepl("save_warmup=1", cmd, fixed = TRUE))
})

test_that(".build_cmdstan_cmd: save_warmup is ignored for the variational method", {
  cmd <- .build_cmdstan_cmd(
    exe_path = "mymodel", method = "variational", data_file = "d.json", init_file = NULL,
    output_prefix = "out_", chain = 1, iter = 1000, warmup = 1000, thin = 1, seed = 1,
    adapt_delta = 0.9, max_depth = 10, stepsize = 1, refresh = 100,
    algorithm = "hmc engine=nuts", metric_file = NULL, adapt_args = NULL,
    mpi = FALSE, mpi_nprocs = 1, n_threads = NULL, cuda_modules = NULL,
    save_warmup = TRUE
  )
  expect_false(grepl("save_warmup", cmd))
})
