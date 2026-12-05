# ===========================================================================
# Tests for generate_nextflow()'s mpi/mpi_nprocs support (R/generate_nextflow.R)
# ===========================================================================

.nf_args <- function(...) {
  defaults <- list(
    queue = "medium", memory = "16 GB", time_limit = "48h", label = "PK",
    module_load = "OpenMPI/4.1.5-GCC-12.3.0", n_chains = 3, methods = "sample",
    initfile = "x.R", model_names = "modX", data_file = "x.json", tag_name = "t",
    iter = 1000, warmup = 1000, compile = FALSE, source_pkg = "pkg",
    init_call = "make_init()", process_name = "mX", overwrite = TRUE
  )
  modifyList(defaults, list(...))
}

test_that("mpi = FALSE never writes ncores or mpi args into run_cmdstan(), and ntasks = ncores", {
  outfile <- tempfile(fileext = ".nf")
  on.exit(unlink(outfile))
  do.call(generate_nextflow, c(list(outfile = outfile, ncores = 64), .nf_args()))
  lines <- readLines(outfile)

  expect_true(any(grepl("--ntasks=64", lines, fixed = TRUE)))
  expect_false(any(grepl("ncores", lines)))
  expect_false(any(grepl("mpi_nprocs", lines)))
  expect_true(any(grepl("run_cmdstan\\(chain", lines)))
})

test_that("mpi = TRUE writes mpi/mpi_nprocs into run_cmdstan(), ranks-per-node clusterOptions, and a header comment", {
  outfile <- tempfile(fileext = ".nf")
  on.exit(unlink(outfile))
  do.call(generate_nextflow, c(list(outfile = outfile, mpi = TRUE, mpi_nprocs = 16), .nf_args(n_chains = 3)))
  lines <- readLines(outfile)

  expect_true(any(grepl("nodes=1 --ntasks=16 --cpus-per-task=1", lines, fixed = TRUE)))
  expect_true(any(grepl("mpi\\s*=\\s*TRUE", lines)))
  expect_true(any(grepl("mpi_nprocs\\s*=\\s*16", lines)))
  expect_false(any(grepl("^\\s*ncores", lines)))
  # No header comment (removed: not tolerated by the Nextflow version in
  # use -- see R/generate_nextflow.R's "Removed Header" note).
})

test_that("supplying ncores together with mpi = TRUE warns that ncores is ignored", {
  outfile <- tempfile(fileext = ".nf")
  on.exit(unlink(outfile))
  expect_warning(
    do.call(generate_nextflow, c(list(outfile = outfile, ncores = 64, mpi = TRUE, mpi_nprocs = 16), .nf_args())),
    "ncores.*ignored"
  )
})

test_that("ncores alone (mpi = FALSE, the default) does not warn", {
  outfile <- tempfile(fileext = ".nf")
  on.exit(unlink(outfile))
  expect_no_warning(
    do.call(generate_nextflow, c(list(outfile = outfile, ncores = 64), .nf_args()))
  )
})

test_that("save_warmup = FALSE (default) leaves the generated file unchanged", {
  outfile <- tempfile(fileext = ".nf")
  on.exit(unlink(outfile))
  do.call(generate_nextflow, c(list(outfile = outfile, ncores = 64), .nf_args()))
  lines <- readLines(outfile)
  expect_false(any(grepl("save_warmup", lines)))
})

test_that("save_warmup = TRUE writes save_warmup = TRUE into run_cmdstan()", {
  outfile <- tempfile(fileext = ".nf")
  on.exit(unlink(outfile))
  do.call(generate_nextflow, c(list(outfile = outfile, ncores = 64, save_warmup = TRUE), .nf_args()))
  lines <- readLines(outfile)
  expect_true(any(grepl("save_warmup\\s*=\\s*TRUE", lines)))
})

test_that("save_warmup and mpi can be combined in one generated call", {
  outfile <- tempfile(fileext = ".nf")
  on.exit(unlink(outfile))
  do.call(generate_nextflow, c(list(outfile = outfile, mpi = TRUE, mpi_nprocs = 16, save_warmup = TRUE), .nf_args()))
  lines <- readLines(outfile)
  expect_true(any(grepl("mpi\\s*=\\s*TRUE", lines)))
  expect_true(any(grepl("save_warmup\\s*=\\s*TRUE", lines)))
})
