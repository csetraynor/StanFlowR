# ===========================================================================
# Tests for the configurable models directory (R/model_dir.R) and the
# functions that build paths under it. Nothing here runs CmdStan:
# .run_system() and compileModel() are mocked.
# ===========================================================================

# Temp project containing `dirs`; working directory and the option are
# restored when the calling test ends.
.local_project <- function(dirs = character(0), env = parent.frame()) {
  root <- tempfile("mdir_")
  dir.create(root)
  for (d in dirs) dir.create(file.path(root, d), recursive = TRUE)
  withr::local_dir(root, .local_envir = env)
  withr::local_options(stanflowr.modelDir = NULL, .local_envir = env)
  getwd()
}

.case_insensitive_fs <- function() {
  d <- tempfile("CaseCheck")
  dir.create(d)
  on.exit(unlink(d, recursive = TRUE))
  dir.exists(file.path(dirname(d), tolower(basename(d))))
}

.add_stan <- function(modelDir, mod = "m1") {
  dir.create(file.path(modelDir, mod, "model"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(modelDir, mod, "data"), recursive = TRUE, showWarnings = FALSE)
  writeLines("parameters { real mu; }", file.path(modelDir, mod, "model", paste0(mod, ".stan")))
}

# --- resolver -------------------------------------------------------------

test_that("auto-detect finds 'Models' or 'models' when only one exists", {
  wd <- .local_project("Models")
  expect_equal(.resolve_model_dir(), file.path(wd, "Models"))
  expect_equal(.resolve_model_dir(absolute = FALSE), "Models")

  wd <- .local_project("models")
  expect_equal(.resolve_model_dir(), file.path(wd, "models"))
})

test_that("auto-detect errors when both 'models' and 'Models' exist", {
  skip_if(.case_insensitive_fs(), "case-insensitive file system: both names can't coexist")
  .local_project(c("models", "Models"))
  expect_error(.resolve_model_dir(), "Both 'models' and 'Models'")
})

test_that("no models directory gives an error naming the directory, source and wd", {
  wd <- .local_project()
  err <- expect_error(.resolve_model_dir())
  expect_match(conditionMessage(err), "'Models'", fixed = TRUE)
  expect_match(conditionMessage(err), "default", fixed = TRUE)
  expect_match(conditionMessage(err), wd, fixed = TRUE)
})

test_that("the option is used, and a missing option directory is reported as such", {
  wd <- .local_project(c("Models", "stan_models"))
  options(stanflowr.modelDir = "stan_models")
  expect_equal(.resolve_model_dir(), file.path(wd, "stan_models"))

  options(stanflowr.modelDir = "nope")
  expect_error(.resolve_model_dir(), "'nope' not found \\(from option 'stanflowr.modelDir'")
})

test_that("the argument overrides the option and auto-detect", {
  wd <- .local_project(c("Models", "stan_models"))
  options(stanflowr.modelDir = "Models")
  expect_equal(.resolve_model_dir("stan_models"), file.path(wd, "stan_models"))
  expect_error(.resolve_model_dir("nope"), "from argument 'modelDir'")
})

test_that("absolute paths are returned unchanged", {
  .local_project()
  abs_dir <- file.path(tempfile("abs_"), "stan_models")
  dir.create(abs_dir, recursive = TRUE)
  expect_equal(.resolve_model_dir(abs_dir), abs_dir)
  expect_equal(.resolve_model_dir(abs_dir, absolute = FALSE), abs_dir)
})

test_that("invalid values are rejected", {
  .local_project("Models")
  expect_error(.resolve_model_dir(""), "single non-empty string")
  expect_error(.resolve_model_dir(c("a", "b")), "single non-empty string")
  expect_error(.resolve_model_dir(NA_character_), "single non-empty string")
  options(stanflowr.modelDir = 1)
  expect_error(.resolve_model_dir(), "option 'stanflowr.modelDir'.*single non-empty string")
})

test_that("stanflowr_model_dir() sets the option and returns the resolved value", {
  wd <- .local_project(c("Models", "stan_models"))
  expect_equal(stanflowr_model_dir(), file.path(wd, "Models"))
  old <- stanflowr_model_dir("stan_models")
  expect_null(old)
  expect_equal(getOption("stanflowr.modelDir"), "stan_models")
  expect_equal(stanflowr_model_dir(), file.path(wd, "stan_models"))
  expect_equal(stanflowr_model_dir("Models"), "stan_models")
  expect_error(stanflowr_model_dir(""), "single non-empty string")
})

# --- compile_cmdstan() ----------------------------------------------------

test_that("compile_cmdstan builds the executable path under each layout", {
  testthat::local_mocked_bindings(compileModel = function(model, stanDir, compiler_flags) model)
  for (md in c("Models", "models", "stan_models")) {
    wd <- .local_project(md)
    options(stanflowr.modelDir = if (md == "stan_models") md else NULL)
    expect_equal(compile_cmdstan("m1", dir = "/fake/cmdstan"),
                 file.path(wd, md, "m1", "model", "m1"))
  }
  wd <- .local_project(c("Models", "stan_models"))
  expect_equal(compile_cmdstan("m1", dir = "/fake/cmdstan", modelDir = "stan_models"),
               file.path(wd, "stan_models", "m1", "model", "m1"))
})

test_that("compile_cmdstan's deprecated 'modeldir' warns once, and conflicts error", {
  testthat::local_mocked_bindings(compileModel = function(model, stanDir, compiler_flags) model)
  wd <- .local_project(c("Models", "stan_models"))
  assign("modeldir_warned", NULL, envir = .sfr_state)
  expect_warning(out <- compile_cmdstan("m1", dir = "/x", modeldir = "stan_models"),
                 "'modeldir' is deprecated")
  expect_equal(out, file.path(wd, "stan_models", "m1", "model", "m1"))
  expect_no_warning(compile_cmdstan("m1", dir = "/x", modeldir = "stan_models"))
  expect_no_error(compile_cmdstan("m1", dir = "/x", modelDir = "stan_models", modeldir = "stan_models"))
  expect_error(compile_cmdstan("m1", dir = "/x", modelDir = "Models", modeldir = "stan_models"),
               "'modeldir' and 'modelDir' differ")
})

# --- run_cmdstan() --------------------------------------------------------

test_that("run_cmdstan builds exe, data, init and output paths under the models directory", {
  cmds <- character(0)
  testthat::local_mocked_bindings(.run_system = function(cmd, ...) { cmds <<- c(cmds, cmd); invisible(0) })
  wd <- .local_project("models")
  .add_stan("models")
  run_cmdstan(chain = 2, modelName = "m1", tag = "t1", seed = 1, init = function() list(mu = 0))
  base <- file.path(wd, "models", "m1")
  expect_match(cmds, paste0("^", file.path(base, "model", "m1", "m1"), " sample"))
  expect_match(cmds, paste0("data file=", file.path(base, "data", "m1.data.R")), fixed = TRUE)
  expect_match(cmds, paste0("init=", file.path(base, "model", "m1", "tempt1", "2", "init.json")), fixed = TRUE)
  expect_match(cmds, paste0("output file=", file.path(base, "model", "m1", "m1_t1_2.csv")), fixed = TRUE)
  expect_true(file.exists(file.path(base, "model", "m1", "tempt1", "2", "init.json")))
})

test_that("run_cmdstan honours an explicit modelDir (it used to be ignored)", {
  cmds <- character(0)
  testthat::local_mocked_bindings(.run_system = function(cmd, ...) { cmds <<- c(cmds, cmd); invisible(0) })
  .local_project("Models")
  abs_dir <- file.path(tempfile("abs_"), "stan_models")
  dir.create(abs_dir, recursive = TRUE)
  run_cmdstan(chain = 1, modelName = "m1", seed = 1, modelDir = abs_dir)
  expect_match(cmds, paste0("^", file.path(abs_dir, "m1", "model", "m1", "m1"), " sample"))
})

# --- read_post() ----------------------------------------------------------

.write_tiny_csv <- function(dir, mod, tag, chain, mu) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  writeLines(c("#     num_warmup = 0", "#     save_warmup = false", "lp__,mu",
               "# Adaptation terminated", paste0("-1,", mu), "# ", "#  Elapsed Time: 1 seconds"),
             file.path(dir, paste0(mod, "_", tag, "_", chain, ".csv")))
}

test_that("read_post reads fits under 'models', a custom name and an absolute path", {
  wd <- .local_project(c("models"))
  .write_tiny_csv(file.path("models", "m1", "model", "m1"), "m1", "t1", 1, 0.5)
  expect_equal(read_post("m1", "t1")$mu, 0.5)

  dir.create("stan_models")
  .write_tiny_csv(file.path("stan_models", "m1", "model", "m1"), "m1", "t1", 1, 0.25)
  options(stanflowr.modelDir = "stan_models")
  expect_equal(read_post("m1", "t1")$mu, 0.25)
  expect_equal(read_post("m1", "t1", modelDir = file.path(wd, "models"))$mu, 0.5)
})

# --- copy_model_from() and lineage ----------------------------------------

test_that("copy_model_from and lineage helpers work under 'models' and return relative paths", {
  .local_project("models")
  .add_stan("models", "mod1")
  out <- suppressMessages(copy_model_from("mod1", "mod2"))
  expect_equal(as.character(out), file.path("models", "mod2", "model", "mod2.stan"))
  expect_equal(model_lineage("mod2"), c("mod1", "mod2"))
  expect_setequal(model_tree()$model, c("mod1", "mod2"))
  expect_false(check_parent_changed("mod2")$changed)
})

test_that("a meta.yml written by an earlier version under 'Models' is still read", {
  .local_project("Models")
  .add_stan("Models", "mod1")
  .add_stan("Models", "mod2")
  writeLines(c("model: mod2", "parent: mod1", "description: old child", "tags:", "- a",
               "created: '2025-01-01'", "user: someone",
               paste0("parent_stan_md5: ", unname(tools::md5sum(file.path("Models", "mod1", "model", "mod1.stan"))))),
             file.path("Models", "mod2", "model", "mod2.meta.yml"))
  expect_equal(model_lineage("mod2"), c("mod1", "mod2"))
  tree <- model_tree()
  expect_equal(tree$description[tree$model == "mod2"], "old child")
  expect_false(check_parent_changed("mod2")$changed)
})

# --- generate_nextflow() --------------------------------------------------

.gen_nf <- function(...) {
  outfile <- tempfile(fileext = ".nf")
  suppressMessages(generate_nextflow(outfile, queue = "q", memory = "8 GB", time_limit = "1h",
    label = "L", module_load = "m", n_chains = 2, methods = "sample", initfile = "i.R",
    model_names = "m1", data_file = "d.json", tag_name = "t", iter = 10, warmup = 10,
    compile = FALSE, source_pkg = "pkg", init_call = "make_init()", ...))
  readLines(outfile)
}

test_that("generate_nextflow writes modelDir only when it isn't 'Models'", {
  .local_project()
  default <- .gen_nf()
  expect_false(any(grepl("modelDir", default)))
  expect_identical(.gen_nf(modelDir = "Models"), default)

  .local_project("models")
  lines <- .gen_nf()
  expect_true(any(grepl('modelDir  = "models",', lines, fixed = TRUE)))
  expect_equal(length(lines), length(default) + 1L)

  expect_true(any(grepl('modelDir  = "stan_models",', .gen_nf(modelDir = "stan_models"), fixed = TRUE)))
})
