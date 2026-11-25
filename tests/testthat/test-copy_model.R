# ===========================================================================
# Tests for copy_model_from() and lineage helpers
# ===========================================================================

.setup_parent <- function(root, parent = "mod1", stan_body = "data { int N; }\nparameters { real mu; }\n") {
  dir.create(file.path(root, "Models", parent, "model"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(root, "Models", parent, "data"), recursive = TRUE, showWarnings = FALSE)
  writeLines(paste0("// ", parent, " header\n", stan_body),
             file.path(root, "Models", parent, "model", paste0(parent, ".stan")))
  invisible(root)
}

test_that("copy_model_from performs a basic copy", {
  root <- tempfile("copymod_"); dir.create(root)
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  .setup_parent(root)

  out <- copy_model_from("mod1", "mod2")
  expect_true(file.exists(file.path("Models", "mod2", "model", "mod2.stan")))
  expect_equal(as.character(out), file.path("Models", "mod2", "model", "mod2.stan"))

  child_code <- read_stan_file(file.path("Models", "mod2", "model", "mod2.stan"))
  expect_true(grepl("mod1 header", child_code)) # parent content preserved
  expect_true(grepl("parameters \\{ real mu; \\}", child_code))
})

test_that("copy_model_from writes the expected header and metadata", {
  root <- tempfile("copymod_"); dir.create(root)
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  .setup_parent(root)

  copy_model_from("mod1", "mod2", description = "test child", tags = c("pk", "stage1"))

  child_code <- read_stan_file(file.path("Models", "mod2", "model", "mod2.stan"))
  expect_true(grepl("// mod2\\.stan", child_code))
  expect_true(grepl("// Parent: mod1", child_code))
  expect_true(grepl("// Description: test child", child_code))
  expect_true(grepl("Inherited from mod1", child_code))

  meta <- yaml::read_yaml(file.path("Models", "mod2", "model", "mod2.meta.yml"))
  expect_equal(meta$model, "mod2")
  expect_equal(meta$parent, "mod1")
  expect_equal(meta$description, "test child")
  expect_equal(unlist(meta$tags), c("pk", "stage1")) # yaml round-trips a
  # character vector as a list of scalars
  expect_true(nzchar(meta$parent_stan_md5))
  expect_equal(
    meta$parent_stan_md5,
    unname(tools::md5sum(file.path("Models", "mod1", "model", "mod1.stan")))
  )
})

test_that("copy_model_from copies and renames data files, and never copies fit output", {
  root <- tempfile("copymod_"); dir.create(root)
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  .setup_parent(root)

  writeLines("{\"N\": 10}", file.path("Models", "mod1", "data", "mod1_data_full.json"))
  writeLines("fake,csv", file.path("Models", "mod1", "data", "mod1_test_1.csv")) # fit output look-alike

  copy_model_from("mod1", "mod2")

  expect_true(file.exists(file.path("Models", "mod2", "data", "mod2_data_full.json")))
  expect_false(file.exists(file.path("Models", "mod2", "data", "mod1_data_full.json")))
  expect_false(file.exists(file.path("Models", "mod2", "data", "mod2_test_1.csv")))
  expect_false(file.exists(file.path("Models", "mod2", "data", "mod1_test_1.csv")))
})

test_that("copy_model_from's copy_inits controls init files and make_init.R separately from data", {
  root <- tempfile("copymod_"); dir.create(root)
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  .setup_parent(root)

  writeLines("{\"N\": 10}", file.path("Models", "mod1", "data", "mod1_data_full.json"))
  writeLines("{\"mu\": 0}", file.path("Models", "mod1", "data", "mod1_init_chain1.json"))
  writeLines("make_init <- function() list(mu = 0)", file.path("Models", "mod1", "model", "make_init.R"))

  copy_model_from("mod1", "mod2") # copy_inits = FALSE by default
  expect_true(file.exists(file.path("Models", "mod2", "data", "mod2_data_full.json")))
  expect_false(file.exists(file.path("Models", "mod2", "data", "mod2_init_chain1.json")))
  expect_false(file.exists(file.path("Models", "mod2", "model", "make_init.R")))

  copy_model_from("mod1", "mod3", copy_inits = TRUE)
  expect_true(file.exists(file.path("Models", "mod3", "data", "mod3_init_chain1.json")))
  expect_true(file.exists(file.path("Models", "mod3", "model", "make_init.R")))
})

test_that("copy_model_from refuses to overwrite an existing child unless asked", {
  root <- tempfile("copymod_"); dir.create(root)
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  .setup_parent(root)

  copy_model_from("mod1", "mod2")
  expect_error(copy_model_from("mod1", "mod2"), "already exists")
  expect_no_error(copy_model_from("mod1", "mod2", overwrite = TRUE))
})

test_that("copy_model_from errors on a missing parent", {
  root <- tempfile("copymod_"); dir.create(root)
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  dir.create(file.path(root, "Models"), recursive = TRUE)

  expect_error(copy_model_from("nope", "mod2"), "not found")
})

test_that("copy_model_from rejects an illegal or identical child name", {
  root <- tempfile("copymod_"); dir.create(root)
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  .setup_parent(root)

  expect_error(copy_model_from("mod1", "mod1"), "differ")
  expect_error(copy_model_from("mod1", "for"), "legal Stan model name")
})

test_that("model_lineage traces a 3-generation chain", {
  root <- tempfile("copymod_"); dir.create(root)
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  .setup_parent(root)

  copy_model_from("mod1", "mod2")
  copy_model_from("mod2", "mod3")

  expect_equal(model_lineage("mod3"), c("mod1", "mod2", "mod3"))
  expect_equal(model_lineage("mod1"), "mod1") # root, no metadata
})

test_that("model_tree lists models with parent/description/tags", {
  root <- tempfile("copymod_"); dir.create(root)
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  .setup_parent(root)

  copy_model_from("mod1", "mod2", description = "child", tags = c("a", "b"))
  tree <- model_tree()

  expect_true(all(c("mod1", "mod2") %in% tree$model))
  row2 <- tree[tree$model == "mod2", ]
  expect_equal(row2$parent, "mod1")
  expect_equal(row2$description, "child")
  expect_equal(row2$tags, "a,b")
  row1 <- tree[tree$model == "mod1", ]
  expect_true(is.na(row1$parent)) # root has no metadata file
})

test_that("check_parent_changed detects a modified parent", {
  root <- tempfile("copymod_"); dir.create(root)
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  .setup_parent(root)

  copy_model_from("mod1", "mod2")
  res1 <- check_parent_changed("mod2")
  expect_false(res1$changed)

  writeLines("// changed\ndata { int N; int M; }", file.path("Models", "mod1", "model", "mod1.stan"))
  res2 <- check_parent_changed("mod2")
  expect_true(res2$changed)
})
