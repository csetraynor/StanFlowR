## StanFlowR: create a child model from an existing parent model
## (the Stan/Torsten analogue of bbr::copy_model_from()).
##
## Layout reused as-is (see cmdstan_mkdir()/compile_cmdstan()/edit_model()
## in compile.R): a model's Stan source lives at
## <modelDir>/<mod>/model/<mod>.stan, its data/init files at
## <modelDir>/<mod>/data/, and fit output CSVs at
## <modelDir>/<mod>/model/<mod>/<mod>_<tag>_<chain>.csv (read_post()'s
## convention) -- copy_model_from() never touches that last directory, so
## fit outputs are never copied by construction.
##
## Metadata is new: one YAML file per model, <modelDir>/<mod>/model/<mod>.meta.yml,
## written/read by the small helpers below.

.current_user <- function() {
  u <- Sys.info()[["user"]]
  if (is.null(u) || !nzchar(u)) u <- Sys.getenv("USER", unset = "unknown")
  u
}

.model_stan_path <- function(mod, modelDir) {
  file.path(modelDir, mod, "model", paste0(mod, ".stan"))
}

.model_meta_path <- function(mod, modelDir) {
  file.path(modelDir, mod, "model", paste0(mod, ".meta.yml"))
}

#' Read a model's metadata file, if any
#'
#' @param mod Model name.
#' @param modelDir Models directory, already resolved.
#' @return The parsed metadata list, or `NULL` if the model has no
#'   metadata file (e.g. it predates `copy_model_from()`, or is a root
#'   model created by hand).
#' @noRd
.read_model_meta <- function(mod, modelDir) {
  path <- .model_meta_path(mod, modelDir)
  if (!file.exists(path)) return(NULL)
  yaml::read_yaml(path)
}

#' Copy a subset of a parent model's files into the child's directory,
#' renaming any filename that starts with the parent's name so it starts
#' with the child's name instead. Filenames that don't encode the parent's
#' name are copied unchanged.
#' @noRd
.copy_renamed_files <- function(files, from_dir, to_dir, parent, child, overwrite) {
  if (!length(files)) return(character(0))
  dir.create(to_dir, recursive = TRUE, showWarnings = FALSE)
  copied <- character(0)
  for (f in files) {
    new_name <- if (startsWith(f, parent)) sub(paste0("^", parent), child, f) else f
    ok <- file.copy(file.path(from_dir, f), file.path(to_dir, new_name), overwrite = overwrite)
    if (ok) copied <- c(copied, new_name)
  }
  copied
}

#' Create a child Stan model from an existing parent model
#'
#' The Stan/Torsten analogue of `bbr::copy_model_from()`: copies a
#' parent's `.stan` file into a new model directory under the standard
#' StanFlowR layout (see [cmdstan_mkdir()]), prepends a new header
#' identifying the child and its parent, and records the relationship in
#' a metadata YAML file. Optionally copies the parent's data and/or init
#' files, renamed to the child's name. Never touches fit output (CSVs,
#' fit objects live under `<modelDir>/<mod>/model/<mod>/` and are not part of
#' what this function reads or writes).
#'
#' @param parent Name of the parent model (must already exist at
#'   `<modelDir>/<parent>/model/<parent>.stan`).
#' @param child Name of the new child model. Must be a legal Stan model
#'   name (checked via [is_legal_stan_vname()]) and must differ from
#'   `parent`.
#' @param modelDir Models directory. If `NULL` (default), see [stanflowr_model_dir()].
#' @param description Optional one-line description of the child model,
#'   written into both the header comment and the metadata file.
#' @param copy_data Logical; copy the parent's data files (default
#'   `TRUE`)? Files in `<modelDir>/<parent>/data/` are copied unless their
#'   name matches `"init"` (case-insensitive) -- those are controlled by
#'   `copy_inits` instead. Filenames starting with the parent's name are
#'   renamed to start with the child's name.
#' @param copy_inits Logical; copy the parent's init-related files
#'   (default `FALSE`, since a child's parameter block usually differs
#'   from its parent's, so inits usually need rewriting rather than
#'   copying). When `TRUE`, copies any file in `<modelDir>/<parent>/data/`
#'   whose name matches `"init"`, and `<modelDir>/<parent>/model/make_init.R`
#'   if it exists, both renamed/copied to the child.
#' @param based_on Optional character vector naming other models this
#'   child draws on conceptually (e.g. a prior source) beyond its direct
#'   Stan `parent`. Recorded in metadata only.
#' @param tags Optional character vector of free-text tags, recorded in
#'   metadata (see [model_tree()]).
#' @param overwrite Logical; if `FALSE` (default), error if the child
#'   model already exists.
#' @return The child's `.stan` file path, invisibly.
#' @examples
#' td <- file.path(tempdir(), "copy_model_from_example")
#' stan_dir <- file.path(td, "Models", "mod1", "model")
#' dir.create(stan_dir, recursive = TRUE)
#' writeLines("// a parent model\ndata { int N; }",
#'            file.path(stan_dir, "mod1.stan"))
#' old_wd <- setwd(td)
#' copy_model_from("mod1", "mod2", description = "First child")
#' setwd(old_wd)
#' @export
copy_model_from <- function(parent, child, modelDir = NULL, description = NULL,
                            copy_data = TRUE, copy_inits = FALSE,
                            based_on = NULL, tags = NULL, overwrite = FALSE) {
  if (!is.character(parent) || length(parent) != 1L || !nzchar(parent)) {
    stop("'parent' must be a single non-empty string.", call. = FALSE)
  }
  if (!is.character(child) || length(child) != 1L || !nzchar(child)) {
    stop("'child' must be a single non-empty string.", call. = FALSE)
  }
  if (identical(parent, child)) {
    stop("'child' must differ from 'parent' (both are '", parent, "').", call. = FALSE)
  }
  if (!is_legal_stan_vname(child)) {
    stop("'", child, "' is not a legal Stan model name (see is_legal_stan_vname()).", call. = FALSE)
  }
  modelDir <- .resolve_model_dir(modelDir, absolute = FALSE)

  parent_stan <- .model_stan_path(parent, modelDir)
  if (!file.exists(parent_stan)) {
    stop("Parent model not found: ", parent_stan, call. = FALSE)
  }

  child_dir       <- file.path(modelDir, child)
  child_model_dir <- file.path(child_dir, "model")
  child_stan      <- .model_stan_path(child, modelDir)
  if (file.exists(child_stan) && !overwrite) {
    stop("Child model already exists: ", child_stan, " (use overwrite = TRUE).", call. = FALSE)
  }
  dir.create(child_model_dir, recursive = TRUE, showWarnings = FALSE)

  parent_code <- read_stan_file(parent_stan)
  parent_md5  <- unname(tools::md5sum(parent_stan))
  created     <- Sys.Date()
  user        <- .current_user()

  header <- paste0(
    "// =====================================================================\n",
    "// ", child, ".stan\n",
    "// Parent: ", parent, "\n",
    "// Created: ", created, " by ", user, "\n",
    if (!is.null(description)) paste0("// Description: ", description, "\n") else "",
    "// =====================================================================\n\n",
    "// ---- Inherited from ", parent, " ----\n"
  )
  writeLines(paste0(header, parent_code), child_stan)

  meta <- list(
    model = child,
    parent = parent,
    based_on = based_on,
    description = description,
    tags = tags,
    created = as.character(created),
    user = user,
    parent_stan_md5 = parent_md5
  )
  yaml::write_yaml(meta, .model_meta_path(child, modelDir))

  parent_data_dir <- file.path(modelDir, parent, "data")
  if (dir.exists(parent_data_dir)) {
    all_files <- list.files(parent_data_dir)
    all_files <- all_files[!grepl("\\.(csv|rds)$", all_files, ignore.case = TRUE)] # never fit output
    is_init <- grepl("init", all_files, ignore.case = TRUE)

    if (copy_data) {
      .copy_renamed_files(all_files[!is_init], parent_data_dir,
                          file.path(child_dir, "data"), parent, child, overwrite)
    }
    if (copy_inits) {
      .copy_renamed_files(all_files[is_init], parent_data_dir,
                          file.path(child_dir, "data"), parent, child, overwrite)
      parent_init_script <- file.path(modelDir, parent, "model", "make_init.R")
      if (file.exists(parent_init_script)) {
        file.copy(parent_init_script, file.path(child_model_dir, "make_init.R"), overwrite = overwrite)
      }
    }
  }

  message("Created '", child, "' from parent '", parent, "' at ", child_stan)
  invisible(child_stan)
}

#' Trace a model's lineage back to its root
#'
#' Follows each model's recorded `parent` (from its metadata file) back
#' until a model with no parent (or no metadata at all -- e.g. a root
#' model created before `copy_model_from()` was used) is reached.
#'
#' @param mod Model name to start from.
#' @param modelDir Models directory. If `NULL` (default), see [stanflowr_model_dir()].
#' @return Character vector, root model first, `mod` last.
#' @examples
#' td <- file.path(tempdir(), "model_lineage_example")
#' dir.create(file.path(td, "Models", "mod1", "model"), recursive = TRUE)
#' writeLines("data { int N; }", file.path(td, "Models", "mod1", "model", "mod1.stan"))
#' old_wd <- setwd(td)
#' copy_model_from("mod1", "mod2")
#' copy_model_from("mod2", "mod3")
#' model_lineage("mod3")
#' setwd(old_wd)
#' @export
model_lineage <- function(mod, modelDir = NULL) {
  modelDir <- .resolve_model_dir(modelDir, absolute = FALSE)
  chain <- character(0)
  current <- mod
  seen <- character(0)
  while (!is.null(current) && !(current %in% seen)) {
    chain <- c(current, chain)
    seen <- c(seen, current)
    meta <- .read_model_meta(current, modelDir)
    current <- if (!is.null(meta) && !is.null(meta$parent) && nzchar(meta$parent)) meta$parent else NULL
  }
  chain
}

#' Table of all models and their lineage metadata
#'
#' @param modelDir Models directory. If `NULL` (default), see [stanflowr_model_dir()].
#' @return A data.frame with one row per subdirectory of the models directory:
#'   `model`, `parent`, `description`, `tags` (comma-joined). Models with
#'   no metadata file get `NA` for `parent`/`description`/`tags`.
#' @examples
#' td <- file.path(tempdir(), "model_tree_example")
#' dir.create(file.path(td, "Models", "mod1", "model"), recursive = TRUE)
#' writeLines("data { int N; }", file.path(td, "Models", "mod1", "model", "mod1.stan"))
#' old_wd <- setwd(td)
#' copy_model_from("mod1", "mod2", description = "child", tags = c("pk"))
#' model_tree()
#' setwd(old_wd)
#' @export
model_tree <- function(modelDir = NULL) {
  modelDir <- .resolve_model_dir(modelDir, absolute = FALSE)
  mods <- list.dirs(modelDir, recursive = FALSE, full.names = FALSE)
  rows <- lapply(mods, function(m) {
    meta <- .read_model_meta(m, modelDir)
    data.frame(
      model = m,
      parent = if (!is.null(meta$parent)) meta$parent else NA_character_,
      description = if (!is.null(meta$description)) meta$description else NA_character_,
      tags = if (length(meta$tags)) paste(meta$tags, collapse = ",") else NA_character_,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

#' Check whether a model's parent has changed since it was copied
#'
#' Compares the parent's current `.stan` file MD5 against the one
#' recorded in the child's metadata at copy time.
#'
#' @param mod Model name (must have metadata recording a parent).
#' @param modelDir Models directory. If `NULL` (default), see [stanflowr_model_dir()].
#' @return A list with `parent`, `changed` (logical), `stored_md5`,
#'   `current_md5`.
#' @examples
#' td <- file.path(tempdir(), "check_parent_changed_example")
#' dir.create(file.path(td, "Models", "mod1", "model"), recursive = TRUE)
#' writeLines("data { int N; }", file.path(td, "Models", "mod1", "model", "mod1.stan"))
#' old_wd <- setwd(td)
#' copy_model_from("mod1", "mod2")
#' check_parent_changed("mod2")$changed
#' setwd(old_wd)
#' @export
check_parent_changed <- function(mod, modelDir = NULL) {
  modelDir <- .resolve_model_dir(modelDir, absolute = FALSE)
  meta <- .read_model_meta(mod, modelDir)
  if (is.null(meta) || is.null(meta$parent) || !nzchar(meta$parent)) {
    stop("'", mod, "' has no recorded parent in its metadata.", call. = FALSE)
  }
  parent_stan <- .model_stan_path(meta$parent, modelDir)
  if (!file.exists(parent_stan)) {
    stop("Parent's .stan file not found: ", parent_stan, call. = FALSE)
  }
  current_md5 <- unname(tools::md5sum(parent_stan))
  list(
    parent = meta$parent,
    changed = !identical(current_md5, meta$parent_stan_md5),
    stored_md5 = meta$parent_stan_md5,
    current_md5 = current_md5
  )
}
