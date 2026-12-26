## StanFlowR: where the models directory lives

# Per-session state (e.g. deprecation warnings already shown).
.sfr_state <- new.env(parent = emptyenv())

#' Resolve the models directory
#'
#' Order: explicit `modelDir` > `getOption("stanflowr.modelDir")` >
#' auto-detect (`"models"` or `"Models"` in the working directory) >
#' `"Models"`.
#'
#' @param modelDir Optional explicit directory, relative or absolute.
#' @param absolute If `TRUE`, a relative directory is returned joined to
#'   `getwd()`; if `FALSE`, returned as given.
#' @param must_exist If `TRUE`, error when the directory doesn't exist.
#' @return A single path string.
#' @noRd
.resolve_model_dir <- function(modelDir = NULL, absolute = TRUE, must_exist = TRUE) {
  source <- "argument 'modelDir'"
  if (is.null(modelDir)) {
    modelDir <- getOption("stanflowr.modelDir")
    source <- "option 'stanflowr.modelDir'"
  }
  if (is.null(modelDir)) {
    # list.dirs() returns the names stored on disk, so this works on
    # case-insensitive file systems, where dir.exists("models") is TRUE
    # for a folder called "Models".
    found <- intersect(c("models", "Models"),
                       list.dirs(".", full.names = FALSE, recursive = FALSE))
    if (length(found) == 2L) {
      stop("Both 'models' and 'Models' exist in ", getwd(), ". Pick one with ",
           "the 'modelDir' argument or options(stanflowr.modelDir = ...).",
           call. = FALSE)
    }
    modelDir <- if (length(found)) found else "Models"
    source <- if (length(found)) "auto-detect" else "default"
  }
  if (!is.character(modelDir) || length(modelDir) != 1L || is.na(modelDir) ||
      !nzchar(modelDir)) {
    stop("Model directory (from ", source, ") must be a single non-empty string.",
         call. = FALSE)
  }
  if (must_exist && !dir.exists(modelDir)) {
    stop("Model directory '", modelDir, "' not found (from ", source,
         "; working directory: ", getwd(), ").", call. = FALSE)
  }
  if (absolute && !grepl("^(/|~|[A-Za-z]:|\\\\\\\\)", modelDir)) {
    modelDir <- file.path(getwd(), modelDir)
  }
  modelDir
}


#' Get or set the models directory
#'
#' StanFlowR keeps each model under `<modelDir>/<mod>/` (Stan source and
#' fit output in `model/`, data in `data/`). `modelDir` defaults to
#' `"Models"`. Functions that take a `modelDir` argument use, in order:
#'
#' 1. the `modelDir` argument, if given;
#' 2. `getOption("stanflowr.modelDir")`, if set;
#' 3. `"models"` or `"Models"`, whichever exists in the working directory
#'    (an error if both do);
#' 4. `"Models"`.
#'
#' A relative path is taken relative to the working directory.
#'
#' @param path A single directory name or path, relative or absolute. If
#'   `NULL` (the default), nothing is set.
#' @return With `path`, the previous value of the option, invisibly. Without
#'   `path`, the directory that functions will use, relative paths joined
#'   to the working directory. This errors if the directory doesn't exist.
#' @examples
#' td <- file.path(tempdir(), "model_dir_example")
#' dir.create(file.path(td, "stan_models"), recursive = TRUE)
#' old_wd <- setwd(td)
#' old <- stanflowr_model_dir("stan_models")
#' stanflowr_model_dir()
#' options(stanflowr.modelDir = old)
#' setwd(old_wd)
#' @export
stanflowr_model_dir <- function(path = NULL) {
  if (is.null(path)) return(.resolve_model_dir())
  .resolve_model_dir(path, must_exist = FALSE) # validates only
  invisible(options(stanflowr.modelDir = path)$stanflowr.modelDir)
}
