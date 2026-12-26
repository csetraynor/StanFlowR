#' Read a model's subject-index sidecar map
#'
#' CmdStan's JSON data reader rejects string fields (e.g. USUBJID), so a
#' model's data builder may write a companion CSV instead, mapping its
#' dense Stan subject index back to USUBJID/arm/group for
#' post-processing. This reads that sidecar file.
#'
#' @param mod Model name (e.g. `"mod10"`).
#' @param which Which data variant's map to read (default `"full"`).
#' @param dataDir Directory the map lives in. If `NULL` (default),
#'   `<models directory>/<mod>/data`; see [stanflowr_model_dir()].
#' @return A data.frame with (at least) `stan_idx`, `group`,
#'   `group_idx`, `USUBJID` columns, read from
#'   `<dataDir>/<mod>_subject_map_<which>.csv`.
#' @examples
#' dataDir <- tempfile()
#' dir.create(dataDir)
#' map <- data.frame(stan_idx = 1:2, group = c("treated", "placebo"),
#'                   group_idx = c(1, 1), USUBJID = c("S1", "S2"),
#'                   stringsAsFactors = FALSE)
#' write.csv(map, file.path(dataDir, "mod10_subject_map_full.csv"), row.names = FALSE)
#' read_subject_map("mod10", dataDir = dataDir)
#' @export
read_subject_map <- function(mod, which = "full", dataDir = NULL) {
  if (is.null(dataDir)) dataDir <- file.path(.resolve_model_dir(absolute = FALSE), mod, "data")
  path <- file.path(dataDir, paste0(mod, "_subject_map_", which, ".csv"))
  if (!file.exists(path)) stop("read_subject_map: no sidecar map at ", path, call. = FALSE)
  utils::read.csv(path, stringsAsFactors = FALSE)
}

#' Check that every element of a (Stan) data list is numeric
#'
#' CmdStan's JSON data reader rejects string-valued fields. Call this
#' before writing a data list to JSON to fail fast, naming the
#' offending field, instead of discovering it at sampling time.
#'
#' @param data_list A named list (as passed to `jsonlite::write_json()`).
#' @return Invisibly `TRUE` if every element is numeric, integer, or
#'   logical (scalar, vector, or array/matrix); otherwise stops with an
#'   error naming the first offending field.
#' @examples
#' check_numeric_only(list(a = 1:3, b = matrix(1:4, 2)))
#' try(check_numeric_only(list(a = 1, b = "oops")))
#' @export
check_numeric_only <- function(data_list) {
  bad <- Filter(function(nm) {
    x <- data_list[[nm]]
    !(is.numeric(x) || is.integer(x) || is.logical(x))
  }, names(data_list))
  if (length(bad)) {
    stop("check_numeric_only: non-numeric field(s) found (CmdStan's JSON reader ",
        "rejects strings): ", paste(bad, collapse = ", "), call. = FALSE)
  }
  invisible(TRUE)
}
