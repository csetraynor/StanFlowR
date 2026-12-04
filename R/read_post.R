#' Parse the save_warmup/num_warmup header fields from a CmdStan CSV
#'
#' CmdStan CSVs never flag individual rows as warmup -- if
#' \code{save_warmup=1} was used, the first \code{num_warmup} data rows
#' (right after the header) are warmup draws, with no other marker. Both
#' values are always written to the comment header (even at their
#' defaults, "# save_warmup = 0 (Default)"), so this parses rather than
#' assumes -- stops with a clear error if either line is missing or
#' malformed, instead of guessing.
#'
#' @param file Path to a CmdStan CSV output file.
#' @return A list with \code{save_warmup} (logical) and \code{num_warmup} (integer).
#' @noRd
.parse_cmdstan_warmup_header <- function(file) {
  lines <- readLines(file)
  comment_lines <- lines[startsWith(lines, "#")]
  sw_line <- grep("save_warmup\\s*=", comment_lines, value = TRUE)
  nw_line <- grep("num_warmup\\s*=", comment_lines, value = TRUE)
  if (length(sw_line) == 0L || length(nw_line) == 0L) {
    stop("Could not find 'save_warmup'/'num_warmup' in the CmdStan CSV header: ",
        file, ". Refusing to guess whether warmup draws are mixed into the data rows.",
        call. = FALSE)
  }
  save_warmup <- suppressWarnings(as.integer(sub(".*save_warmup\\s*=\\s*([01]).*", "\\1", sw_line[1])))
  num_warmup  <- suppressWarnings(as.integer(sub(".*num_warmup\\s*=\\s*([0-9]+).*", "\\1", nw_line[1])))
  if (is.na(save_warmup) || is.na(num_warmup)) {
    stop("Malformed 'save_warmup'/'num_warmup' header line in: ", file, call. = FALSE)
  }
  list(save_warmup = (save_warmup == 1L), num_warmup = num_warmup)
}


#' Read CmdStan posterior output
#'
#' Reads CmdStan CSV output files for a model, combines chains into a single data.frame.
#'
#' @param mod Model name.
#' @param tag Run tag used in output file naming.
#' @param chains Optional integer vector specifying which chains to read.
#' @param modelDir Model directory (default \code{"Models"}).
#' @param include_warmup Logical (default \code{FALSE}). CmdStan CSVs written
#'   with \code{save_warmup=1} (see \code{run_cmdstan(save_warmup = TRUE)})
#'   have the warmup draws as the first \code{num_warmup} data rows, with no
#'   other marker -- by default these are dropped so they can never reach a
#'   posterior summary. Set \code{TRUE} to keep them; the returned
#'   data.frame then has an \code{is_warmup} logical column so warmup and
#'   posterior draws cannot be confused. Files written with
#'   \code{save_warmup=0} (the CmdStan default) are unaffected either way --
#'   there are no warmup rows to drop.
#' @return A data.frame with a \code{Chain} column identifying each chain
#'   (and, if \code{include_warmup = TRUE}, an \code{is_warmup} column).
#' @export
read_post <- function(mod, tag, chains = NULL, modelDir = "Models", include_warmup = FALSE) {
  model_dir <- get_model_file(mod, modelDir)
  all_files <- list.files(model_dir, pattern = paste0("_", tag, "_"),
                          include.dirs = FALSE, recursive = TRUE, full.names = FALSE)
  csv_files <- grep("\\.csv$", all_files, value = TRUE)
  if (length(csv_files) == 0) {
    stop("No CSV files found for model '", mod, "' with tag '", tag, "'.", call. = FALSE)
  }

  full_paths <- file.path(model_dir, csv_files)
  pars <- colnames_cmdstan(full_paths[1])

  if (!is.null(chains)) {
    full_paths <- full_paths[chains]
  }

  headers <- lapply(full_paths, .parse_cmdstan_warmup_header)

  # Chains of the same run must agree on save_warmup/num_warmup -- if they
  # don't, something is wrong with how the files were produced/tagged, and
  # guessing which rows to drop per chain would be worse than stopping.
  if (length(unique(vapply(headers, `[[`, logical(1), "save_warmup"))) > 1L) {
    stop("Chains disagree on 'save_warmup' in their CSV headers for model '", mod,
        "', tag '", tag, "' -- refusing to guess which rows are warmup.", call. = FALSE)
  }
  if (headers[[1]]$save_warmup &&
      length(unique(vapply(headers, `[[`, integer(1), "num_warmup"))) > 1L) {
    stop("Chains disagree on 'num_warmup' in their CSV headers for model '", mod,
        "', tag '", tag, "' -- refusing to guess which rows are warmup.", call. = FALSE)
  }

  post_list <- lapply(seq_along(full_paths), function(i) {
    df <- select_vars_cmdstan(full_paths[i], vars = pars)
    n_warmup_rows <- if (headers[[i]]$save_warmup) headers[[i]]$num_warmup else 0L
    if (n_warmup_rows > nrow(df)) {
      stop("CSV header says ", n_warmup_rows, " warmup row(s) should be present but the ",
          "file only has ", nrow(df), " data row(s): ", full_paths[i],
          ". Refusing to guess which rows are warmup.", call. = FALSE)
    }

    df$is_warmup <- seq_len(nrow(df)) <= n_warmup_rows
    if (!include_warmup) {
      df <- df[!df$is_warmup, , drop = FALSE]
      df$is_warmup <- NULL
    }
    df$Chain <- as.character(i)
    df
  })

  post <- do.call(rbind, post_list)

  # Consistency check: every chain must contribute the same number of rows
  # after dropping warmup -- a mismatch means thinning/num_warmup/indexing
  # is inconsistent across chains, not just "chains differ in length".
  n_per_chain <- tapply(seq_len(nrow(post)), post$Chain, length)
  if (length(unique(n_per_chain)) > 1L) {
    stop("Inconsistent draw counts across chains after include_warmup = ", include_warmup,
        ": ", paste(names(n_per_chain), n_per_chain, sep = "=", collapse = ", "),
        ". Check thinning/num_warmup consistency across chains.", call. = FALSE)
  }

  post
}
