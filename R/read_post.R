#' Locate comment lines ("#...") in a CmdStan CSV
#'
#' Fast path: shells out to \code{grep -n "^#"}, which streams the file
#' without loading it into R and returns only the (few) matching lines --
#' cheap even for a CSV with millions of data rows. Falls back to
#' \code{readLines()} if \code{grep} isn't on \code{PATH} or the call
#' otherwise fails.
#'
#' @param file Path to a CmdStan CSV file.
#' @return A data.frame with integer \code{line} (1-indexed, ascending)
#'   and character \code{text} (without the trailing newline).
#' @noRd
.cmdstan_comment_lines <- function(file) {
  if (nzchar(Sys.which("grep"))) {
    out <- suppressWarnings(tryCatch(
      system2("grep", c("-n", "^#", file), stdout = TRUE, stderr = FALSE),
      error = function(e) NULL
    ))
    if (!is.null(out)) {
      if (length(out) == 0L) return(data.frame(line = integer(0), text = character(0), stringsAsFactors = FALSE))
      return(data.frame(line = as.integer(sub("^([0-9]+):.*", "\\1", out)),
                        text = sub("^[0-9]+:", "", out),
                        stringsAsFactors = FALSE))
    }
  }
  lines <- readLines(file)
  is_c <- startsWith(lines, "#")
  data.frame(line = which(is_c), text = lines[is_c], stringsAsFactors = FALSE)
}


#' Total line count of a file
#'
#' Fast path via \code{wc -l}; falls back to \code{readLines()}.
#' @param file Path to a file.
#' @return Integer line count.
#' @noRd
.cmdstan_total_lines <- function(file) {
  if (nzchar(Sys.which("wc"))) {
    out <- suppressWarnings(tryCatch(
      system2("wc", c("-l", file), stdout = TRUE, stderr = FALSE),
      error = function(e) NULL
    ))
    if (!is.null(out) && length(out) >= 1L) {
      n <- suppressWarnings(as.integer(sub("^\\s*([0-9]+).*", "\\1", out[1])))
      if (!is.na(n)) return(n)
    }
  }
  length(readLines(file))
}


#' Is the last line of a file a complete CmdStan data row?
#'
#' Fast path via \code{tail -n 1}; falls back to \code{readLines()}. Used
#' only for a file with no trailing comment footer (still being written),
#' to decide whether its last physical line is a finished draw or a
#' row the sampler is still writing.
#'
#' @param file Path to a file.
#' @param expected_ncol Expected number of comma-separated fields.
#' @return \code{TRUE} if the last line has exactly \code{expected_ncol} fields.
#' @noRd
.cmdstan_last_line_complete <- function(file, expected_ncol) {
  last <- NULL
  if (nzchar(Sys.which("tail"))) {
    out <- suppressWarnings(tryCatch(
      system2("tail", c("-n", "1", file), stdout = TRUE, stderr = FALSE),
      error = function(e) NULL
    ))
    if (!is.null(out) && length(out) >= 1L) last <- out[length(out)]
  }
  if (is.null(last)) {
    all_lines <- readLines(file)
    if (length(all_lines) == 0L) return(TRUE)
    last <- all_lines[length(all_lines)]
  }
  length(strsplit(last, ",", fixed = TRUE)[[1]]) == expected_ncol
}


#' Find the CmdStan CSV column-header line number
#'
#' The header (column names) is the first line that is not part of the
#' leading contiguous run of comment lines starting at line 1.
#'
#' @param cl Output of \code{.cmdstan_comment_lines()}, sorted ascending by \code{line}.
#' @return Integer line number of the header row.
#' @noRd
.cmdstan_header_line <- function(cl) {
  n <- 0L
  for (ln in cl$line) {
    if (ln == n + 1L) n <- ln else break
  }
  n + 1L
}


#' Structural layout of a CmdStan CSV's warmup/sampling blocks
#'
#' CmdStan writes warmup draws (if \code{save_warmup=1}) as data rows
#' directly after the column-header line, then a "# Adaptation terminated"
#' comment block (step size, mass matrix), then the post-warmup sampling
#' draws, then (once the run finishes) a trailing "# Elapsed Time" comment
#' block. This holds across CmdStan/Torsten versions even though the
#' \emph{text} of the \code{save_warmup}/\code{num_warmup} header fields
#' does not (e.g. \code{0}/\code{1} in CmdStan 2.33 vs \code{false}/
#' \code{true} in CmdStan 2.40) -- so block boundaries are found by
#' comment-line *position*, not by parsing those header values. If the
#' header values do parse, they are cross-checked against the structural
#' count and a (non-fatal) warning is issued on a mismatch; an unparseable
#' header is not an error -- the structure alone is used.
#'
#' A file with no "# Adaptation terminated" line has no sampling block at
#' all (the run was killed before warmup finished) -- that IS an error,
#' since there is then no way to know where warmup ends.
#'
#' @param file Path to a CmdStan CSV file.
#' @return A list: \code{header_line}, \code{n_warmup_rows},
#'   \code{sampling_start} (line number of the first sampling row),
#'   \code{sampling_end} (line number of the last sampling row, or
#'   \code{NA} if the run has no trailing footer yet -- still running),
#'   \code{complete} (logical, whether a trailing footer was found).
#' @noRd
.cmdstan_block_positions <- function(file) {
  cl <- .cmdstan_comment_lines(file)
  if (nrow(cl) == 0L) {
    stop("No comment header found in CmdStan CSV (expected lines starting with '#'): ",
        file, call. = FALSE)
  }
  cl <- cl[order(cl$line), ]
  header_line <- .cmdstan_header_line(cl)

  adapt_idx <- which(grepl("Adaptation terminated", cl$text, fixed = TRUE))
  if (length(adapt_idx) == 0L) {
    stop("No '# Adaptation terminated' marker found in CmdStan CSV: ", file,
        ". The run was likely killed before warmup finished -- cannot determine ",
        "where warmup draws end.", call. = FALSE)
  }
  adapt_line <- cl$line[adapt_idx[1]]
  n_warmup_rows <- max(adapt_line - header_line - 1L, 0L)

  j <- adapt_idx[1]
  while (j < nrow(cl) && cl$line[j + 1L] == cl$line[j] + 1L) j <- j + 1L
  sampling_start <- cl$line[j] + 1L

  if (j < nrow(cl)) {
    sampling_end <- cl$line[j + 1L] - 1L
    complete <- TRUE
  } else {
    sampling_end <- NA_integer_
    complete <- FALSE
  }

  # Cross-check against save_warmup/num_warmup header text, if parseable --
  # on a mismatch, trust the structure (warn, don't stop); if unparseable,
  # say nothing (expected: version text formats differ, see above).
  header_comments <- cl[cl$line < header_line, ]
  sw_line <- grep("save_warmup\\s*=", header_comments$text, value = TRUE)
  nw_line <- grep("num_warmup\\s*=", header_comments$text, value = TRUE)
  if (length(sw_line) > 0L && length(nw_line) > 0L) {
    sw_val <- tolower(sub(".*save_warmup\\s*=\\s*(true|false|[01]).*", "\\1", sw_line[1], ignore.case = TRUE))
    save_warmup_hdr <- if (sw_val %in% c("true", "1")) TRUE else if (sw_val %in% c("false", "0")) FALSE else NA
    num_warmup_hdr <- suppressWarnings(as.integer(sub(".*num_warmup\\s*=\\s*([0-9]+).*", "\\1", nw_line[1])))
    if (!is.na(save_warmup_hdr) && !is.na(num_warmup_hdr)) {
      hdr_n_warmup <- if (save_warmup_hdr) num_warmup_hdr else 0L
      if (hdr_n_warmup != n_warmup_rows) {
        warning("CmdStan CSV header says ", hdr_n_warmup, " warmup row(s) but the file ",
                "structurally has ", n_warmup_rows, " -- trusting the structure: ", file,
                call. = FALSE)
      }
    }
  }

  list(header_line = header_line, n_warmup_rows = n_warmup_rows,
      sampling_start = sampling_start, sampling_end = sampling_end, complete = complete)
}


#' Read a block of data rows from a CmdStan CSV, selected columns only
#'
#' @param file Path to a CmdStan CSV file.
#' @param vars Character vector of column names to read.
#' @param skip_lines Number of lines to skip from the top of the file.
#' @param n_rows Number of data rows to read, or \code{NA} to read to EOF.
#' @return A data.frame with columns \code{vars}, or \code{NULL} if \code{n_rows <= 0}.
#' @noRd
.read_cmdstan_rows <- function(file, vars, skip_lines, n_rows) {
  if (!is.na(n_rows) && n_rows <= 0L) return(NULL)
  cols_all <- colnames_cmdstan(file)
  col_idx <- match(vars, cols_all)
  if (anyNA(col_idx)) {
    stop("Column(s) not found in CmdStan CSV: ", paste(vars[is.na(col_idx)], collapse = ", "),
        ": ", file, call. = FALSE)
  }
  dt <- data.table::fread(file, skip = skip_lines,
                          nrows = if (is.na(n_rows)) Inf else n_rows,
                          header = FALSE, select = col_idx)
  data.table::setnames(dt, vars)
  as.data.frame(dt)
}


#' Read the sampling (post-warmup) and/or warmup block of a CmdStan CSV
#'
#' Routes every read through \code{.cmdstan_block_positions()} so a
#' mid-file comment block (warmup/sampling boundary) or a trailing footer
#' never reaches \code{fread()} as data, and so \code{include_warmup =
#' FALSE} never reads the warmup rows off disk at all. A still-running
#' file (no trailing footer) has its last physical line checked for
#' completeness and dropped if it's a partial write-in-progress row.
#'
#' @param file Path to a CmdStan CSV file.
#' @param vars Character vector of column names to read.
#' @param include_warmup Logical; include the warmup block if present.
#' @return A list: \code{data} (data.frame, with \code{is_warmup} if
#'   \code{include_warmup}), \code{complete} (logical), \code{n_dropped}
#'   (0 or 1, whether an incomplete trailing row was dropped).
#' @noRd
.read_cmdstan_block <- function(file, vars, include_warmup) {
  pos <- .cmdstan_block_positions(file)

  warmup_dt <- NULL
  if (include_warmup && pos$n_warmup_rows > 0L) {
    warmup_dt <- .read_cmdstan_rows(file, vars, pos$header_line, pos$n_warmup_rows)
    if (!is.null(warmup_dt)) warmup_dt$is_warmup <- TRUE
  }

  n_dropped <- 0L
  if (is.na(pos$sampling_end)) {
    cols_all <- colnames_cmdstan(file)
    total_lines <- .cmdstan_total_lines(file)
    n_raw <- total_lines - pos$sampling_start + 1L
    if (n_raw > 0L && !.cmdstan_last_line_complete(file, length(cols_all))) {
      n_raw <- n_raw - 1L
      n_dropped <- 1L
    }
    n_sampling <- max(n_raw, 0L)
  } else {
    n_sampling <- pos$sampling_end - pos$sampling_start + 1L
  }
  sampling_dt <- .read_cmdstan_rows(file, vars, pos$sampling_start - 1L, n_sampling)
  if (include_warmup && !is.null(sampling_dt)) sampling_dt$is_warmup <- FALSE

  data <- if (include_warmup) {
    rbind(warmup_dt, sampling_dt)
  } else {
    sampling_dt
  }
  list(data = data, complete = pos$complete, n_dropped = n_dropped)
}


#' Read CmdStan posterior output
#'
#' Reads CmdStan CSV output files for a model, combines chains into a single data.frame.
#'
#' @param mod Model name.
#' @param tag Run tag used in output file naming.
#' @param chains Optional integer vector specifying which chains to read.
#' @param modelDir Models directory. If \code{NULL} (default), see
#'   \code{\link{stanflowr_model_dir}()}.
#' @param include_warmup Logical (default \code{FALSE}). CmdStan CSVs written
#'   with \code{save_warmup=1} (see \code{run_cmdstan(save_warmup = TRUE)})
#'   have the warmup draws as the first data rows, immediately before a
#'   "# Adaptation terminated" comment block -- by default these are never
#'   read off disk, so they can never reach a posterior summary. Set
#'   \code{TRUE} to read and keep them; the returned data.frame then has an
#'   \code{is_warmup} logical column so warmup and posterior draws cannot
#'   be confused. Files with no warmup rows (\code{save_warmup=0}, the
#'   CmdStan default) are unaffected either way.
#' @param allow_unequal Logical (default \code{FALSE}). If chains have
#'   different draw counts after dropping warmup (e.g. a multi-chain run
#'   still in progress, chains at slightly different iterations), this is
#'   normally an error. Set \code{TRUE} to get a warning instead.
#' @param vars Character vector of column names to read, or \code{NULL}
#'   (default) to read every column. For a model with thousands of
#'   columns (e.g. one generated quantity per observation), restricting
#'   \code{vars} to what a given plot/table actually needs skips the
#'   unused columns at the \code{fread()} level rather than reading
#'   everything and subsetting in R afterward. Unknown names error out
#'   immediately (same as asking for a column that doesn't exist).
#' @return A data.frame with a \code{Chain} column identifying each chain
#'   (and, if \code{include_warmup = TRUE}, an \code{is_warmup} column).
#' @export
read_post <- function(mod, tag, chains = NULL, modelDir = NULL,
                      include_warmup = FALSE, allow_unequal = FALSE, vars = NULL) {
  model_dir <- get_model_file(mod, modelDir)
  all_files <- list.files(model_dir, pattern = paste0("_", tag, "_"),
                          include.dirs = FALSE, recursive = TRUE, full.names = FALSE)
  csv_files <- grep("\\.csv$", all_files, value = TRUE)
  if (length(csv_files) == 0) {
    stop("No CSV files found for model '", mod, "' with tag '", tag, "'.", call. = FALSE)
  }

  full_paths <- file.path(model_dir, csv_files)
  pars <- colnames_cmdstan(full_paths[1])
  if (!is.null(vars)) {
    missing_vars <- setdiff(vars, pars)
    if (length(missing_vars) > 0L) {
      stop("Column(s) not found in CmdStan CSV: ", paste(missing_vars, collapse = ", "), call. = FALSE)
    }
    pars <- vars
  }

  if (!is.null(chains)) {
    full_paths <- full_paths[chains]
  }

  post_list <- lapply(seq_along(full_paths), function(i) {
    res <- .read_cmdstan_block(full_paths[i], pars, include_warmup)
    if (!res$complete) {
      n <- if (is.null(res$data)) 0L else nrow(res$data)
      message("read_post(): chain ", i, " (", full_paths[i], ") has no finished-run footer yet -- ",
              "read ", n, " draw(s)", if (res$n_dropped > 0L) " (dropped 1 incomplete trailing row)" else "", ".")
    }
    df <- res$data
    if (is.null(df)) {
      df <- as.data.frame(matrix(nrow = 0, ncol = length(pars)))
      names(df) <- pars
      if (include_warmup) df$is_warmup <- logical(0)
    }
    df$Chain <- as.character(i)
    df
  })

  post <- do.call(rbind, post_list)

  n_per_chain <- tapply(seq_len(nrow(post)), post$Chain, length)
  if (length(unique(n_per_chain)) > 1L) {
    msg <- paste0("Inconsistent draw counts across chains after include_warmup = ", include_warmup,
                  ": ", paste(names(n_per_chain), n_per_chain, sep = "=", collapse = ", "),
                  ". Check thinning/num_warmup consistency across chains",
                  if (!allow_unequal) ", or pass allow_unequal = TRUE if a run is still in progress." else ".")
    if (allow_unequal) warning(msg, call. = FALSE) else stop(msg, call. = FALSE)
  }

  post
}
