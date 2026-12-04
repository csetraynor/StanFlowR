#' Arrange a list of ggplots into one patchwork figure
#'
#' @param ... ggplot objects (ignored if `plotlist` is given).
#' @param plotlist Optional list of ggplot objects (used instead of `...`).
#' @param ncol Number of columns.
#' @return A patchwork object.
#' @export
arrange_plots <- function(..., plotlist = NULL, ncol = 2) {
  plots <- if (!is.null(plotlist)) plotlist else list(...)
  patchwork::wrap_plots(plots, ncol = ncol)
}

#' Thin a posterior draws data.frame
#'
#' @param post A data.frame with a `Chain` column (as returned by
#'   [read_post()]).
#' @param n Number of draws to keep in total, spread proportionally across
#'   chains (default 500).
#' @param seed Optional seed for reproducible thinning.
#' @return A data.frame, same columns as `post`, with `n` rows (or all of
#'   them if `n >= nrow(post)`).
#' @export
thin_draws <- function(post, n = 500, seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  if (nrow(post) <= n) return(post)
  idx <- sort(sample.int(nrow(post), n))
  post[idx, , drop = FALSE]
}

#' Summarise indexed posterior columns (e.g. `ipredPK.1`, `ipredPK.2`, ...)
#'
#' Generalises the common "one column per observation index" CmdStan output
#' pattern: for each distinct index, summarise the column's draws with the
#' requested quantiles.
#'
#' @param post A data.frame (or matrix) of draws, columns named
#'   `"<prefix>.<index>"`.
#' @param prefix The column name prefix before the `.<index>` suffix.
#' @param probs Named or unnamed numeric vector of quantile probabilities
#'   (default median + 90% interval: `c(lo = 0.05, median = 0.5, hi = 0.95)`).
#' @return A data.frame with one row per index: `idx` plus one column per
#'   requested probability (named from `probs`, or `qXX` if unnamed).
#' @importFrom stats quantile
#' @export
summarise_indexed_draws <- function(post, prefix, probs = c(lo = 0.05, median = 0.5, hi = 0.95)) {
  if (is.null(names(probs))) names(probs) <- paste0("q", probs * 100)
  cols <- grep(paste0("^", prefix, "\\."), names(post), value = TRUE)
  if (!length(cols)) stop("No columns matching '", prefix, ".<index>' found.", call. = FALSE)
  idx <- as.integer(sub(paste0("^", prefix, "\\."), "", cols))
  ord <- order(idx)
  cols <- cols[ord]; idx <- idx[ord]

  mat <- as.matrix(post[, cols, drop = FALSE])
  ## apply() drops to a plain vector (not a matrix) when length(probs) == 1;
  ## force the intended [length(probs) x ncol(mat)] shape regardless.
  qs <- vapply(seq_len(ncol(mat)), function(j) {
    stats::quantile(mat[, j], probs = probs, na.rm = TRUE)
  }, numeric(length(probs)))
  qs <- matrix(qs, nrow = length(probs), ncol = ncol(mat))
  out <- as.data.frame(t(qs))
  names(out) <- names(probs)
  out$idx <- idx
  out[, c("idx", names(probs)), drop = FALSE]
}

#' Probability integral transform (PIT) / posterior predictive p-value
#'
#' For each observation, the fraction of posterior-predictive replicates at
#' or below the observed value. Approximately Uniform(0,1) if the model is
#' well calibrated.
#'
#' @param y_obs Numeric vector of observed values, length `n_obs`.
#' @param yrep Numeric matrix of replicate draws, `n_draws` x `n_obs`
#'   (columns aligned with `y_obs`).
#' @return Numeric vector of PIT values, length `n_obs`.
#' @export
pit_values <- function(y_obs, yrep) {
  stopifnot(length(y_obs) == ncol(yrep))
  vapply(seq_along(y_obs), function(j) mean(yrep[, j] <= y_obs[j]), numeric(1))
}

#' Visual predictive check (VPC) bin summary, with simulated-replicate CIs
#'
#' Standard VPC algorithm: observed percentiles are computed once per bin
#' directly from the data; simulated percentiles are computed once PER
#' REPLICATE (draw) within each bin, and the median + interval of those
#' per-replicate percentiles across replicates gives the simulated CI band.
#'
#' @param time Numeric vector, observation times.
#' @param y Numeric vector, observed values (same length as `time`).
#' @param yrep Numeric matrix, `n_draws` x `length(time)`, simulated
#'   replicates aligned with `time`/`y`.
#' @param bins Either a single integer (number of equal-width bins) or an
#'   explicit numeric vector of bin edges.
#' @param probs Percentiles to track (default 5/50/95).
#' @param group Optional factor/character vector (same length as `time`)
#'   to stratify the whole computation by (e.g. dose regimen).
#' @return A data.frame with one row per bin (x `group` level): bin
#'   midpoint, observed percentiles, and median + 90% CI of each
#'   simulated percentile across replicates.
#' @importFrom stats quantile
#' @export
vpc_bin_summary <- function(time, y, yrep, bins = 10, probs = c(0.05, 0.5, 0.95), group = NULL) {
  stopifnot(length(time) == length(y), ncol(yrep) == length(time))
  if (is.null(group)) group <- rep("all", length(time))

  if (length(bins) == 1L) {
    edges <- seq(min(time), max(time), length.out = bins + 1)
  } else {
    edges <- bins
  }
  bin_id <- cut(time, breaks = edges, include.lowest = TRUE)
  bin_mid <- (edges[-length(edges)] + edges[-1]) / 2

  do.call(rbind, lapply(split(seq_along(time), group), function(ix_g) {
    g <- group[ix_g[1]]
    do.call(rbind, lapply(levels(bin_id), function(b) {
      ix <- ix_g[bin_id[ix_g] == b]
      if (!length(ix)) return(NULL)
      obs_q <- stats::quantile(y[ix], probs, na.rm = TRUE)
      sim_q <- apply(yrep[, ix, drop = FALSE], 1, stats::quantile, probs = probs, na.rm = TRUE)
      # sim_q: length(probs) x n_draws -> median/CI across draws, per percentile
      sim_summary <- apply(sim_q, 1, function(z) stats::quantile(z, c(0.05, 0.5, 0.95), na.rm = TRUE))
      row <- data.frame(
        group = g, bin = b, bin_mid = bin_mid[which(levels(bin_id) == b)], n = length(ix)
      , stringsAsFactors = FALSE)
      for (p in seq_along(probs)) {
        pname <- paste0("p", probs[p] * 100)
        row[[paste0("obs_", pname)]] <- obs_q[p]
        row[[paste0("sim_", pname, "_lo")]]  <- sim_summary[1, p]
        row[[paste0("sim_", pname, "_med")]] <- sim_summary[2, p]
        row[[paste0("sim_", pname, "_hi")]]  <- sim_summary[3, p]
      }
      row
    }))
  }))
}

#' Prediction-corrected value for a pcVPC
#'
#' `y_obs * pred_typical / pred_individual`: rescales each observation by
#' the ratio of the (time-matched) population-typical prediction to that
#' subject's own individual prediction, removing between-subject
#' differences in covariates/dose before binning for a pcVPC.
#'
#' @param y Numeric vector, observed (or simulated-replicate) values.
#' @param pred_typical Numeric vector, same length, the population-typical
#'   prediction at each point (e.g. with all covariates at reference, no
#'   eta).
#' @param pred_individual Numeric vector, same length, that subject's own
#'   (covariate- and eta-informed) prediction at each point.
#' @return Numeric vector, prediction-corrected values.
#' @export
pcvpc_correction <- function(y, pred_typical, pred_individual) {
  y * pred_typical / pred_individual
}

#' Split a vector of subject IDs into pages for faceted plotting
#'
#' @param ids Vector of subject identifiers (unique values are paged; order
#'   of first appearance is preserved).
#' @param per_page Number of subjects per page (default 9).
#' @return A list of vectors, one per page.
#' @export
paginate_ids <- function(ids, per_page = 9) {
  u <- unique(ids)
  split(u, ceiling(seq_along(u) / per_page))
}

#' Eta shrinkage from posterior point-estimate etas
#'
#' Standard shrinkage formula applied to posterior (rather than empirical
#' Bayes) point estimates: `1 - sd(eta_hat) / omega`.
#'
#' @param eta_hat A numeric matrix or data.frame, `n_subject` x `n_eta`, of
#'   per-subject point-estimate etas (e.g. posterior means or medians).
#' @param omega Numeric vector of length `n_eta`, the posterior
#'   (point-estimate) SD for each eta.
#' @return A data.frame with one row per eta: `eta` (column name/index),
#'   `sd_eta_hat`, `omega`, `shrinkage` (as a fraction, 0 = none, 1 = total).
#' @importFrom stats sd
#' @export
eta_shrinkage <- function(eta_hat, omega) {
  eta_hat <- as.data.frame(eta_hat)
  stopifnot(ncol(eta_hat) == length(omega))
  sd_hat <- vapply(eta_hat, stats::sd, numeric(1), na.rm = TRUE)
  data.frame(
    eta = names(eta_hat) %||% paste0("eta", seq_along(omega)),
    sd_eta_hat = sd_hat,
    omega = omega,
    shrinkage = 1 - sd_hat / omega
  , stringsAsFactors = FALSE)
}

#' Eta vs. covariate plot
#'
#' @param eta Numeric vector, one value (e.g. posterior mean) per subject.
#' @param covariate Numeric or factor vector, same length as `eta`.
#' @param eta_label,covariate_label Axis labels.
#' @return A ggplot2 object: scatter (+ loess smooth for numeric
#'   covariates, boxplot for factor covariates) of `eta` vs `covariate`.
#' @export
eta_vs_covariate_plot <- function(eta, covariate, eta_label = "eta", covariate_label = "covariate") {
  df <- data.frame(eta = eta, covariate = covariate, stringsAsFactors = FALSE)
  p <- ggplot2::ggplot(df, ggplot2::aes(x = covariate, y = eta))
  if (is.numeric(covariate)) {
    p <- p + ggplot2::geom_point(alpha = 0.6) +
      ggplot2::geom_smooth(method = "loess", se = FALSE, formula = y ~ x)
  } else {
    p <- p + ggplot2::geom_boxplot() + ggplot2::geom_jitter(width = 0.15, alpha = 0.5)
  }
  p + ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
    ggplot2::labs(x = covariate_label, y = eta_label)
}

#' Prior vs. posterior density overlay for one parameter
#'
#' @param draws Numeric vector of posterior draws.
#' @param prior_mean,prior_sd Normal prior hyperparameters (the only prior
#'   family used by this helper; build the curve manually for other
#'   families).
#' @param label Plot title / facet label.
#' @return A ggplot2 object.
#' @importFrom stats dnorm
#' @export
prior_posterior_overlay <- function(draws, prior_mean, prior_sd, label = "") {
  x_range <- range(c(draws, prior_mean - 4 * prior_sd, prior_mean + 4 * prior_sd))
  prior_curve <- data.frame(
    x = seq(x_range[1], x_range[2], length.out = 200)
  , stringsAsFactors = FALSE)
  prior_curve$density <- stats::dnorm(prior_curve$x, prior_mean, prior_sd)
  ggplot2::ggplot() +
    ggplot2::geom_density(data = data.frame(x = draws, stringsAsFactors = FALSE), ggplot2::aes(x = x),
                          fill = "steelblue", alpha = 0.4, color = "steelblue") +
    ggplot2::geom_line(data = prior_curve, ggplot2::aes(x = x, y = density),
                       color = "red", linetype = "dashed", linewidth = 0.8) +
    ggplot2::labs(title = label, x = "value", y = "density")
}

#' Map one posterior draw to a model's simulation parameters
#'
#' Generic adapter: applies a user-supplied mapping function to one row of
#' a posterior draws data.frame, so project-specific parameter names (Stan
#' column names -> simulator parameter names) never need to live in this
#' package.
#'
#' @param draw_row A single-row data.frame or named list (one posterior
#'   draw, or a one-row summary such as the posterior median).
#' @param param_map A function taking `draw_row` and returning a named
#'   list or data.frame (e.g. `list(theta = ..., omega = ..., sigma = ...)`)
#'   in whatever shape the downstream simulator expects.
#' @return The result of `param_map(draw_row)`.
#' @export
map_draw_to_params <- function(draw_row, param_map) {
  if (!is.function(param_map)) stop("'param_map' must be a function.", call. = FALSE)
  param_map(draw_row)
}

#' Coverage of observations within a prediction interval
#'
#' @param y_obs Numeric vector of observed values.
#' @param lo,hi Numeric vectors (same length as `y_obs`), the lower/upper
#'   bound of the interval for each observation.
#' @param group Optional grouping vector (same length) for a by-group
#'   breakdown in addition to the overall figure.
#' @return A data.frame: one row for `"overall"` plus one row per group
#'   level, with `n`, `n_inside`, `pct_inside`.
#' @export
ppc_coverage_table <- function(y_obs, lo, hi, group = NULL) {
  inside <- y_obs >= lo & y_obs <= hi
  overall <- data.frame(group = "overall", n = length(y_obs),
                        n_inside = sum(inside), pct_inside = 100 * mean(inside), stringsAsFactors = FALSE)
  if (is.null(group)) return(overall)
  by_group <- do.call(rbind, lapply(split(inside, group), function(x) {
    data.frame(n = length(x), n_inside = sum(x), pct_inside = 100 * mean(x), stringsAsFactors = FALSE)
  }))
  by_group$group <- rownames(by_group)
  rbind(overall, by_group[, c("group", "n", "n_inside", "pct_inside")])
}

#' Posterior summary vs. a Normal prior, with contraction
#'
#' One-row summary of a parameter's posterior relative to its (Normal)
#' prior: point estimate, 95% credible interval, and contraction
#' (`1 - posterior_sd / prior_sd`; 0 = no information gain over the
#' prior, 1 = fully determined by the data). Companion to
#' [prior_posterior_overlay()] (which plots the same comparison) -- this
#' returns the numbers for a table instead.
#'
#' @param draws Numeric vector of posterior draws.
#' @param prior_mean,prior_sd Normal prior hyperparameters, on the same
#'   scale as `draws`.
#' @param label Row label (e.g. the parameter name).
#' @return A one-row data.frame: `param`, `post_mean`, `ci_lo`, `ci_hi`,
#'   `prior_mean`, `prior_sd`, `contraction`.
#' @importFrom stats quantile sd
#' @export
prior_posterior_contraction <- function(draws, prior_mean, prior_sd, label = "") {
  ci <- stats::quantile(draws, c(0.025, 0.975))
  data.frame(param = label, post_mean = mean(draws), ci_lo = ci[1], ci_hi = ci[2],
            prior_mean = prior_mean, prior_sd = prior_sd,
            contraction = 1 - stats::sd(draws) / prior_sd, row.names = NULL, stringsAsFactors = FALSE)
}

#' Percent change from baseline, observed or simulated
#'
#' @param y Numeric vector (or matrix, draws x observations) of
#'   values.
#' @param baseline Numeric vector, the matching per-observation baseline
#'   (e.g. that subject's `UPCR0`), same length as `ncol(y)`/`length(y)`.
#' @return `100 * (y - baseline) / baseline`, same shape as `y`.
#' @export
pct_change_from_baseline <- function(y, baseline) {
  if (is.matrix(y)) {
    sweep(sweep(y, 2, baseline, "-"), 2, baseline, "/") * 100
  } else {
    100 * (y - baseline) / baseline
  }
}

#' Responder-rate posterior predictive check
#'
#' Fraction of observations at or below (or above) a response threshold,
#' observed vs. posterior-predictive, optionally by group.
#'
#' @param y_obs Numeric vector of observed values.
#' @param yrep Numeric matrix of replicate draws, `n_draws` x
#'   `length(y_obs)`.
#' @param threshold Response threshold.
#' @param direction `"below"` (response = `y <= threshold`, the default)
#'   or `"above"`.
#' @param group Optional grouping vector.
#' @return A data.frame: `group` ("overall" plus one row per group
#'   level), `observed_rate`, `ppc_rate_median`, `ppc_rate_lo`,
#'   `ppc_rate_hi` (90% interval of the posterior-predictive rate).
#' @importFrom stats quantile
#' @export
responder_rate_ppc <- function(y_obs, yrep, threshold, direction = c("below", "above"), group = NULL) {
  direction <- match.arg(direction)
  resp_obs <- if (direction == "below") y_obs <= threshold else y_obs >= threshold
  resp_rep <- if (direction == "below") yrep <= threshold else yrep >= threshold
  if (is.null(group)) group <- rep("overall", length(y_obs))
  do.call(rbind, lapply(split(seq_along(y_obs), group), function(ix) {
    rates <- rowMeans(resp_rep[, ix, drop = FALSE])
    data.frame(group = group[ix[1]], observed_rate = 100 * mean(resp_obs[ix]),
              ppc_rate_median = 100 * stats::median(rates),
              ppc_rate_lo = 100 * stats::quantile(rates, 0.05),
              ppc_rate_hi = 100 * stats::quantile(rates, 0.95), stringsAsFactors = FALSE)
  }))
}

#' Paginate subject IDs for faceted plotting, annotated by group
#'
#' As [paginate_ids()], but subjects are paginated WITHIN each group
#' (e.g. arm) separately, so no page mixes groups -- convenient for
#' "individual fits, paginated, stratified by arm."
#'
#' @param ids Vector of subject identifiers.
#' @param group Grouping vector, same length as `ids` (one value per
#'   `ids` element; if `ids` has duplicates -- e.g. one row per
#'   observation -- the first group value for each unique id is used).
#' @param per_page Subjects per page (default 9).
#' @return A data.frame: `page` (unique across the whole return value),
#'   `group`, `page_in_group`, `id`.
#' @export
paginate_ids_by_group <- function(ids, group, per_page = 9) {
  tab <- data.frame(id = ids, group = group, stringsAsFactors = FALSE)
  tab <- tab[!duplicated(tab$id), ]
  out <- do.call(rbind, lapply(split(tab, tab$group), function(g) {
    pages <- paginate_ids(g$id, per_page = per_page)
    do.call(rbind, lapply(seq_along(pages), function(p) {
      data.frame(group = g$group[1], page_in_group = p, id = pages[[p]], stringsAsFactors = FALSE)
    }))
  }))
  out$page <- match(paste(out$group, out$page_in_group), unique(paste(out$group, out$page_in_group)))
  out
}
