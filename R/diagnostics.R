#' Flag high pairwise correlations among a set of posterior draws
#'
#' @param draws_df A data.frame or matrix of posterior draws, one column
#'   per parameter (e.g. a subset of a [read_post()] result).
#' @param threshold Absolute correlation above which a pair is flagged
#'   (default 0.7).
#' @return A data.frame, one row per pair: `param_1`, `param_2`, `r`,
#'   `flag`.
#' @examples
#' set.seed(1)
#' draws <- data.frame(a = rnorm(100), b = rnorm(100), stringsAsFactors = FALSE)
#' draws$c <- draws$a * 2 + rnorm(100, sd = 0.01) # strongly correlated with a
#' flag_correlated_pairs(draws, threshold = 0.9)
#' @export
flag_correlated_pairs <- function(draws_df, threshold = 0.7) {
  draws_df <- as.data.frame(draws_df)
  cm <- stats::cor(draws_df)
  pairs <- t(utils::combn(names(draws_df), 2))
  out <- data.frame(param_1 = pairs[, 1], param_2 = pairs[, 2],
            r = apply(pairs, 1, function(p) cm[p[1], p[2]]), stringsAsFactors = FALSE)
  out$flag <- abs(out$r) > threshold
  out
}

#' LOO (expected log predictive density) by group
#'
#' Splits a pointwise log-likelihood matrix by group and computes
#' [loo::loo()] separately on each subset's columns (holding the full
#' posterior draws fixed), reporting the group-level elpd and the count
#' of problematic Pareto-k values.
#'
#' @param log_lik_matrix A `draws x observations` log-likelihood matrix
#'   (e.g. from [cmdstan_extract_log_lik()], reshaped to 2D by combining
#'   chains).
#' @param group Grouping vector, length `ncol(log_lik_matrix)`.
#' @param pareto_k_threshold Pareto-k value above which an observation is
#'   flagged (default 0.7).
#' @return A data.frame, one row per group: `group`, `n`, `elpd`,
#'   `elpd_se`, `n_pareto_k_high`.
#' @examples
#' set.seed(1)
#' log_lik <- matrix(rnorm(50 * 20, -2, 0.5), nrow = 50)
#' group <- rep(c("a", "b"), each = 10)
#' loo_by_group(log_lik, group)
#' @export
loo_by_group <- function(log_lik_matrix, group, pareto_k_threshold = 0.7) {
  do.call(rbind, lapply(split(seq_len(ncol(log_lik_matrix)), group), function(ix) {
    fit <- loo::loo(log_lik_matrix[, ix, drop = FALSE])
    data.frame(group = group[ix[1]], n = length(ix),
              elpd = fit$estimates["elpd_loo", "Estimate"],
              elpd_se = fit$estimates["elpd_loo", "SE"],
              n_pareto_k_high = sum(fit$diagnostics$pareto_k > pareto_k_threshold), stringsAsFactors = FALSE)
  }))
}

#' PIT summary (mean/sd + KS test vs. uniform) by group
#'
#' @param pit Numeric vector of PIT values (e.g. from [pit_values()]).
#' @param group Grouping vector, same length as `pit`.
#' @return A data.frame, one row per group: `group`, `n`, `mean`, `sd`,
#'   `ks_p` (p-value of a KS test against Uniform(0,1)).
#' @examples
#' set.seed(1)
#' pit_summary_by_group(runif(40), rep(c("a", "b"), each = 20))
#' @importFrom stats ks.test sd
#' @export
pit_summary_by_group <- function(pit, group) {
  out <- do.call(rbind, lapply(split(pit, group), function(x) {
    ks <- suppressWarnings(stats::ks.test(x, "punif"))
    data.frame(n = length(x), mean = mean(x), sd = stats::sd(x), ks_p = ks$p.value, stringsAsFactors = FALSE)
  }))
  out$group <- names(split(pit, group)) # direct assignment: transform() refactors
  # the data.frame under R 3.6's stringsAsFactors = TRUE default and turns this
  # back into a factor
  out[, c("group", "n", "mean", "sd", "ks_p")]
}

#' Emax-type concentration-effect curve, posterior median + interval band
#'
#' Evaluates `1 - Emax*Cp/(EC50+Cp)` (or any user-supplied Emax-form
#' function) over a grid of concentrations, across posterior draws of
#' `EC50`/`Emax`, and summarises the resulting curve's median + interval
#' at each grid point.
#'
#' @param Cp_grid Numeric vector of concentrations to evaluate the curve
#'   at.
#' @param EC50_draws,Emax_draws Numeric vectors of posterior draws (same
#'   length).
#' @param probs Quantiles to summarise the curve at each grid point
#'   (default median + 90% interval).
#' @param fun The curve function, `function(Cp, EC50, Emax)`; default is
#'   the standard inhibitory Emax form `1 - Emax*Cp/(EC50+Cp)`.
#' @return A data.frame: `Cp` plus one column per requested probability.
#' @examples
#' set.seed(1)
#' emax_curve_summary(seq(0, 10, length.out = 5), rnorm(50, 3, 0.2), rnorm(50, 0.5, 0.05))
#' @importFrom stats quantile
#' @export
emax_curve_summary <- function(Cp_grid, EC50_draws, Emax_draws,
                               probs = c(lo = 0.05, median = 0.5, hi = 0.95),
                               fun = function(Cp, EC50, Emax) 1 - Emax * Cp / (EC50 + Cp)) {
  stopifnot(length(EC50_draws) == length(Emax_draws))
  mat <- vapply(Cp_grid, function(cp) fun(cp, EC50_draws, Emax_draws), numeric(length(EC50_draws)))
  qs <- vapply(seq_len(ncol(mat)), function(j) stats::quantile(mat[, j], probs = probs), numeric(length(probs)))
  qs <- matrix(qs, nrow = length(probs), ncol = ncol(mat))
  out <- as.data.frame(t(qs)); names(out) <- names(probs); out$Cp <- Cp_grid
  out[, c("Cp", names(probs)), drop = FALSE]
}
