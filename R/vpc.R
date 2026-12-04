#' pcVPC bin summary: prediction-correction + binning in one step
#'
#' Convenience wrapper combining [pcvpc_correction()] and
#' [vpc_bin_summary()]: corrects both the observed values and every
#' simulated replicate by `pred_typical/pred_individual`, then bins.
#'
#' @inheritParams vpc_bin_summary
#' @param pred_typical,pred_individual Numeric vectors (same length as
#'   `time`/`y`), passed to [pcvpc_correction()].
#' @return Same shape as [vpc_bin_summary()].
#' @examples
#' set.seed(1)
#' time <- rep(c(1, 2), each = 10)
#' y <- rnorm(20, 10)
#' yrep <- matrix(rnorm(20 * 30, 10), nrow = 30)
#' pcvpc_bin_summary(time, y, yrep, pred_typical = rep(10, 20),
#'                   pred_individual = rep(9, 20), bins = 2)
#' @export
pcvpc_bin_summary <- function(time, y, yrep, pred_typical, pred_individual,
                              bins = 10, probs = c(0.05, 0.5, 0.95), group = NULL) {
  y_pc <- pcvpc_correction(y, pred_typical, pred_individual)
  yrep_pc <- yrep * (pred_typical / pred_individual) # recycled across rows (draws)
  vpc_bin_summary(time, y_pc, yrep_pc, bins = bins, probs = probs, group = group)
}
