#' Compare target, weighted and unweighted bin proportions
#'
#' @param training_bal data.frame with the discretized evaluation data.
#' @param prediction_margins Named list with the bin proportions of the prediction points.
#' @param w Numeric vector of weights.
#'
#' @return data.frame with columns var, level, target, weighted, unweighted.
#' @noRd
.calibration_table <- function(training_bal, prediction_margins, w) {
  res <- lapply(names(prediction_margins), function(m) {
    levs <- seq_along(prediction_margins[[m]])
    f <- factor(as.integer(training_bal[[m]]), levels = levs)

    wt <- tapply(w, f, sum)
    wt[is.na(wt)] <- 0
    uw <- table(f)

    data.frame(
      var = m,
      level = levs,
      target = as.numeric(prediction_margins[[m]]),
      weighted = as.numeric(wt) / sum(wt),
      unweighted = as.numeric(uw) / sum(uw),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, res)
}
