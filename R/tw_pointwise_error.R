#' Compute pointwise errors with IDs
#'
#' Computes pointwise errors for each evaluated observation and returns them
#' together with their IDs. For numeric outcomes, the error is the residual
#' (obs - pred). For categorical outcomes, it is a misclassification indicator
#' (1 = misclassified).
#'
#' @inheritParams tw_weighted_metrics
#'
#' @return A data frame of class `pe` with columns `id`, `obs`, `pred`, `error`.
#'
#' @seealso [tw_calculate_weights()], [tw_weighted_metrics()]
#' @export
tw_pointwise_error <- function(
  predictions,
  id = "rowIndex",
  observed = "obs",
  predicted = "pred"
) {
  predictions <- .as_plain_df(predictions, "predictions")

  # Checks
  missing_cols <- setdiff(c(id, observed, predicted), names(predictions))
  if (length(missing_cols) > 0) {
    stop(
      "Column(s) not found in `predictions`: ",
      paste(missing_cols, collapse = ", ")
    )
  }
  if (anyNA(predictions[[id]])) {
    stop("`id` values must not be missing.")
  }
  if (anyDuplicated(predictions[[id]])) {
    stop("`id` values must be unique.")
  }

  obs <- predictions[[observed]]
  pred <- predictions[[predicted]]
  type <- .outcome_type(obs, pred)

  res <- data.frame(
    id = predictions[[id]],
    obs = obs,
    pred = pred,
    error = .pointwise_error(obs, pred, type)
  )
  class(res) <- c("pe", class(res))
  return(res)
}
