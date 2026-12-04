#' Weighted error statistics
#'
#' @param weights A `twcv` object from [tw_calculate_weights()].
#' @param predictions data.frame with one row per evaluated observation, e.g.
#'   caret's `model$pred`, `tune::collect_predictions()`
#' @param id,observed,predicted Names of the columns in `predictions`
#'   containing the observation ID, the observed outcome and the prediction.
#'   Defaults match caret (`"rowIndex"`, `"obs"`, `"pred"`).
#' @param metrics Metrics to calculate. Either `NULL` (defaults: rmse, mae and
#'   bias for numeric outcomes; accuracy and kappa for categorical outcomes),
#'   a character vector of built-in metrics, or a named list of built-in names
#'   and/or functions with signature `function(obs, pred, w)`.
#'   Built-in regression metrics: `"bias"`, `"mse"`, `"rmse"`, `"mae"`, `"rsq"`.
#'   Built-in classification metrics: `"accuracy"`, `"error_rate"`,
#'   `"balanced_accuracy"`, `"kappa"`.
#' @param allow_partial Logical. If `FALSE` (default), an error is raised when
#'   the predictions do not cover all weighted observations.
#'
#' @return A named numeric vector of weighted error statistics.
#'
#' @seealso [tw_calculate_weights()], [tw_pointwise_error()]
#'
#' @export
tw_weighted_metrics <- function(
  weights,
  predictions,
  id = "rowIndex",
  observed = "obs",
  predicted = "pred",
  metrics = NULL,
  allow_partial = FALSE
) {
  if (!inherits(weights, "twcv")) {
    stop(
      "`weights` must be a 'twcv' object from tw_calculate_weights().",
      call. = FALSE
    )
  }

  # Match the predictions to the weights by ID
  dat <- .align_predictions(
    weights = weights,
    predictions = predictions,
    id = id,
    observed = observed,
    predicted = predicted,
    allow_partial = allow_partial
  )
  # Determine the outcome type and the metric functions
  type <- .outcome_type(dat$obs, dat$pred)
  if (is.function(metrics)) {
    stop(
      "Custom metric functions must be supplied as a named list, e.g. metrics = list(medae = my_fun)."
    )
  }
  metric_funs <- .resolve_metrics(metrics, type)

  # For classification, use the same factor levels for observed and predicted classes
  if (type == "class") {
    levs <- union(as.character(unique(dat$obs)), as.character(unique(dat$pred)))
    dat$obs <- factor(as.character(dat$obs), levels = levs)
    dat$pred <- factor(as.character(dat$pred), levels = levs)
  }

  # Weighted metrics
  res <- vapply(
    metric_funs,
    function(f) as.numeric(f(dat$obs, dat$pred, dat$weight)),
    numeric(1)
  )

  return(res)
}
