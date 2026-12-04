#' Match prediction results to weights by ID
#'
#' Checks the requested columns, the IDs (missing, duplicated, unmatched) and
#' coverage of the weighted observations, and returns a data frame with one row
#' per matched observation.
#'
#' @param weights A `twcv` object.
#' @param predictions data.frame with prediction results.
#' @param id,observed,predicted Column names in `predictions`.
#' @param allow_partial Logical. Allow predictions that do not cover all
#'   weighted observations?
#'
#' @return data.frame with columns id, obs, pred, weight.
#' @noRd
.align_predictions <- function(
  weights,
  predictions,
  id,
  observed,
  predicted,
  allow_partial = FALSE
) {
  predictions <- .as_plain_df(predictions, "predictions")

  # Check that the columns exist
  cols <- c(id, observed, predicted)
  if (!is.character(cols) || length(cols) != 3) {
    stop("`id`, `observed` and `predicted` must each be a single column name.")
  }
  missing_cols <- setdiff(cols, names(predictions))
  if (length(missing_cols) > 0) {
    stop(
      "Column(s) not found in `predictions`: ",
      paste(missing_cols, collapse = ", "),
      ". Available columns: ",
      .format_values(names(predictions), n = 15)
    )
  }

  # Check the prediction IDs
  pred_ids <- predictions[[id]]
  if (is.factor(pred_ids)) {
    pred_ids <- as.character(pred_ids)
  }

  if (anyNA(pred_ids)) {
    stop("Column '", id, "' contains missing IDs.")
  }
  if (anyDuplicated(pred_ids)) {
    stop(
      "Duplicate IDs in column '",
      id,
      "' (e.g. ",
      .format_values(unique(pred_ids[duplicated(pred_ids)])),
      "). ",
      "Each observation must appear once. With caret, use savePredictions = 'final'. ",
      "For repeated CV, compute the metrics separately for each repetition."
    )
  }

  # Match predictions to weights
  w_df <- weights$weights
  idx <- match(pred_ids, w_df$id)

  # Prediction IDs without a weight -> likely weights computed on different data
  if (anyNA(idx)) {
    stop(
      sum(is.na(idx)),
      " prediction ID(s) have no matching weight (e.g. ",
      .format_values(pred_ids[is.na(idx)]),
      "). ",
      "Were the weights calculated on the same data the predictions refer to?"
    )
  }

  # Weights without predictions -> partial coverage
  if (length(idx) < nrow(w_df)) {
    covered <- sum(w_df$weight[idx]) / sum(w_df$weight)
    msg <- sprintf(
      paste(
        "Predictions cover %d of %d weighted observations (%.1f%% of total weight).",
        "The weights were calibrated on all observations, so the matched subset",
        "is only approximately balanced."
      ),
      length(idx),
      nrow(w_df),
      100 * covered
    )
    if (!allow_partial) {
      stop(msg, " Set allow_partial = TRUE to proceed anyway.")
    }
    warning(msg)
  }

  res <- data.frame(
    id = pred_ids,
    obs = predictions[[observed]],
    pred = predictions[[predicted]],
    weight = w_df$weight[idx],
    stringsAsFactors = FALSE
  )

  # Drop rows with missing observed or predicted values
  valid <- !is.na(res$obs) & !is.na(res$pred) & is.finite(res$weight)
  if (sum(valid) == 0) {
    stop("No valid observations left after matching predictions to weights.")
  }
  if (!all(valid)) {
    warning(
      sum(!valid),
      " row(s) with missing observed or predicted values are dropped."
    )
  }

  res[valid, , drop = FALSE]
}
