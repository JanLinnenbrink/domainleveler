#' Match prediction results to weights by ID
#'
#' Checks the requested columns and the IDs, and ensures that the predictions
#' cover exactly the weighted observations. Returns a data frame with one row
#' per observation.
#'
#' @param weights A `twcv` object.
#' @param predictions data.frame with prediction results.
#' @param id,observed,predicted Column names in `predictions`.
#'
#' @return data.frame with columns id, obs, pred, weight.
#' @noRd
.align_predictions <- function(weights, predictions, id, observed, predicted) {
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

  # Prediction IDs without a weight
  if (anyNA(idx)) {
    stop(
      sum(is.na(idx)),
      " prediction ID(s) have no matching weight (e.g. ",
      .format_values(pred_ids[is.na(idx)]),
      "). ",
      "Were the weights calculated on the same data the predictions refer to?"
    )
  }

  res <- data.frame(
    id = pred_ids,
    obs = predictions[[observed]],
    pred = predictions[[predicted]],
    weight = w_df$weight[idx],
    stringsAsFactors = FALSE
  )

  # Rows with missing observed or predicted values cannot be evaluated
  complete <- !is.na(res$obs) & !is.na(res$pred)
  n_incomplete <- sum(!complete)
  res <- res[complete, , drop = FALSE]

  # Predictions must cover all weighted observations
  if (nrow(res) < nrow(w_df)) {
    stop(
      sprintf(
        "Predictions cover %d of %d weighted observations",
        nrow(res),
        nrow(w_df)
      ),
      if (n_incomplete > 0) {
        sprintf(
          " (%d row(s) with missing observed or predicted values)",
          n_incomplete
        )
      },
      ". The weights are calibrated on all observations, so they are not valid ",
      "for a subset. Calculate the weights only for the evaluated observations, ",
      "using the same IDs as in `predictions` (see `id` in tw_calculate_weights())."
    )
  }

  res
}
