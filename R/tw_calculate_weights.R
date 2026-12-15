#' Prediction-domain adaptive weighting based on raking
#'
#' @param evaluation_data data.frame or sf object containing the predictor values of the observations being evaluated.
#' @param modeldomain SpatRaster containing the predictors. Not needed when predpoints are supplied.
#' @param predpoints data.frame or sf object containing the predictor values at the prediction points.
#' Alternative to `modeldomain`.
#' @param id Identifies the observations. Either `NULL` (row numbers are used), the name of a column in `evaluation_data`, or a vector with one
#' value per row. Must match the IDs in the prediction results passed to [tw_weighted_metrics()] (e.g. caret's `rowIndex`).
#' @param predictors Character vector of predictor names used for balancing. Defaults to all layers of `modeldomain` / columns of `predpoints`.
#' @param samplesize numeric. How many points in the modeldomain should be sampled as prediction points?
#' Only required if modeldomain is used instead of predpoints.
#' @param sampling character. How to draw prediction points from the modeldomain? See `sf::st_sample`.
#' Only required if modeldomain is used instead of predpoints.
#' @param balance_by Numeric step size for quantile binning.
#' @param shrink_lambda Shrinkage parameter applied after calibration raking.
#'
#' @return An object of class `twcv`, a list with elements:
#'   \describe{
#'     \item{weights}{data.frame with columns `id`, `weight` (final weights) and `weight_raw` (before shrinkage).}
#'     \item{predictors}{Predictors used for balancing.}
#'     \item{id_col}{Name of the ID column, if one was used.}
#'     \item{unsupported_vars}{Predictors with bins that contain prediction
#'       points but no evaluation observations.}
#'     \item{support}{data.frame with per-bin support information.}
#'     \item{ess, ess_ratio}{Effective sample size and its ratio to n.}
#'     \item{raking}{list with `converged` and `iterations`.}
#'     \item{training_bal}{Discretized predictors of the evaluation data.}
#'     \item{prediction_margins}{Bin proportions in the prediction domain.}
#'     \item{settings}{Settings used.}
#'   }
#'
#' @examples
#' \dontrun{
#' library(sf)
#' library(terra)
#' library(ggplot2)
#' library(CAST)
#'
#' data(splotdata)
#' splotdata <- splotdata[splotdata$Country == "Chile",]
#'
#' predictors <- c("bio_1", "bio_4", "bio_5", "bio_6",
#'                "bio_8", "bio_9", "bio_12", "bio_13",
#'                "bio_14", "bio_15", "elev")
#'
#' trainDat <- sf::st_drop_geometry(splotdata)
#' predictors_sp <- terra::rast(system.file("extdata", "predictors_chile.tif",package="CAST"))
#' terra::plot(predictors_sp[["bio_1"]])
#' terra::plot(vect(splotdata), add = T)
#'
#' w <- tw_calculate_weights(evaluation_data = trainDat[,predictors], modeldomain = predictors_sp)
#' plot(w)
#' }
#'
#' @export
#'
tw_calculate_weights <- function(
  evaluation_data,
  modeldomain = NULL,
  predpoints = NULL,
  id = NULL,
  predictors = NULL,
  samplesize = 1000,
  sampling = "regular",
  balance_by = 0.2,
  shrink_lambda = 0.2
) {
  # Checks
  if (
    !is.numeric(shrink_lambda) ||
      length(shrink_lambda) != 1L ||
      shrink_lambda < 0 ||
      shrink_lambda > 1
  ) {
    stop("shrink_lambda must be in the range 0,1", call. = FALSE)
  }

  if (
    !is.numeric(balance_by) ||
      length(balance_by) != 1L ||
      balance_by <= 0 ||
      balance_by >= 1
  ) {
    stop("`balance_by` must be a single number in (0, 1).", call. = FALSE)
  }

  if (is.null(predpoints) && is.null(modeldomain)) {
    stop("either `modeldomain` or `predpoints` must be supplied", call. = FALSE)
  }

  if (!is.null(predpoints) && !is.null(modeldomain)) {
    warning(
      "Both `modeldomain` and `predpoints` supplied; using `predpoints`.",
      call. = FALSE
    )
  }

  # Sample prediction points if not supplied
  if (is.null(predpoints)) {
    if (!inherits(modeldomain, "SpatRaster")) {
      stop("`modeldomain` must be a SpatRaster.", call. = FALSE)
    }
    if (!is.null(predictors)) {
      miss <- setdiff(predictors, names(modeldomain))
      if (length(miss)) {
        stop(
          "Predictor(s) not found in `modeldomain`: ",
          .format_values(miss),
          call. = FALSE
        )
      }
      modeldomain <- modeldomain[[predictors]]
    }
    predpoints <- .generate_predpoints(
      modeldomain = modeldomain,
      samplesize = samplesize,
      sampling = sampling
    )
  }

  # Standardize the inputs (prediction points and training points data frames)
  eval_dat <- .as_plain_df(evaluation_data, "evaluation_data")
  pred_dat <- .as_plain_df(predpoints, "predpoints")

  id_info <- .resolve_ids(eval_dat, id)
  eval_dat <- id_info$data
  ids <- id_info$ids

  if (is.null(predictors)) {
    predictors <- names(pred_dat)
  }
  .check_predictors(predictors, eval_dat, pred_dat)

  extra <- setdiff(names(eval_dat), predictors)
  if (length(extra)) {
    message("Columns not used for balancing: ", .format_values(extra, n = 10))
  }
  eval_dat <- eval_dat[, predictors, drop = FALSE]
  pred_dat <- pred_dat[, predictors, drop = FALSE]

  # Missing values
  complete_pred <- stats::complete.cases(pred_dat)
  if (!all(complete_pred)) {
    message(sprintf(
      "Dropping %d of %d prediction points with missing predictor values.",
      sum(!complete_pred),
      length(complete_pred)
    ))
    pred_dat <- pred_dat[complete_pred, , drop = FALSE]
  }
  if (nrow(pred_dat) < 2L) {
    stop("Fewer than 2 complete prediction points available.", call. = FALSE)
  }

  # Missing predictor values in the evaluation data
  incomplete_eval <- !stats::complete.cases(eval_dat)
  if (any(incomplete_eval)) {
    na_vars <- names(eval_dat)[vapply(eval_dat, anyNA, logical(1))]
    stop(
      sum(incomplete_eval),
      " evaluation observation(s) have missing values in predictor(s) ",
      paste(na_vars, collapse = ", "),
      " (IDs: ",
      .format_values(ids[incomplete_eval]),
      "). ",
      "Remove or impute these observations before calculating the weights. ",
      "When removing rows, pass the original IDs via `id` so they still match ",
      "the predictions.",
      call. = FALSE
    )
  }

  # Construct balanced representations of sample and grid task descriptors for weighting
  eval_bal <- .prepare_for_balancing(
    df = eval_dat,
    vars = predictors,
    ref_df = pred_dat,
    by = balance_by
  )

  pred_bal <- .prepare_for_balancing(
    df = pred_dat,
    vars = predictors,
    ref_df = pred_dat,
    by = balance_by
  )

  eval_bal_df <- as.data.frame(
    stats::setNames(
      lapply(predictors, function(v) eval_bal[[paste0(v, "_cat")]]),
      predictors
    ),
    check.names = FALSE
  )
  prediction_margins <- .compute_prediction_margins(
    pred_task_bal = pred_bal,
    balancing_vars = predictors
  )

  # Applies iterative proportional fitting (raking)
  tw <- .rake_weights(
    balance_df = eval_bal_df,
    prediction_margins = prediction_margins
  )

  if (!isTRUE(tw$converged)) {
    warning(
      sprintf(
        paste(
          "Raking did not converge after %d iterations.",
          "Weights may not fully match the prediction-domain margins."
        ),
        tw$iterations
      ),
      call. = FALSE
    )
  }

  # Normalize weights by their mean
  w_raw <- tw$weights / mean(tw$weights)

  # Shrink the normalized weights towards 1 to mitigate extreme values
  w <- (1 - shrink_lambda) * w_raw + shrink_lambda

  # Check for any unsupported bins and issue a warning
  support <- .check_balance_support(eval_bal_df, prediction_margins)
  unsupported_vars <- unique(support$var[support$unsupported])
  if (length(unsupported_vars)) {
    warning(
      "The predictor(s) ",
      paste(unsupported_vars, collapse = ", "),
      " have bins in the prediction domain without any evaluation observations. ",
      "Raking is likely to fail; consider restricting the prediction area to ",
      "avoid extrapolation.",
      call. = FALSE
    )
  }

  # Compute the effective sample size
  ess <- sum(w)^2 / sum(w^2)

  # A low ESS ratio means that a low fraction of training points receive large amounts of weight
  # This is a sign that the coverage of the joint distribution of the predictors is poor and raking is unreliable
  # ranges from 0 (concentrated) to 1 (uniform)
  ess_ratio <- ess / length(w)

  res <- list(
    weights = data.frame(
      id = ids,
      weight = w,
      weight_raw = w_raw,
      stringsAsFactors = FALSE
    ),
    predictors = predictors,
    id_col = id_info$id_col,
    unsupported_vars = unsupported_vars,
    support = support,
    ess = ess,
    ess_ratio = ess_ratio,
    raking = list(converged = tw$converged, iterations = tw$iterations),
    training_bal = eval_bal_df,
    prediction_margins = prediction_margins,
    settings = list(
      balance_by = balance_by,
      shrink_lambda = shrink_lambda,
      n_prediction_points = nrow(pred_dat)
    )
  )
  class(res) <- "twcv"
  return(res)
}
