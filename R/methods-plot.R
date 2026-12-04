#' Plot the calibration results
#' @description Generic plot function for twcv class
#'
#' @name plot
#' @param x An object of type \emph{twcv}.
#' @param predictions Optional. data.frame with prediction results (see
#'   [tw_weighted_metrics()]). If supplied, a second plot shows the pointwise
#'   errors against the weights. If `NULL`, only the calibration plot is returned.
#' @inheritParams tw_weighted_metrics
#' @param ... other arguments.
#' @author Jan Linnenbrink
#'
#' @importFrom rlang .data
#' @export
plot.twcv <- function(
  x,
  predictions = NULL,
  id = "rowIndex",
  observed = "obs",
  predicted = "pred",
  allow_partial = FALSE,
  ...
) {
  # plot margin calibration
  cal <- .calibration_table(
    x$training_bal,
    x$prediction_margins,
    x$weights$weight
  )
  calibration_plot <- ggplot2::ggplot(
    cal,
    ggplot2::aes(
      y = .data[["var"]],
      x = abs(.data[["target"]] - .data[["weighted"]]),
      fill = as.factor(.data[["level"]])
    )
  ) +
    ggplot2::geom_point(shape = 21, colour = "grey", size = 3) +
    ggplot2::scale_fill_viridis_d("Bin", option = 5) +
    ggplot2::labs(
      y = "",
      x = "abs(target proportion - weighted training proportion)"
    ) +
    ggplot2::theme_bw() +
    ggplot2::theme(
      aspect.ratio = 0.8,
      panel.grid.minor = ggplot2::element_blank()
    )

  # stop if predictions not supplied
  if (is.null(predictions)) {
    return(calibration_plot)
  }

  # match predictions to weights by ID and compute pointwise errors
  dat <- .align_predictions(
    weights = x,
    predictions = predictions,
    id = id,
    observed = observed,
    predicted = predicted,
    allow_partial = allow_partial
  )
  type <- .outcome_type(dat$obs, dat$pred)
  dat$loss <- abs(.pointwise_error(dat$obs, dat$pred, type))

  # plot weight vs loss
  error_plot <- ggplot2::ggplot(
    dat,
    ggplot2::aes(.data[["weight"]], .data[["loss"]])
  ) +
    ggplot2::geom_point(alpha = 0.6) +
    ggplot2::geom_smooth(
      method = "lm",
      formula = y ~ x,
      se = FALSE,
      colour = "blue"
    ) +
    ggplot2::labs(
      x = "Weight",
      y = if (type == "numeric") "Absolute error" else "Misclassified (0/1)"
    ) +
    ggplot2::theme_bw() +
    ggplot2::theme(
      aspect.ratio = 0.8,
      panel.grid.minor = ggplot2::element_blank()
    )

  return(list(calibration_plot, error_plot))
}
