#' Extract weights from a twcv object
#'
#' @param object A `twcv` object.
#' @param ... Unused.
#' @return Named numeric vector of weights (names are the IDs).
#' @importFrom stats weights
#' @export
weights.twcv <- function(object, ...) {
  stats::setNames(object$weights$weight, object$weights$id)
}

#' @export
as.data.frame.twcv <- function(x, ...) {
  x$weights
}

#' @export
print.twcv <- function(x, ...) {
  w <- x$weights$weight
  cat("<twcv> prediction-domain weights\n")
  cat(sprintf("  Observations : %d\n", length(w)))
  cat(sprintf("  Predictors   : %s\n", paste(x$predictors, collapse = ", ")))
  cat(sprintf("  ESS          : %.1f (ratio %.2f)\n", x$ess, x$ess_ratio))
  cat(sprintf("  Weight range : %.2f - %.2f\n", min(w), max(w)))
  if (length(x$unsupported_vars)) {
    cat(
      "  Unsupported bins in:",
      paste(x$unsupported_vars, collapse = ", "),
      "\n"
    )
  }
  if (!isTRUE(x$raking$converged)) {
    cat("  Raking did NOT converge\n")
  }
  invisible(x)
}
