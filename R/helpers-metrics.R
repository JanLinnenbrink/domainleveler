#' Built-in weighted regression metrics
#' @noRd
.regression_metrics <- list(
  bias = function(obs, pred, w) sum(w * (obs - pred)) / sum(w),
  mse = function(obs, pred, w) sum(w * (obs - pred)^2) / sum(w),
  rmse = function(obs, pred, w) sqrt(sum(w * (obs - pred)^2) / sum(w)),
  mae = function(obs, pred, w) sum(w * abs(obs - pred)) / sum(w),
  rsq = function(obs, pred, w) {
    stats::cov.wt(cbind(obs, pred), wt = w / sum(w), cor = TRUE)$cor[1, 2]^2
  }
)

#' Built-in weighted classification metrics
#' @noRd
.classification_metrics <- list(
  accuracy = function(obs, pred, w) sum(w * (obs == pred)) / sum(w),
  error_rate = function(obs, pred, w) sum(w * (obs != pred)) / sum(w),
  balanced_accuracy = function(obs, pred, w) {
    recall <- vapply(
      levels(droplevels(obs)),
      function(k) {
        i <- obs == k
        sum(w[i] * (pred[i] == k)) / sum(w[i])
      },
      numeric(1)
    )
    mean(recall)
  },
  kappa = function(obs, pred, w) {
    cm <- tapply(w, list(obs, pred), sum)
    cm[is.na(cm)] <- 0
    cm <- cm / sum(cm)
    p_obs <- sum(diag(cm))
    p_exp <- sum(rowSums(cm) * colSums(cm))
    (p_obs - p_exp) / (1 - p_exp)
  }
)

#' Determine whether the outcome is numeric ("numeric") or categorical ("class")
#' @noRd
.outcome_type <- function(obs, pred) {
  if (is.numeric(obs) && is.numeric(pred)) {
    return("numeric")
  }
  if (is.numeric(obs) || is.numeric(pred)) {
    stop(
      "Observed and predicted values must both be numeric (regression) or both ",
      "categorical (classification). Did you select a probability column as `predicted`?"
    )
  }
  "class"
}

#' Convert the `metrics` argument into a named list of metric functions
#'
#' @param metrics NULL (defaults), character vector of built-in metric names,
#'   or a named list containing built-in names and/or functions(obs, pred, w).
#' @param type "numeric" or "class".
#' @noRd
.resolve_metrics <- function(metrics, type) {
  available <- if (type == "numeric") {
    .regression_metrics
  } else {
    .classification_metrics
  }
  other <- if (type == "numeric") {
    .classification_metrics
  } else {
    .regression_metrics
  }

  # Defaults
  if (is.null(metrics)) {
    metrics <- if (type == "numeric") {
      c("rmse", "mae", "bias")
    } else {
      c("accuracy", "kappa")
    }
  }
  metrics <- as.list(metrics)

  metric_names <- names(metrics)
  if (is.null(metric_names)) {
    metric_names <- rep("", length(metrics))
  }

  res <- vector("list", length(metrics))
  for (i in seq_along(metrics)) {
    m <- metrics[[i]]

    if (is.function(m)) {
      # custom metric
      if (metric_names[i] == "") {
        stop(
          "Custom metric functions must be named, e.g. metrics = list(medae = my_fun)."
        )
      }
      res[[i]] <- m
    } else if (is.character(m) && length(m) == 1) {
      # built-in metric
      if (m %in% names(other)) {
        stop(
          "Metric '",
          m,
          "' is for ",
          if (type == "numeric") "categorical" else "numeric",
          " outcomes, but the outcome is ",
          if (type == "numeric") "numeric." else "categorical."
        )
      }
      if (!(m %in% names(available))) {
        stop(
          "Unknown metric '",
          m,
          "'. Available: ",
          paste(names(available), collapse = ", ")
        )
      }
      res[[i]] <- available[[m]]
      if (metric_names[i] == "") metric_names[i] <- m
    } else {
      stop("Each element of `metrics` must be a metric name or a function.")
    }
  }

  if (anyDuplicated(metric_names)) {
    stop("Metric names must be unique.")
  }
  names(res) <- metric_names
  res
}

#' Pointwise error: residual (numeric) or misclassification indicator (class)
#' @noRd
.pointwise_error <- function(obs, pred, type) {
  if (type == "numeric") {
    obs - pred
  } else {
    as.integer(as.character(obs) != as.character(pred))
  }
}
