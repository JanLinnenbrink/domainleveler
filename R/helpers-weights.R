#' Samples prediction points if not supplied
#'
#' @param modeldomain SpatRaster object containing the predictor stack.
#'
#' @return Named list of empirical target margins.
#' @noRd
.generate_predpoints <- function(modeldomain, samplesize, sampling) {
  # Check modeldomain is indeed a sf/SpatRaster
  if (!any(c("SpatRaster") %in% class(modeldomain))) {
    stop("modeldomain must be a 'SpatRaster' object.")
  }

  # If modeldomain is a SpatRaster, transform into polygon
  predictor_stack <- modeldomain

  modeldomain[!is.na(modeldomain)] <- 1
  modeldomain <- terra::as.polygons(
    modeldomain,
    values = FALSE,
    na.all = TRUE
  ) |>
    sf::st_as_sf() |>
    sf::st_union()

  # Check modeldomain is indeed a polygon sf
  if (
    !any(
      class(sf::st_geometry(modeldomain)) %in%
        c("sfc_POLYGON", "sfc_MULTIPOLYGON")
    )
  ) {
    stop("modeldomain must be a sf/sfc polygon object.")
  }

  # We sample
  message(paste0(
    samplesize,
    " prediction points are sampled from the modeldomain"
  ))
  predpoints <- suppressMessages(sf::st_sample(
    x = modeldomain,
    size = samplesize,
    type = sampling
  ))
  sf::st_crs(predpoints) <- sf::st_crs(modeldomain)

  message("predictor values are extracted for prediction points")
  predpoints <- terra::extract(
    predictor_stack,
    terra::vect(predpoints),
    ID = FALSE
  )
  return(predpoints)
}


#' Prepare variables for balancing via discretization
#'
#' Transforms variables into categorical representations suitable for
#' balancing. Numeric variables are discretized using quantiles of a
#' reference distribution; categorical variables are aligned to the
#' reference support.
#'
#' @param df Data frame to transform.
#' @param vars Variables to transform.
#' @param ref_df Reference data frame.
#' @param by Quantile step size.
#'
#' @return Modified data frame with additional \code{*_cat} variables.
#' @noRd
.prepare_for_balancing <- function(df, vars, ref_df, by = 0.2) {
  df_out <- df

  for (v in vars) {
    if (!(v %in% names(df))) {
      stop("Variable '", v, "' not found in df.", call. = FALSE)
    }
    if (!(v %in% names(ref_df))) {
      stop("Variable '", v, "' not found in ref_df.", call. = FALSE)
    }

    x_ref <- ref_df[[v]]
    x <- df[[v]]
    out_name <- paste0(v, "_cat")

    # numeric variables
    if (is.numeric(x_ref) && length(unique(stats::na.omit(x_ref))) > 2) {
      probs <- unique(c(seq(0, 1, by = by), 1))
      qtiles <- stats::quantile(
        x_ref,
        probs = probs,
        na.rm = TRUE,
        names = FALSE
      )

      qtiles <- unique(qtiles)

      # degenerate case
      if (length(qtiles) < 2) {
        levs <- paste0(v, "_Q1")
        df_out[[out_name]] <- factor(
          ifelse(is.na(x), NA, levs),
          levels = levs,
          ordered = TRUE
        )
        next
      }

      qtiles[1] <- -Inf
      qtiles[length(qtiles)] <- Inf

      n_bins <- length(qtiles) - 1L
      levs <- paste0(v, "_Q", seq_len(n_bins))

      df_out[[out_name]] <- cut(
        x,
        breaks = qtiles,
        include.lowest = TRUE,
        labels = levs,
        ordered_result = TRUE
      )
    } else {
      ref_levels <- sort(unique(as.character(stats::na.omit(x_ref))))
      x_chr <- as.character(x)

      x_chr[!(x_chr %in% ref_levels) & !is.na(x_chr)] <- NA_character_

      df_out[[out_name]] <- factor(
        x_chr,
        levels = ref_levels,
        ordered = FALSE
      )
    }
  }

  df_out
}


#' Compute the margins of the prediction points
#'
#' Extracts empirical target-domain margins for discretized balancing variables.
#'
#' @param pred_task_bal Data frame of discretized deployment-task descriptors.
#' @param balancing_vars Character vector of balancing-variable names. For each
#'   variable `v`, the function expects a column named `paste0(v, "_cat")`.
#'
#' @return Named list of empirical target margins.
#' @noRd
.compute_prediction_margins <- function(pred_task_bal, balancing_vars) {
  out <- lapply(balancing_vars, function(v) {
    vn <- paste0(v, "_cat")
    if (!(vn %in% names(pred_task_bal))) {
      stop("Missing column in pred_task_bal: ", vn, call. = FALSE)
    }
    tab <- table(pred_task_bal[[vn]])
    as.numeric(tab) / sum(tab)
  })
  names(out) <- balancing_vars
  out
}


#' Compute calibration weights by iterative proportional fitting
#'
#' Reweights validation tasks so that weighted empirical margins match target
#' margins for a set of discretized balancing variables.
#'
#' @param balance_df Data frame of discretized balancing variables.
#' @param prediction_margins Named list of target proportions for each balancing
#'   variable.
#' @param base_weights Optional numeric vector of starting weights.
#' @param max_iter Maximum number of raking iterations.
#' @param tol Convergence tolerance based on relative weight change.
#'
#' @return A list with elements:
#'   \describe{
#'     \item{weights}{Final calibration weights.}
#'     \item{converged}{Logical indicating whether convergence was reached.}
#'     \item{iterations}{Number of iterations performed.}
#'   }
#' @noRd
.rake_weights <- function(
  balance_df,
  prediction_margins,
  base_weights = NULL,
  max_iter = 500,
  tol = 1e-6
) {
  n <- nrow(balance_df)
  if (is.null(base_weights)) {
    w <- rep(1, n)
  } else {
    w <- as.numeric(base_weights)
  }

  margin_names <- names(prediction_margins)

  for (iter in seq_len(max_iter)) {
    w_old <- w

    for (m in margin_names) {
      x <- as.integer(balance_df[[m]])
      levs <- seq_along(prediction_margins[[m]])
      target_prop <- prediction_margins[[m]]

      # only observations with a (non-missing) bin take part in this margin
      in_bin <- !is.na(x)

      # calculate the number of training points currently in each quantile
      # uses the weights from the previous balancing variable
      # -> already weighted, but likely not ideally for this variable
      current_totals <- tapply(w[in_bin], factor(x[in_bin], levels = levs), sum)
      current_totals[is.na(current_totals)] <- 0
      ok <- current_totals > 0

      # calculate the desired number of training points in each quantile that matches the target margins:
      # Number of training points * target proportion vector
      target_totals <- sum(w[in_bin]) * target_prop / sum(target_prop[ok])

      # calculates the weight needed to adjust the training point distribution to the target margins
      # (weights > 1 are used to up-weigh underrepresented classes, weights < 1 to down-weight over-represented ones)
      adj <- rep(NA_real_, length(levs))
      adj[ok] <- target_totals[ok] / current_totals[ok]

      valid <- in_bin & !is.na(adj[x])
      w[valid] <- w[valid] * adj[x[valid]]
    }

    # Compute the relative strength of the absolute change of weights from base (or previous) to new weights
    rel_change <- max(abs(w - w_old) / pmax(abs(w_old), 1e-12))

    # When the changes converge (i.e., when the weight difference from previous iteration to new one is small), stop and return weights
    # (when the weights for predictor B are changed, weights for predictor A might be off again, and another iteration starts,
    # until the diff between them is small)
    if (rel_change < tol) break
  }

  converged <- iter < max_iter || rel_change < tol

  list(
    weights = w,
    converged = converged,
    iterations = iter
  )
}


#' Checks if all quintiles of the prediction points are supported by the training points.
#' Otherwise, raking is prone to errors.
#'
#' @param balance_df data frame containing the training margins.
#' @param prediction_margins data frame containing the prediction point margins.
#' @param eps Tolerance
#'
#' @return data frame containing the predictors, their quintiles and information if they are supported.
#' @noRd
.check_balance_support <- function(
  balance_df,
  prediction_margins,
  eps = 1e-12
) {
  out <- lapply(names(prediction_margins), function(m) {
    levs <- seq_along(prediction_margins[[m]])

    sample_counts <- table(
      factor(as.integer(balance_df[[m]]), levels = levs)
    )

    data.frame(
      var = m,
      level = levs,
      sample_n = as.numeric(sample_counts),
      target_prop = as.numeric(prediction_margins[[m]]),
      unsupported = as.numeric(sample_counts) == 0 &
        as.numeric(prediction_margins[[m]]) > eps
    )
  })

  do.call(rbind, out)
}
