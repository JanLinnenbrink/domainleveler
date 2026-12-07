#' Convert sf / tibble / data.table input to a plain data.frame
#' @noRd
.as_plain_df <- function(x, arg) {
  if (inherits(x, "sf")) {
    x <- sf::st_drop_geometry(x)
  }
  if (!is.data.frame(x)) {
    stop(sprintf("`%s` must be a data.frame or sf object.", arg), call. = FALSE)
  }
  as.data.frame(x, stringsAsFactors = FALSE)
}

#' Format a few values for error messages
#' @noRd
.format_values <- function(x, n = 5) {
  x <- as.character(x)
  out <- paste(x[seq_len(min(n, length(x)))], collapse = ", ")
  if (length(x) > n) {
    out <- paste0(out, ", ... (", length(x), " total)")
  }
  out
}

#' Resolve observation IDs
#'
#' @param dat data.frame of evaluation data.
#' @param id NULL (row numbers), a single column name in `dat`, or a vector
#'   with one value per row.
#' @return list(ids, data, id_col). If `id` is a column name, that column is
#'   removed from `data` so it is not used as a predictor.
#' @noRd
.resolve_ids <- function(dat, id) {
  if (is.null(id)) {
    return(list(ids = seq_len(nrow(dat)), data = dat, id_col = NULL))
  }

  id_col <- NULL
  if (is.character(id) && length(id) == 1L && id %in% names(dat)) {
    id_col <- id
    ids <- dat[[id]]
    dat[[id]] <- NULL
  } else if (length(id) == nrow(dat)) {
    ids <- id
  } else if (is.character(id) && length(id) == 1L) {
    stop(
      sprintf("ID column '%s' not found in `evaluation_data`.", id),
      call. = FALSE
    )
  } else {
    stop(
      "`id` must be a column name in `evaluation_data` or a vector with one ",
      "value per row.",
      call. = FALSE
    )
  }

  if (is.factor(ids)) {
    ids <- as.character(ids)
  }
  if (!is.atomic(ids)) {
    stop("IDs must be an atomic vector (numeric or character).", call. = FALSE)
  }
  if (anyNA(ids)) {
    stop("IDs must not contain missing values.", call. = FALSE)
  }
  if (anyDuplicated(ids)) {
    stop(
      "IDs must be unique. Duplicated: ",
      .format_values(unique(ids[duplicated(ids)])),
      call. = FALSE
    )
  }

  list(ids = ids, data = dat, id_col = id_col)
}

#' Check that predictors exist in both data sets and have compatible types
#' @noRd
.check_predictors <- function(predictors, eval_dat, pred_dat) {
  miss_eval <- setdiff(predictors, names(eval_dat))
  if (length(miss_eval)) {
    stop(
      "Predictor(s) missing in `evaluation_data`: ",
      .format_values(miss_eval),
      ". Use `predictors` to choose which variables are balanced.",
      call. = FALSE
    )
  }
  miss_pred <- setdiff(predictors, names(pred_dat))
  if (length(miss_pred)) {
    stop(
      "Predictor(s) missing in the prediction domain: ",
      .format_values(miss_pred),
      call. = FALSE
    )
  }
  for (v in predictors) {
    if (is.numeric(eval_dat[[v]]) != is.numeric(pred_dat[[v]])) {
      stop(
        sprintf(
          "Predictor '%s' is numeric in one data set but categorical in the other.",
          v
        ),
        call. = FALSE
      )
    }
  }
  invisible(TRUE)
}
