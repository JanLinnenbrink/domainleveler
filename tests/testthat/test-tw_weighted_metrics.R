# tests/testthat/test-tw_weighted_metrics.R

# ---- regression --------------------------------------------------------------

test_that("returns a named numeric vector with default metrics", {
  d <- make_example()
  w <- example_weights(d)
  m <- tw_weighted_metrics(w, d$preds)

  expect_type(m, "double")
  expect_named(m, c("rmse", "mae", "bias"))
  expect_true(all(is.finite(m)))
})

test_that("equal weights reproduce unweighted metrics", {
  d <- make_example()
  w <- example_weights(d, shrink_lambda = 1)
  m <- tw_weighted_metrics(
    w,
    d$preds,
    metrics = c("bias", "mse", "rmse", "mae", "rsq")
  )
  err <- d$preds$obs - d$preds$pred

  expect_equal(m[["bias"]], mean(err))
  expect_equal(m[["mse"]], mean(err^2))
  expect_equal(m[["rmse"]], sqrt(mean(err^2)))
  expect_equal(m[["mae"]], mean(abs(err)))
  expect_equal(m[["rsq"]], cor(d$preds$obs, d$preds$pred)^2)
})

test_that("metrics are weighted with the raking weights", {
  d <- make_example()
  w <- example_weights(d)
  m <- tw_weighted_metrics(w, d$preds, metrics = c("rmse", "mae", "bias"))

  wt <- w$weights$weight # aligned: IDs are 1..n in both
  err <- d$preds$obs - d$preds$pred
  expect_equal(m[["rmse"]], sqrt(sum(wt * err^2) / sum(wt)))
  expect_equal(m[["mae"]], sum(wt * abs(err)) / sum(wt))
  expect_equal(m[["bias"]], sum(wt * err) / sum(wt))

  # weighting changes the result compared to equal weights
  m_unw <- tw_weighted_metrics(example_weights(d, shrink_lambda = 1), d$preds)
  expect_false(isTRUE(all.equal(m[["rmse"]], m_unw[["rmse"]])))
})

test_that("row order of predictions does not matter", {
  d <- make_example()
  w <- example_weights(d)
  m1 <- tw_weighted_metrics(w, d$preds)
  m2 <- tw_weighted_metrics(w, d$preds[sample(nrow(d$preds)), ])
  expect_equal(m1, m2)
})

test_that("custom ID and column names work", {
  d <- make_example()
  d$eval$site <- paste0("s", seq_len(nrow(d$eval)))
  w <- tw_calculate_weights(d$eval, predpoints = d$pred, id = "site")

  preds <- data.frame(
    plot_id = d$eval$site,
    y = d$preds$obs,
    yhat = d$preds$pred
  )
  preds <- preds[sample(nrow(preds)), ]

  m <- tw_weighted_metrics(
    w,
    preds,
    id = "plot_id",
    observed = "y",
    predicted = "yhat"
  )
  m_ref <- tw_weighted_metrics(
    example_weights(d[c("eval", "pred", "preds")]),
    d$preds
  )
  expect_equal(m, m_ref)
})

# ---- ID and input checks -----------------------------------------------------

test_that("weights must be a twcv object", {
  d <- make_example()
  expect_error(tw_weighted_metrics(list(), d$preds), "twcv")
  expect_error(tw_weighted_metrics(1:200, d$preds), "twcv")
})

test_that("missing columns are reported", {
  d <- make_example()
  w <- example_weights(d)
  expect_error(tw_weighted_metrics(w, d$preds, id = "row"), "not found")
  expect_error(tw_weighted_metrics(w, d$preds, observed = "y"), "not found")
  expect_error(tw_weighted_metrics(w, d$preds, predicted = "yhat"), "not found")
})

test_that("ID problems are caught", {
  d <- make_example()
  w <- example_weights(d)

  # duplicated IDs
  expect_error(
    tw_weighted_metrics(w, rbind(d$preds, d$preds[1, ])),
    "Duplicate"
  )

  # missing IDs
  bad <- d$preds
  bad$rowIndex[1] <- NA
  expect_error(tw_weighted_metrics(w, bad), "missing IDs")

  # IDs without a weight
  bad <- d$preds
  bad$rowIndex[1] <- 9999
  expect_error(tw_weighted_metrics(w, bad), "no matching weight")
})

test_that("partial coverage requires allow_partial", {
  d <- make_example()
  w <- example_weights(d)
  partial <- d$preds[-(1:10), ]

  expect_error(tw_weighted_metrics(w, partial), "allow_partial")
  expect_warning(
    m <- tw_weighted_metrics(w, partial, allow_partial = TRUE),
    "cover 190 of 200"
  )
  expect_named(m, c("rmse", "mae", "bias"))
})

test_that("rows with missing observed or predicted values are dropped", {
  d <- make_example()
  w <- example_weights(d)
  bad <- d$preds
  bad$pred[1:3] <- NA

  expect_warning(m <- tw_weighted_metrics(w, bad), "3 row\\(s\\)")
  expect_true(all(is.finite(m)))
})

test_that("metrics can be computed per repetition", {
  d <- make_example()
  w <- example_weights(d)
  cv <- rbind(
    transform(d$preds, Rep = "Rep1"),
    transform(d$preds, Rep = "Rep2")
  )

  expect_error(tw_weighted_metrics(w, cv), "Duplicate")
  res <- sapply(split(cv, cv$Rep), function(p) tw_weighted_metrics(w, p))
  expect_equal(res[, "Rep1"], tw_weighted_metrics(w, d$preds))
})

# ---- metric selection --------------------------------------------------------

test_that("metric selection is validated", {
  d <- make_example()
  w <- example_weights(d)

  expect_error(
    tw_weighted_metrics(w, d$preds, metrics = "foo"),
    "Unknown metric"
  )
  expect_error(
    tw_weighted_metrics(w, d$preds, metrics = "accuracy"),
    "for categorical outcomes"
  )
  expect_error(
    tw_weighted_metrics(w, d$preds, metrics = c("rmse", "rmse")),
    "unique"
  )
})

test_that("custom metrics work and must be named", {
  d <- make_example()
  w <- example_weights(d, shrink_lambda = 1)
  medae <- function(obs, pred, w) stats::median(abs(obs - pred))

  m <- tw_weighted_metrics(w, d$preds, metrics = list("rmse", medae = medae))
  expect_named(m, c("rmse", "medae"))
  expect_equal(m[["medae"]], median(abs(d$preds$obs - d$preds$pred)))

  expect_error(tw_weighted_metrics(w, d$preds, metrics = list(medae)), "named")
  expect_error(tw_weighted_metrics(w, d$preds, metrics = medae), "named list")
})

test_that("custom metrics receive the weights", {
  d <- make_example()
  w <- example_weights(d)
  sum_w <- function(obs, pred, w) sum(w)

  m <- tw_weighted_metrics(w, d$preds, metrics = list(sum_w = sum_w))
  expect_equal(m[["sum_w"]], sum(w$weights$weight))
})

# ---- classification ----------------------------------------------------------

test_that("classification uses class defaults and matches unweighted values", {
  d <- make_example()
  w <- example_weights(d, shrink_lambda = 1)
  cls <- example_classes(d)

  m <- tw_weighted_metrics(w, cls)
  expect_named(m, c("accuracy", "kappa"))
  expect_equal(m[["accuracy"]], mean(cls$obs == cls$pred))

  # unweighted Cohen's kappa
  tab <- table(cls$obs, cls$pred) / nrow(cls)
  po <- sum(diag(tab))
  pe <- sum(rowSums(tab) * colSums(tab))
  expect_equal(m[["kappa"]], (po - pe) / (1 - pe))
})

test_that("all classification metrics work", {
  d <- make_example()
  w <- example_weights(d, shrink_lambda = 1)
  cls <- example_classes(d)

  m <- tw_weighted_metrics(
    w,
    cls,
    metrics = c("accuracy", "error_rate", "balanced_accuracy", "kappa")
  )
  expect_equal(m[["error_rate"]], 1 - m[["accuracy"]])

  recall <- sapply(levels(cls$obs), function(k) {
    mean(cls$pred[cls$obs == k] == k)
  })
  expect_equal(m[["balanced_accuracy"]], mean(recall))
})

test_that("classification works with characters and differing levels", {
  d <- make_example()
  w <- example_weights(d)
  cls <- example_classes(d)

  cls_chr <- transform(cls, obs = as.character(obs), pred = as.character(pred))
  expect_equal(tw_weighted_metrics(w, cls_chr), tw_weighted_metrics(w, cls))

  # predicted factor with an extra, unused level
  cls_lev <- cls
  cls_lev$pred <- factor(as.character(cls$pred), levels = c("hi", "lo", "mid"))
  expect_equal(tw_weighted_metrics(w, cls_lev), tw_weighted_metrics(w, cls))
})

test_that("regression metrics are rejected for categorical outcomes", {
  d <- make_example()
  w <- example_weights(d)
  expect_error(
    tw_weighted_metrics(w, example_classes(d), metrics = "rmse"),
    "for numeric outcomes"
  )
})

test_that("mixed numeric and categorical columns are rejected", {
  d <- make_example()
  w <- example_weights(d)
  mixed <- d$preds
  mixed$pred <- as.character(round(mixed$pred))
  expect_error(tw_weighted_metrics(w, mixed), "both be numeric")
})
