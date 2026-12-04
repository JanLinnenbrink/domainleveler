# tests/testthat/helper-data.R

#' Example data: biased evaluation data, prediction points and CV-style predictions
make_example <- function(n = 200, seed = 1) {
  set.seed(seed)
  n_low <- round(0.7 * n)

  eval <- data.frame(
    x1 = c(runif(n_low, 0, 0.5), runif(n - n_low, 0.5, 1)),
    x2 = rnorm(n),
    lc = sample(c("a", "b", "c"), n, replace = TRUE, prob = c(.6, .3, .1))
  )
  pred <- data.frame(
    x1 = runif(1000),
    x2 = rnorm(1000),
    lc = sample(c("a", "b", "c"), 1000, replace = TRUE)
  )

  obs <- 2 * eval$x1 + eval$x2 + rnorm(n, sd = 0.1)
  preds <- data.frame(
    rowIndex = seq_len(n),
    obs = obs,
    pred = obs + rnorm(n, sd = 0.2 + eval$x1) # errors grow with x1
  )

  list(eval = eval, pred = pred, preds = preds)
}

example_weights <- function(d, ...) {
  tw_calculate_weights(d$eval, predpoints = d$pred, ...)
}

example_classes <- function(d) {
  data.frame(
    rowIndex = d$preds$rowIndex,
    obs = factor(ifelse(d$preds$obs > 1, "hi", "lo")),
    pred = factor(ifelse(d$preds$pred > 1, "hi", "lo"))
  )
}
