# tests/testthat/test-tw_pointwise_error.R

test_that("pointwise errors for numeric outcomes", {
  d <- make_example()
  pe <- tw_pointwise_error(d$preds)

  expect_s3_class(pe, "pe")
  expect_s3_class(pe, "data.frame")
  expect_named(pe, c("id", "obs", "pred", "error"))
  expect_equal(nrow(pe), nrow(d$preds))
  expect_equal(pe$id, d$preds$rowIndex)
  expect_equal(pe$error, d$preds$obs - d$preds$pred)
})

test_that("row order and IDs are preserved", {
  d <- make_example()
  shuffled <- d$preds[sample(nrow(d$preds)), ]
  pe <- tw_pointwise_error(shuffled)

  expect_equal(pe$id, shuffled$rowIndex)
  expect_equal(pe$error, shuffled$obs - shuffled$pred)
})

test_that("custom column names work", {
  preds <- data.frame(
    site = c("a", "b", "c"),
    y = c(1, 2, 3),
    yhat = c(1.5, 2, 2)
  )
  pe <- tw_pointwise_error(
    preds,
    id = "site",
    observed = "y",
    predicted = "yhat"
  )

  expect_equal(pe$id, c("a", "b", "c"))
  expect_equal(pe$error, c(-0.5, 0, 1))
})

test_that("pointwise errors for categorical outcomes are 0/1 indicators", {
  cls <- data.frame(
    rowIndex = 1:4,
    obs = c("a", "b", "a", "c"),
    pred = c("a", "a", "a", "b")
  )
  expect_equal(tw_pointwise_error(cls)$error, c(0L, 1L, 0L, 1L))

  # factors with differing levels give the same result
  cls_fct <- cls
  cls_fct$obs <- factor(cls$obs, levels = c("a", "b", "c"))
  cls_fct$pred <- factor(cls$pred, levels = c("b", "a"))
  expect_equal(tw_pointwise_error(cls_fct)$error, c(0L, 1L, 0L, 1L))
})

test_that("sf input is accepted", {
  skip_if_not_installed("sf")
  preds <- data.frame(
    rowIndex = 1:3,
    obs = c(1, 2, 3),
    pred = c(1, 1, 1),
    x = 1:3,
    y = 1:3
  )
  preds_sf <- sf::st_as_sf(preds, coords = c("x", "y"))

  pe <- tw_pointwise_error(preds_sf)
  expect_equal(pe$error, c(0, 1, 2))
})

test_that("invalid input is rejected", {
  d <- make_example()

  expect_error(tw_pointwise_error(d$preds$obs), "data.frame")
  expect_error(tw_pointwise_error(d$preds, id = "row"), "not found")

  bad <- d$preds
  bad$rowIndex[1] <- NA
  expect_error(tw_pointwise_error(bad), "must not be missing")

  expect_error(tw_pointwise_error(rbind(d$preds, d$preds[1, ])), "unique")

  mixed <- d$preds
  mixed$pred <- as.character(round(mixed$pred))
  expect_error(tw_pointwise_error(mixed), "both be numeric")
})
