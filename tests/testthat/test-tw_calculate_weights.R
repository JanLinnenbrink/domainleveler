# tests/testthat/test-tw_calculate_weights.R

test_that("tw_calculate_weights recognizes erroneous input", {
  sf::sf_use_s2(TRUE)
  aoi <- sf::st_as_sfc(
    "POLYGON ((0 0, 10 0, 10 10, 0 10, 0 0))",
    crs = "epsg:25832"
  )
  tpoints <- sf::st_as_sfc(
    "MULTIPOINT ((1 1), (1 2), (2 2), (2 3), (1 4), (5 4))",
    crs = "epsg:25832"
  ) |>
    sf::st_cast("POINT") |>
    sf::st_as_sf()
  tpoints$fct <- factor(sample(LETTERS[1:4], nrow(tpoints), replace = TRUE))

  set.seed(1)
  predpoints <- sf::st_as_sf(sf::st_sample(aoi, 20))
  predpoints$fct <- factor(sample(
    LETTERS[1:4],
    nrow(predpoints),
    replace = TRUE
  ))

  # neither predpoints nor modeldomain supplied
  expect_error(
    tw_calculate_weights(tpoints),
    "either modeldomain or predpoints must be supplied"
  )

  # shrink_lambda inappropriate
  expect_error(
    tw_calculate_weights(tpoints, predpoints = predpoints, shrink_lambda = 3),
    "shrink_lambda must be in the range 0,1"
  )

  # different predictors in predpoints and tpoints
  predpoints$y <- 1:nrow(predpoints)
  expect_error(
    tw_calculate_weights(tpoints, predpoints = predpoints),
    "tpoints and predpoints (or the modeldomain) need to contain the predictor data and have the same column names.",
    fixed = TRUE
  )

  # Modeldomain is not a raster
  expect_error(
    tw_calculate_weights(tpoints, modeldomain = data.frame(x = 1)),
    "modeldomain must be a 'SpatRaster' object."
  )
})

test_that("tw_calculate_weights works with data.frame inputs and categorical features", {
  set.seed(100)
  tpoints <- data.frame(
    x = seq(0, 10, length.out = 20),
    y = seq(0, 10, length.out = 20),
    fct = factor(rep(c("a", "b", "c"), length.out = 20))
  )
  predpoints <- data.frame(
    x = seq(0, 10, length.out = 30),
    y = seq(0, 10, length.out = 30),
    fct = factor(rep(c("a", "b", "c"), length.out = 30))
  )

  res <- suppressWarnings(tw_calculate_weights(
    tpoints,
    predpoints = predpoints
  ))

  expect_s3_class(res, "twcv")
  expect_named(
    res,
    c(
      "weights",
      "ids",
      "unsupported_flag",
      "unsupported_vars",
      "ess",
      "ess_ratio",
      "training_bal",
      "prediction_margins"
    )
  )

  # weights component
  expect_true(is.list(res$weights))
  expect_named(
    res$weights,
    c("weights", "converged", "iterations", "weights_raw")
  )
  expect_length(res$weights$weights, nrow(tpoints))
  expect_equal(sum(res$weights$weights), nrow(tpoints), tolerance = 1e-6)
  expect_true(is.logical(res$weights$converged))
  expect_true(is.numeric(res$weights$iterations))

  # ids and other outputs
  expect_equal(res$ids, seq_len(nrow(tpoints)))
  expect_true(res$ess_ratio >= 0 && res$ess_ratio <= 1)
  expect_equal(nrow(res$training_bal), nrow(tpoints))
  expect_named(res$prediction_margins, c("x", "y", "fct"))
  expect_true(all(sapply(res$prediction_margins, function(p) {
    abs(sum(p) - 1) < 1e-6
  })))

  # resulting weights
  expect_equal(round(res$weights$weights[1], 2), 0.97)
})

test_that("tw_calculate_weights works with sf inputs", {
  set.seed(100)

  sf::sf_use_s2(TRUE)
  aoi <- sf::st_as_sfc(
    "POLYGON ((0 0, 10 0, 10 10, 0 10, 0 0))",
    crs = "epsg:25832"
  )
  tpoints <- sf::st_as_sfc(
    "MULTIPOINT ((1 1), (2 2), (3 3), (4 4), (5 5))",
    crs = "epsg:25832"
  ) |>
    sf::st_cast("POINT") |>
    sf::st_as_sf()
  tpoints$var1 <- runif(nrow(tpoints), 0, 10)
  tpoints$var2 <- runif(nrow(tpoints), 0, 10)

  predpoints <- sf::st_as_sf(sf::st_sample(aoi, 10))
  predpoints$var1 <- runif(nrow(predpoints), 0, 10)
  predpoints$var2 <- runif(nrow(predpoints), 0, 10)

  res <- suppressWarnings(tw_calculate_weights(
    tpoints,
    predpoints = predpoints
  ))
  expect_s3_class(res, "twcv")
  expect_length(res$weights$weights, nrow(tpoints))
  expect_equal(round(res$weights$weights[1], 2), 0.53)
})

test_that("tw_calculate_weights works with modeldomain and samples prediction points", {
  skip_if_not_installed("terra")

  set.seed(100)
  r1 <- terra::rast(
    nrows = 10,
    ncols = 10,
    xmin = 0,
    xmax = 10,
    ymin = 0,
    ymax = 10
  )
  terra::values(r1) <- runif(100, 0, 10)
  r2 <- terra::rast(
    nrows = 10,
    ncols = 10,
    xmin = 0,
    xmax = 10,
    ymin = 0,
    ymax = 10
  )
  terra::values(r2) <- runif(100, 0, 10)
  modeldomain <- c(r1, r2)
  names(modeldomain) <- c("var1", "var2")

  tpoints <- data.frame(
    var1 = seq(0, 10, length.out = 10),
    var2 = seq(0, 10, length.out = 10)
  )

  expect_message(
    res <- suppressWarnings(tw_calculate_weights(
      tpoints,
      modeldomain = modeldomain,
      samplesize = 5,
      sampling = "random",
      balance_by = 0.5
    )),
    "prediction points are sampled"
  )

  expect_s3_class(res, "twcv")
  expect_length(res$weights$weights, nrow(tpoints))
  expect_equal(round(res$weights$weights[1], 2), 2.6)
})

test_that("tw_calculate_weights warns about unsupported quintiles", {
  set.seed(100)
  tpoints <- data.frame(x = runif(20, 0, 10))
  predpoints <- data.frame(x = runif(20, 100, 200))

  expect_warning(
    res <- tw_calculate_weights(tpoints, predpoints = predpoints),
    "quintiles that are not supported"
  )

  expect_equal(res$unsupported_flag, 1)
  expect_equal(res$unsupported_vars, "x")
})
