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
    "must be supplied"
  )

  # shrink_lambda inappropriate
  expect_error(
    tw_calculate_weights(tpoints, predpoints = predpoints, shrink_lambda = 3),
    "shrink_lambda"
  )

  # predictor in predpoints that is missing in the evaluation data
  predpoints$y <- 1:nrow(predpoints)
  expect_error(
    tw_calculate_weights(tpoints, predpoints = predpoints),
    "missing in `evaluation_data`",
    fixed = TRUE
  )

  # modeldomain is not a raster
  expect_error(
    tw_calculate_weights(tpoints, modeldomain = data.frame(x = 1)),
    "SpatRaster"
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
      "predictors",
      "id_col",
      "unsupported_vars",
      "support",
      "ess",
      "ess_ratio",
      "raking",
      "training_bal",
      "prediction_margins",
      "settings"
    )
  )

  # weights component
  expect_s3_class(res$weights, "data.frame")
  expect_named(res$weights, c("id", "weight", "weight_raw"))
  expect_equal(nrow(res$weights), nrow(tpoints))
  expect_equal(sum(res$weights$weight), nrow(tpoints), tolerance = 1e-6)
  expect_equal(mean(res$weights$weight_raw), 1, tolerance = 1e-6)

  # raking diagnostics
  expect_true(is.logical(res$raking$converged))
  expect_true(is.numeric(res$raking$iterations))

  # ids and other outputs
  expect_equal(res$weights$id, seq_len(nrow(tpoints)))
  expect_null(res$id_col)
  expect_equal(res$predictors, c("x", "y", "fct"))
  expect_true(res$ess_ratio >= 0 && res$ess_ratio <= 1)
  expect_equal(nrow(res$training_bal), nrow(tpoints))
  expect_named(res$prediction_margins, c("x", "y", "fct"))
  expect_true(all(sapply(res$prediction_margins, function(p) {
    abs(sum(p) - 1) < 1e-6
  })))

  # resulting weights
  expect_equal(round(res$weights$weight[1], 2), 0.97)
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
  expect_equal(nrow(res$weights), nrow(tpoints))
  expect_equal(round(res$weights$weight[1], 2), 0.53)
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
  expect_equal(nrow(res$weights), nrow(tpoints))
  expect_equal(round(res$weights$weight[1], 2), 2.6)
})

test_that("tw_calculate_weights warns about unsupported bins", {
  set.seed(100)
  tpoints <- data.frame(x = runif(20, 0, 10))
  predpoints <- data.frame(x = runif(20, 100, 200))

  expect_warning(
    res <- tw_calculate_weights(tpoints, predpoints = predpoints),
    "not supported|without any evaluation observations"
  )

  expect_equal(res$unsupported_vars, "x")
  expect_true(any(res$support$unsupported))
})

test_that("unsupported_vars is empty when all bins are supported", {
  set.seed(100)
  tpoints <- data.frame(x = runif(100, 0, 10))
  predpoints <- data.frame(x = runif(100, 0, 10))

  res <- tw_calculate_weights(tpoints, predpoints = predpoints)
  expect_length(res$unsupported_vars, 0)
})

test_that("id can be a column name or a vector", {
  set.seed(100)
  tpoints <- data.frame(
    site = paste0("s", 1:20),
    x = runif(20, 0, 10),
    y = runif(20, 0, 10)
  )
  predpoints <- data.frame(x = runif(50, 0, 10), y = runif(50, 0, 10))

  # column name: IDs are taken from the column, which is not used as predictor
  res <- suppressWarnings(
    tw_calculate_weights(tpoints, predpoints = predpoints, id = "site")
  )
  expect_equal(res$weights$id, tpoints$site)
  expect_equal(res$id_col, "site")
  expect_false("site" %in% res$predictors)

  # vector of IDs
  ids <- rev(tpoints$site)
  res2 <- suppressWarnings(suppressMessages(
    tw_calculate_weights(tpoints, predpoints = predpoints, id = ids)
  ))
  expect_equal(res2$weights$id, ids)

  # IDs do not change the weights
  expect_equal(res$weights$weight, res2$weights$weight)
})

test_that("invalid ids are rejected", {
  set.seed(100)
  tpoints <- data.frame(x = runif(20, 0, 10))
  predpoints <- data.frame(x = runif(50, 0, 10))

  expect_error(
    tw_calculate_weights(tpoints, predpoints = predpoints, id = rep(1, 20)),
    "unique"
  )
  expect_error(
    tw_calculate_weights(tpoints, predpoints = predpoints, id = c(NA, 2:20)),
    "missing"
  )
  expect_error(
    tw_calculate_weights(tpoints, predpoints = predpoints, id = "nope"),
    "not found"
  )
  expect_error(
    tw_calculate_weights(tpoints, predpoints = predpoints, id = 1:3),
    "one value per row"
  )
})

test_that("extra columns are ignored and predictors can be selected", {
  set.seed(100)
  tpoints <- data.frame(
    x = runif(20, 0, 10),
    y = runif(20, 0, 10),
    outcome = rnorm(20)
  )
  predpoints <- data.frame(x = runif(50, 0, 10), y = runif(50, 0, 10))

  # extra column in the evaluation data -> message, not an error
  expect_message(
    res <- suppressWarnings(tw_calculate_weights(
      tpoints,
      predpoints = predpoints
    )),
    "not used for balancing"
  )
  expect_equal(res$predictors, c("x", "y"))

  # only balance a subset of the predictors
  res_x <- suppressWarnings(suppressMessages(
    tw_calculate_weights(tpoints, predpoints = predpoints, predictors = "x")
  ))
  expect_equal(res_x$predictors, "x")
  expect_named(res_x$prediction_margins, "x")

  # predictor that does not exist
  expect_error(
    suppressMessages(
      tw_calculate_weights(tpoints, predpoints = predpoints, predictors = "z")
    ),
    "missing"
  )
})
test_that("shrink_lambda = 1 gives equal weights", {
  set.seed(100)
  # biased towards low x, but all bins supported
  tpoints <- data.frame(x = c(runif(40, 0, 5), runif(20, 5, 10)))
  predpoints <- data.frame(x = runif(200, 0, 10))

  res <- tw_calculate_weights(
    tpoints,
    predpoints = predpoints,
    shrink_lambda = 1
  )
  expect_true(all(abs(res$weights$weight - 1) < 1e-12))
})

test_that("without shrinkage, weighted margins match the prediction margins", {
  set.seed(100)
  # biased towards low x and class "a", but all bins supported
  tpoints <- data.frame(
    x = c(runif(150, 0, 5), runif(50, 5, 10)),
    fct = factor(sample(
      c("a", "b", "c"),
      200,
      replace = TRUE,
      prob = c(.6, .3, .1)
    ))
  )
  predpoints <- data.frame(
    x = runif(500, 0, 10),
    fct = factor(sample(c("a", "b", "c"), 500, replace = TRUE))
  )

  res <- expect_no_warning(
    tw_calculate_weights(tpoints, predpoints = predpoints, shrink_lambda = 0)
  )
  expect_length(res$unsupported_vars, 0)

  cal <- domainleveler:::.calibration_table(
    res$training_bal,
    res$prediction_margins,
    res$weights$weight
  )
  expect_lt(max(abs(cal$target - cal$weighted)), 1e-3)
})

test_that("prediction margins keep empty bins", {
  df <- data.frame(
    v_cat = factor(c("v_Q1", "v_Q3"), levels = c("v_Q1", "v_Q2", "v_Q3"))
  )
  m <- domainleveler:::.compute_prediction_margins(df, "v")
  expect_equal(m$v, c(0.5, 0, 0.5))
})
