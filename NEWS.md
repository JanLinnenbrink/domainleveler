# domainleveler (development version)

* Development version.
* `tw_calculate_weights()` calculates raking weights for evaluation data
  from a predictor raster or prediction points. Observation IDs can be
  supplied via `id`; predictors can be selected via `predictors`.
* `tw_weighted_metrics()` matches prediction results to the weights by ID and
  computes weighted metrics for numeric and categorical outcomes, including
  custom metric functions.
* `tw_pointwise_error()` returns pointwise errors with IDs.
* `plot()`, `print()`, `weights()` and `as.data.frame()` methods for `twcv`
  objects.
