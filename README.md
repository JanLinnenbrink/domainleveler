
<!-- README.md is generated from README.Rmd. Please edit that file -->

# domainleveler

<!-- badges: start -->

<!-- badges: end -->

**domainleveler** reweights cross-validation errors using raking so that
evaluation better reflects the predictor conditions in a prediction
domain. This is done based on the cross-validation predictions supplied
by the user.

> *Experimental*: This is an implementation of weighted evaluation based
> on raking (Brenning and Suesse (2026)).

## Installation

You can install the development version of domainleveler from
[GitHub](https://github.com/) with:

``` r
# install.packages("pak")
pak::pak("JanLinnenbrink/domainleveler")
```

## Example

### Data and setup

We use an example where the sampling effort is biased along a predictor
included in the model (e.g., towards low elevation) to demonstrate the
weighting functions implemented in this package:

``` r
library(domainleveler)
library(terra)
library(sf)
library(caret)

set.seed(100)

calc_rmse <- function(pred, obs) {
  sqrt(mean((pred - obs)^2, na.rm = TRUE))
}

raster_stack <- terra::rast(system.file(
  "extdata",
  "rasters_example.tif",
  package = "domainleveler"
))
data(train_data)

predictor_names <- setdiff(names(raster_stack), "outcome")
predictor_stack <- raster_stack[[predictor_names]]

terra::plot(predictor_stack[["elev"]])
terra::plot(vect(train_data), add = T)
```

<img src="man/figures/README-example-1.png" alt="" width="100%" />

### kNNDM cross-validation

We train a random forest model and assess its performance using kNNDM
cross-validation (Linnenbrink et al. (2024)).

``` r
# Split the data into folds using kNNDM
knndm_folds <- CAST::knndm(
  tpoints = train_data,
  modeldomain = predictor_stack[["elev"]],
  k = 5
)
#> 1000 prediction points are sampled from the modeldomain
#> Calculating euclidean distances in geographic space (projected coordinates).

# Train a random forest model
ctrl_knndm <- trainControl(
  method = "cv",
  index = knndm_folds$indx_train,
  indexOut = knndm_folds$indx_test,
  savePredictions = "final",
  verboseIter = FALSE
)

rf_knndm <- train(
  x = st_drop_geometry(train_data)[, predictor_names],
  y = st_drop_geometry(train_data)[["outcome"]],
  method = "ranger",
  trControl = ctrl_knndm,
  metric = "RMSE",
  num.trees = 300,
  importance = "impurity"
)

knndm_rmse <- calc_rmse(rf_knndm$pred$pred, rf_knndm$pred$obs)

plot(knndm_folds)
```

<img src="man/figures/README-unnamed-chunk-2-1.png" alt="" width="100%" />

### True RMSE and RMSE from geographic kNNDM

We can also calculate the true RMSE in this setting:

``` r
rf_pred <- predict(predictor_stack, model = rf_knndm, na.rm = TRUE)
rf_pred_vals <- terra::values(rf_pred, mat = FALSE)
outcome_vals <- terra::values(raster_stack$outcome, mat = FALSE)
true_rmse <- calc_rmse(rf_pred_vals, outcome_vals)
true_rmse
#> [1] 7.660114
knndm_rmse
#> [1] 6.646014
```

As can be seen by comparing the RMSE estimate obtained by kNNDM to the
true RMSE, using kNNDM alone is sometimes not sufficient with biased
sampling. This happens because kNNDM was applied in geographic space and
does not necessarily correct the sampling bias along elevation. To
correct for this, we can use raking to obtain weights that correct for
the sampling bias along elevation.

The workflow has two steps:

1.  calculate weights with `tw_calculate_weights()`
2.  calculate weighted metrics with `tw_weighted_error_stats()`.

First, weights are calculated from the predictor values of the
evaluation points in `train_data`. Each weight corresponds to a row in
that data. After obtaining weights via `tw_calculate_weights()`, we
match CV errors to their corresponding weight point using caret’s
`rowIndex` and compute the weighted RMSE with `tw_weighted_metrics()`.

``` r
# Calculate weights from raking
# Step 1: weights
w <- tw_calculate_weights(train_data, modeldomain = predictor_stack)
#> Warning: [as.polygons] only the first layer is polygonized when 'dissolve=TRUE'
#> 1000 prediction points are sampled from the modeldomain
#> predictor values are extracted for prediction points
#> Columns not used for balancing: outcome
#> Warning: Raking did not converge after 500 iterations. Weights may not fully
#> match the prediction-domain margins.
w
#> <twcv> prediction-domain weights
#>   Observations : 100
#>   Predictors   : temp, ph, slope, elev
#>   ESS          : 14.5 (ratio 0.15)
#>   Weight range : 0.20 - 16.22
#>   Raking did NOT converge

# Step 2: weighted metrics
m <- tw_weighted_metrics(
  w,
  predictions = rf_knndm$pred,
  id = "rowIndex",
  observed = "obs",
  predicted = "pred",
  metrics = c("rmse", "mae")
)
weighted_rmse <- m[["rmse"]]

cowplot::plot_grid(
  plotlist = plot(w, predictions = rf_knndm$pred, id = "rowIndex"),
  nrow = 1,
  align = "v",
  labels = c("A", "B")
)
```

<img src="man/figures/README-unnamed-chunk-4-1.png" alt="" width="100%" />

Panel B shows the relationship between the weights and absolute CV
errors. Weights are determined by predictor balance, not by the errors
themselves, resulting in a higher RMSE which gets closer to the true
RMSE:

|               |     RMSE |
|:--------------|---------:|
| True RMSE     | 7.660114 |
| kNNDM RMSE    | 6.646014 |
| Weighted RMSE | 7.491875 |

## References

<div id="refs" class="references csl-bib-body hanging-indent">

<div id="ref-Brenning2026" class="csl-entry">

Brenning, Alexander, and Thomas Suesse. 2026. *Aligning Validation with
Deployment: Target-Weighted Cross-Validation for Spatial Prediction*.
arXiv. <https://doi.org/10.48550/ARXIV.2603.29981>.

</div>

<div id="ref-Linnenbrink2024" class="csl-entry">

Linnenbrink, Jan, Carles Milà, Marvin Ludwig, and Hanna Meyer. 2024.
“<span class="nocase">kNNDM</span> CV: *K* -Fold Nearest-Neighbour
Distance Matching Cross-Validation for Map Accuracy Estimation.”
*Geoscientific Model Development* 17 (15): 5897–912.
<https://doi.org/10.5194/gmd-17-5897-2024>.

</div>

</div>
