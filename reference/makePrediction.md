# Make Predictions

`makePrediction` uses a trained model to make predictions on new data,
and evaluates them when the observed values are available.

- **Prediction**: for new accessions without observed values of the
  target (`y` is `NULL`, not a column of `newdata`, or all `NA`), it
  returns the predictions and, for classification, the class
  probabilities.

- **Evaluation**: when `newdata` contains the observed values of `y`
  (e.g. a test set), it also returns ROC curves and AUC (classification)
  or residuals (regression).

## Usage

``` r
makePrediction(
  newdata,
  y = NULL,
  positive = NULL,
  model,
  scale = FALSE,
  auc = FALSE
)
```

## Arguments

- newdata:

  A data frame containing the predictors used to train the model, and
  optionally the observed values of the target variable.

- y:

  The name of the target variable. Optional: if `NULL` (default), not in
  `newdata`, or all `NA`, only predictions are returned.

- positive:

  The positive class for the target variable if `y` is a factor, given
  as one of the original levels of `y` (e.g. `"R"`). When supplied with
  `auc = TRUE`, a single One-vs-Rest ROC curve is computed for this
  class against all other classes combined. Default: `NULL`.

- model:

  A model object returned by
  [`caret::train`](https://rdrr.io/pkg/caret/man/train.html), typically
  the `Training` element of the
  [`tuneTrain()`](https://icarda.github.io/icardaFIGSr/reference/tuneTrain.md)
  result (the final, refined model). The `Tuning` element (the model
  from the coarse search) can be used as well, e.g. to check whether the
  refined tuning improves the predictions on the test set.

- scale:

  A logical value. If `TRUE`, scales the variable importance values to
  between 0-100. Default: `FALSE`.

- auc:

  A logical value. If `TRUE` and the observed values of `y` are
  available, calculates the area under the ROC curve (AUC) for
  classification models: One-vs-Rest ROC curves for `positive` if it is
  given, otherwise for every class (for a binary target, a single curve
  for the first level of `y`), plus the overall multiclass AUC of Hand &
  Till (2001) (`AUC_HandTill`), which is not affected by class
  imbalance. Default: `FALSE`.

## Value

A list containing:

- `Predictions`: the predicted values (regression) or classes
  (classification).

- For classification models: `ClassProbabilities` (a data frame with one
  column per class) and `ClassProbabilitiesPlot`; with `auc = TRUE` and
  observed values, also `AUC`, `ROC_Curves` and `AUC_HandTill`.

- For regression models with observed values:
  `ResidualsVsPredictedPlot`.

## Details

This function uses `caret`, `ggplot2`, and `plotROC` for calculations
and plotting.

## See also

[`predict.train`](https://rdrr.io/pkg/caret/man/predict.train.html)

## Author

Zakaria Kehel, Bancy Ngatia, Khadija Aziz, Zainab Azough, Chafik Analy,
Khadija Aouzal

## Examples

``` r
data("septoriaDurumWC")

# Train and tune a model (small settings to run quickly)
knn.fit <- tuneTrain(data = septoriaDurumWC, y = "ST_S", method = "knn",
                     positive = "R", number = 3, repeats = 1, length = 3)
#> Refined Training with optimized grid...

# Predict class probabilities on the held-out test set, with ROC curve
knn.pred <- makePrediction(newdata = knn.fit$`Test Data`, y = "ST_S",
                           positive = "R", model = knn.fit$Training, auc = TRUE)
head(knn.pred$ClassProbabilities)
#>      R    S
#> 1 0.75 0.25
#> 2 1.00 0.00
#> 3 0.25 0.75
#> 4 0.00 1.00
#> 5 0.50 0.50
#> 6 0.75 0.25
knn.pred$AUC
#> $`R vs Rest`
#> [1] 0.6659
#> 

# Predict new accessions without septoria scores, and rank them by
# their probability of being resistant
new_accessions <- knn.fit$`Test Data`
new_accessions$ST_S <- NULL
new.pred <- makePrediction(newdata = new_accessions, model = knn.fit$Training)
ranked <- cbind(new_accessions, new.pred$ClassProbabilities)
head(ranked[order(ranked$R, decreasing = TRUE), c("R", "S")])
#>     R S
#> 2   1 0
#> 32  1 0
#> 57  1 0
#> 65  1 0
#> 83  1 0
#> 101 1 0
```
