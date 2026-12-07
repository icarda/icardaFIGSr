# Make Predictions

`makePrediction` makes predictions. It returns a list containing a data
frame of predictions or class probabilities, and corresponding plots.

## Usage

``` r
makePrediction(newdata, y, positive = NULL, model, scale = FALSE, auc = FALSE)
```

## Arguments

- newdata:

  A data frame. The test dataset.

- y:

  The name of the target variable.

- positive:

  The positive class for the target variable if `y` is a factor, given
  as one of the original levels of `y` (e.g. `"R"`). When supplied with
  `auc = TRUE`, a single One-vs-Rest ROC curve is computed for this
  class against all other classes combined. Default: `NULL`.

- model:

  A model object. The trained model returned by
  [`caret::train`](https://rdrr.io/pkg/caret/man/train.html).

- scale:

  A logical value. If `TRUE`, scales the variable importance values to
  between 0-100. Default: `FALSE`.

- auc:

  A logical value. If `TRUE`, calculates the area under the ROC curve
  (AUC) for classification models: One-vs-Rest ROC curves for `positive`
  if it is given, otherwise for every class (for a binary target, a
  single curve for the first level of `y`), plus the overall multiclass
  AUC of Hand & Till (2001) (`AUC_HandTill`), which is not affected by
  class imbalance. Default: `FALSE`.

## Value

A list containing predictions, class probabilities, and corresponding
plots.

- For classification models, class probabilities and ROC curves are
  included.

- For regression models, predictions and residuals vs. predicted plots
  are included.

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
```
