# Variable Importance and Predictions

**\[deprecated\]** `varimpPred` calculates variable importance and makes
predictions. It returns a list containing a data frame of variable
importance scores, predictions or class probabilities, and corresponding
plots.

## Usage

``` r
varimpPred(
  newdata,
  y,
  positive = NULL,
  model,
  scale = FALSE,
  auc = FALSE,
  predict = FALSE,
  type = "prob",
  ...
)
```

## Arguments

- newdata:

  A data frame. The test dataset.

- y:

  A character string. The name of the target variable.

- positive:

  A character string. The positive class for the target variable if `y`
  is a factor. Default: `NULL`.

- model:

  A model object. The trained model returned by
  [`caret::train`](https://rdrr.io/pkg/caret/man/train.html).

- scale:

  A logical value. If `TRUE`, scales the variable importance values to
  between 0-100. Default: `FALSE`.

- auc:

  A logical value. If `TRUE`, calculates the area under the ROC curve
  (AUC) for classification models. Default: `FALSE`.

- predict:

  A logical value. If `TRUE`, calculates predictions or class
  probabilities. Default: `FALSE`.

- type:

  A character string. The type of prediction, e.g., `"prob"` or `"raw"`.
  Default: `"prob"`.

- ...:

  Additional arguments to be passed to
  [`caret::varImp`](https://rdrr.io/pkg/caret/man/varImp.html).

## Value

A list containing variable importance scores, predictions, class
probabilities, and corresponding plots.

- For classification models, class probabilities and ROC curves are
  included if `predict = TRUE`.

- For regression models, predictions and residuals vs. predicted plots
  are included if `predict = TRUE`.

## Details

This function uses `caret`, `ggplot2`, and `plotROC` for calculations
and plotting. Variable importance is calculated based on the type of
model.

For example, for regression models, the absolute value of the
t-statistic of each parameter is used in the importance calculation. For
classification models, a variable importance score is calculated for
each class (except for some tree-based methods). See
[`caret::varImp`](https://rdrr.io/pkg/caret/man/varImp.html) for
details.

## See also

[`varImp`](https://rdrr.io/pkg/caret/man/varImp.html),
[`predict.train`](https://rdrr.io/pkg/caret/man/predict.train.html)

## Author

Zakaria Kehel, Bancy Ngatia, Khadija Aziz, Zainab Azough, Chafik Analy

## Examples

``` r
data("septoriaDurumWC")

# Train and tune a model (small settings to run quickly)
knn.fit <- tuneTrain(data = septoriaDurumWC, y = "ST_S", method = "knn",
                     positive = "R", number = 3, repeats = 1, length = 3)
#> Refined Training with optimized grid...

# Deprecated: use makePrediction() instead
knn.varimp <- varimpPred(newdata = knn.fit$`Test Data`, y = "ST_S",
                         positive = "R", model = knn.fit$Training,
                         auc = TRUE, predict = TRUE)
#> Warning: `varimpPred()` was deprecated in icardaFIGSr 2.0.0.
#> ℹ Please use `makePrediction()` instead.
#> ℹ The new function `makePrediction()` now returns only predictions. Variable
#>   importance scores can be extracted from `tuneTrain()` result. To avoid
#>   breaking code, `varimpPred()` will still work in this version (2.0.0).
#>   However, it is recommended to update your code to use `makePrediction()` to
#>   make predictions and `tuneTrain()` to extract variable importance scores.
#> Warning: Ignoring unknown parameters: `size`
```
