# Train, Compare and Rank Several Models

`modelingSummary` trains several machine learning algorithms on the same
data with
[`tuneTrain()`](https://icarda.github.io/icardaFIGSr/reference/tuneTrain.md),
ranks them from best to worst according to their cross-validation
performance on a chosen metric, and reports their performance on the
same held-out test set. It works for both classification (factor `y`)
and regression (numeric `y`).

## Usage

``` r
modelingSummary(
  data,
  y,
  methods = c("knn", "svmLinear2", "rf"),
  metric = NULL,
  p = 0.7,
  length = 10,
  control = "repeatedcv",
  number = 10,
  repeats = 10,
  process = c("center", "scale"),
  summary = NULL,
  positive = NULL,
  parallelComputing = FALSE,
  seed = 1234,
  classtype = lifecycle::deprecated(),
  ...
)
```

## Arguments

- data:

  A `data.frame` containing the target variable and predictors.

- y:

  Character. The name of the target variable column in `data`.

- methods:

  Character vector. The `caret` methods to compare, e.g. `"knn"`,
  `"svmLinear2"`, `"rf"`, `"nnet"`, `"treebag"`. See
  `names(caret::getModelInfo())` for all options. Methods whose packages
  are not installed, or that fail to train, are skipped with a warning.
  Default: `c("knn", "svmLinear2", "rf")`.

- metric:

  Character. The metric used both to tune each model (see
  [`tuneTrain()`](https://icarda.github.io/icardaFIGSr/reference/tuneTrain.md))
  and to rank the models, averaged across the cross-validation folds.
  For classification: `"Accuracy"` (default), `"Kappa"`,
  `"BalancedAccuracy"` or `"AUC"`. For regression: `"RMSE"` (default),
  `"Rsquared"` or `"MAE"`. `RMSE` and `MAE` are ranked from lowest to
  highest, all others from highest to lowest.

- p:

  Numeric. Proportion of data used for training. Default: 0.7.

- length:

  Integer. Number of tuning parameter combinations. Default: 10.

- control:

  Character. Resampling method, see
  [`caret::trainControl()`](https://rdrr.io/pkg/caret/man/trainControl.html).
  Default: `"repeatedcv"`.

- number:

  Integer. Number of folds or resampling iterations. Default: 10.

- repeats:

  Integer. Number of repeats for repeated k-fold cross-validation.
  Default: 10.

- process:

  Character vector. Pre-processing steps, see
  [`caret::preProcess()`](https://rdrr.io/pkg/caret/man/preProcess.html).
  Default: `c("center", "scale")`.

- summary:

  Function computing the resampling performance metrics. If `NULL`
  (default),
  [`caret::multiClassSummary()`](https://rdrr.io/pkg/caret/man/postResample.html)
  is used for classification and
  [`caret::defaultSummary()`](https://rdrr.io/pkg/caret/man/postResample.html)
  for regression.

- positive:

  Character. The positive class for binary classification, given as one
  of the levels of `y`. Default: `NULL` (first level).

- parallelComputing:

  Logical. If `TRUE`, uses parallel processing. Default: `FALSE`.

- seed:

  Integer. Random seed passed to
  [`tuneTrain()`](https://icarda.github.io/icardaFIGSr/reference/tuneTrain.md)
  for the train/test split and the resampling folds, shared by all
  models. Default: 1234.

- classtype:

  **\[deprecated\]** No longer used: the number of classes is detected
  from `y`.

- ...:

  Additional arguments passed to
  [`tuneTrain()`](https://icarda.github.io/icardaFIGSr/reference/tuneTrain.md).

## Value

A list containing:

- `Ranking`: a `data.frame` with one row per model, ordered from best to
  worst, with the rank, the method, the mean (`CV_Mean`) and standard
  deviation (`CV_SD`) of the ranking metric across resampling folds, and
  the test-set metrics (columns starting with `Test_`).

- `BestMethod`: the name of the best-ranked method.

- `Metric`: the metric used for ranking.

- `Models`: the
  [`tuneTrain()`](https://icarda.github.io/icardaFIGSr/reference/tuneTrain.md)
  results for each model, in ranking order.

- `RankingPlot`: box plots of the ranking metric across resampling
  folds, best model on top.

- `Resamples`: a
  [`caret::resamples()`](https://rdrr.io/pkg/caret/man/resamples.html)
  object for a paired, fold-by-fold comparison of the models (e.g.
  [`summary()`](https://rdrr.io/r/base/summary.html),
  [`lattice::bwplot()`](https://rdrr.io/pkg/lattice/man/xyplot.html)),
  or `NULL` if the models do not share the same folds or fewer than two
  models were trained.

- `CVDifferences`: pairwise differences between models on the ranking
  metric, from [`diff()`](https://rdrr.io/r/base/diff.html) on
  `Resamples`; use [`summary()`](https://rdrr.io/r/base/summary.html) to
  get the paired tests. `NULL` when `Resamples` is `NULL`.

## Details

All models are trained and tested on the same train/test split and use
the same resampling folds, as
[`tuneTrain()`](https://icarda.github.io/icardaFIGSr/reference/tuneTrain.md)
creates both from `seed` (for `control = "cv"`, `"repeatedcv"` and
`"boot"`).

Models are ranked on the cross-validation (validation) folds, ties being
broken by the test-set value of the same metric. The test set is not
used to choose the model: the `Test_` columns of the best model give an
unbiased estimate of its performance on new data. `CVDifferences` tells
whether the best model is consistently better than the others across
folds; with small datasets, small differences in `CV_Mean` may not be
meaningful.

For binary classification, `AUC` is the area under the ROC curve of the
positive class. For multiclass classification, `AUC` is the multiclass
AUC of Hand & Till (2001) and `BalancedAccuracy` is the mean balanced
accuracy across classes.

## See also

[`tuneTrain()`](https://icarda.github.io/icardaFIGSr/reference/tuneTrain.md),
[`caret::train()`](https://rdrr.io/pkg/caret/man/train.html),
[`caret::confusionMatrix()`](https://rdrr.io/pkg/caret/man/confusionMatrix.html),
[`caret::postResample()`](https://rdrr.io/pkg/caret/man/postResample.html)

## Author

Zakaria Kehel, Khadija Aziz, Khadija Aouzal

## Examples

``` r
data(septoriaDurumWC)

# Compare two algorithms (small settings to run quickly)
models <- modelingSummary(data = septoriaDurumWC, y = "ST_S",
                          methods = c("knn", "svmLinear2"),
                          positive = "R", metric = "AUC",
                          number = 3, repeats = 1, length = 3)
#> Training model: knn
#> Refined Training with optimized grid...
#> Training model: svmLinear2
#> Refined Training with optimized grid...
models$Ranking
#>   Rank     Method CV_Mean  CV_SD Test_Accuracy Test_Kappa Test_BalancedAccuracy
#> 1    1 svmLinear2  0.6279 0.0895        0.6780     0.3576                0.6797
#> 2    2        knn  0.6176 0.0763        0.6441     0.2875                0.6440
#>   Test_AUC
#> 1   0.7028
#> 2   0.6659
models$BestMethod
#> [1] "svmLinear2"

# Is the best model consistently better across folds?
summary(models$CVDifferences)
#> 
#> Call:
#> summary.diff.resamples(object = models$CVDifferences)
#> 
#> p-value adjustment: bonferroni 
#> Upper diagonal: estimates of the difference
#> Lower diagonal: p-value for H0: difference = 0
#> 
#> AUC 
#>            svmLinear2 knn   
#> svmLinear2            0.0103
#> knn        0.7606           
#> 

# \donttest{
# Regression: rank models by RMSE (lower is better)
data(DurumWheatDHEWC)
reg <- modelingSummary(data = DurumWheatDHEWC, y = "DHE",
                       methods = c("knn", "rf"),
                       number = 5, repeats = 1)
#> Training model: knn
#> Refined Training with optimized grid...
#> Training model: rf
#> Refined Training with optimized grid...
reg$Ranking
#>   Rank Method CV_Mean  CV_SD Test_RMSE Test_Rsquared Test_MAE
#> 1    1    knn  4.4794 0.7874    4.3604        0.3851   3.3249
#> 2    2     rf  4.6056 0.4076    4.5625        0.3628   3.6647
# }
```
