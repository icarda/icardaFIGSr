# Automated Data Splitting, Tuning, and Model Training

A high-level wrapper for the `caret` framework that automates data
partitioning, two-stage hyperparameter tuning (coarse and refined), and
comprehensive model evaluation for both classification and regression.

## Usage

``` r
tuneTrain(
  data,
  y,
  p = 0.7,
  method = "knn",
  parallelComputing = FALSE,
  length = 10,
  control = "repeatedcv",
  number = 10,
  repeats = 10,
  process = c("center", "scale"),
  summary = multiClassSummary,
  positive = NULL,
  imbalanceMethod = NULL,
  metric = NULL,
  seed = 1234,
  ...
)
```

## Arguments

- data:

  A `data.frame` containing the target variable and predictors.

- y:

  Character. The name of the target variable column in `data`.

- p:

  Numeric. Proportion of data used for training (0 \< p \< 1). Default:
  0.7.

- method:

  Character. The model type (e.g., "knn", "rf", "nnet"). Use
  `names(caret::getModelInfo())` for available options.

- parallelComputing:

  Logical. If `TRUE`, uses `doParallel` for multi-core processing.
  Default: `FALSE`.

- length:

  Integer. Initial number of tuning parameter combinations. Default: 10.

- control:

  Character. Resampling method (e.g., "cv", "repeatedcv"). Default:
  "repeatedcv".

- number:

  Integer. Number of folds or resampling iterations. Default: 10.

- repeats:

  Integer. Number of repeats for k-fold cross-validation. Default: 10.

- process:

  Character vector. Pre-processing steps (e.g., "center", "scale").
  Default: `c("center", "scale")`.

- summary:

  Function. Performance metric computation. Default:
  `multiClassSummary`.

- positive:

  Character. The positive class used for the ROC curve and AUC
  (One-vs-Rest for a multiclass target). For a binary target, defaults
  to the first class. Default: `NULL`.

- imbalanceMethod:

  Character. Subsampling method for imbalanced classes (classification
  only), applied by `caret` to the training data within each resampling
  fold and before fitting the final model; the validation folds and the
  test set are never subsampled, so their results are not biased. One of
  `"up"` (randomly duplicate observations of the smaller classes),
  `"down"` (randomly drop observations of the larger classes), `"smote"`
  (synthetic observations of the smaller classes; needs the themis
  package) or `"rose"` (synthetic observations; needs the ROSE package,
  binary targets only). Default: `NULL` (no subsampling).

- metric:

  Character. The cross-validation metric used to choose the tuning
  parameters, in both the coarse and the refined search. For
  classification: `"Accuracy"`, `"Kappa"`, `"BalancedAccuracy"` or
  `"AUC"`; for regression: `"RMSE"`, `"Rsquared"` or `"MAE"`. Other
  metrics computed by `summary` can be given with their `caret` name
  (e.g. `"logLoss"`, `"prAUC"`). `RMSE`, `MAE` and `logLoss` are
  minimized, all others maximized. Default: `NULL`, i.e. `"Accuracy"`
  for classification and `"RMSE"` for regression (the `caret` defaults).
  `"AUC"` is recommended when the predicted probabilities are used to
  rank accessions, and `"BalancedAccuracy"` or `"Kappa"` when the
  classes are imbalanced. See 'Details'.

- seed:

  Integer. Random seed used for the train/test split and the resampling
  folds. Models trained with the same `data`, `y`, `p`, `control`,
  `number`, `repeats` and `seed` share the same split and folds, so
  their resampling results can be compared directly. Default: 1234.

- ...:

  Additional arguments passed to
  [`trainControl`](https://rdrr.io/pkg/caret/man/trainControl.html) and
  [`train`](https://rdrr.io/pkg/caret/man/train.html).

## Value

A `list` containing:

- `Tuning`: Model from the first, coarse search, over `length` candidate
  values of each tuning parameter.

- `Training`: Final model. For KNN, RF, SVM (`svmLinear2`) and NNET, it
  is refined with a grid search centered on the best parameters of
  `Tuning`; for other methods, it is the same model as `Tuning`. All the
  test-set results below (`Predictions`, `ModelQuality`, ROC/AUC, ...)
  and `VariableImportance` come from this model, which is the one to
  pass to
  [`makePrediction`](https://icarda.github.io/icardaFIGSr/reference/makePrediction.md).

- `ModelQuality`: Confusion Matrix on the test set, with `positive` as
  the positive class (Classification).

- `QualityMetrics`: RMSE, R-squared and MAE on the test set
  (Regression).

- `VariableImportance`: A plot of relative feature importance.

- `Predictions`: Predicted values for the test set.

- `ClassProbabilitiesPlot`: Distribution of the predicted class
  probabilities on the test set (Classification), as in
  [`makePrediction`](https://icarda.github.io/icardaFIGSr/reference/makePrediction.md).

- `AUC`, `ROC_Curves`: One-vs-Rest AUC values and ROC curves on the test
  set (Classification): for `positive` against all other classes when it
  is given, or the first class when the target is binary; otherwise one
  curve per class.

- `AUC_HandTill`: Overall multiclass AUC of Hand & Till (2001) on the
  test set, the mean of the pairwise class AUCs; equals the usual AUC
  for a binary target (Classification).

- `Residuals vs. Predicted Plot`: Residual analysis (Regression).

- `Predicted vs. Actual Plot`: Actual vs Predicted values (Regression).

- `Training Data` / `Test Data`: The partitioned datasets.

## Details

The function automatically detects the task type:

- If `y` is a **factor**, classification is performed with class
  probability estimation.

- If `y` is **numeric**, regression is performed.

A two-stage tuning process is used for specific methods (KNN, RF, SVM,
NNET) where an initial coarse search (returned as `Tuning`) is followed
by a refined grid search centered on the best initial parameters
(returned as `Training`). Both stages use the same training set and
resampling folds.

The tuning parameters are chosen on `metric`. Accuracy, the default for
classification, only checks whether the predicted class is right at a
probability threshold of 0.5: it can be misleading with imbalanced
classes, and ignores how well the predicted probabilities rank the
observations. For classification, `metric` must be computed by
`summary`: `"AUC"` and `"BalancedAccuracy"` need
[`caret::multiClassSummary`](https://rdrr.io/pkg/caret/man/postResample.html)
(the default) or
[`caret::twoClassSummary`](https://rdrr.io/pkg/caret/man/postResample.html).

## See also

[`trainControl`](https://rdrr.io/pkg/caret/man/trainControl.html),
[`train`](https://rdrr.io/pkg/caret/man/train.html),
[`predict.train`](https://rdrr.io/pkg/caret/man/predict.train.html)

## Author

Chafik Analy, Khadija Aziz, Zakaria Kehel, Bancy Ngatia, Khadija Aouzal

## Examples

``` r
# Loading test datasets
data(septoriaDurumWC)

## Binary classification of ST_S with balanced data
## (small number of folds, repeats and tuning values to run quickly)
knn.ST_S <- tuneTrain(data = as.data.frame(septoriaDurumWC),
                      y = 'ST_S',
                      method = 'knn',
                      number = 3, repeats = 1, length = 3,
                      positive = 'R')
#> Refined Training with optimized grid...
knn.ST_S$ModelQuality
#> Confusion Matrix and Statistics
#> 
#>           Reference
#> Prediction  R  S
#>          R 20 10
#>          S 11 18
#>                                           
#>                Accuracy : 0.6441          
#>                  95% CI : (0.5087, 0.7645)
#>     No Information Rate : 0.5254          
#>     P-Value [Acc > NIR] : 0.04424         
#>                                           
#>                   Kappa : 0.2875          
#>                                           
#>  Mcnemar's Test P-Value : 1.00000         
#>                                           
#>             Sensitivity : 0.6452          
#>             Specificity : 0.6429          
#>          Pos Pred Value : 0.6667          
#>          Neg Pred Value : 0.6207          
#>              Prevalence : 0.5254          
#>          Detection Rate : 0.3390          
#>    Detection Prevalence : 0.5085          
#>       Balanced Accuracy : 0.6440          
#>                                           
#>        'Positive' Class : R               
#>                                           

# \donttest{
data(DurumWheatDHEWC)
data(BarleyRNOWC)

## Binary classification of RNO with imbalanced data
knn.RNO <- tuneTrain(data = BarleyRNOWC,
                     y = 'RNO',
                     method = 'knn',
                     summary = caret::multiClassSummary,
                     process = c("scale", "center"),
                     imbalanceMethod = "up",
                     number = 5, repeats = 1)
#> Positive class not defined. Defaulting to the first class: '1'.
#> Refined Training with optimized grid...

## Regression of DHE
if (requireNamespace("e1071", quietly = TRUE)) {
  svm.DHE <- tuneTrain(data = DurumWheatDHEWC,
                       y = 'DHE',
                       method = 'svmLinear2',
                       summary = caret::defaultSummary,
                       number = 5, repeats = 1)
}
#> Refined Training with optimized grid...
# }
```
