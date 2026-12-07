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

  Character. The positive class for binary classification. Default:
  `NULL`.

- imbalanceMethod:

  **\[experimental\]** Character. Subsampling method ("up" or "down").
  Default: `NULL`.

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

\#' @return A `list` containing:

- `Tuning`: Initial model tuning results.

- `Training`: Final model trained on optimized parameters.

- `ModelQuality`: Confusion Matrix (Classification) or Residual Metrics
  (Regression).

- `VariableImportance`: A plot of relative feature importance.

- `Predictions`: Predicted values for the test set.

- `ROC_Plot`: ROC plots (Classification).

- `Residuals vs. Predicted Plot`: Residual analysis (Regression).

- `Predicted vs. Actual Plot`: Actual vs Predicted values (Regression).

- `Training Data` / `Test Data`: The partitioned datasets.

## Details

The function automatically detects the task type:

- If `y` is a **factor**, classification is performed with class
  probability estimation.

- If `y` is **numeric**, regression is performed.

A two-stage tuning process is used for specific methods (KNN, RF, SVM,
NNET) where an initial coarse search is followed by a refined grid
search centered on the best initial parameters. '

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
#> Positive class not defined. Defaulting to the first alphabetical class: '1'.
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
