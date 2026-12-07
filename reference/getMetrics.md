# Performance Measures for classification tasks

**\[deprecated\]**

`getMetrics()` is deprecated: the confusion matrix and performance
measures of a model are returned by
[`tuneTrain()`](https://icarda.github.io/icardaFIGSr/reference/tuneTrain.md)
(`ModelQuality`), and models are compared with
[`modelingSummary()`](https://icarda.github.io/icardaFIGSr/reference/modelingSummary.md).

This function allows to obtain performance measures from Confusion
Matrix, it returns a data frame containing performance measures from the
confusion matrix given by the `caret` package.

## Usage

``` r
getMetrics(y, yhat, classtype)
```

## Arguments

- y:

  expression. The class variable.

- yhat:

  expression. The vector of predicted values.

- classtype:

  character or numeric. The number of levels in `y`.

## Value

Outputs an object with performance measures calculated from the
confusion matrix given by the `caret` package. A data frame is the
resulting output with the first column giving the name of the
performance measure, and the second column giving the corresponding
value.

## Details

`getMetrics` works with target variables that have two, three, four, six
or eight classes.

The function relies on the `caret` package to obtain the confusion
matrix from which performance measures are extracted. It can be run for
several algorithms, and the results combined into one data frame for
easier comparison (see section 'Examples').

Predictions have to be obtained beforehand and used as input for `yhat`.
The `predict.train` function in `caret` should be run without argument
`type` when obtaining the predictions.

## See also

[`confusionMatrix`](https://rdrr.io/pkg/caret/man/confusionMatrix.html)

## Author

Zakaria Kehel, Bancy Ngatia, Khadija Aziz, Chafik Analy

## Examples

``` r
# Split data and train a quick KNN model
data(septoriaDurumWC)
set.seed(1234)
idx <- caret::createDataPartition(septoriaDurumWC$ST_S, p = 0.7, list = FALSE)
data.train <- as.data.frame(septoriaDurumWC[idx, ])
data.test <- as.data.frame(septoriaDurumWC[-idx, ])

knn.mod <- caret::train(ST_S ~ ., data = data.train, method = "knn",
                        trControl = caret::trainControl(method = "cv", number = 3))
#> Loading required package: ggplot2
#> Loading required package: lattice

# Get performance measures from the predictions
pred.knn <- predict(knn.mod, newdata = data.test)
metrics.knn <- getMetrics(y = data.test$ST_S, yhat = pred.knn, classtype = 2)
#> Warning: `getMetrics()` was deprecated in icardaFIGSr 2.0.0.
#> ℹ Please use `tuneTrain()` instead.
#> ℹ Performance measures are returned by `tuneTrain()` in `ModelQuality`; use
#>   `modelingSummary()` to compare several models.
metrics.knn
#> $Metrics
#>                            Metrics
#> Accuracy                     0.644
#> 95% CI              (0.509, 0.764)
#> No Information Rate          0.525
#> P-Value [Acc > NIR]      0.0442402
#> Kappa                        0.288
#> Sensitivity                  0.645
#> Specificity                  0.643
#> 
#> $CM
#>    R  S
#> R 20 10
#> S 11 18
#> 
```
