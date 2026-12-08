# Predictive modeling workflow: tuneTrain, modelingSummary and makePrediction

## 1. Overview

In FIGS, a model learns the relationship between the environment of the
collecting sites of evaluated accessions and a trait, and is then used
to identify the most promising accessions among those not yet evaluated.
`icardaFIGSr` covers this in three steps:

                 data (evaluated accessions)
                             |
                             v
       tuneTrain()          train and tune one model
                             |
                             v
       modelingSummary()    compare several methods, choose the best one
                             |
                             v
       makePrediction()     evaluate it on the test set,
                            then predict new unseen values (unevaluated accessions)

- **[`tuneTrain()`](https://icarda.github.io/icardaFIGSr/reference/tuneTrain.md)**
  splits the data into a training set and a test set, tunes the model
  hyperparameters with cross-validation on the training set, and reports
  the model performance on the test set.
- **[`modelingSummary()`](https://icarda.github.io/icardaFIGSr/reference/modelingSummary.md)**
  runs
  [`tuneTrain()`](https://icarda.github.io/icardaFIGSr/reference/tuneTrain.md)
  for several methods on the same split and the same cross-validation
  folds, and ranks them.
- **[`makePrediction()`](https://icarda.github.io/icardaFIGSr/reference/makePrediction.md)**
  applies the chosen model to new data: in *evaluation mode* when the
  observed values are known (e.g. the test set), in *prediction mode*
  otherwise (unseen observations).

A key rule: **the model is chosen on the cross-validation results, and
evaluated once on the test set**. The test set is never used to train or
choose the model, so its results are an unbiased estimate of the
performance on unseen values.

Section 2 walks through the whole workflow on a binary classification
task. Section 3 shows what changes for multiclass classification and
regression.

To keep this vignette quick to build, models are tuned with 5-fold
cross-validation repeated twice (`number = 5, repeats = 2`) and 5
candidate values per hyperparameter (`length = 5`). For real analyses,
the defaults (10-fold cross-validation repeated 10 times, 10 candidate
values) give more stable results.

``` r
library(icardaFIGSr)
```

## 2. The workflow: binary classification

The `septoriaDurumWC` dataset contains durum wheat accessions evaluated
for Septoria tritici blotch (`ST_S`: `R` = resistant, `S` =
susceptible), with climatic variables of their collecting sites (monthly
minimum and maximum temperature and precipitation, and bioclimatic
variables). The aim is to identify the accessions most likely to be
resistant.

``` r
data("septoriaDurumWC")
table(septoriaDurumWC$ST_S)
#> 
#>   R   S 
#> 106  94
```

### 2.1 Train and tune a model: `tuneTrain()`

`y` is a factor, so
[`tuneTrain()`](https://icarda.github.io/icardaFIGSr/reference/tuneTrain.md)
performs a classification. `positive = "R"` sets the class of interest,
used for the confusion matrix and the ROC curve. `metric = "AUC"`
chooses the hyperparameters that best rank the accessions by their
probability of being resistant, which is how the model is used in FIGS;
the default, `"Accuracy"`, only checks whether the predicted class is
right.

``` r
knn.ST_S <- tuneTrain(data = septoriaDurumWC,
                      y = "ST_S",
                      method = "knn",
                      positive = "R",
                      metric = "AUC",
                      number = 5, repeats = 2, length = 5)
```

The model performance on the test set:

``` r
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
knn.ST_S$AUC
#> $`R vs Rest`
#> [1] 0.6659
```

``` r
knn.ST_S$ROC_Curves
#> $`R vs Rest`
```

![ROC curve of the KNN model on the test
set](ML_Workflows_files/figure-html/unnamed-chunk-6-1.png)

ROC curve of the KNN model on the test set

The climatic variables that contribute most to the model:

``` r
knn.ST_S$VariableImportance
```

![Variable importance of the KNN
model](ML_Workflows_files/figure-html/unnamed-chunk-7-1.png)

Variable importance of the KNN model

Tuning is done in two stages: a coarse search over `length` candidate
values (returned as `Tuning`), then, for KNN, random forest, SVM and
neural networks, a refined search around the best value (returned as
`Training`). `Training` is the final model: all the results above come
from it.

``` r
knn.ST_S$Tuning$bestTune
#>   k
#> 1 5
knn.ST_S$Training$bestTune
#>   k
#> 2 4
```

### 2.2 Compare methods: `modelingSummary()`

[`modelingSummary()`](https://icarda.github.io/icardaFIGSr/reference/modelingSummary.md)
trains several methods with
[`tuneTrain()`](https://icarda.github.io/icardaFIGSr/reference/tuneTrain.md)
and ranks them on the cross-validation results of `metric`, which is
also used to tune each model. All models share the same training/test
split and the same cross-validation folds, so they are compared fold by
fold. With the same settings and seed, its KNN model is the same as
`knn.ST_S`.

``` r
models.ST_S <- modelingSummary(data = septoriaDurumWC,
                               y = "ST_S",
                               methods = c("knn", "rf", "svmLinear2"),
                               metric = "AUC",
                               positive = "R",
                               number = 5, repeats = 2, length = 5)
models.ST_S$Ranking
#>   Rank     Method CV_Mean  CV_SD Test_Accuracy Test_Kappa Test_BalancedAccuracy
#> 1    1         rf  0.6952 0.0949        0.6441     0.2851                0.6423
#> 2    2        knn  0.6691 0.0804        0.6441     0.2875                0.6440
#> 3    3 svmLinear2  0.6373 0.0860        0.7119     0.4232                0.7120
#>   Test_AUC
#> 1   0.6521
#> 2   0.6659
#> 3   0.6866
```

`CV_Mean` and `CV_SD` are the mean and standard deviation of the AUC
across the cross-validation folds, used for the ranking. The test-set
metrics (`Test_` columns) are given for information only.

``` r
models.ST_S$RankingPlot
```

![AUC of each model across the cross-validation
folds](ML_Workflows_files/figure-html/unnamed-chunk-10-1.png)

AUC of each model across the cross-validation folds

The paired comparison tests whether the differences in AUC between
models are significant (estimates above the diagonal, adjusted p-values
below it). When they are not, the models perform similarly, and the
simpler or faster one can be preferred.

``` r
summary(models.ST_S$CVDifferences)
#> 
#> Call:
#> summary.diff.resamples(object = models.ST_S$CVDifferences)
#> 
#> p-value adjustment: bonferroni 
#> Upper diagonal: estimates of the difference
#> Lower diagonal: p-value for H0: difference = 0
#> 
#> AUC 
#>            rf     knn     svmLinear2
#> rf                0.02612 0.05799   
#> knn        0.3376         0.03187   
#> svmLinear2 0.1867 0.7336
```

Each element of `Models` is a complete
[`tuneTrain()`](https://icarda.github.io/icardaFIGSr/reference/tuneTrain.md)
result. We keep the best-ranked one, **rf**:

``` r
best <- models.ST_S$Models[[models.ST_S$BestMethod]]
```

### 2.3 Evaluate the chosen model: `makePrediction()`, evaluation mode

The test set contains the observed scores, so
[`makePrediction()`](https://icarda.github.io/icardaFIGSr/reference/makePrediction.md)
compares the predictions with them and, with `auc = TRUE`, returns the
ROC curve and AUC.

``` r
best.eval <- makePrediction(newdata = best$`Test Data`,
                            y = "ST_S",
                            model = best$Training,
                            positive = "R",
                            auc = TRUE)

table(Predicted = best.eval$Predictions, Observed = best$`Test Data`$ST_S)
#>          Observed
#> Predicted  R  S
#>         R 21 11
#>         S 10 17
best.eval$AUC
#> $`R vs Rest`
#> [1] 0.6521
```

``` r
best.eval$ClassProbabilitiesPlot
```

![Predicted probabilities of each class on the test
set](ML_Workflows_files/figure-html/unnamed-chunk-14-1.png)

Predicted probabilities of each class on the test set

### 2.4 Predict scores for unevaluated accessions: `makePrediction()`, prediction mode

For accessions that have not been evaluated, `y` is not given (or is not
a column of `newdata`). Here the test set accessions, without their
scores, play the role of new accessions.
[`makePrediction()`](https://icarda.github.io/icardaFIGSr/reference/makePrediction.md)
checks that all the predictors used by the model are in `newdata`.

``` r
new_accessions <- best$`Test Data`
new_accessions$ST_S <- NULL

best.new <- makePrediction(newdata = new_accessions, model = best$Training)
table(best.new$Predictions)
#> 
#>  R  S 
#> 32 27
```

The class probabilities rank the accessions, from the most to the least
likely to be resistant: the top of the list is the FIGS subset to
evaluate first.

``` r
ranked <- cbind(new_accessions, best.new$ClassProbabilities)
head(ranked[order(ranked$R, decreasing = TRUE), c("R", "S")], 10)
#>         R     S
#> 65  0.962 0.038
#> 162 0.932 0.068
#> 163 0.928 0.072
#> 83  0.916 0.084
#> 136 0.910 0.090
#> 177 0.906 0.094
#> 98  0.874 0.126
#> 102 0.866 0.134
#> 32  0.862 0.138
#> 137 0.856 0.144
```

## 3. Other tasks

The workflow is the same for other tasks; only the target variable and
the evaluation metrics change. The `DurumWheatDHEWC` dataset contains
the days to heading (`DHE`) of durum wheat accessions, with the climatic
variables of their collecting sites.

``` r
data("DurumWheatDHEWC")
summary(DurumWheatDHEWC$DHE)
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>   164.0   169.0   174.0   173.4   178.0   188.0
```

### 3.1 Multiclass classification

The days to heading are grouped into three classes: `1` (early, 172 days
or less), `2` (intermediate, 173 to 180 days) and `3` (late, more than
180 days). `DHE` itself is removed from the predictors, since the
classes are derived from it.

``` r
dhe_class <- as.data.frame(DurumWheatDHEWC)
dhe_class$DHE_class <- cut(dhe_class$DHE, breaks = c(-Inf, 172, 180, Inf),
                           labels = c("1", "2", "3"))
dhe_class$DHE <- NULL
table(dhe_class$DHE_class)
#> 
#>  1  2  3 
#> 96 87 10
```

The late class is rare: `imbalanceMethod = "up"` upsamples it in the
training folds, so the model does not ignore it, and
`metric = "BalancedAccuracy"` tunes the model on the mean balanced
accuracy across classes, which, unlike accuracy, is not dominated by the
frequent classes.

``` r
rf.DHE_class <- tuneTrain(data = dhe_class,
                          y = "DHE_class",
                          method = "rf",
                          imbalanceMethod = "up",
                          metric = "BalancedAccuracy",
                          number = 5, repeats = 2, length = 5)
rf.DHE_class$ModelQuality$table
#>           Reference
#> Prediction  1  2  3
#>          1 20  7  1
#>          2  8 16  2
#>          3  0  3  0
rf.DHE_class$ModelQuality$byClass[, "Balanced Accuracy"]
#>  Class: 1  Class: 2  Class: 3 
#> 0.7192118 0.6464020 0.4722222
```

Without `positive`,
[`makePrediction()`](https://icarda.github.io/icardaFIGSr/reference/makePrediction.md)
computes a One-vs-Rest ROC curve and AUC for every class, and the
overall multiclass AUC of Hand & Till (2001), which is not affected by
class imbalance.

``` r
rf.eval <- makePrediction(newdata = rf.DHE_class$`Test Data`,
                          y = "DHE_class",
                          model = rf.DHE_class$Training,
                          auc = TRUE)
rf.eval$AUC
#> $`1 vs Rest`
#> [1] 0.7512
#> 
#> $`2 vs Rest`
#> [1] 0.6284
#> 
#> $`3 vs Rest`
#> [1] 0.7377
rf.eval$AUC_HandTill
#> [1] 0.6811
```

``` r
rf.eval$ROC_Curves[["3 vs Rest"]]
```

![One-vs-Rest ROC curve of the late class on the test
set](ML_Workflows_files/figure-html/unnamed-chunk-21-1.png)

One-vs-Rest ROC curve of the late class on the test set

### 3.2 Regression

`DHE` is numeric, so
[`tuneTrain()`](https://icarda.github.io/icardaFIGSr/reference/tuneTrain.md)
and
[`modelingSummary()`](https://icarda.github.io/icardaFIGSr/reference/modelingSummary.md)
perform a regression. Models are ranked on `RMSE` (lower is better);
`Rsquared` and `MAE` can be used as well.

``` r
dhe <- as.data.frame(DurumWheatDHEWC)

models.DHE <- modelingSummary(data = dhe,
                              y = "DHE",
                              methods = c("knn", "svmLinear2"),
                              metric = "RMSE",
                              number = 5, repeats = 2, length = 5)
models.DHE$Ranking
#>   Rank     Method CV_Mean  CV_SD Test_RMSE Test_Rsquared Test_MAE
#> 1    1        knn  4.4430 0.5975    4.2646        0.4300   3.2386
#> 2    2 svmLinear2  4.5255 0.6078    4.1182        0.4499   3.2874

best.DHE <- models.DHE$Models[[models.DHE$BestMethod]]
```

On the test set,
[`tuneTrain()`](https://icarda.github.io/icardaFIGSr/reference/tuneTrain.md)
returns the RMSE, R² and MAE, and a plot of the predicted against the
observed values.

``` r
best.DHE$QualityMetrics
#>     RMSE Rsquared      MAE 
#> 4.264626 0.429993 3.238636
best.DHE$`Predicted vs. Actual Plot`
```

![Predicted vs observed days to heading on the test
set](ML_Workflows_files/figure-html/unnamed-chunk-23-1.png)

Predicted vs observed days to heading on the test set

In evaluation mode,
[`makePrediction()`](https://icarda.github.io/icardaFIGSr/reference/makePrediction.md)
returns the residuals plot; in prediction mode, the predicted values
only.

``` r
dhe.eval <- makePrediction(newdata = best.DHE$`Test Data`, y = "DHE",
                           model = best.DHE$Training)
dhe.eval$ResidualsVsPredictedPlot
```

![Residuals vs predicted days to heading on the test
set](ML_Workflows_files/figure-html/unnamed-chunk-24-1.png)

Residuals vs predicted days to heading on the test set

``` r

new_dhe <- best.DHE$`Test Data`
new_dhe$DHE <- NULL
head(makePrediction(newdata = new_dhe, model = best.DHE$Training)$Predictions)
#> [1] 178.4 178.0 176.8 178.0 171.5 170.2
```

## 4. Practical tips

- **Speed vs stability**: `number`, `repeats` and `length` control the
  number of models fitted. Small values are fine to explore; the
  defaults give more stable estimates. `parallelComputing = TRUE` uses
  several cores.
- **Metric**: `metric` sets the criterion used to tune (and, in
  [`modelingSummary()`](https://icarda.github.io/icardaFIGSr/reference/modelingSummary.md),
  to rank) the models. `"AUC"` suits ranking accessions by probability;
  `"BalancedAccuracy"` or `"Kappa"` suit imbalanced classes; `"RMSE"`,
  `"MAE"` or `"Rsquared"` are used for regression.
- **Methods**: any `caret` method can be used
  (`names(caret::getModelInfo())`);
  [`modelingSummary()`](https://icarda.github.io/icardaFIGSr/reference/modelingSummary.md)
  skips the methods whose packages are not installed, with a warning.
- **Reproducibility**: the `seed` argument (default `1234`) fixes the
  split and the folds. Models trained with the same data, settings and
  seed can be compared directly.
