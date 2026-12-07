# Predictive Modeling using tuneTrain()

### Binary classification: balanced data

`septoriaDurumWC` dataset is used to illustrate the binary
classification of balanced data. This dataset includes monthly data for
3 climatic variables (tmin, tmax and precipitation), 19 bioclimatic
variables and evaluation of durum wheat accessions for Septoria Tritici.

The response to Septoria Tritici is labeled as `R` for `Resistant` and
`S` for `Susceptible`.

- **R (Resistant):** represents samples/observations that are resistant
  to Septoria. This level indicates the wheat genotypes or environmental
  conditions where Septoria’s impact is minimal or absent.
- **S (Susceptible):** represents samples/observations that are
  susceptible to Septoria. This level indicates the wheat genotypes or
  environmental conditions where Septoria’s impact is significant.

``` r
library(icardaFIGSr)
library(dplyr)
library(pROC)
library(caret)

# Load data sample
data("septoriaDurumWC")

# Check data is balanced
septoriaDurumWC |>
  count(ST_S)
#> # A tibble: 2 × 2
#>   ST_S      n
#>   <fct> <int>
#> 1 R       106
#> 2 S        94

## Run binary classification of ST_S with balanced data
knn.ST_S <- tuneTrain(data = as.data.frame(septoriaDurumWC),
                      y =  'ST_S',
                      method = 'knn', # using knn algorithm
                      summary = multiClassSummary, # Important for classification tasks
                      repeats = 3)
```

Let’s explore the results..

``` r
# Plot class probabilities
knn.ST_S$ProbabilitiesPlot
```

![Class Probabilities for ST_S using
KNN](ML_Workflows_files/figure-html/unnamed-chunk-3-1.png)

Class Probabilities for ST_S using KNN

``` r
# ROC plot
knn.ST_S$ROC_Plot
```

![Roc Plot for ST_S using
KNN](ML_Workflows_files/figure-html/unnamed-chunk-4-1.png)

Roc Plot for ST_S using KNN

``` r
# Variable importance
knn.ST_S$VariableImportance
```

![Variable Importance for ST_S using
KNN](ML_Workflows_files/figure-html/unnamed-chunk-5-1.png)

Variable Importance for ST_S using KNN

``` r
# Model quality
knn.ST_S$ModelQuality
#> Confusion Matrix and Statistics
#> 
#>           Reference
#> Prediction  R  S
#>          R 21  7
#>          S 10 21
#>                                           
#>                Accuracy : 0.7119          
#>                  95% CI : (0.5792, 0.8224)
#>     No Information Rate : 0.5254          
#>     P-Value [Acc > NIR] : 0.002722        
#>                                           
#>                   Kappa : 0.4252          
#>                                           
#>  Mcnemar's Test P-Value : 0.627626        
#>                                           
#>             Sensitivity : 0.6774          
#>             Specificity : 0.7500          
#>          Pos Pred Value : 0.7500          
#>          Neg Pred Value : 0.6774          
#>              Prevalence : 0.5254          
#>          Detection Rate : 0.3559          
#>    Detection Prevalence : 0.4746          
#>       Balanced Accuracy : 0.7137          
#>                                           
#>        'Positive' Class : R               
#> 

# Training object
knn.ST_S$Training
#> k-Nearest Neighbors 
#> 
#> 141 samples
#>  55 predictor
#>   2 classes: 'R', 'S' 
#> 
#> Pre-processing: centered (55), scaled (55) 
#> Resampling: Cross-Validated (10 fold, repeated 3 times) 
#> Summary of sample sizes: 126, 127, 127, 127, 127, 128, ... 
#> Resampling results across tuning parameters:
#> 
#>   k  logLoss   AUC        prAUC      Accuracy   Kappa      F1       
#>   3  5.578817  0.6519487  0.6852779  0.6233089  0.2428749  0.6302828
#>   4  3.240550  0.6541312  0.6809749  0.6160928  0.2324486  0.6116665
#>   5  2.520929  0.6518211  0.6703715  0.6304029  0.2662652  0.6090447
#>   6  1.730480  0.6350765  0.6556762  0.6063858  0.2179131  0.5832534
#>   7  1.346676  0.6298753  0.6486829  0.6229182  0.2531358  0.5959531
#>   Sensitivity  Specificity  Pos_Pred_Value  Neg_Pred_Value  Precision
#>   0.6184524    0.6261905    0.6706421       0.6007335       0.6706421
#>   0.5732143    0.6626984    0.6781806       0.5702201       0.6781806
#>   0.5505952    0.7206349    0.6981349       0.5886051       0.6981349
#>   0.5321429    0.6896825    0.6653704       0.5669108       0.6653704
#>   0.5333333    0.7253968    0.6976190       0.5808598       0.6976190
#>   Recall     Detection_Rate  Balanced_Accuracy
#>   0.6184524  0.3294872       0.6223214        
#>   0.5732143  0.3057875       0.6179563        
#>   0.5505952  0.2937241       0.6356151        
#>   0.5321429  0.2840171       0.6109127        
#>   0.5333333  0.2843346       0.6293651        
#> 
#> Accuracy was used to select the optimal model using the largest value.
#> The final value used for the model was k = 5.

# Tuning object
knn.ST_S$Tuning
#> k-Nearest Neighbors 
#> 
#> 141 samples
#>  55 predictor
#>   2 classes: 'R', 'S' 
#> 
#> Pre-processing: centered (55), scaled (55) 
#> Resampling: Cross-Validated (10 fold, repeated 3 times) 
#> Summary of sample sizes: 126, 127, 127, 127, 127, 128, ... 
#> Resampling results across tuning parameters:
#> 
#>   k   logLoss    AUC        prAUC      Accuracy   Kappa      F1       
#>    5  2.5209294  0.6518211  0.6703715  0.6327839  0.2710271  0.6098994
#>    7  1.3466764  0.6298753  0.6486829  0.6229182  0.2531358  0.5959531
#>    9  1.2784133  0.6040675  0.6266710  0.6038462  0.2169613  0.5745126
#>   11  0.9451790  0.6134921  0.6321459  0.6074481  0.2257342  0.5678823
#>   13  0.7705769  0.6250283  0.6371485  0.6101709  0.2291272  0.5794418
#>   15  0.6790751  0.6372732  0.6474107  0.6205372  0.2514703  0.5862406
#>   17  0.6788754  0.6214215  0.6341831  0.5947985  0.1993237  0.5589354
#>   19  0.6737221  0.6161139  0.6328890  0.6077900  0.2273115  0.5640419
#>   21  0.6677000  0.6218041  0.6441636  0.5960440  0.2038360  0.5587186
#>   23  0.6673214  0.6153628  0.6424293  0.5839316  0.1792798  0.5474596
#>   Sensitivity  Specificity  Pos_Pred_Value  Neg_Pred_Value  Precision
#>   0.5505952    0.7253968    0.7003571       0.5909199       0.7003571
#>   0.5333333    0.7253968    0.6976190       0.5808598       0.6976190
#>   0.5101190    0.7126984    0.6792063       0.5600529       0.6792063
#>   0.5065476    0.7253968    0.6964093       0.5724076       0.6964093
#>   0.5238095    0.7103175    0.6808141       0.5758261       0.6808141
#>   0.5255952    0.7325397    0.7050204       0.5865801       0.7050204
#>   0.4988095    0.7047619    0.6713095       0.5568074       0.6713095
#>   0.4892857    0.7444444    0.6976118       0.5589983       0.6976118
#>   0.4988095    0.7103175    0.6719444       0.5555902       0.6719444
#>   0.4952381    0.6888889    0.6536376       0.5484955       0.6536376
#>   Recall     Detection_Rate  Balanced_Accuracy
#>   0.5505952  0.2937241       0.6379960        
#>   0.5333333  0.2843346       0.6293651        
#>   0.5101190  0.2720879       0.6114087        
#>   0.5065476  0.2698413       0.6159722        
#>   0.5238095  0.2792308       0.6170635        
#>   0.5255952  0.2795726       0.6290675        
#>   0.4988095  0.2657631       0.6017857        
#>   0.4892857  0.2606593       0.6168651        
#>   0.4988095  0.2651038       0.6045635        
#>   0.4952381  0.2632234       0.5920635        
#> 
#> Accuracy was used to select the optimal model using the largest value.
#> The final value used for the model was k = 5.
```

> *Note the difference between Model Training and Tuning objects at the
> end of the output. The final hyperparameter value is different (6 vs
> 7).*

``` r
# You can also access the training and testing datasets from the resulted list
knn.ST_S$`Training Data`
knn.ST_S$`Test Data` 
```

### Binary classification: imbalanced data

`BarleyRNOWC` dataset is used to illustrate the binary classification of
imbalanced data, with the purpose of modeling the response
classification of barley Kernel row number type to climate variables.

The response variable RNO categorizes barley into the following levels:

- **1 (Six-rowed):** represents barley genotypes with six distinct rows
  of kernels on the spike.
- **2 (Two-rowed):** represents barley genotypes with two distinct rows
  of kernels on the spike.
- **3 (Two-rowed - rudimentary florets):** represents two-rowed barley
  with underdeveloped or rudimentary florets.
- **4 (Irregular lateral florets):** represents barley genotypes with
  irregularly developed lateral florets on the spike.
- **5 (Irregular: 2 and 6 rows):** represents heterogeneous genotypes
  showing spikes with both two-rowed and six-rowed characteristics.
- **10 (Heterogeneous):** represents a genetically diverse group with
  mixed spike structures.

For this example, we use only the first 2 categories : `six-rowed`
(cl_1) and `two-rowed` (cl_2).

``` r
# Load sample data
data(BarleyRNOWC)

# Count classes for data imbalance check
BarleyRNOWC %>%
  count(RNO)
#>   RNO   n
#> 1   1 170
#> 2   2  30

## Binary classification of RNO
rf.RNO <- tuneTrain(data = BarleyRNOWC,
                      y = 'RNO',
                      method = 'rf',
                      summary = multiClassSummary,
                      imbalanceMethod = "up",
                      process = c("scale", "center"),
                      repeats = 3)

# same outputs of binary classification task
names(rf.RNO)
#> [1] "Tuning"             "Training"           "Training Data"     
#> [4] "Test Data"          "Predictions"        "VariableImportance"
#> [7] "ModelQuality"       "ProbabilitiesPlot"  "ROC_Plot"
```

``` r
## Plot class probabilities
rf.RNO$ProbabilitiesPlot
```

![Class Probabilities for RNO using Random
Forest](ML_Workflows_files/figure-html/unnamed-chunk-8-1.png)

Class Probabilities for RNO using Random Forest

``` r
## ROC plot
rf.RNO$ROC_Plot
```

![Roc Plot for RNO using Random
Forest](ML_Workflows_files/figure-html/unnamed-chunk-9-1.png)

Roc Plot for RNO using Random Forest

``` r
## Variable importance
rf.RNO$VariableImportance
```

![Variable Importance for RNO using Random
Forest](ML_Workflows_files/figure-html/unnamed-chunk-10-1.png)

Variable Importance for RNO using Random Forest

### Regression

`DurumWheatDHEWC` dataset is designed for modeling climate impacts on
the days to heading (DHE) of durum wheat. It contains multiple columns
representing climate variables, which are used as predictors, and a
numeric response variable, DHE, which indicates the number of days
required for durum wheat to reach the heading stage.

``` r
# Load sample data for regression task
data("DurumWheatDHEWC")

## Regression of DHE (days to heading)
svm.DHE <- tuneTrain(data = DurumWheatDHEWC,
                      y =  'DHE',
                      method = 'svmLinear2',
                      summary = defaultSummary,
                      repeats = 3)

# Regression outputs
names(svm.DHE)
#> [1] "Tuning"                       "Training"                    
#> [3] "Training Data"                "Test Data"                   
#> [5] "Predictions"                  "VariableImportance"          
#> [7] "QualityMetrics"               "Residuals vs. Predicted Plot"
#> [9] "Predicted vs. Actual Plot"
```

``` r
svm.DHE$VariableImportance
```

![Variable Importance for
DHE](ML_Workflows_files/figure-html/unnamed-chunk-12-1.png)

Variable Importance for DHE

``` r
svm.DHE$QualityMetrics
#>      RMSE  Rsquared       MAE 
#> 4.1181546 0.4498833 3.2874291
svm.DHE$`Predicted vs. Actual Plot`
```

![Predicted vs Actual
DHE](ML_Workflows_files/figure-html/unnamed-chunk-13-1.png)

Predicted vs Actual DHE

``` r
svm.DHE$`Residuals vs. Predicted Plot`
```

![Residuals vs predicted
DHE](ML_Workflows_files/figure-html/unnamed-chunk-14-1.png)

Residuals vs predicted DHE

### Multiclass classification

In this case, we use the same `DurumWheatDHEWC` dataset to create days
to heading classes variable (DHE_Class) to fit a multiclass model.
DHE_classes are descibed as follows:

- **1 (Early):** Represents samples/observations with early days to
  heading, indicating adaptability to shorter growing seasons or
  favorable early-season conditions.
- **2 (Intermediate):** Represents samples/observations with moderate
  days to heading, indicating typical or average responses under given
  environmental conditions.
- **3 (Late):** Represents samples/observations with late days to
  heading, suggesting adaptability to longer growing seasons or
  late-season conditions.

``` r
# Create DHE Classes from DurumWheatDHEWC dataset
DurumWheatDHEWC$DHE_class <- ifelse(
  DurumWheatDHEWC$DHE <= 172, "1",
  ifelse(DurumWheatDHEWC$DHE <= 180, "2", "3")
 )
 
# Convert to factor 
DurumWheatDHEWC$DHE_class <- factor(DurumWheatDHEWC$DHE_class)
   
# Count classes for data imbalance check
DurumWheatDHEWC %>%
   count(DHE_class)
#>   DHE_class  n
#> 1         1 96
#> 2         2 87
#> 3         3 10
```

``` r
## Run Multiclass Classification
rf.DHE_class <- tuneTrain(data = DurumWheatDHEWC,
                              y =  'DHE_class',
                              method = 'rf',
                              parallelComputing = FALSE,
                              summary = multiClassSummary,
                              imbalanceMethod ="up", # Here we upsample the less represented class (3)
                              repeats = 3)
# List returned objects
names(rf.DHE_class)
#>  [1] "Tuning"             "Training"           "Training Data"     
#>  [4] "Test Data"          "Predictions"        "VariableImportance"
#>  [7] "ModelQuality"       "ProbabilitiesPlot"  "AUC_Values"        
#> [10] "ROC_Plot"
rf.DHE_class$ModelQuality
#> Confusion Matrix and Statistics
#> 
#>           Reference
#> Prediction X1 X2 X3
#>         X1 28  0  0
#>         X2  0 26  1
#>         X3  0  0  2
#> 
#> Overall Statistics
#>                                           
#>                Accuracy : 0.9825          
#>                  95% CI : (0.9061, 0.9996)
#>     No Information Rate : 0.4912          
#>     P-Value [Acc > NIR] : < 2.2e-16       
#>                                           
#>                   Kappa : 0.9676          
#>                                           
#>  Mcnemar's Test P-Value : NA              
#> 
#> Statistics by Class:
#> 
#>                      Class: X1 Class: X2 Class: X3
#> Sensitivity             1.0000    1.0000   0.66667
#> Specificity             1.0000    0.9677   1.00000
#> Pos Pred Value          1.0000    0.9630   1.00000
#> Neg Pred Value          1.0000    1.0000   0.98182
#> Prevalence              0.4912    0.4561   0.05263
#> Detection Rate          0.4912    0.4561   0.03509
#> Detection Prevalence    0.4912    0.4737   0.03509
#> Balanced Accuracy       1.0000    0.9839   0.83333
rf.DHE_class$ProbabilitiesPlot
```

![](ML_Workflows_files/figure-html/unnamed-chunk-16-1.png)

``` r
rf.DHE_class$ROC_Plot
```

![](ML_Workflows_files/figure-html/unnamed-chunk-16-2.png)

## splitData()

``` r

# Subset septoriaDurumWC where column names having 3, ex tmin3, prec13
septoriaDurumWC_subset <- icardaFIGSr::septoriaDurumWC|>
  dplyr::select(ST_S,contains("3"))

# split data
septoriaDurumWC_subset_split <- icardaFIGSr::splitData(septoriaDurumWC,
                        seed = 123, y="ST_S", p=0.7)

# Check results
names(septoriaDurumWC_subset_split)
#> [1] "trainset" "testset"
```

## getMetrics()

``` r

# Call the ST_S knn model fitted in tunTrain function section

data.test <- knn.ST_S$`Test Data`

pred.ST_S <- predict(knn.ST_S$Tuning, newdata = data.test[ , -1])

metrics.knn.ST_S <- getMetrics(y = data.test$ST_S,
                                       yhat = pred.ST_S, classtype = 2)

metrics.knn.ST_S
#> $Metrics
#>                            Metrics
#> Accuracy                     0.712
#> 95% CI              (0.579, 0.822)
#> No Information Rate          0.525
#> P-Value [Acc > NIR]     0.00272201
#> Kappa                        0.425
#> Sensitivity                  0.677
#> Specificity                  0.750
#> 
#> $CM
#>    R  S
#> R 21  7
#> S 10 21
```

## getMetricsPCA()

Please run below code chunk to test
[`getMetricsPCA()`](https://icarda.github.io/icardaFIGSr/reference/getMetricsPCA.md)
on any model rutrned by
[`tuneTrain()`](https://icarda.github.io/icardaFIGSr/reference/tuneTrain.md).

``` r

## Run Binary classification of ST_S with balanced data using random forest
rf.ST_S <- tuneTrain(
                      data = as.data.frame(septoriaDurumWC),
                      y =  'ST_S',
                      method = 'rf', # using rf algorithm
                      summary = multiClassSummary, # Important for classification tasks  
                      parallelComputing = FALSE,
                      repeats = 3,
                      process = c("center","scale"))

# get test data from one of the model to be used for prediction
data.test <- rf.ST_S$`Test Data`

# Obtain predictions from previously run models : knn.ST_S and rf.ST_S
pred.knn.ST_S <- predict(knn.ST_S$Tuning, newdata = data.test[ , -1])
pred.rf.ST_S <- predict(rf.ST_S$Tuning, newdata = data.test[ , -1])

# Get metrics for your model using computed metrics.knn.ST_S
metrics.knn.ST_S <- metrics.knn.ST_S
metrics.rf.ST_S <- icardaFIGSr::getMetrics(y = data.test$ST_S,
                         yhat = pred.rf.ST_S, classtype = 2)

# Indexing for 2-class models to remove extra column with
# names of performance measures
metrics.all <- cbind(metrics.knn.ST_S, metrics.rf.ST_S)
  
## check data structure
metrics.all
#>         metrics.knn.ST_S metrics.rf.ST_S
#> Metrics data.frame,1     data.frame,1   
#> CM      data.frame,2     data.frame,2
```

``` r
metrics.all[1,1]
#> [[1]]
#>                            Metrics
#> Accuracy                     0.712
#> 95% CI              (0.579, 0.822)
#> No Information Rate          0.525
#> P-Value [Acc > NIR]     0.00272201
#> Kappa                        0.425
#> Sensitivity                  0.677
#> Specificity                  0.750
```

``` r
metrics.all[2,1]
#> [[1]]
#>    R  S
#> R 21  7
#> S 10 21
```

## makePrediction()

[`makePrediction()`](https://icarda.github.io/icardaFIGSr/reference/makePrediction.md)
returns predictions or classes probabilities and corresponding plots.

``` r
# Make prediction for septoriaDurumWC using the previous tuning model knn.ST_S$Tuning

data("septoriaDurumWC")

septoriaDurumWC <- as.data.frame(septoriaDurumWC)

knn.pred <- makePrediction(newdata = septoriaDurumWC,
                                      y='ST_S',
                                      model = knn.ST_S$Tuning,
                                      positive = "R",
                                      auc = TRUE)

names(knn.pred)
#> [1] "Predictions"            "ClassProbabilities"     "AUC"                   
#> [4] "ROC_Curves"             "AUC_HandTill"           "ClassProbabilitiesPlot"
```
