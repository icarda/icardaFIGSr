# icardaFIGSr: A Toolkit for Focused Identification of Germplasm Strategy (FIGS)

[![CRAN_Status_Badge](https://www.r-pkg.org/badges/version/icardaFIGSr)](https://CRAN.R-project.org/package=icardaFIGSr)
[![R-CMD-check](https://badges.cranchecks.info/summary/icardaFIGSr.svg)](https://cran.r-project.org/web/checks/check_results_icardaFIGSr.html)

## Overview

The `icardaFIGSr` package provides tools for applying the Focused
Identification of Germplasm Strategy (FIGS) to plant genetic resources
data. With FIGS, users can subset collections efficiently to identify
promising accessions based on traits, environmental data, and
statistical workflows. This package is designed to support researchers
and genebank managers in the identification of targeted germplasm
subsets for plant breeding, research & development, and conservation
purposes.

## Features

- **Data Retrieval**:
  - Access and preprocess ICARDA genebank and environmental datasets.
  - Handle climatic data and crop-specific parameters effectively.
- **Modeling and Analysis**: a three-step predictive modeling workflow
  for classification (binary and multiclass) and regression, built on
  `caret`:
  - [`tuneTrain()`](https://icarda.github.io/icardaFIGSr/reference/tuneTrain.md):
    splits the data into training and test sets, tunes the
    hyperparameters by repeated cross-validation in two stages (coarse,
    then refined for KNN, RF, SVM and NNET) on a metric of your choice
    (e.g. Accuracy, AUC, Balanced Accuracy, RMSE), optionally handles
    class imbalance (up/down-sampling, SMOTE, ROSE), and evaluates the
    final model on the test set.
  - [`modelingSummary()`](https://icarda.github.io/icardaFIGSr/reference/modelingSummary.md):
    trains several methods on the same split and cross-validation folds,
    ranks them on the chosen metric, and tests whether their differences
    are significant.
  - [`makePrediction()`](https://icarda.github.io/icardaFIGSr/reference/makePrediction.md):
    evaluates a trained model on data with known values (confusion
    matrix, One-vs-Rest ROC curves and AUC, Hand & Till multiclass AUC,
    residuals), or predicts classes, class probabilities or values for
    unevaluated accessions, so they can be ranked to select a FIGS
    subset.
  - Results such as predictions, confusion matrices and probabilities
    are reported, along with variable importance and diagnostic plots.
- **Built-in Datasets**:
  - Access preloaded datasets such as `DurumWheatDHEWC`, `BarleyRNOWC`,
    and `FIGS` subsets, among others.

## Installation

Install the latest release from CRAN:

``` r
install.packages("icardaFIGSr")
```

Or, install the development version from GitHub:

``` r
devtools::install_github("icarda/icardaFIGSr")
```

## Getting Started

### Load the Package

``` r
library(icardaFIGSr)
```

### Example Workflow

#### 1. Load a Built-in Dataset

``` r
# Durum wheat accessions with septoria scores (ST_S: R = resistant, S = susceptible)
# and climatic variables
data("septoriaDurumWC")
head(septoriaDurumWC)
```

#### 2. Model Training and Prediction

``` r
# Train and tune a classification model on the loaded dataset
knn.fit <- tuneTrain(data = septoriaDurumWC, y = "ST_S", method = "knn",
                     positive = "R")

# Variable importance of the trained model
knn.fit$VariableImportance

# Predict new accessions without septoria scores, and rank them by
# their probability of being resistant
new_accessions <- knn.fit$`Test Data`
new_accessions$ST_S <- NULL
new.pred <- makePrediction(newdata = new_accessions, model = knn.fit$Training)
ranked <- cbind(new_accessions, new.pred$ClassProbabilities)
head(ranked[order(ranked$R, decreasing = TRUE), c("R", "S")])
```

#### 3. Extract Onset Data

``` r
# Extract onset and climatic data for durum wheat
durum <- getAccessions(crop = 'Durum wheat', coor = FALSE)
onset_data <- getOnset(sites = unique(durum$SiteCode), crop = 'ICDW',
                var = c('tavg', 'prec'), cv = TRUE)
# Climate data
head(onset_data[[1]])

# Onset and phenological data
head(onset_data[[2]])
```

#### 4. Visualize Spatial Data

``` r
# Map accessions by population type
mapAccessions(df = durum, long = "Longitude", lat = "Latitude", y = "PopulationType")
```

## Vignettes

More details and examples are available as vignettes:

1.  [Accessing Crop-Related
    Data](https://icarda.github.io/icardaFIGSr/articles/CropData.html):
    [`vignette("CropData")`](https://icarda.github.io/icardaFIGSr/articles/CropData.md)
2.  [Predictive Modeling
    Workflow](https://icarda.github.io/icardaFIGSr/articles/ML_Workflows.html):
    [`vignette("ML_Workflows")`](https://icarda.github.io/icardaFIGSr/articles/ML_Workflows.md)
3.  [Extracting Sites Climate
    Data](https://icarda.github.io/icardaFIGSr/articles/Sites_climate.html):
    [`vignette("Sites_climate")`](https://icarda.github.io/icardaFIGSr/articles/Sites_climate.md)

To view vignettes locally:

``` r
browseVignettes("icardaFIGSr")
```

## Acknowledgments

This package was developed with contributions from:

> - **Khadija Aouzal** (*Maintainer and Author*)
> - **Zakaria Kehel** (*Author*)
> - **Chafik Analy** (*Author*)
> - **Khadija Aziz** (*Author*)
> - **Bancy Ngatia** (*Author*)
> - **Zainab Azough**, **Amal Ibnelhobyb**, **Fawzy Nawar**, **Tamara
>   Ortiz** (*Contributors*)

## Contact

For questions, please contact : Khadija Aouzal <k.aouzal@cgiar.org> or
Zakaria Kehel <z.kehel@cgiar.org>
