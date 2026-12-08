# Changelog

## icardaFIGSr 2.0.0

### Maintainer

- The maintainer is now Khadija Aouzal (previously Zakaria Kehel).

### Requirements

- The package now requires R \>= 4.1.0 (previously R \>= 3.5.0).

### Predictive modeling

- New
  [`makePrediction()`](https://icarda.github.io/icardaFIGSr/reference/makePrediction.md):
  applies a model trained by
  [`tuneTrain()`](https://icarda.github.io/icardaFIGSr/reference/tuneTrain.md)
  to new data. In *evaluation mode* (observed values given in `y`), it
  returns predictions, class probabilities, the confusion matrix,
  One-vs-Rest ROC curves and AUC, and the Hand & Till multiclass AUC for
  classification, or RMSE, R², MAE and a residuals plot for regression.
  In *prediction mode* (no `y`), it returns the predicted classes and
  class probabilities, or the predicted values, of unevaluated
  accessions.

- [`tuneTrain()`](https://icarda.github.io/icardaFIGSr/reference/tuneTrain.md)
  has been refactored:

  - New `metric` argument to choose the metric used to tune the
    hyperparameters (e.g. `"AUC"`, `"BalancedAccuracy"`, `"Kappa"`,
    `"RMSE"`, `"MAE"`). Defaults to `"Accuracy"` for classification and
    `"RMSE"` for regression.
  - New `imbalanceMethod` argument to handle imbalanced classes by
    subsampling the training folds: `"up"`, `"down"`, `"smote"`
    (requires themis) or `"rose"` (requires ROSE, binary targets only).
  - `positive` sets the class of interest for the confusion matrix and
    the ROC curve; for binary targets it defaults to the first class.
  - Tuning is done in two stages: a coarse search (`Tuning`), then, for
    KNN, random forest, SVM and neural networks, a refined search around
    the best value (`Training`, the final model).
  - ROC curves and AUC are now computed One-vs-Rest for each class, with
    the Hand & Till AUC for multiclass targets.
  - Class labels that are not valid R names (e.g. `"1"`, `"2"`) are
    handled internally; predictions, confusion matrices, probabilities,
    plots and the returned test data use the original labels.

- [`modelingSummary()`](https://icarda.github.io/icardaFIGSr/reference/modelingSummary.md)
  now ranks models on their cross-validation results (mean and standard
  deviation of `metric` across folds) rather than on the test set, uses
  the same split and folds for all models, tunes each model on `metric`,
  and tests the differences between models(`CVDifferences`). Methods
  whose packages are not installed are skipped with a warning.

### Data retrieval

- Migrated from httr to httr2, and to the updated ICARDA Genebank API,
  with client-credentials authentication.
- [`getAccessions()`](https://icarda.github.io/icardaFIGSr/reference/getAccessions.md):
  the `doi`, `taxon` and `collectionYear` arguments are deprecated.
- [`extractWCdata()`](https://icarda.github.io/icardaFIGSr/reference/extractWCdata.md)
  now uses geodata to download WorldClim 2.1 data (instead of raster),
  and gains a `path` argument to choose where the climate data are
  stored. When the WorldClim server cannot be reached, it returns `NULL`
  with an informative message instead of failing.
- Updated the URL of the ICARDA onset data source used by
  [`getOnset()`](https://icarda.github.io/icardaFIGSr/reference/getOnset.md)
  and
  [`getDaily()`](https://icarda.github.io/icardaFIGSr/reference/getDaily.md).

### Deprecated functions

- [`splitData()`](https://icarda.github.io/icardaFIGSr/reference/splitData.md),
  [`getMetrics()`](https://icarda.github.io/icardaFIGSr/reference/getMetrics.md)
  and
  [`getMetricsPCA()`](https://icarda.github.io/icardaFIGSr/reference/getMetricsPCA.md)
  are deprecated: data splitting, evaluation metrics and PCA
  pre-processing are handled by
  [`tuneTrain()`](https://icarda.github.io/icardaFIGSr/reference/tuneTrain.md)
  and
  [`makePrediction()`](https://icarda.github.io/icardaFIGSr/reference/makePrediction.md).
- [`varimpPred()`](https://icarda.github.io/icardaFIGSr/reference/varimpPred.md)
  is deprecated in favour of
  [`makePrediction()`](https://icarda.github.io/icardaFIGSr/reference/makePrediction.md);
  it now returns predictions only.
- `modelingSummary(classtype)` is deprecated and no longer used: the
  number of classes is detected from the data.

### Documentation

- Three vignettes have been added:
  - [`vignette("CropData")`](https://icarda.github.io/icardaFIGSr/articles/CropData.md):
    accessing crop-related data.
  - [`vignette("ML_Workflows")`](https://icarda.github.io/icardaFIGSr/articles/ML_Workflows.md):
    the predictive modeling workflow
    ([`tuneTrain()`](https://icarda.github.io/icardaFIGSr/reference/tuneTrain.md)
    →
    [`modelingSummary()`](https://icarda.github.io/icardaFIGSr/reference/modelingSummary.md)
    →
    [`makePrediction()`](https://icarda.github.io/icardaFIGSr/reference/makePrediction.md)).
  - [`vignette("Sites_climate")`](https://icarda.github.io/icardaFIGSr/articles/Sites_climate.md):
    extracting climate data for sites.
- New pkgdown website: <https://icarda.github.io/icardaFIGSr/>.

## icardaFIGSr 1.0.2

CRAN release: 2021-12-10

- Resubmission to CRAN after the package was archived.

## icardaFIGSr 1.0.1

CRAN release: 2021-08-05

- Initial CRAN release.
