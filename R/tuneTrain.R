#' @title Automated Data Splitting, Tuning, and Model Training
#' 
#' @description A high-level wrapper for the `caret` framework that automates 
#' data partitioning, two-stage hyperparameter tuning (coarse and refined), 
#' and comprehensive model evaluation for both classification and regression.
#' 
#' @param data A \code{data.frame} containing the target variable and predictors.
#' @param y Character. The name of the target variable column in \code{data}.
#' @param p Numeric. Proportion of data used for training (0 < p < 1). Default: 0.7.
#' @param method Character. The model type (e.g., "knn", "rf", "nnet").
#' Use \code{names(caret::getModelInfo())} for available options.
#' @param parallelComputing Logical. If \code{TRUE}, uses \code{doParallel} for 
#' multi-core processing. Default: \code{FALSE}.
#' @param length Integer. Initial number of tuning parameter combinations. Default: 10.
#' @param control Character. Resampling method (e.g., "cv", "repeatedcv"). Default: "repeatedcv".
#' @param number Integer. Number of folds or resampling iterations. Default: 10.
#' @param repeats Integer. Number of repeats for k-fold cross-validation. Default: 10.
#' @param process Character vector. Pre-processing steps (e.g., "center", "scale").
#' Default: \code{c("center", "scale")}.
#' @param summary Function. Performance metric computation. Default: \code{multiClassSummary}.
#' @param positive Character. The positive class used for the ROC curve and AUC
#'  (One-vs-Rest for a multiclass target). For a binary target, defaults to the first class.
#'  Default: \code{NULL}.
#' @param imbalanceMethod Character. Subsampling method for imbalanced classes
#'  (classification only), applied by \code{caret} to the training data within each
#'  resampling fold and before fitting the final model; the validation folds and the
#'  test set are never subsampled, so their results are not biased. One of
#'  \code{"up"} (randomly duplicate observations of the smaller classes),
#'  \code{"down"} (randomly drop observations of the larger classes),
#'  \code{"smote"} (synthetic observations of the smaller classes; needs the
#'  \pkg{themis} package) or \code{"rose"} (synthetic observations; needs the
#'  \pkg{ROSE} package, binary targets only). Default: \code{NULL} (no subsampling).
#' @param metric Character. The cross-validation metric used to choose the tuning
#'  parameters, in both the coarse and the refined search.
#'  For classification: \code{"Accuracy"}, \code{"Kappa"}, \code{"BalancedAccuracy"} or
#'  \code{"AUC"}; for regression: \code{"RMSE"}, \code{"Rsquared"} or \code{"MAE"}.
#'  Other metrics computed by \code{summary} can be given with their \code{caret} name
#'  (e.g. \code{"logLoss"}, \code{"prAUC"}). \code{RMSE}, \code{MAE} and \code{logLoss}
#'  are minimized, all others maximized.
#'  Default: \code{NULL}, i.e. \code{"Accuracy"} for classification and \code{"RMSE"} for
#'  regression (the \code{caret} defaults). \code{"AUC"} is recommended when the predicted
#'  probabilities are used to rank accessions, and \code{"BalancedAccuracy"} or
#'  \code{"Kappa"} when the classes are imbalanced. See 'Details'.
#' @param seed Integer. Random seed used for the train/test split and the resampling folds.
#'  Models trained with the same \code{data}, \code{y}, \code{p}, \code{control},
#'  \code{number}, \code{repeats} and \code{seed} share the same split and folds,
#'  so their resampling results can be compared directly. Default: 1234.
#' @param ... Additional arguments passed to \code{\link[caret]{trainControl}} and \code{\link[caret]{train}}.
#' 
#' @return A \code{list} containing:
#' \itemize{
#'   \item \code{Tuning}: Model from the first, coarse search, over \code{length} candidate
#'    values of each tuning parameter.
#'   \item \code{Training}: Final model. For KNN, RF, SVM (\code{svmLinear2}) and NNET, it is
#'    refined with a grid search centered on the best parameters of \code{Tuning}; for other
#'    methods, it is the same model as \code{Tuning}. All the test-set results below
#'    (\code{Predictions}, \code{ModelQuality}, ROC/AUC, ...) and \code{VariableImportance}
#'    come from this model, which is the one to pass to \code{\link{makePrediction}}.
#'   \item \code{ModelQuality}: Confusion Matrix on the test set, with \code{positive} as the positive class (Classification).
#'   \item \code{QualityMetrics}: RMSE, R-squared and MAE on the test set (Regression).
#'   \item \code{VariableImportance}: A plot of relative feature importance.
#'   \item \code{Predictions}: Predicted values for the test set.
#'   \item \code{ClassProbabilitiesPlot}: Distribution of the predicted class probabilities
#'    on the test set (Classification), as in \code{\link{makePrediction}}.
#'   \item \code{AUC}, \code{ROC_Curves}: One-vs-Rest AUC values and ROC curves on the test set
#'    (Classification): for \code{positive} against all other classes when it is given, or the
#'    first class when the target is binary; otherwise one curve per class.
#'   \item \code{AUC_HandTill}: Overall multiclass AUC of Hand & Till (2001) on the test set,
#'    the mean of the pairwise class AUCs; equals the usual AUC for a binary target (Classification).
#'   \item \code{Residuals vs. Predicted Plot}: Residual analysis (Regression).
#'   \item \code{Predicted vs. Actual Plot}: Actual vs Predicted values (Regression).
#'   \item \code{Training Data} / \code{Test Data}: The partitioned datasets.
#' }
#' 
#' @details
#' The function automatically detects the task type:
#' \itemize{
#'   \item If \code{y} is a \strong{factor}, classification is performed with class probability estimation.
#'   \item If \code{y} is \strong{numeric}, regression is performed.
#' }
#' A two-stage tuning process is used for specific methods (KNN, RF, SVM, NNET) where
#' an initial coarse search (returned as \code{Tuning}) is followed by a refined grid search
#' centered on the best initial parameters (returned as \code{Training}). Both stages use the
#' same training set and resampling folds.
#'
#' The tuning parameters are chosen on \code{metric}. Accuracy, the default for classification,
#' only checks whether the predicted class is right at a probability threshold of 0.5: it can be
#' misleading with imbalanced classes, and ignores how well the predicted probabilities rank
#' the observations. For classification, \code{metric} must be computed by \code{summary}:
#' \code{"AUC"} and \code{"BalancedAccuracy"} need \code{caret::multiClassSummary} (the default)
#' or \code{caret::twoClassSummary}.
#'
#' @author Chafik Analy, Khadija Aziz, Zakaria Kehel, Bancy Ngatia, Khadija Aouzal
#' @examples
#' # Loading test datasets
#' data(septoriaDurumWC)
#'
#' ## Binary classification of ST_S with balanced data
#' ## (small number of folds, repeats and tuning values to run quickly)
#' knn.ST_S <- tuneTrain(data = as.data.frame(septoriaDurumWC),
#'                       y = 'ST_S',
#'                       method = 'knn',
#'                       number = 3, repeats = 1, length = 3,
#'                       positive = 'R')
#' knn.ST_S$ModelQuality
#'
#' \donttest{
#' data(DurumWheatDHEWC)
#' data(BarleyRNOWC)
#'
#' ## Binary classification of RNO with imbalanced data
#' knn.RNO <- tuneTrain(data = BarleyRNOWC,
#'                      y = 'RNO',
#'                      method = 'knn',
#'                      summary = caret::multiClassSummary,
#'                      process = c("scale", "center"),
#'                      imbalanceMethod = "up",
#'                      number = 5, repeats = 1)
#'
#' ## Regression of DHE
#' if (requireNamespace("e1071", quietly = TRUE)) {
#'   svm.DHE <- tuneTrain(data = DurumWheatDHEWC,
#'                        y = 'DHE',
#'                        method = 'svmLinear2',
#'                        summary = caret::defaultSummary,
#'                        number = 5, repeats = 1)
#' }
#' }
#' @seealso
#'  \code{\link[caret]{trainControl}},
#'  \code{\link[caret]{train}},
#'  \code{\link[caret]{predict.train}}
#' @name tuneTrain
#' @importFrom caret createDataPartition createFolds createMultiFolds createResample trainControl train varImp confusionMatrix postResample multiClassSummary
#' @importFrom ggplot2 ggplot aes geom_histogram theme_bw scale_colour_brewer scale_fill_brewer labs facet_wrap geom_point geom_line geom_abline annotate coord_equal geom_smooth
#' @importFrom pROC roc auc ggroc multiclass.roc
#' @importFrom stats predict
#' @importFrom utils stack
#' @importFrom parallel detectCores makeCluster stopCluster
#' @importFrom doParallel registerDoParallel
#' @importFrom foreach registerDoSEQ
#' @export

tuneTrain <- function(data, y, p = 0.7,
                      method = "knn",
                      parallelComputing = FALSE,
                      length = 10,
                      control = "repeatedcv",
                      number = 10, repeats = 10,
                      process = c("center", "scale"),
                      summary = multiClassSummary,
                      positive = NULL,
                      imbalanceMethod = NULL,
                      metric = NULL,
                      seed = 1234, ...) {
  
  # Validate inputs
  if (!is.data.frame(data)) stop("'data' must be a data frame.")
  data <- as.data.frame(data)
  
  # Ensure target variable exists in the dataset
  if (!y %in% names(data)) stop("Error: Target variable '", y, "' not found in the dataset.")

  # Level Sanitization and Mapping
  if (is.factor(data[[y]])) {
    orig_levels <- levels(data[[y]])
    valid_levels <- make.names(orig_levels)
    name_map <- setNames(orig_levels, valid_levels)
    
    # Update the data to valid names for caret
    levels(data[[y]]) <- valid_levels
    
    # Positive Class Handling
    if (!is.null(positive)) {
      if (!(as.character(positive) %in% orig_levels)) {
        stop("Provided positive class '", positive, "' not found in levels: ",
             paste(orig_levels, collapse = ", "))
      }
      positive <- valid_levels[match(as.character(positive), orig_levels)]
    } else if (length(valid_levels) == 2) {
      # Default to the first level
      positive <- valid_levels[1]
      message("Positive class not defined. Defaulting to the first class: '", orig_levels[1], "'.")
    }
  } else {
    name_map <- NULL
  }

  # Parallel computing initialization if enabled
  if (parallelComputing) {
    closeAllConnections()
    cores <- parallel::detectCores()
    cls <-  parallel::makeCluster(max(1, cores - 1))
    doParallel::registerDoParallel(cls)
    on.exit({if (exists("cls")) parallel::stopCluster(cls)
      foreach::registerDoSEQ()
      }, add = TRUE)
  }
  
  # Metric used to choose the tuning parameters, under its caret name
  caret_metric <- .caret_metric(metric, is.factor(data[[y]]), nlevels(data[[y]]) == 2)

  # Set a seed for reproducibility
  set.seed(seed)
  
  # Determine if classification or regression
  classProbs <- is.factor(data[[y]])
  subsampling <- .check_imbalance(imbalanceMethod, is.factor(data[[y]]), nlevels(data[[y]]))

  # Data splitting
  trainIndex <- caret::createDataPartition(y = data[[y]], p = p, list = FALSE)
  data.train <- data[trainIndex, ]
  data.test <- data[-trainIndex, ]

  trainx <- data.train[, names(data.train) != y, drop = FALSE]
  trainy <- data.train[[y]]
  testx <- data.test[, names(data.test) != y, drop = FALSE]
  testy <- data.test[[y]]

  # Resampling folds created once, so that coarse and refined tuning use the
  # same folds, and models trained with the same seed can be compared fold by fold
  folds <- .make_folds(trainy, control, number, repeats)

  # Control object for training
  ctrl <- caret::trainControl(method = control,
                        number = number,
                        repeats = repeats,
                        index = folds,
                        sampling = subsampling,
                        summaryFunction = summary,
                        classProbs = classProbs, ...)
  
  # Coarse tuning
  tune.mod = caret::train(trainx, trainy, method = method,
                          tuneLength = length, preProcess = process, trControl = ctrl,
                          metric = caret_metric, ...)
  # caret falls back to another metric (with a warning) when the requested one is not
  # computed by the summary function: stop instead, so tuning follows 'metric'
  if (!identical(tune.mod$metric, caret_metric)) {
    stop("Metric '", caret_metric, "' is not computed by the 'summary' function. ",
         "Use another 'metric', or a 'summary' function that computes it ",
         "(e.g. caret::multiClassSummary for classification).")
  }

  # Refined tuning
  grid <- .generate_refined_grid(method, tune.mod, trainx)
  if (!is.null(grid)) {
    message("Refined Training with optimized grid...")
    train.mod <- caret::train(trainx, trainy, method = method, 
                              tuneGrid = grid, tuneLength = length,
                              preProcess = process, trControl = ctrl,
                              metric = caret_metric, ...)
  } else {
    train.mod <- tune.mod
  }
  
  # Returned datasets keep the original class labels
  # The models store the original labels
  if (!is.null(name_map)) {
    tune.mod$originalLevels <- name_map
    train.mod$originalLevels <- name_map
    levels(data.train[[y]]) <- unname(name_map[levels(data.train[[y]])])
    levels(data.test[[y]]) <- unname(name_map[levels(data.test[[y]])])
  }

  # Evaluating the model and getting results
  return(.evaluate_model(train.mod, tune.mod, testx, testy, data.train,
                         data.test, positive, name_map))
  
}

# Internal helper: validate imbalanceMethod, returned as caret's 'sampling' value.
.check_imbalance <- function(imbalanceMethod, is_class, n_classes) {
  if (is.null(imbalanceMethod)) return(NULL)
  allowed <- c("up", "down", "smote", "rose")
  if (!is.character(imbalanceMethod) || base::length(imbalanceMethod) != 1 ||
      !imbalanceMethod %in% allowed) {
    stop("'imbalanceMethod' must be NULL or one of: ", paste0("'", allowed, "'", collapse = ", "), ".")
  }
  if (!is_class) {
    warning("'imbalanceMethod' only applies to classification: ignored for a numeric 'y'.",
            call. = FALSE)
    return(NULL)
  }
  pkg <- switch(imbalanceMethod, smote = "themis", rose = "ROSE", NULL)
  if (!is.null(pkg) && !requireNamespace(pkg, quietly = TRUE)) {
    stop("imbalanceMethod = '", imbalanceMethod, "' needs the '", pkg,
         "' package: install it with install.packages(\"", pkg, "\").")
  }
  if (imbalanceMethod == "rose" && n_classes != 2) {
    stop("imbalanceMethod = 'rose' only works for a binary target; ",
         "use 'up', 'down' or 'smote' for ", n_classes, " classes.")
  }
  imbalanceMethod
}

# Internal helper shared by tuneTrain() and modelingSummary(): name of a metric in
# caret's resampling results. NULL gives caret's default (Accuracy or RMSE).
# Metric names that are not listed are passed to caret as they are.
.caret_metric <- function(metric, is_class, binary) {
  if (is.null(metric)) return(if (is_class) "Accuracy" else "RMSE")
  if (!is.character(metric) || base::length(metric) != 1) {
    stop("'metric' must be a single character string.")
  }
  if (identical(metric, "BalancedAccuracy")) {
    if (!is_class) stop("'BalancedAccuracy' is a classification metric.")
    return(if (binary) "Balanced_Accuracy" else "Mean_Balanced_Accuracy")
  }
  if (is_class && metric %in% c("RMSE", "Rsquared", "MAE")) {
    stop("'", metric, "' is a regression metric; 'y' is a factor (classification).")
  }
  if (!is_class && metric %in% c("Accuracy", "Kappa", "AUC")) {
    stop("'", metric, "' is a classification metric; 'y' is numeric (regression).")
  }
  metric
}

# Internal helper for creating resampling folds (training row indices per resample).
# Returns NULL for other resampling methods, which caret then creates itself.
.make_folds <- function(y, control, number, repeats) {
  switch(control,
         "cv"         = caret::createFolds(y, k = number, returnTrain = TRUE),
         "repeatedcv" = caret::createMultiFolds(y, k = number, times = repeats),
         "boot"       = caret::createResample(y, times = number),
         NULL)
}

# Internal helper for generating the refined grid
.generate_refined_grid <- function(method, tune_mod, trainx) {
  best <- tune_mod$bestTune
  switch(method,
         "nnet" = {
           max_size <- min(ncol(trainx), floor(nrow(trainx) / 10))
           expand.grid(.size = seq(max(1, best$size - 1), min(max_size, best$size + 1), by = 1),
                       .decay = 10^seq(-5, -1, length.out = 5))
         },
         "knn"  = {
           seqStart <- if (best$k - 2 <= 0) best$k else best$k - 2
           expand.grid(.k = seq(seqStart, best$k + 2, by = 1))
         },
         "rf"   = expand.grid(.mtry = seq(max(1, best$mtry - 2), min(ncol(trainx), best$mtry + 2), by = 1)),
         "svmLinear2" = {
           seqStart <- if (best$cost <= 1) best$cost else best$cost - 1
           expand.grid(.cost = seq(seqStart, best$cost + 1, by = 0.25))
         },
         NULL # Default for treebag or others
  )
}

# Internal helper for evaluating the model
.evaluate_model <- function(train_mod, tune_mod, testx, testy, 
                            d_train, d_test, positive = NULL, name_map = NULL) {
  preds <- stats::predict(train_mod, testx)
  # Common components
  res <- list(Tuning = tune_mod, Training = train_mod, 
              `Training Data` = d_train, `Test Data` = d_test,
              Predictions = preds,
              VariableImportance = plot(caret::varImp(train_mod)))
  
  if (is.factor(testy)) {
    # Classification task
    probs <- stats::predict(train_mod, testx, type = "prob")
    # Predictions and confusion matrix with the original class labels
    res$Predictions <- .relabel(preds, name_map)
    res$ModelQuality <- caret::confusionMatrix(
      res$Predictions, .relabel(testy, name_map),
      positive = if (is.null(positive)) NULL else name_map[[positive]])
    res$ClassProbabilitiesPlot <- .plot_probabilities(probs, name_map)
    
    # ROC and AUC: same One-vs-Rest logic as makePrediction()
    res <- c(res, .roc_analysis(testy, as.data.frame(probs), positive, name_map))
  } else {
    # Regression task
    res$QualityMetrics <- caret::postResample(preds, testy)

    # Data frame for plotting
    plot_df <- data.frame(Actual = as.numeric(testy), Predicted = as.numeric(preds))
    plot_df$Residuals <- plot_df$Actual - plot_df$Predicted

    # Residuals vs Predicted
    res$`Residuals vs. Predicted Plot` <- ggplot2::ggplot(data = plot_df, ggplot2::aes(x = Predicted, y = Residuals)) +
      ggplot2::geom_point() +
      ggplot2::theme_bw() +
      ggplot2::labs(title = "Residual Analysis", x = "Predicted", y = "Residuals")
    
    # Predicted vs Actual
    res$`Predicted vs. Actual Plot` <- ggplot2::ggplot(data = plot_df, ggplot2::aes(x = Actual, y = Predicted)) +
      ggplot2::geom_point() +
      ggplot2::geom_smooth(method = "loess") +
      ggplot2::theme_bw() +
      ggplot2::labs(x = "Actual", y = "Predicted", title = "Predicted vs Actual Values")
  }
  return(res)
}
