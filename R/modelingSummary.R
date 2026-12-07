#' @title Train, Compare and Rank Several Models
#' @description `modelingSummary` trains several machine learning algorithms on the
#'  same data with [tuneTrain()], ranks them from best to worst according to their
#'  cross-validation performance on a chosen metric, and reports their performance
#'  on the same held-out test set.
#'  It works for both classification (factor `y`) and regression (numeric `y`).
#' @param data A `data.frame` containing the target variable and predictors.
#' @param y Character. The name of the target variable column in `data`.
#' @param methods Character vector. The `caret` methods to compare, e.g.
#'  `"knn"`, `"svmLinear2"`, `"rf"`, `"nnet"`, `"treebag"`.
#'  See `names(caret::getModelInfo())` for all options. Methods whose packages are
#'  not installed, or that fail to train, are skipped with a warning.
#'  Default: `c("knn", "svmLinear2", "rf")`.
#' @param metric Character. The metric used to rank the models, averaged across the
#'  cross-validation folds.
#'  For classification: `"Accuracy"` (default), `"Kappa"`, `"BalancedAccuracy"` or `"AUC"`.
#'  For regression: `"RMSE"` (default), `"Rsquared"` or `"MAE"`.
#'  `RMSE` and `MAE` are ranked from lowest to highest, all others from highest to lowest.
#' @param p Numeric. Proportion of data used for training. Default: 0.7.
#' @param length Integer. Number of tuning parameter combinations. Default: 10.
#' @param control Character. Resampling method, see [caret::trainControl()]. Default: `"repeatedcv"`.
#' @param number Integer. Number of folds or resampling iterations. Default: 10.
#' @param repeats Integer. Number of repeats for repeated k-fold cross-validation. Default: 10.
#' @param process Character vector. Pre-processing steps, see [caret::preProcess()].
#'  Default: `c("center", "scale")`.
#' @param summary Function computing the resampling performance metrics. If `NULL` (default),
#'  [caret::multiClassSummary()] is used for classification and
#'  [caret::defaultSummary()] for regression.
#' @param positive Character. The positive class for binary classification, given as one
#'  of the levels of `y`. Default: `NULL` (first level).
#' @param parallelComputing Logical. If `TRUE`, uses parallel processing. Default: `FALSE`.
#' @param seed Integer. Random seed passed to [tuneTrain()] for the train/test split and
#'  the resampling folds, shared by all models. Default: 1234.
#' @param classtype `r lifecycle::badge("deprecated")` No longer used: the number of
#'  classes is detected from `y`.
#' @param ... Additional arguments passed to [tuneTrain()].
#' @return A list containing:
#' \itemize{
#'   \item `Ranking`: a `data.frame` with one row per model, ordered from best to worst,
#'     with the rank, the method, the mean (`CV_Mean`) and standard deviation (`CV_SD`)
#'     of the ranking metric across resampling folds, and the test-set metrics
#'     (columns starting with `Test_`).
#'   \item `BestMethod`: the name of the best-ranked method.
#'   \item `Metric`: the metric used for ranking.
#'   \item `Models`: the [tuneTrain()] results for each model, in ranking order.
#'   \item `RankingPlot`: box plots of the ranking metric across resampling folds,
#'     best model on top.
#'   \item `Resamples`: a [caret::resamples()] object for a paired, fold-by-fold comparison
#'     of the models (e.g. `summary()`, `lattice::bwplot()`), or `NULL` if the models
#'     do not share the same folds or fewer than two models were trained.
#'   \item `CVDifferences`: pairwise differences between models on the ranking metric,
#'     from `diff()` on `Resamples`; use `summary()` to get the paired tests. `NULL` when
#'     `Resamples` is `NULL`.
#' }
#' @details All models are trained and tested on the same train/test split and use the
#'  same resampling folds, as [tuneTrain()] creates both from `seed`
#'  (for `control = "cv"`, `"repeatedcv"` and `"boot"`).
#'
#'  Models are ranked on the cross-validation (validation) folds, ties being broken by the
#'  test-set value of the same metric. The test set is not used to choose the model: the
#'  `Test_` columns of the best model give an unbiased estimate of its performance on new
#'  data. `CVDifferences` tells whether the best model is consistently better than the
#'  others across folds; with small datasets, small differences in `CV_Mean` may not be
#'  meaningful.
#'
#'  For binary classification, `AUC` is the area under the ROC curve of the positive
#'  class. For multiclass classification, `AUC` is the multiclass AUC of Hand & Till (2001)
#'  and `BalancedAccuracy` is the mean balanced accuracy across classes.
#' @author Zakaria Kehel, Khadija Aziz, Khadija Aouzal
#' @examples
#' data(septoriaDurumWC)
#'
#' # Compare two algorithms (small settings to run quickly)
#' models <- modelingSummary(data = septoriaDurumWC, y = "ST_S",
#'                           methods = c("knn", "svmLinear2"),
#'                           positive = "R", metric = "AUC",
#'                           number = 3, repeats = 1, length = 3)
#' models$Ranking
#' models$BestMethod
#'
#' # Is the best model consistently better across folds?
#' summary(models$CVDifferences)
#'
#' \donttest{
#' # Regression: rank models by RMSE (lower is better)
#' data(DurumWheatDHEWC)
#' reg <- modelingSummary(data = DurumWheatDHEWC, y = "DHE",
#'                        methods = c("knn", "rf"),
#'                        number = 5, repeats = 1)
#' reg$Ranking
#' }
#' @seealso [tuneTrain()], [caret::train()], [caret::confusionMatrix()],
#'  [caret::postResample()]
#' @name modelingSummary
#' @importFrom caret getModelInfo confusionMatrix postResample multiClassSummary defaultSummary resamples
#' @importFrom stats predict sd
#' @importFrom pROC roc auc multiclass.roc
#' @importFrom lifecycle deprecated is_present deprecate_warn
#' @importFrom ggplot2 ggplot aes geom_col geom_boxplot coord_flip theme_bw labs
#' @export

modelingSummary <- function(data, y,
                            methods = c("knn", "svmLinear2", "rf"),
                            metric = NULL,
                            p = 0.7, length = 10,
                            control = "repeatedcv", number = 10, repeats = 10,
                            process = c("center", "scale"),
                            summary = NULL,
                            positive = NULL,
                            parallelComputing = FALSE,
                            seed = 1234,
                            classtype = lifecycle::deprecated(), ...) {

  if (lifecycle::is_present(classtype)) {
    lifecycle::deprecate_warn("2.0.0", "modelingSummary(classtype)",
                              details = "The number of classes is now detected from `y`.")
  }

  # Validate inputs
  if (!is.data.frame(data)) stop("'data' must be a data frame.")
  data <- as.data.frame(data)  # tibbles / data.tables are not handled by caret's varImp
  if (!is.character(y) || base::length(y) != 1 || !y %in% names(data)) {
    stop("'y' must be the name of a column of 'data'.")
  }
  if (!is.character(methods) || base::length(methods) == 0) {
    stop("'methods' must be a character vector of caret methods.")
  }

  yvec <- data[[y]]
  if (is.character(yvec)) data[[y]] <- yvec <- factor(yvec)
  if (!is.factor(yvec) && !is.numeric(yvec)) {
    stop("'y' must be a factor (classification) or numeric (regression).")
  }
  is_class <- is.factor(yvec)
  task <- if (is_class) "Classification" else "Regression"

  # Ranking metric
  allowed <- if (is_class) c("Accuracy", "Kappa", "BalancedAccuracy", "AUC") else c("RMSE", "Rsquared", "MAE")
  if (is.null(metric)) metric <- allowed[1]
  if (!metric %in% allowed) {
    stop("For ", tolower(task), ", 'metric' must be one of: ", paste(allowed, collapse = ", "))
  }
  higher_better <- !metric %in% c("RMSE", "MAE")

  if (is.null(summary)) summary <- if (is_class) caret::multiClassSummary else caret::defaultSummary

  # Positive class for binary classification (sanitized as in tuneTrain)
  binary <- is_class && nlevels(yvec) == 2
  if (binary) {
    if (is.null(positive)) positive <- levels(yvec)[1]
    if (!positive %in% levels(yvec)) {
      stop("'positive' must be one of the levels of '", y, "': ", paste(levels(yvec), collapse = ", "))
    }
  }
  pos_clean <- if (binary) make.names(positive) else NULL

  # Keep only methods that exist, suit the task and have their packages installed
  methods <- unique(methods)
  usable <- vapply(methods, function(m) {
    info <- tryCatch(caret::getModelInfo(m, regex = FALSE)[[1]], error = function(e) NULL)
    if (is.null(info)) {
      warning("Unknown caret method '", m, "': skipped.", call. = FALSE)
      return(FALSE)
    }
    if (!task %in% info$type) {
      warning("Method '", m, "' does not support ", tolower(task), ": skipped.", call. = FALSE)
      return(FALSE)
    }
    missing_pkgs <- info$library[!vapply(info$library, requireNamespace, logical(1), quietly = TRUE)]
    if (base::length(missing_pkgs) > 0) {
      warning("Method '", m, "' needs package(s) ", paste(missing_pkgs, collapse = ", "),
              ": skipped.", call. = FALSE)
      return(FALSE)
    }
    TRUE
  }, logical(1))
  methods <- methods[usable]
  if (base::length(methods) == 0) stop("None of the requested methods can be used.")

  # Train each model on the same split
  fits <- lapply(methods, function(m) {
    message("Training model: ", m)
    tryCatch(
      tuneTrain(data = data, y = y, p = p, method = m,
                parallelComputing = parallelComputing, length = length,
                control = control, number = number, repeats = repeats,
                process = process, summary = summary, positive = positive,
                seed = seed, ...),
      error = function(e) {
        warning("Method '", m, "' failed and was skipped: ", conditionMessage(e), call. = FALSE)
        NULL
      }
    )
  })
  names(fits) <- methods
  fits <- Filter(Negate(is.null), fits)
  if (base::length(fits) == 0) stop("No model could be trained.")

  # Safety check: all models must share the same test set
  test_rows <- lapply(fits, function(f) rownames(f$`Test Data`))
  if (!all(vapply(test_rows, identical, logical(1), test_rows[[1]]))) {
    warning("Models were evaluated on different test sets; their metrics are not directly comparable.",
            call. = FALSE)
  }

  # Test-set metrics for one model
  score <- function(f) {
    test_d <- f$`Test Data`
    test_y <- test_d[[y]]
    preds <- f$Predictions

    if (!is_class) {
      q <- caret::postResample(preds, test_y)
      return(c(RMSE = q[["RMSE"]], Rsquared = q[["Rsquared"]], MAE = q[["MAE"]]))
    }

    # Test Data and Predictions use the original class labels; switch to the
    # make.names() labels of the model's class probabilities
    levels(test_y) <- make.names(levels(test_y))
    levels(preds) <- make.names(levels(preds))
    test_x <- test_d[, names(test_d) != y, drop = FALSE]
    probs <- as.data.frame(stats::predict(f$Training, test_x, type = "prob"))
    colnames(probs) <- make.names(colnames(probs))

    if (binary) {
      cm <- caret::confusionMatrix(preds, test_y, positive = pos_clean)
      bal_acc <- cm$byClass[["Balanced Accuracy"]]
      neg_clean <- setdiff(levels(test_y), pos_clean)
      auc_val <- as.numeric(pROC::auc(pROC::roc(test_y, probs[[pos_clean]],
                                                levels = c(neg_clean, pos_clean),
                                                direction = "<", quiet = TRUE)))
    } else {
      cm <- caret::confusionMatrix(preds, test_y)
      bal_acc <- mean(cm$byClass[, "Balanced Accuracy"], na.rm = TRUE)
      auc_val <- as.numeric(pROC::auc(pROC::multiclass.roc(test_y, probs, quiet = TRUE)))
    }
    c(Accuracy = cm$overall[["Accuracy"]], Kappa = cm$overall[["Kappa"]],
      BalancedAccuracy = bal_acc, AUC = auc_val)
  }

  scores <- do.call(rbind, lapply(fits, score))
  colnames(scores) <- paste0("Test_", colnames(scores))

  # ---- Rank models on cross-validation (validation folds) ----
  # Name of the ranking metric in caret's resampling results
  cv_col <- switch(metric,
                   BalancedAccuracy = if (binary) "Balanced_Accuracy" else "Mean_Balanced_Accuracy",
                   metric)
  cv_values <- lapply(fits, function(f) f$Training$resample[[cv_col]])
  if (all(vapply(cv_values, is.null, logical(1)))) {
    stop("Metric '", metric, "' is not computed during resampling by the 'summary' function. ",
         "Use another 'metric' or a 'summary' function that computes it ",
         "(e.g. caret::multiClassSummary for classification).")
  }
  cv_mean <- vapply(cv_values, function(v) if (is.null(v)) NA_real_ else mean(v, na.rm = TRUE), numeric(1))
  cv_sd <- vapply(cv_values, function(v) if (is.null(v)) NA_real_ else stats::sd(v, na.rm = TRUE), numeric(1))

  ranking <- data.frame(Method = names(fits),
                        CV_Mean = round(cv_mean, 4), CV_SD = round(cv_sd, 4),
                        round(scores, 4), row.names = NULL, check.names = FALSE)
  # Order by CV mean; ties broken by the test-set value of the same metric
  sign <- if (higher_better) -1 else 1
  ranking <- ranking[order(sign * ranking$CV_Mean, sign * ranking[[paste0("Test_", metric)]],
                           na.last = TRUE), ]
  ranking <- data.frame(Rank = seq_len(nrow(ranking)), ranking, row.names = NULL, check.names = FALSE)
  fits <- fits[ranking$Method]

  # Ranking plot: metric across folds, best model on top
  cv_df <- do.call(rbind, lapply(names(fits), function(m) {
    if (is.null(cv_values[[m]])) NULL else data.frame(Method = m, Value = cv_values[[m]])
  }))
  cv_df$Method <- factor(cv_df$Method, levels = rev(ranking$Method))
  n_resamples <- nrow(cv_df) / base::length(unique(cv_df$Method))
  ranking_plot <- ggplot2::ggplot(cv_df, ggplot2::aes(x = Method, y = Value)) +
    ggplot2::geom_boxplot(fill = "steelblue", alpha = 0.4) +
    ggplot2::coord_flip() +
    ggplot2::theme_bw() +
    ggplot2::labs(x = NULL, y = cv_col,
                  title = "Model ranking (cross-validation)",
                  subtitle = paste0(n_resamples, " resamples per model; ", metric,
                                    if (higher_better) " (higher is better)" else " (lower is better)"))

  # Paired comparison: only valid if all models used the same folds
  resamps <- cv_diff <- NULL
  if (base::length(fits) > 1) {
    folds <- lapply(fits, function(f) f$Training$control$index)
    paired <- !is.null(folds[[1]]) && all(vapply(folds, identical, logical(1), folds[[1]]))
    if (!paired) {
      warning("Models do not share the same resampling folds (use control = 'cv', ",
              "'repeatedcv' or 'boot'): the ranking is based on unpaired resamples ",
              "and no paired comparison is returned.", call. = FALSE)
    } else {
      resamps <- caret::resamples(lapply(fits, function(f) f$Training))
      cv_diff <- diff(resamps, metric = cv_col)
    }
  }

  list(Ranking = ranking,
       BestMethod = ranking$Method[1],
       Metric = metric,
       Models = fits,
       RankingPlot = ranking_plot,
       Resamples = resamps,
       CVDifferences = cv_diff)
}
