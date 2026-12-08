#' @title Make Predictions
#' @description `makePrediction` uses a trained model to make predictions on new data,
#'  and evaluates them when the observed values are available.
#'
#'  - **Prediction**: for new accessions without observed values of the target
#'    (`y` is `NULL`, not a column of `newdata`, or all `NA`), it returns the
#'    predictions and, for classification, the class probabilities.
#'  - **Evaluation**: when `newdata` contains the observed values of `y` (e.g. a test set),
#'    it also returns ROC curves and AUC (classification) or residuals (regression).
#' @param newdata A data frame containing the predictors used to train the model,
#'  and optionally the observed values of the target variable.
#' @param y The name of the target variable. Optional: if `NULL` (default), not in
#'  `newdata`, or all `NA`, only predictions are returned.
#' @param positive The positive class for the target variable if `y` is a factor,
#'  given as one of the original levels of `y` (e.g. `"R"`).
#'  When supplied with `auc = TRUE`, a single One-vs-Rest ROC curve is computed
#'  for this class against all other classes combined. Default: `NULL`.
#' @param model A model object returned by `caret::train`, typically the `Training` element
#'  of the [tuneTrain()] result (the final, refined model). The `Tuning` element (the model
#'  from the coarse search) can be used as well, e.g. to check whether the refined tuning
#'  improves the predictions on the test set.
#' @param scale A logical value. If `TRUE`, scales the variable importance values to between 0-100.
#'  Default: `FALSE`.
#' @param auc A logical value.
#'  If `TRUE` and the observed values of `y` are available, calculates the area under
#'  the ROC curve (AUC) for classification models:
#'  One-vs-Rest ROC curves for `positive` if it is given, otherwise for every class
#'  (for a binary target, a single curve for the first level of `y`),
#'  plus the overall multiclass AUC of Hand & Till (2001) (`AUC_HandTill`), which is
#'  not affected by class imbalance. Default: `FALSE`.
#' @return A list containing:
#'
#' - `Predictions`: the predicted values (regression) or classes (classification).
#' - For classification models: `ClassProbabilities` (a data frame with one column per
#'   class) and `ClassProbabilitiesPlot`; with `auc = TRUE` and observed values,
#'   also `AUC`, `ROC_Curves` and `AUC_HandTill`.
#' - For regression models with observed values: `ResidualsVsPredictedPlot`.
#'
#' @details This function uses `caret`, `ggplot2`, and `plotROC` for calculations and plotting.
#'
#' @author Zakaria Kehel, Bancy Ngatia, Khadija Aziz, Zainab Azough, Chafik Analy, Khadija Aouzal
#' @examples
#' data("septoriaDurumWC")
#'
#' # Train and tune a model (small settings to run quickly)
#' knn.fit <- tuneTrain(data = septoriaDurumWC, y = "ST_S", method = "knn",
#'                      positive = "R", number = 3, repeats = 1, length = 3)
#'
#' # Predict class probabilities on the held-out test set, with ROC curve
#' knn.pred <- makePrediction(newdata = knn.fit$`Test Data`, y = "ST_S",
#'                            positive = "R", model = knn.fit$Training, auc = TRUE)
#' head(knn.pred$ClassProbabilities)
#' knn.pred$AUC
#'
#' # Predict new accessions without septoria scores, and rank them by
#' # their probability of being resistant
#' new_accessions <- knn.fit$`Test Data`
#' new_accessions$ST_S <- NULL
#' new.pred <- makePrediction(newdata = new_accessions, model = knn.fit$Training)
#' ranked <- cbind(new_accessions, new.pred$ClassProbabilities)
#' head(ranked[order(ranked$R, decreasing = TRUE), c("R", "S")])
#' @seealso \code{\link[caret]{predict.train}}
#' @name makePrediction
#' @importFrom caret predict.train
#' @importFrom utils stack
#' @importFrom stats reorder
#' @importFrom ggplot2 ggplot aes geom_histogram theme_bw scale_colour_brewer scale_fill_brewer labs coord_equal annotate geom_point
#' @importFrom plotROC geom_roc style_roc calc_auc
#' @export

makePrediction <- function(newdata, y = NULL, positive = NULL, model, scale = FALSE, auc = FALSE) {

  # Validate inputs
  if (missing(newdata) || !is.data.frame(newdata)) stop("'newdata' must be a data frame.")
  if (missing(model) || !inherits(model, "train")) {
    stop("'model' must be a trained model returned by caret::train(), e.g. the 'Training' element of tuneTrain().")
  }
  if (!is.null(y) && (!is.character(y) || length(y) != 1)) {
    stop("'y' must be a single character string naming the target variable, or NULL.")
  }
  newdata <- as.data.frame(newdata)

  # All predictors used by the model must be present in newdata
  predictors <- setdiff(colnames(model$trainingData), ".outcome")
  missing_vars <- setdiff(predictors, names(newdata))
  if (length(missing_vars) > 0) {
    stop("Missing predictor(s) in newdata: ", paste(missing_vars, collapse = ", "))
  }

  is_class <- identical(model$modelType, "Classification")

  # Evaluation mode if the observed values of y are available, prediction mode otherwise
  evaluate <- !is.null(y) && y %in% names(newdata) && !all(is.na(newdata[[y]]))
  if (!is.null(y) && !y %in% names(newdata)) {
    message("Target '", y, "' not found in newdata: returning predictions only.")
  }
  if (evaluate) {
    if (is_class && !is.factor(newdata[[y]])) stop("The model is a classification model: '", y, "' must be a factor.")
    if (!is_class && !is.numeric(newdata[[y]])) stop("The model is a regression model: '", y, "' must be numeric.")
  }

  # --- PREDICTION MODE (new data without observed values) ---
  if (!evaluate) {
    if (auc) message("AUC and ROC curves need the observed values of 'y': skipped.")
    preds <- stats::predict(model, newdata)
    if (!is_class) return(list(Predictions = preds))

    # Outputs use the original class labels stored by tuneTrain() (if any)
    name_map <- .label_map(model)
    prob_mod <- as.data.frame(stats::predict(model, newdata, type = "prob"))
    return(list(Predictions = .relabel(preds, name_map),
                ClassProbabilities = .relabel_columns(prob_mod, name_map),
                ClassProbabilitiesPlot = .plot_probabilities(prob_mod, name_map)))
  }

  yvec <- newdata[[y]]

  # --- CLASSIFICATION CASE ---
  if (is_class) {
    # Harmonize levels (e.g., "1" -> "X1") to match how the model was trained
    orig_levels <- levels(yvec)
    valid_levels <- make.names(orig_levels)
    # Original labels, used for all outputs: stored in the model by tuneTrain(),
    # otherwise taken from the levels of y
    name_map <- if (!is.null(model$originalLevels)) model$originalLevels
                else stats::setNames(orig_levels, valid_levels)

    newdata_clean <- newdata
    levels(newdata_clean[[y]]) <- valid_levels
    yvec_clean <- newdata_clean[[y]]

    # Generate probabilities
    prob_mod <- as.data.frame(stats::predict(model, newdata_clean, type = "prob"))
    # Column names follow the levels the model was trained on (raw or make.names()-ed);
    # harmonize them so they always match valid_levels
    colnames(prob_mod) <- make.names(colnames(prob_mod))

    res <- list(Predictions = .relabel(stats::predict(model, newdata_clean), name_map),
                ClassProbabilities = .relabel_columns(prob_mod, name_map))

    # ROC and AUC Calculation
    if (auc) {
      if (!is.null(positive) && !positive %in% orig_levels) {
        stop("'positive' must be one of the levels of '", y, "': ",
             paste(orig_levels, collapse = ", "))
      }
      pos_clean <- if (is.null(positive)) NULL else valid_levels[match(positive, orig_levels)]
      res <- c(res, .roc_analysis(yvec_clean, prob_mod, pos_clean, name_map))
    }
    
    # Probability Distribution Plot
    res$ClassProbabilitiesPlot <- .plot_probabilities(prob_mod, name_map)

    return(res)
  }

  # --- REGRESSION CASE ---
  preds <- stats::predict(model, newdata)
  res_df <- data.frame(Actual = yvec, Predicted = preds, Residuals = yvec - preds)

  p <- ggplot2::ggplot(res_df, ggplot2::aes(x = Predicted, y = Residuals)) +
    ggplot2::geom_point(alpha = 0.5, color = "steelblue") +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
    ggplot2::theme_minimal() +
    ggplot2::labs(title = "Residuals vs Predicted")

  list(Predictions = preds, ResidualsVsPredictedPlot = p)
}

# Internal helper: original class labels of a model trained by tuneTrain().
# Returns a named character vector (original labels named by the make.names()
# labels used by caret), or the identity map for other caret models.
.label_map <- function(model) {
  map <- model$originalLevels
  if (is.null(map)) map <- stats::setNames(model$levels, model$levels)
  map
}

# Internal helpers: replace the make.names() labels of a factor, or the column
# names of a class probability data frame, by the original ones.
# Labels missing from name_map are kept as they are.
.original_labels <- function(labels, name_map) {
  out <- unname(name_map[labels])
  ifelse(is.na(out), labels, out)
}
.relabel <- function(f, name_map) {
  levels(f) <- .original_labels(levels(f), name_map)
  f
}
.relabel_columns <- function(df, name_map) {
  colnames(df) <- .original_labels(colnames(df), name_map)
  df
}

# Internal helper shared by tuneTrain() and makePrediction(): One-vs-Rest ROC
# curves and AUC, plus the overall multiclass AUC of Hand & Till (2001).
# yvec: observed classes, with make.names() levels matching colnames(prob_mod).
# positive: make.names() name of the positive class, or NULL.
# name_map: display names, named by the make.names() levels.
# Classes evaluated: `positive` only when given; otherwise the first level for a
# binary target (both One-vs-Rest curves are mirror images with the same AUC),
# or every class for a multiclass target.
.roc_analysis <- function(yvec, prob_mod, positive = NULL, name_map) {
  levs <- levels(yvec)
  target_classes <- if (!is.null(positive)) positive
                    else if (length(levs) == 2) levs[1]
                    else levs

  roc_list <- lapply(target_classes, function(cl) {
    disp_name <- paste(name_map[[cl]], "vs Rest")
    is_cl <- factor(ifelse(yvec == cl, "class", "rest"), levels = c("rest", "class"))
    roc_obj <- pROC::roc(response = is_cl, predictor = prob_mod[[cl]],
                         levels = c("rest", "class"), direction = "<", quiet = TRUE)
    auc_val <- round(as.numeric(pROC::auc(roc_obj)), 4)
    plot_obj <- pROC::ggroc(roc_obj) +
      # Chance line, in data coordinates (ggroc() reverses the specificity axis)
      ggplot2::annotate("segment", x = 1, xend = 0, y = 0, yend = 1,
                        linetype = "dashed", colour = "grey") +
      ggplot2::theme_minimal() +
      ggplot2::labs(title = paste("ROC:", disp_name), subtitle = paste("AUC:", auc_val))
    list(auc = auc_val, plot = plot_obj, name = disp_name)
  })
  roc_names <- vapply(roc_list, `[[`, character(1), "name")

  list(
    AUC = stats::setNames(lapply(roc_list, `[[`, "auc"), roc_names),
    ROC_Curves = stats::setNames(lapply(roc_list, `[[`, "plot"), roc_names),
    # Mean of pairwise AUCs, insensitive to class imbalance.
    # Equals the usual AUC for two classes.
    AUC_HandTill = round(as.numeric(pROC::auc(
      pROC::multiclass.roc(response = yvec, predictor = prob_mod, quiet = TRUE)
    )), 4)
  )
}

# Internal helper shared by tuneTrain() and makePrediction(): histogram of
# predicted class probabilities, one panel per class.
# name_map: display names, named by probability column names.
.plot_probabilities <- function(prob_mod, name_map) {
  prob_df <- utils::stack(as.data.frame(prob_mod))
  colnames(prob_df) <- c("Probability", "Class")
  prob_df$Class <- factor(prob_df$Class, levels = names(name_map),
                          labels = as.character(name_map))

  ggplot2::ggplot(prob_df, ggplot2::aes(x = Probability, fill = Class, color = Class)) +
    ggplot2::geom_histogram(alpha = 0.4, position = "identity", binwidth = 0.05) +
    ggplot2::theme_bw() +
    ggplot2::scale_fill_brewer(palette = "Dark2") +
    ggplot2::scale_colour_brewer(palette = "Dark2") +
    ggplot2::facet_wrap(~ Class) +
    ggplot2::labs(title = "Probability Distribution", y = "Count")
}


#' @title Variable Importance and Predictions
#' @description `r lifecycle::badge("deprecated")`
#' `varimpPred` calculates variable importance and makes predictions. It returns a list containing a data frame of variable importance scores, predictions or class probabilities, and corresponding plots.
#' @param newdata A data frame. The test dataset.
#' @param y A character string. The name of the target variable.
#' @param positive A character string. The positive class for the target variable if `y` is a factor. Default: `NULL`.
#' @param model A model object. The trained model returned by `caret::train`.
#' @param scale A logical value. If `TRUE`, scales the variable importance values to between 0-100. Default: `FALSE`.
#' @param auc A logical value. If `TRUE`, calculates the area under the ROC curve (AUC) for classification models. Default: `FALSE`.
#' @param predict A logical value. If `TRUE`, calculates predictions or class probabilities. Default: `FALSE`.
#' @param type A character string. The type of prediction, e.g., `"prob"` or `"raw"`. Default: `"prob"`.
#' @param ... Additional arguments to be passed to `caret::varImp`.
#' @return A list containing variable importance scores, predictions, class probabilities, and corresponding plots.
#'
#' - For classification models, class probabilities and ROC curves are included if `predict = TRUE`.
#' - For regression models, predictions and residuals vs. predicted plots are included if `predict = TRUE`.
#'
#' @details This function uses `caret`, `ggplot2`, and `plotROC` for calculations and plotting. Variable importance is calculated based on the type of model.
#'
#' For example, for regression models, the absolute value of the t-statistic of each parameter is used in the importance calculation.
#' For classification models, a variable importance score is calculated for each class (except for some tree-based methods). 
#' See `caret::varImp` for details.
#' @author Zakaria Kehel, Bancy Ngatia, Khadija Aziz, Zainab Azough, Chafik Analy
#' @examples
#' data("septoriaDurumWC")
#'
#' # Train and tune a model (small settings to run quickly)
#' knn.fit <- tuneTrain(data = septoriaDurumWC, y = "ST_S", method = "knn",
#'                      positive = "R", number = 3, repeats = 1, length = 3)
#'
#' # Deprecated: use makePrediction() instead
#' knn.varimp <- varimpPred(newdata = knn.fit$`Test Data`, y = "ST_S",
#'                          positive = "R", model = knn.fit$Training,
#'                          auc = TRUE, predict = TRUE)
#' @seealso \code{\link[caret]{varImp}}, \code{\link[caret]{predict.train}}
#' @name varimpPred
#' @importFrom caret varImp predict.train
#' @importFrom utils stack
#' @importFrom stats reorder
#' @importFrom ggplot2 ggplot aes geom_histogram theme_bw scale_colour_brewer scale_fill_brewer labs coord_equal annotate geom_point
#' @importFrom plotROC geom_roc style_roc calc_auc
#' @export

varimpPred <- function(newdata, y, positive = NULL, model, scale = FALSE, auc = FALSE, predict = FALSE, type = "prob", ...) {
  # Deprecation message using lifecycle::deprecate_warn()
  lifecycle::deprecate_warn("2.0.0", "varimpPred()", "makePrediction()",
                            details = paste(
                              "The new function `makePrediction()` now returns only predictions. Variable importance scores can be extracted from `tuneTrain()` result.",
                              "To avoid breaking code, `varimpPred()` will still work in this version (2.0.0).",
                              "However, it is recommended to update your code to use `makePrediction()` to make predictions and `tuneTrain()` to extract variable importance scores."
                            ))
  # Validate inputs
  if (missing(newdata) || !is.data.frame(newdata)) {
    stop("'newdata' must be a data frame.")
  }
  if (missing(y) || !is.character(y)) {
    stop("'y' must be a character string specifying the target variable.")
  }
  if (missing(model)) {
    stop("Please provide a trained model in 'model'.")
  }
  
  yvec <- newdata[[y]]
  
  # Classification case
  if (is.factor(yvec)) {
    if (predict) {
      prob.mod <- as.data.frame(caret::predict.train(model, newdata, type = type))
      roc_curves <- list()
      auc_values <- list()
      
      if (auc) {
        for (class_name in colnames(prob.mod)) {
          roc_obj <- pROC::roc(
            yvec,
            prob.mod[[class_name]],
            levels = rev(levels(yvec)),
            direction = "<"
          )
          auc_values[[class_name]] <- round(pROC::auc(roc_obj), 4)
          roc_curves[[class_name]] <- pROC::ggroc(roc_obj) +
            ggplot2::labs(title = paste("ROC Curve for", class_name, "AUC:", auc_values[[class_name]])) +
            ggplot2::theme_minimal()
        }
      }
    }
    
    varimp <- caret::varImp(model, scale = scale, ...)
    varimp.mod <- data.frame(
      Variable = rownames(varimp$importance),
      Importance = varimp$importance[, positive]
    )
    plot.varimp <- ggplot2::ggplot(varimp.mod, ggplot2::aes(x = reorder(Variable, Importance), y = Importance)) +
      ggplot2::geom_bar(stat = "identity", fill = "steelblue") +
      ggplot2::theme_minimal() +
      ggplot2::coord_flip() +
      ggplot2::labs(title = "Variable Importance", x = "Variable", y = "Importance")
    
    prob.newdf <- utils::stack(prob.mod)
    colnames(prob.newdf) <- c("Probability", "Class")
    prob.plot <- ggplot2::ggplot(prob.newdf, ggplot2::aes(x = Probability, fill = Class, colour = Class)) +
      ggplot2::geom_histogram(alpha = 0.4, size = 1, position = "identity", binwidth = 0.05) +
      ggplot2::theme_bw() +
      ggplot2::scale_colour_brewer(palette = "Dark2") +
      ggplot2::scale_fill_brewer(palette = "Dark2") +
      ggplot2::labs(y = "Count")
    
    return(list(
      VariableImportance = varimp.mod,
      VariableImportancePlot = plot.varimp,
      ClassProbabilities = prob.mod,
      ClassProbabilitiesPlot = prob.plot,
      ROC_Curves = if (auc) roc_curves else NULL,
      AUC = if (auc) auc_values else NULL
    ))
  }
  
  # Regression case
  else if (is.numeric(yvec)) {
    varimp <- caret::varImp(model, scale = scale, ...)
    varimp.mod <- data.frame(
      Variable = rownames(varimp$importance),
      Importance = varimp$importance[, 1]
    )
    
    plot.varimp <- ggplot2::ggplot(varimp.mod, ggplot2::aes(x = reorder(Variable, Importance), y = Importance)) +
      ggplot2::geom_bar(stat = "identity", fill = "steelblue") +
      ggplot2::theme_minimal() +
      ggplot2::coord_flip() +
      ggplot2::labs(title = "Variable Importance", x = "Variable", y = "Importance")
    
    if (predict) {
      pred.mod <- caret::predict.train(model, newdata, type = "raw")
      resids <- newdata[[y]] - pred.mod
      respred.df <- data.frame(Residuals = resids, Predicted = pred.mod)
      respred.plot <- ggplot2::ggplot(respred.df, ggplot2::aes(x = Predicted, y = Residuals)) +
        ggplot2::geom_point(color = "blue") +
        ggplot2::theme_minimal() +
        ggplot2::labs(title = "Residuals vs Predicted", x = "Predicted", y = "Residuals")
      return(list(
        VariableImportance = varimp.mod,
        VariableImportancePlot = plot.varimp,
        Predictions = pred.mod,
        ResidualsVsPredictedPlot = respred.plot
      ))
    }
    
    return(list(
      VariableImportance = varimp.mod,
      VariableImportancePlot = plot.varimp
    ))
  }
  
  else {
    stop("Unsupported response variable type. 'y' must be numeric or a factor.")
  }
  
}
