#' @title Make Predictions
#' @description `makePrediction` makes predictions.
#'  It returns a list containing a data frame of predictions or class probabilities, and corresponding plots.
#' @param newdata A data frame. The test dataset.
#' @param y The name of the target variable.
#' @param positive The positive class for the target variable if `y` is a factor,
#'  given as one of the original levels of `y` (e.g. `"R"`).
#'  When supplied with `auc = TRUE`, a single One-vs-Rest ROC curve is computed
#'  for this class against all other classes combined. Default: `NULL`.
#' @param model A model object. The trained model returned by `caret::train`.
#' @param scale A logical value. If `TRUE`, scales the variable importance values to between 0-100.
#'  Default: `FALSE`.
#' @param auc A logical value.
#'  If `TRUE`, calculates the area under the ROC curve (AUC) for classification models:
#'  One-vs-Rest ROC curves for `positive` if it is given, otherwise for every class
#'  (for a binary target, a single curve for the first level of `y`),
#'  plus the overall multiclass AUC of Hand & Till (2001) (`AUC_HandTill`), which is
#'  not affected by class imbalance. Default: `FALSE`.
#' @return A list containing predictions, class probabilities, and corresponding plots.
#'
#' - For classification models, class probabilities and ROC curves are included.
#' - For regression models, predictions and residuals vs. predicted plots are included.
#'
#' @details This function uses `caret`, `ggplot2`, and `plotROC` for calculations and plotting.
#'
#' @author Zakaria Kehel, Bancy Ngatia, Khadija Aziz, Zainab Azough, Chafik Analy, Khadija Aouzal
#' @examples
#' # Example for classification model
#' data("septoriaDurumWC")
#' split.data <- splitData(septoriaDurumWC, seed = 1234, y = "ST_S", p = 0.7)
#' ctrl <- caret::trainControl(method = "cv", number = 3, classProbs = TRUE)
#'
#' knn.mod <- caret::train(ST_S ~ ., data = split.data$trainset, method = "knn",
#'                         trControl = ctrl)
#' knn.pred <- makePrediction(newdata = split.data$testset, y = "ST_S",
#'                            positive = "R", model = knn.mod)
#' head(knn.pred$ClassProbabilities)
#'
#' # Example with SVM and ROC curve
#' if (requireNamespace("e1071", quietly = TRUE)) {
#'   svm.mod <- caret::train(ST_S ~ ., data = split.data$trainset,
#'                           method = "svmLinear2", trControl = ctrl)
#'   svm.pred <- makePrediction(newdata = split.data$testset, y = "ST_S",
#'                              positive = "R", model = svm.mod, auc = TRUE)
#'   svm.pred$AUC
#' }
#' @seealso \code{\link[caret]{predict.train}}
#' @name makePrediction
#' @importFrom caret predict.train
#' @importFrom utils stack
#' @importFrom stats reorder
#' @importFrom ggplot2 ggplot aes geom_histogram theme_bw scale_colour_brewer scale_fill_brewer labs coord_equal annotate geom_point
#' @importFrom plotROC geom_roc style_roc calc_auc
#' @export

makePrediction <- function(newdata, y, positive = NULL, model, scale = FALSE, auc = FALSE) {
  
  # Validate inputs
  if (missing(newdata) || !is.data.frame(newdata)) stop("'newdata' must be a data frame.")
  if (missing(y) || !is.character(y)) stop("'y' must be a character string for target variable.")
  if (missing(model)) stop("Please provide a trained model.")
  if (!y %in% names(newdata)) stop("Target '", y, "' not found in newdata.")
  
  yvec <- newdata[[y]]
  
  # --- CLASSIFICATION CASE ---
  if (is.factor(yvec)) {
    # Harmonize levels (e.g., "1" -> "X1") to match how the model was trained
    orig_levels <- levels(yvec)
    valid_levels <- make.names(orig_levels)
    name_map <- setNames(orig_levels, valid_levels) # For mapping back in plots
    
    newdata_clean <- newdata
    levels(newdata_clean[[y]]) <- valid_levels
    yvec_clean <- newdata_clean[[y]]
    
    # Generate probabilities
    prob_mod <- as.data.frame(stats::predict(model, newdata_clean, type = "prob"))
    # Column names follow the levels the model was trained on (raw or make.names()-ed);
    # harmonize them so they always match valid_levels
    colnames(prob_mod) <- make.names(colnames(prob_mod))
    
    res <- list(ClassProbabilities = prob_mod)
    
    # ROC and AUC Calculation
    if (auc) {
      # Classes to evaluate: the positive class only, or every class
      if (!is.null(positive)) {
        if (!positive %in% orig_levels) {
          stop("'positive' must be one of the levels of '", y, "': ",
               paste(orig_levels, collapse = ", "))
        }
        target_classes <- valid_levels[match(positive, orig_levels)]
      } else if (length(valid_levels) == 2) {
        # Binary: both One-vs-Rest curves are mirror images with the same AUC,
        # so keep only the first level (caret's default event class)
        target_classes <- valid_levels[1]
      } else {
        target_classes <- valid_levels
      }

      # One-vs-Rest ROC: each target class against all other classes combined
      roc_list <- lapply(target_classes, function(cl) {
        disp_name <- paste(name_map[[cl]], "vs Rest")
        is_cl <- factor(ifelse(yvec_clean == cl, "class", "rest"),
                        levels = c("rest", "class"))
        roc_obj <- pROC::roc(response = is_cl, predictor = prob_mod[[cl]],
                             levels = c("rest", "class"), direction = "<", quiet = TRUE)
        auc_val <- round(as.numeric(pROC::auc(roc_obj)), 4)
        plot_obj <- pROC::ggroc(roc_obj) +
          ggplot2::theme_minimal() +
          ggplot2::labs(title = paste("ROC:", disp_name), subtitle = paste("AUC:", auc_val))
        list(auc = auc_val, plot = plot_obj, name = disp_name)
      })

      res$AUC <- setNames(lapply(roc_list, `[[`, "auc"), sapply(roc_list, `[[`, "name"))
      res$ROC_Curves <- setNames(lapply(roc_list, `[[`, "plot"), sapply(roc_list, `[[`, "name"))

      # Overall multiclass AUC (Hand & Till, 2001): mean of pairwise AUCs,
      # insensitive to class imbalance. Equals the usual AUC for two classes.
      res$AUC_HandTill <- round(as.numeric(pROC::auc(
        pROC::multiclass.roc(response = yvec_clean, predictor = prob_mod, quiet = TRUE)
      )), 4)
    }
    
    # Probability Distribution Plot
    prob_df <- utils::stack(prob_mod)
    colnames(prob_df) <- c("Probability", "Class")
    prob_df$Class <- factor(prob_df$Class, levels = names(name_map), labels = name_map)
    
    res$ClassProbabilitiesPlot <- ggplot2::ggplot(prob_df, ggplot2::aes(x = Probability, fill = Class, color = Class)) +
      ggplot2::geom_histogram(alpha = 0.4, position = "identity", binwidth = 0.05) +
      ggplot2::theme_bw() +
      ggplot2::scale_fill_brewer(palette = "Dark2") +
      ggplot2::scale_colour_brewer(palette = "Dark2") +
      ggplot2::labs(title = "Probability Distribution", y = "Count")
    
    return(res)
  }
  
  # --- REGRESSION CASE ---
  else if (is.numeric(yvec)) {
    preds <- stats::predict(model, newdata)
    res_df <- data.frame(Actual = yvec, Predicted = preds, Residuals = yvec - preds)
    
    p <- ggplot2::ggplot(res_df, ggplot2::aes(x = Predicted, y = Residuals)) +
      ggplot2::geom_point(alpha = 0.5, color = "steelblue") +
      ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
      ggplot2::theme_minimal() +
      ggplot2::labs(title = "Residuals vs Predicted")
    
    return(list(Predictions = preds, ResidualsVsPredictedPlot = p))
  }
  
  else {
    stop("Unsupported response type. 'y' must be numeric or factor.")
  }
}


#' @title Variable Importance and Predictions
#' @description `varimpPred` calculates variable importance and makes predictions. It returns a list containing a data frame of variable importance scores, predictions or class probabilities, and corresponding plots.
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
#' # Example for classification model
#' data("septoriaDurumWC")
#' split.data <- splitData(septoriaDurumWC, seed = 1234, y = "ST_S", p = 0.7)
#' ctrl <- caret::trainControl(method = "cv", number = 3, classProbs = TRUE)
#'
#' knn.mod <- caret::train(ST_S ~ ., data = split.data$trainset, method = "knn",
#'                         trControl = ctrl)
#' knn.varimp <- varimpPred(newdata = split.data$testset, y = "ST_S",
#'                          positive = "R", model = knn.mod, predict = TRUE)
#'
#' # Example with SVM and ROC curve
#' if (requireNamespace("e1071", quietly = TRUE)) {
#'   svm.mod <- caret::train(ST_S ~ ., data = split.data$trainset,
#'                           method = "svmLinear2", trControl = ctrl)
#'   svm.varimp <- varimpPred(newdata = split.data$testset, y = "ST_S",
#'                            positive = "R", model = svm.mod,
#'                            auc = TRUE, predict = TRUE)
#' }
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
