#' @title Performance Measures for classification tasks
#' @description `r lifecycle::badge("deprecated")`
#'
#'  `getMetrics()` is deprecated: the confusion matrix and performance measures of a
#'  model are returned by [tuneTrain()] (`ModelQuality`), and models are compared with
#'  [modelingSummary()].
#'
#'  This function allows to obtain performance measures from Confusion Matrix,
#'  it returns a data frame containing performance measures from the confusion matrix given by the \code{caret} package.
#' @param y expression. The class variable.
#' @param yhat expression. The vector of predicted values.
#' @param classtype character or numeric. The number of levels in \code{y}.
#' @return Outputs an object with performance measures calculated from the confusion matrix
#'  given by the \code{caret} package. A data frame is the resulting output with the first column
#'  giving the name of the performance measure, and the second column giving the corresponding value.
#' @details \code{getMetrics} works with target variables that have two, three, four, six or eight classes.
#'
#' The function relies on the \code{caret} package to obtain the confusion matrix
#'  from which performance measures are extracted. It can be run for several algorithms,
#'  and the results combined into one data frame for easier comparison (see section 'Examples').
#'
#' Predictions have to be obtained beforehand and used as input for \code{yhat}.
#'  The \code{predict.train} function in \code{caret} should be run without argument \code{type} when obtaining the predictions.
#' @author Zakaria Kehel, Bancy Ngatia, Khadija Aziz, Chafik Analy
#' @examples
#' # Split data and train a quick KNN model
#' data(septoriaDurumWC)
#' set.seed(1234)
#' idx <- caret::createDataPartition(septoriaDurumWC$ST_S, p = 0.7, list = FALSE)
#' data.train <- as.data.frame(septoriaDurumWC[idx, ])
#' data.test <- as.data.frame(septoriaDurumWC[-idx, ])
#'
#' knn.mod <- caret::train(ST_S ~ ., data = data.train, method = "knn",
#'                         trControl = caret::trainControl(method = "cv", number = 3))
#'
#' # Get performance measures from the predictions
#' pred.knn <- predict(knn.mod, newdata = data.test)
#' metrics.knn <- getMetrics(y = data.test$ST_S, yhat = pred.knn, classtype = 2)
#' metrics.knn
#' @seealso
#'  \code{\link[caret]{confusionMatrix}}
#' @name getMetrics
#' @importFrom caret confusionMatrix
#' @importFrom stats xtabs
#' @export

getMetrics <- function(y, yhat, classtype) {

  lifecycle::deprecate_warn("2.0.0", "getMetrics()", "tuneTrain()",
    details = paste("Performance measures are returned by `tuneTrain()` in `ModelQuality`;",
                    "use `modelingSummary()` to compare several models."))
  cm = caret::confusionMatrix(stats::xtabs(~ yhat + y))
  accu = data.frame(measures = "Accuracy", values = format(data.frame(cm$overall)[1, ], digits = 3))
  lcl = format(data.frame(cm$overall)[3, ], digits = 3)
  ucl = format(data.frame(cm$overall)[4, ], digits = 3)
  ci = data.frame(measures = "95% CI", values = paste0("(", lcl, ", ", ucl, ")"))
  nir = data.frame(measures = "No Information Rate", values = format(data.frame(cm$overall)[5, ], digits = 3))
  pval = data.frame(measures = "P-Value [Acc > NIR]", values = data.frame(cm$overall)[6, ])
  kap = data.frame(measures = "Kappa", values = format(data.frame(cm$overall)[2, ], digits = 3))
  
  if (length(yhat) == length(y)){
    if( classtype == 2) {
      s = data.frame(format(data.frame(cm$byClass)[1:2, 1], digits = 3))
      rownames(s) <- c("Sensitivity", "Specificity")
      colnames(s) <- "1"
    } 
    else {
      
      sensitivity <- as.data.frame(format(cm$byClass[,1],digits = 3))
      rownames(sensitivity) <- paste("Sensitivity",sprintf("Class %s",seq(1:classtype)), sep = " ")
      colnames(sensitivity) <- "Metrics"
      
      specificity <- as.data.frame(format(cm$byClass[,2],digits = 3))
      rownames(specificity) <- paste("Specificity",sprintf("Class %s",seq(1:classtype)),sep = " ")
      colnames(specificity) <- "Metrics"
      
      recall <- as.data.frame(format(cm$byClass[,6],digits = 3))
      rownames(recall) <- paste("Recall",sprintf("Class %s",seq(1:classtype)),sep = " ")
      colnames(recall) <- "Metrics"
      
      balancedAccuracy <- as.data.frame(format(cm$byClass[,11],digits = 3))
      rownames(balancedAccuracy) <- paste("balanced Accuracy",sprintf("Class %s",seq(1:classtype)),sep = " ")
      colnames(balancedAccuracy) <- "Metrics"
      
      s <- rbind(sensitivity,specificity,recall,balancedAccuracy)
    }
    
    table1 = as.data.frame.matrix(cm$table)
    measures = rbind(accu[1], ci[1], nir[1], pval[1], kap[1])
    values = rbind(as.character(as.factor(accu$values)), as.character(as.factor(ci$values)), as.character(as.factor(nir$values)), format(as.numeric(as.character(pval$values), 3)), as.character(as.factor(kap$values)))
    metrics.df = as.data.frame(values)
    row.names(metrics.df)<- measures$measures
    colnames(metrics.df) <- "Metrics"
    colnames(s) <- "Metrics"
    metrics.df2 = rbind(metrics.df,s)
    metrics.df3 <- NULL
    metrics.df3$Metrics <- metrics.df2
    metrics.df3$CM <- table1
    
    
    return(metrics.df3)
    
  }
}
