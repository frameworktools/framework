# Only aggregate performance, parameter paths, and feature summaries belong
# here. In particular, never serialize a tree, support vector or recipe.
.fw_prediction_tables <- function(x) {
  if (inherits(x, c("workflow", "model_fit"))) {
    if (inherits(x, "workflow")) x <- x$fit$fit
    if (!inherits(x, "model_fit") || is.null(x$fit)) stop("Fit the model before publishing.", call. = FALSE)
    engine <- x$fit
    if (inherits(engine, c("workflow", "model_fit"))) return(NULL)
    result <- .fw_regression_tables(engine) %||% .fw_prediction_tables(engine)
    if (!is.null(result)) return(result)
    return(.fw_artifact_model(engine)$tables)
  }
  if (inherits(x, "conf_mat")) {
    return(list(.fw_result_table(.fw_artifact_contingency(x$table), "Confusion matrix")))
  }
  if (inherits(x, "roc") && !is.null(x$auc)) {
    if (!identical(attr(x$auc, "partial.auc"), FALSE) && !is.null(attr(x$auc, "partial.auc"))) {
      stop("Publish a labeled partial AUC table including its bounds.", call. = FALSE)
    }
    data <- data.frame(auc = as.numeric(x$auc), percent = isTRUE(x$percent),
                       cases = length(x$cases), controls = length(x$controls))
    return(list(.fw_result_table(data, "Area under the ROC curve")))
  }
  if (inherits(x, "rpart")) {
    tables <- list(.fw_result_table(data.frame(method = x$method, nodes = nrow(x$frame),
                                               leaves = sum(x$frame$var == "<leaf>")), "Decision tree"))
    if (!is.null(x$cptable)) tables[[2]] <- .fw_result_table(as.data.frame(x$cptable), "Complexity and error")
    return(c(tables, .fw_importance(x$variable.importance)))
  }
  if (inherits(x, "randomForest")) {
    data <- data.frame(type = x$type, trees = x$ntree, mtry = x$mtry)
    if (!is.null(x$mse)) data$oob_mse <- utils::tail(x$mse, 1L)
    if ("OOB" %in% colnames(x$err.rate)) data$oob_error <- utils::tail(x$err.rate[, "OOB"], 1L)
    tables <- list(.fw_result_table(data, "Random forest"))
    if (!is.null(x$importance)) tables[[2]] <- .fw_result_table(x$importance, "Variable importance", "feature")
    return(tables)
  }
  if (inherits(x, "ranger")) {
    data <- data.frame(type = x$treetype, trees = x$num.trees, mtry = x$mtry, n = x$num.samples)
    data$oob_error <- x$prediction.error
    return(c(list(.fw_result_table(data, "Random forest")), .fw_importance(x$variable.importance)))
  }
  if (inherits(x, "xgb.Booster")) {
    if (!requireNamespace("xgboost", quietly = TRUE)) stop("Install xgboost to publish this fit.", call. = FALSE)
    importance <- as.data.frame(xgboost::xgb.importance(model = x))
    fields <- intersect(c("Feature", "Gain", "Cover", "Frequency", "Weight", "Class"), names(importance))
    return(list(.fw_result_table(importance[fields], "XGBoost feature importance")))
  }
  if (inherits(x, "svm")) {
    data <- data.frame(support_vectors = x$tot.nSV, cost = x$cost, gamma = x$gamma)
    return(list(.fw_result_table(data, "Support vector machine")))
  }
  if (inherits(x, "cv.glmnet")) {
    path <- data.frame(lambda = x$lambda, mean = x$cvm, std_error = x$cvsd,
                       minimum = x$lambda == x$lambda.min, one_se = x$lambda == x$lambda.1se)
    return(list(.fw_result_table(path, paste("Cross-validation", x$name))))
  }
  if (inherits(x, "glmnet")) {
    path <- data.frame(lambda = x$lambda, nonzero = x$df, deviance_ratio = x$dev.ratio)
    return(list(.fw_result_table(path, "Regularization path")))
  }
  if (inherits(x, "lda")) return(.fw_result_matrix(x$scaling, "Discriminant coefficients", "feature"))
  if (inherits(x, "nnet") && !inherits(x, "multinom")) {
    data <- data.frame(inputs = x$n[1], hidden = x$n[2], outputs = x$n[3],
                       objective = x$value, convergence = x$convergence)
    return(list(.fw_result_table(data, "Neural network")))
  }
  if (inherits(x, "prcomp")) {
    data <- data.frame(component = seq_along(x$sdev), standard_deviation = x$sdev,
                       variance_fraction = x$sdev^2 / sum(x$sdev^2))
    return(list(.fw_result_table(data, "Principal components"),
                .fw_result_table(x$rotation, "Component loadings", "feature")))
  }
  if (inherits(x, "factanal")) return(.fw_result_matrix(unclass(x$loadings), "Factor loadings", "feature"))
  if (inherits(x, "kmeans")) {
    data <- data.frame(cluster = seq_along(x$size), n = x$size, within_ss = x$withinss)
    return(list(.fw_result_table(data, "K-means clusters")))
  }
  if (inherits(x, "hclust")) {
    return(list(.fw_result_table(data.frame(method = x$method, n = length(x$order),
                                             max_height = max(x$height)), "Hierarchical clustering")))
  }
  if (inherits(x, "corr.test")) return(.fw_result_matrix(x$r, "Correlations", "variable"))
  NULL
}

.fw_importance <- function(x) {
  if (!length(x)) return(list())
  data <- data.frame(feature = names(x) %||% seq_along(x), importance = as.numeric(x))
  list(.fw_result_table(data[order(-data$importance), ], "Variable importance"))
}
