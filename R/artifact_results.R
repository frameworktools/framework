# Additional result types produce ordinary artifact tables. Select fields
# locally. Never hand the serializer an entire fit, summary, or model frame.
.fw_result_table <- function(data, title, key = NULL) {
  if (!is.null(key)) {
    labels <- rownames(data)
    if (is.null(labels)) labels <- as.character(seq_len(nrow(data)))
    data <- data.frame(stats::setNames(list(labels), key), as.data.frame(data, optional = TRUE),
                       row.names = NULL, check.names = FALSE)
  }
  if (!is.data.frame(data) || !ncol(data)) {
    stop("No supported result columns. Publish a reviewed summary table.", call. = FALSE)
  }
  .fw_artifact_table(data, title)
}

.fw_result_matrix <- function(x, title, key = "term") {
  if (!is.matrix(x) && !is.data.frame(x)) {
    stop("No coefficient matrix available. Publish a reviewed summary table.", call. = FALSE)
  }
  list(.fw_result_table(x, title, key))
}

# These classes have specialized inference. Preserve the package's own
# column labels and intervals instead of manufacturing normal Wald tests.
.fw_regression_tables <- function(x) {
  # A restored fit may lack the package's registered method. Never fall
  # through to summary.default or a different parent-class summary.
  methods <- intersect(class(x), c("svyglm", "geeglm", "lme", "gls", "glmmTMB", "betareg",
                                   "zeroinfl", "rlm", "lm_robust", "clm", "plm"))
  if (length(methods) && is.null(utils::getS3method("summary", methods[1], optional = TRUE))) {
    stop("Load the package that created this fit before publishing.", call. = FALSE)
  }
  if (inherits(x, "summary.glm")) return(.fw_result_matrix(x$coefficients, "GLM coefficients"))
  if (inherits(x, "summary.lm")) return(.fw_result_matrix(x$coefficients, "Linear model coefficients"))
  if (inherits(x, "svyglm")) {
    design <- if (inherits(x$survey.design, "svyrep.design")) "replicate weights" else "survey design"
    return(.fw_result_matrix(summary(x)$coefficients, paste("Survey GLM,", design, x$family$family, x$family$link)))
  }
  if (inherits(x, "geeglm")) {
    title <- paste("GEE,", x$family$family, x$family$link, "with", x$corstr, "working correlation")
    return(.fw_result_matrix(summary(x)$coefficients, title))
  }
  if (inherits(x, "ols") && inherits(x, "rms")) {
    return(.fw_result_matrix(cbind(estimate = x$coefficients, std_error = sqrt(diag(x$var))), "rms least squares"))
  }
  if (inherits(x, "mlm") && !inherits(x, "manova")) {
    fits <- summary(x)
    return(lapply(seq_along(fits), function(i) {
      .fw_result_table(fits[[i]]$coefficients, names(fits)[i], "term")
    }))
  }
  if (inherits(x, c("lme", "gls"))) {
    title <- if (inherits(x, "lme")) "Mixed model fixed effects" else "Generalized least squares"
    return(.fw_result_matrix(summary(x)$tTable, paste(title, x$method)))
  }
  if (inherits(x, c("glmmTMB", "betareg", "zeroinfl"))) {
    components <- summary(x)$coefficients
    keys <- intersect(c("cond", "zi", "disp", "mean", "precision", "count", "zero"), names(components))
    keys <- keys[vapply(components[keys], function(m) is.matrix(m) && nrow(m) > 0L, logical(1))]
    if (!length(keys)) stop("No supported coefficient components.", call. = FALSE)
    labels <- c(cond = "conditional", zi = "zero inflation", disp = "dispersion")
    return(lapply(keys, function(key) {
      component <- if (key %in% names(labels)) labels[[key]] else key
      .fw_result_table(components[[key]], paste(class(x)[1], component), "term")
    }))
  }
  if (inherits(x, "rma.uni")) {
    estimates <- data.frame(term = rownames(x$b), estimate = as.numeric(x$b), std_error = x$se,
                            statistic = x$zval, p_value = x$pval, conf_low = x$ci.lb, conf_high = x$ci.ub)
    return(list(.fw_result_table(estimates, paste("Meta-analysis", x$method)),
                .fw_result_table(data.frame(studies = x$k, tau_squared = x$tau2, I_squared = x$I2),
                                 "Heterogeneity")))
  }
  if (inherits(x, "lavaan")) {
    if (!requireNamespace("lavaan", quietly = TRUE)) stop("Install lavaan to publish this fit.", call. = FALSE)
    estimates <- lavaan::parameterEstimates(x)
    fields <- c("lhs", "op", "rhs", "group", "level", "est", "se", "z", "pvalue", "ci.lower", "ci.upper")
    return(list(.fw_result_table(estimates[intersect(fields, names(estimates))], "Structural model parameters")))
  }
  if (inherits(x, "rq")) {
    # Default summary.rq may refit by evaluating the original data call.
    return(.fw_result_matrix(cbind(estimate = stats::coef(x)), paste("Quantile regression, tau =", x$tau)))
  }
  if (inherits(x, "loess")) {
    return(list(.fw_result_table(data.frame(n = x$n, effective_parameters = x$enp,
                                            residual_scale = x$s, span = x$pars$span), "LOESS fit")))
  }
  titles <- c(rlm = "Robust linear regression", lm_robust = "Linear regression with robust errors",
              nls = "Nonlinear least squares", clm = "Cumulative link model", plm = "Panel regression")
  type <- intersect(class(x), names(titles))
  if (length(type)) {
    title <- titles[[type[1]]]
    if (inherits(x, "lm_robust")) title <- paste(title, x$se_type)
    if (inherits(x, "clm")) title <- paste(title, x$link)
    return(.fw_result_matrix(summary(x)$coefficients, title))
  }
  NULL
}

.fw_comparison_tables <- function(x) {
  multiple <- inherits(x, "fixest_multi")
  if (!multiple && (!identical(class(x), "list") || !length(x) ||
                    is.null(names(x)) || anyNA(names(x)) || any(!nzchar(names(x))) ||
                    anyDuplicated(names(x)))) return(NULL)
  tables <- list()
  for (i in seq_along(x)) {
    fit <- x[[i]]
    parts <- .fw_regression_tables(fit)
    if (is.null(parts)) {
      result <- .fw_artifact_model(fit)
      parts <- Filter(function(t) identical(t$role, "coefficients"), result$tables)
    }
    if (!length(parts)) return(NULL)
    if (length(tables) + length(parts) > 10L) {
      stop("Split this comparison into publications of at most ten result tables.", call. = FALSE)
    }
    label <- names(x)[i]
    if (!length(label) || is.na(label) || !nzchar(label)) label <- paste("Model", i)
    for (part in parts) {
      part$title <- paste(label, part$title, sep = " - ")
      tables[[length(tables) + 1L]] <- part
    }
  }
  tables
}

.fw_result_tables <- function(x) {
  if (inherits(x, "framework_display_table")) {
    return(list(.fw_result_table(x$cells, x$caption %||% "Table")))
  }
  if (inherits(x, "aovlist")) return(.fw_artifact_anova_tables(summary(x)))
  if (inherits(x, "manova")) return(.fw_result_matrix(summary(x)$stats, "MANOVA (Pillai)"))
  if (inherits(x, "TukeyHSD")) {
    return(lapply(names(x), function(name) {
      .fw_result_table(x[[name]], paste("Tukey HSD", name), "contrast")
    }))
  }
  if (inherits(x, "emmGrid")) {
    result <- summary(x)
    if (!inherits(result, "summary_emm")) stop("Load emmeans to summarize this grid.", call. = FALSE)
    title <- if ("contrast" %in% names(result)) "Contrasts" else "Estimated marginal means"
    adjustment <- attr(result, "adjust", exact = TRUE)
    if (length(adjustment) == 1L) title <- paste(title, "with adjustment", adjustment)
    return(list(.fw_result_table(as.data.frame(result), title)))
  }
  if (inherits(x, "mipo")) {
    pooled <- summary(x)
    fields <- c("term", "estimate", "std.error", "statistic", "df", "p.value")
    return(list(.fw_result_table(pooled[fields], paste("Pooled estimates across", x$m, "imputations"))))
  }
  if (inherits(x, c("matchit", "weightit"))) {
    weights <- x$weights
    if (!is.numeric(weights) || !length(weights) || !all(is.finite(weights)) || !any(weights > 0)) {
      stop("Publish a reviewed weight summary for this design.", call. = FALSE)
    }
    data <- data.frame(n = length(weights), positive_weights = sum(weights > 0),
                       effective_sample_size = sum(weights)^2 / sum(weights^2))
    return(list(.fw_result_table(data, "Matching or weighting, overall weight summary")))
  }
  if (inherits(x, "boot") && is.matrix(x$t)) {
    return(list(.fw_result_table(data.frame(statistic = seq_along(x$t0), estimate = as.numeric(x$t0),
                                           std_error = apply(x$t, 2L, stats::sd, na.rm = TRUE)), "Bootstrap")))
  }
  .fw_survival_tables(x) %||% .fw_regression_tables(x) %||% .fw_comparison_tables(x) %||%
    .fw_prediction_tables(x) %||% .fw_series_tables(x)
}
