# Keep the fitted steps in their original order, including censor-only
# times and both sides of a jump. Do not reconstruct or resample the curve.
.fw_survival_tables <- function(x) {
  if (inherits(x, "survfit")) {
    if (!requireNamespace("survival", quietly = TRUE) || is.null(x$surv) ||
        !is.null(dim(x$surv)) || inherits(x, c("survfitms", "survfitcox"))) {
      stop("Publish a reviewed curve summary for multi-state or predicted survival.", call. = FALSE)
    }
    data <- data.frame(time = x$time, at_risk = x$n.risk, events = x$n.event,
                       censored = x$n.censor, survival = x$surv)
    if (!is.null(x$strata)) data$stratum <- rep(names(x$strata), times = x$strata)
    if (!is.null(x$n.enter)) data$entered <- x$n.enter
    title <- "Survival by time"
    if (!is.null(x$lower) && !is.null(x$upper)) {
      data$lower <- x$lower
      data$upper <- x$upper
      title <- paste0(title, " (", 100 * x$conf.int, "% intervals)")
    }
    return(list(.fw_result_table(data, title)))
  }
  if (inherits(x, "survdiff")) {
    observed <- if (is.matrix(x$obs)) rowSums(x$obs) else x$obs
    expected <- if (is.matrix(x$exp)) rowSums(x$exp) else x$exp
    df <- if (length(x$n) == 1L) 1L else sum(expected > 0) - 1L
    test <- data.frame(chisq = x$chisq, df = df,
                       p_value = x$pvalue %||% stats::pchisq(x$chisq, df, lower.tail = FALSE))
    groups <- data.frame(group = names(x$n) %||% seq_along(x$n), n = as.numeric(x$n),
                         observed = as.numeric(observed), expected = as.numeric(expected))
    return(list(.fw_result_table(test, "Survival curve comparison"),
                .fw_result_table(groups, "Observed and expected events")))
  }
  if (inherits(x, "cox.zph")) return(.fw_result_matrix(x$table, "Proportional hazards test"))
  if (inherits(x, "cuminc")) {
    curves <- unclass(x)
    curves$Tests <- NULL
    values <- lapply(names(curves), function(label) {
      curve <- curves[[label]]
      data.frame(group_cause = label, time = curve$time, incidence = curve$est,
                 variance = curve$var, std_error = sqrt(curve$var))
    })
    tables <- list(.fw_result_table(do.call(rbind, values), "Cumulative incidence"))
    if (!is.null(x$Tests)) tables[[2]] <- .fw_result_table(x$Tests, "Gray's test", "cause")
    return(tables)
  }
  NULL
}
