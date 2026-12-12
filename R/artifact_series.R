# An explicitly shared series is data. A forecast or fitted time-series
# model gets a separate summary, excluding the observed history.
.fw_series_frame <- function(x) {
  if (inherits(x, "zoo")) {
    if (!requireNamespace("zoo", quietly = TRUE)) stop("Install zoo to preserve the time index.", call. = FALSE)
    index <- zoo::index(x)
    if (!inherits(index, c("Date", "POSIXt"))) index <- as.character(index)
    values <- zoo::coredata(x)
  } else {
    index <- as.numeric(stats::time(x))
    values <- as.vector(x)
    if (is.matrix(x)) values <- matrix(values, nrow(x), dimnames = list(NULL, colnames(x)))
  }
  data <- if (is.matrix(values)) as.data.frame(values) else data.frame(value = values)
  rownames(data) <- NULL
  if (inherits(x, "ts")) {
    data <- data.frame(time = index, frequency = stats::frequency(x), data)
  } else {
    data <- data.frame(time = index, data)
  }
  data
}

.fw_series_tables <- function(x) {
  if (inherits(x, "forecast")) {
    if (!inherits(x$mean, "ts") || !is.null(dim(x$mean))) return(NULL)
    data <- data.frame(time = as.numeric(stats::time(x$mean)), forecast = as.numeric(x$mean))
    for (bound in c("lower", "upper")) {
      values <- x[[bound]]
      if (is.null(values)) next
      for (i in seq_len(ncol(values))) {
        data[[paste(bound, x$level[i], "%")]] <- as.numeric(values[, i])
      }
    }
    return(list(.fw_result_table(data, "Forecast intervals")))
  }
  if (inherits(x, "stl")) {
    series <- x$time.series
    data <- data.frame(component = colnames(series), std_dev = apply(series, 2L, stats::sd))
    return(list(.fw_result_table(data, "STL component variation")))
  }
  if (inherits(x, "Arima")) {
    estimates <- x$coef
    data <- data.frame(term = names(estimates), estimate = as.numeric(estimates))
    if (length(x$var.coef)) data$std_error <- sqrt(diag(x$var.coef))[data$term]
    return(list(.fw_result_table(data, "ARIMA coefficients")))
  }
  if (inherits(x, "HoltWinters")) {
    data <- data.frame(alpha = x$alpha, beta = x$beta, gamma = x$gamma, sse = x$SSE)
    return(list(.fw_result_table(data, "Holt-Winters smoothing")))
  }
  if (inherits(x, "varest")) {
    return(lapply(names(x$varresult), function(name) {
      .fw_result_table(summary(x$varresult[[name]])$coefficients, paste("VAR", name), "term")
    }))
  }
  if (inherits(x, "acf") && prod(dim(x$acf)[2:3]) == 1L) {
    data <- data.frame(lag = as.numeric(x$lag), value = as.numeric(x$acf))
    return(list(.fw_result_table(data, paste("Autocorrelation", x$type))))
  }
  NULL
}
