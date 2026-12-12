# Inspect the payload, including ancillary files, for private model state.
sharing_document <- function(x) {
  stage <- withr::local_tempdir()
  path <- .fw_artifact_file(x, stage, cloud = TRUE)
  jsonlite::read_json(path)
}

test_that("model summaries and comparisons only carry coefficient tables", {
  d <- mtcars
  rownames(d) <- paste0("secret-subject-", seq_len(nrow(d)))
  fit <- stats::lm(mpg ~ wt, d)
  logit <- stats::glm(am ~ wt, data = d, family = stats::binomial())
  summary_fit <- summary(fit)
  summary_fit$private <- "private-summary"
  result <- sharing_document(summary_fit)
  expect_identical(result$kind, "table")
  expect_equal(result$tables[[1]]$rows[[2]][[2]], unname(stats::coef(fit)[2]))
  expect_no_match(as.character(jsonlite::toJSON(result)), "private-summary|secret-subject|residuals")
  models <- list(first = fit, second = logit)
  bundle <- .fw_bundle_build(models)
  on.exit(unlink(bundle$path, recursive = TRUE))
  expect_false(file.exists(file.path(bundle$path, "data.csv")))
  tables <- jsonlite::read_json(file.path(bundle$path, "representation.json"))$tables
  expect_length(tables, 2)
  expect_match(tables[[1]]$title, "first")
  expect_match(tables[[2]]$title, "second")
  expect_equal(tables[[2]]$rows[[2]][[2]], unname(stats::coef(logit)[2]))
  for (file in list.files(bundle$path, recursive = TRUE, full.names = TRUE)) {
    expect_no_match(paste(readLines(file, warn = FALSE), collapse = ""), "secret-subject|fitted.values|residuals")
  }
  expect_null(.fw_artifact_structured(list(model = fit, data = d)))
  expect_null(.fw_artifact_structured(list(fit, logit)))
  expect_null(.fw_artifact_structured(structure(fit, class = c("other_model", "lm"))))
})

test_that("random effect groups publish counts without identifiers", {
  skip_if_not_installed("lme4")
  d <- lme4::sleepstudy
  d$Subject <- factor(paste0("secret-id-", d$Subject))
  attr(d$Subject, "label") <- "secret-label"
  fit <- lme4::lmer(Reaction ~ Days + (1 | Subject), d)
  fit_document <- sharing_document(fit)
  group <- Filter(function(v) identical(v$role, "group"), fit_document$variables)[[1]]
  expect_identical(group$summary$distinct, 18L)
  expect_null(group$levels)
  expect_null(group$summary$top)
  expect_identical(group$label, "secret-label")
  expect_no_match(as.character(jsonlite::toJSON(fit_document)), "secret-id")
  numeric_group <- .fw_mv_variable("subject", "group", c(8888, 9999), "secret")
  expect_identical(names(numeric_group$summary), c("count", "missing", "distinct"))
})

test_that("explicit tables keep values, labels and the caller's selected rows", {
  d <- data.frame(name = c("ok", rep("rare group", 10)))
  for (count in 0:1) {
    document <- sharing_document(.fw_table_slice(d, count))
    table <- document$tables[[1]]
    expect_equal(table$row_count, count)
    expect_identical(table$columns[[1]]$summary$top[[1]]$value, "rare group")
    expect_equal(table$columns[[1]]$summary$distinct, 2)
  }
  chain <- structure(matrix(1:4, ncol = 2), class = "mcmc")
  expect_identical(sharing_document(chain)$tables[[1]]$rows, list(list(1L, 3L), list(2L, 4L)))
  expect_identical(sharing_document(.fw_table_slice(chain, 1))$tables[[1]]$rows, list(list(1L, 3L)))
  expect_error(.fw_artifact_frame(data.frame(id = 1L, items = I(list(1:3)))), "items")
  expect_error(.fw_artifact_frame(structure(d, class = c("sf", "data.frame"))), "geometry")
})

test_that("publishing a folder preserves meaningful whitespace and double precision", {
  d <- data.frame(category = factor(c("small", "A|B", " control ")),
                  estimate = c(0.12345678901234568, 1.2000000000000004, 1/3),
                  row.names = c(" a ", "b", " c"))
  original <- serialize(d, NULL)
  bundle <- .fw_bundle_build(d)
  on.exit(unlink(bundle$path, recursive = TRUE))
  paths <- file.path(bundle$path, c("table.json", "representation.json"))
  expect_identical(readLines(paths[1]), readLines(paths[2]))
  rows <- jsonlite::read_json(paths[1])$tables[[1]]$rows
  expect_identical(vapply(rows, function(r) r[[1]], character(1)), rownames(d))
  expect_identical(vapply(rows, function(r) r[[2]], character(1)), as.character(d$category))
  expect_identical(vapply(rows, function(r) r[[3]], numeric(1)), d$estimate)
  csv <- utils::read.csv(file.path(bundle$path, "data.csv"), stringsAsFactors = FALSE)
  expect_identical(csv$estimate, d$estimate)
  expect_identical(csv$row, rownames(d))
  expect_identical(serialize(d, NULL), original)
})

test_that("survival reports retain all fitted steps and original strata", {
  skip_if_not_installed("survival")
  d <- survival::lung
  d$time <- d$time + 0.0137
  fit <- survival::survfit(survival::Surv(time, status) ~ sex, d)
  table <- sharing_document(fit)$tables[[1]]
  times <- vapply(table$rows, function(r) r[[1]], numeric(1))
  expect_identical(times, fit$time)
  expect_equal(vapply(table$rows, function(r) r[[5]], numeric(1)), fit$surv)
  expect_equal(vapply(table$rows, function(r) r[[2]], numeric(1)), fit$n.risk)
  expect_identical(vapply(table$rows, function(r) r[[6]], character(1)), rep(names(fit$strata), fit$strata))
  response <- survival::Surv(c(0.5, 4), c(1, 0))
  expect_equal(sharing_document(response)$tables[[1]]$rows, list(list(0.5, 1), list(4, 0)))
  tiny <- data.frame(t = c(1, 3, 3, 7), event = c(1, 1, 0, 1), arm = c("A", "B", "B", "B"))
  tiny_fit <- survival::survfit(survival::Surv(t, event) ~ arm, tiny)
  expect_identical(sharing_document(tiny_fit)$tables[[1]]$rows[[1]][[6]], "arm=A")
  single <- survival::survfit(survival::Surv(time, status) ~ 1, d, conf.type = "none")
  expect_length(sharing_document(single)$tables[[1]]$columns, 5L)
  test <- survival::survdiff(survival::Surv(time, status) ~ sex, d)
  expect_equal(sharing_document(test)$tables[[1]]$rows[[1]][[1]], test$chisq)
  cox <- survival::coxph(survival::Surv(time, status) ~ age, d)
  for (model in list(cox, survival::survreg(survival::Surv(time, status) ~ age, d))) {
    responses <- Filter(function(v) identical(v$role, "response"), sharing_document(model)$variables)
    expect_length(responses, 2L)
    for (response in responses) {
      expect_equal(response$summary$min, min(d[[response$name]]))
      expect_equal(response$summary$max, max(d[[response$name]]))
    }
  }
  diagnostic <- survival::cox.zph(cox)
  expect_equal(sharing_document(diagnostic)$tables[[1]]$row_count, nrow(diagnostic$table))
})

test_that("predictions, scores and per-record membership stay local", {
  x <- iris[1:4]
  rownames(x) <- paste0("secret-row-", seq_len(nrow(x)))
  pca <- stats::prcomp(x)
  result <- sharing_document(pca)
  expect_identical(result$tables[[2]]$row_count, 4L)
  expect_equal(result$tables[[2]]$rows[[1]][[2]], unname(pca$rotation[1, 1]))
  expect_no_match(as.character(jsonlite::toJSON(result)), "secret-row")
  clusters <- stats::kmeans(x, centers = as.matrix(x[c(1, 51, 101), ]))
  sizes <- sharing_document(clusters)$tables[[1]]
  expect_equal(vapply(sizes$rows, function(r) r[[2]], numeric(1)), clusters$size)
  sample <- structure(list(cases = 1:4, controls = 5:8, auc = 0.75,
                           thresholds = "secret-threshold", predictor = "secret-scores"), class = "roc")
  expect_no_match(as.character(jsonlite::toJSON(sharing_document(sample))), "secret")
  expect_identical(sharing_document(sample)$tables[[1]]$rows[[1]][[1]], 0.75)
})

test_that("forecasts exclude history and time series preserve indices", {
  series <- stats::ts(cbind(time = 1:3, frequency = 4:6), start = 2002, frequency = 4)
  frame <- .fw_artifact_frame(series)
  expect_equal(frame$time, c(2002, 2002.25, 2002.5))
  expect_equal(frame$frequency, rep(4, 3))
  expect_equal(frame[[4]], 4:6)
  forecast <- structure(list(mean = stats::ts(11:13, start = 2003), level = 95,
                             lower = matrix(10:12), upper = matrix(12:14),
                             x = "secret-history", fitted = "secret-fit"), class = "forecast")
  document <- sharing_document(forecast)
  expect_identical(document$tables[[1]]$rows[[1]], list(2003L, 11L, 10L, 12L))
  expect_no_match(as.character(jsonlite::toJSON(document)), "secret")
})

test_that("unnamed chi-square matrices have valid JSON column names", {
  result <- sharing_document(stats::chisq.test(matrix(c(20, 30, 40, 50), 2)))
  expect_identical(vapply(result$tables[[1]]$columns, function(x) x$name, character(1)), c("V1", "V2"))
})

test_that("show_table shares the displayed precision without hidden row labels", {
  skip_if_not_installed("knitr")
  table <- show_table(data.frame(mean = 1.23456789, row.names = "secret-row"), digits = 2, caption = "Means")
  result <- sharing_document(table)
  expect_identical(result$tables[[1]]$title, "Means")
  expect_identical(result$tables[[1]]$rows[[1]], list("1.23"))
  label <- "  Treatment | B  "
  expect_identical(sharing_document(show_table(data.frame(arm = label)))$tables[[1]]$rows[[1]], list(label))
  expect_no_match(as.character(jsonlite::toJSON(result)), "secret-row|23456789")
})

test_that("grid figures draw into a temporary device and restore the caller", {
  skip_if_not_installed("svglite")
  stage <- withr::local_tempdir()
  device <- grDevices::dev.cur()
  path <- .fw_artifact_file(grid::textGrob("visible-label"), stage)
  expect_match(paste(readLines(path), collapse = ""), "visible-label")
  expect_identical(grDevices::dev.cur(), device)
})

test_that("GAM random intercepts also hide grouping levels", {
  skip_if_not_installed("mgcv")
  d <- data.frame(y = iris$Sepal.Length, x = iris$Petal.Length,
                  id = factor(paste0("secret-site-", iris$Species)))
  fit <- mgcv::gam(y ~ x + s(id, bs = "re"), data = d)
  document <- sharing_document(fit)
  id <- Filter(function(v) identical(v$name, "id"), document$variables)[[1]]
  expect_identical(id$role, "group")
  expect_identical(id$summary$distinct, 3L)
  expect_no_match(as.character(jsonlite::toJSON(document)), "secret-site")
})
