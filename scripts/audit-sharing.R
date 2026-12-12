# Run in a fresh process with the release on R_LIBS. Only locally constructed
# examples are used. Cloud delivery is replaced before any calls to publish().
# Rscript --vanilla scripts/audit-sharing.R /path/to/results.csv
library(framework)
library(ggplot2)
output <- commandArgs(trailingOnly = TRUE)[1]
stopifnot(!is.na(output))
output <- file.path(normalizePath(dirname(output), mustWork = TRUE), basename(output))
# Optional directory for local contract tests with the Cloud parser.
capture <- Sys.getenv("FW_AUDIT_ARTIFACTS")
if (nzchar(capture)) capture <- normalizePath(capture, mustWork = TRUE)
root <- tempfile("sharing-")
dir.create(root)
setwd(root)
Sys.setenv(FW_CONFIG_HOME = file.path(root, "config"), FW_CLOUD_TOKEN = "",
           FW_PROJECT_TOKEN = "", FW_TOKEN_FILE = file.path(root, "absent"),
           FW_CLOUD_URL = "http://127.0.0.1:9", FW_LEDGER = "off")
yaml::write_yaml(list(default = list(project_name = "Sharing", publish = list(
  destinations = list(local = list(driver = "folder", path = "site"))))), "settings.yml")
set.seed(391)
options(mc.cores = 1)
grDevices::pdf(NULL)
grDevices::dev.control(displaylist = "enable")
results <- list()
recipes <- FALSE
describe <- function(path) {
  stopifnot(file.exists(path), file.size(path) > 0)
  if (tools::file_ext(path) == "json") {
    doc <- jsonlite::read_json(path)
    if (endsWith(path, ".vl.json")) {
      stopifnot(!is.null(doc[["$schema"]]))
      return("Vega-Lite JSON")
    }
    stopifnot(identical(doc$schema, "framework.artifact/v1"))
    return(paste0(doc$kind, if (length(doc$model$type)) paste0("/", doc$model$type)))
  }
  if (endsWith(path, ".svg")) {
    svg <- paste(readLines(path, warn = FALSE), collapse = "")
    stopifnot(grepl("<(text|circle|path|line|polyline|polygon|image) ", svg))
  }
  tools::file_ext(path)
}
testthat::local_mocked_bindings(
  .fw_cloud_publish = function(source, ..., plot_description = NULL) {
    result <- describe(source)
    if (nzchar(capture) && !endsWith(source, ".vl.json") && !recipes) {
      path <- file.path(capture, paste(length(results) + 1L, basename(source), sep = "-"))
      stopifnot(file.copy(source, path, overwrite = TRUE))
    }
    if (!is.null(plot_description)) {
      stopifnot(file.size(plot_description) > 0)
      result <- paste(result, "live")
    }
    result
  }, .package = "framework", .env = globalenv()
)
brief <- function(e) {
  msg <- strsplit(conditionMessage(e), "\n")[[1]][1]
  if (startsWith(msg, "publish() accepts")) "unsupported class" else substr(msg, 1, 150)
}
probe <- function(group, label, object) {
  id <- length(results) + 1L
  message(id, " ", label)
  slug <- paste0("case-", id)
  note <- character()
  attempt <- function(expr) {
    tryCatch(withCallingHandlers(suppressMessages(expr), warning = function(w) {
      note <<- union(note, brief(w))
      invokeRestart("muffleWarning")
    }), error = function(e) {
      note <<- union(note, brief(e))
      NULL
    })
  }
  value <- attempt(force(object))
  if (is.null(value)) {
    classes <- ""
    folder <- cloud <- "fixture failed"
  } else {
    classes <- paste(class(value), collapse = "/")
    if (inherits(value, "lmerModLmerTest")) {
      table <- framework:::.fw_artifact_structured(value)$tables[[1]]
      exported <- vapply(table$rows, function(row) row[[4]], numeric(1))
      stopifnot(isTRUE(all.equal(exported, unname(coef(summary(value))[, "t value"]))))
    }
    folder <- attempt({
      publish(value, to = "local", slug = slug)
      dir <- file.path("site", slug)
      meta <- jsonlite::read_json(file.path(dir, "artifact.json"))
      stopifnot(file.size(file.path(dir, "index.html")) > 0)
      describe(file.path(dir, meta$original))
    })
    cloud <- attempt(publish(value, to = "cloud", slug = slug))
    if (is.null(folder)) folder <- "rejected"
    if (is.null(cloud)) cloud <- "rejected"
  }
  if (folder == "table" && group %in% c("Regression", "Grouped", "Survival", "ML", "Time series")) {
    doc <- jsonlite::read_json(file.path("site", slug, "representation.json"))
    tab <- doc$tables[[1]]
    stopifnot(length(doc$tables) >= 1L, tab$row_count > 0L)
    if (label == "TMB mixed") {
      observed <- vapply(tab$rows, function(row) row[[2]], numeric(1))
      stopifnot(isTRUE(all.equal(observed, unname(summary(value)$coefficients$cond[, "Estimate"]))))
    }
    if (label == "NLME mixed") stopifnot(tab$row_count == nrow(summary(value)$tTable))
    if (label == "ROC") stopifnot(isTRUE(all.equal(tab$rows[[1]][[1]], as.numeric(value$auc))))
    if (label == "Forecast intervals") stopifnot(tab$row_count == length(value$mean))
    if (label %in% c("Kaplan-Meier", "Competing risks")) {
      times <- if (label == "Kaplan-Meier") value$time else {
        curves <- unclass(value)
        curves$Tests <- NULL
        unlist(lapply(curves, function(curve) curve$time), use.names = FALSE)
      }
      stopifnot(identical(vapply(tab$rows, function(row) row[[1L + (label == "Competing risks")]],
                                numeric(1)), as.numeric(times)))
    }
    if (label == "Classification tree") stopifnot(tab$rows[[1]][[2]] == nrow(value$frame))
    if (label == "Multiple fixest") stopifnot(length(doc$tables) == length(value))
    if (label == "PCA") stopifnot(doc$tables[[2]]$row_count == nrow(value$rotation))
  }
  results[[id]] <<- data.frame(group, label, classes, folder, cloud,
                               notes = paste(unique(note), collapse = " | "))
  write.csv(do.call(rbind, results), output, row.names = FALSE)
}

d <- mtcars
d$gear <- factor(d$gear)
fit <- lm(mpg ~ wt + gear, d)
logit <- glm(am ~ wt + hp, d, family = binomial())
p <- ggplot(d, aes(wt, mpg)) + geom_point()
probe("Regression", "Linear", fit)
probe("Regression", "Logistic", logit)
probe("Regression", "Quasipoisson", glm(carb ~ wt, d, family = quasipoisson()))
probe("Regression", "Negative binomial", MASS::glm.nb(Days ~ Sex, MASS::quine))
probe("Regression", "Ordinal logistic", MASS::polr(gear ~ wt, d, Hess = TRUE))
probe("Regression", "Cumulative link", ordinal::clm(gear ~ wt, data = d))
probe("Regression", "Multinomial", nnet::multinom(gear ~ wt, d, trace = FALSE))
probe("Regression", "GAM", mgcv::gam(mpg ~ s(wt, k = 5), data = d))
probe("Regression", "Robust regression", MASS::rlm(mpg ~ wt, d))
probe("Regression", "Quantile regression", quantreg::rq(mpg ~ wt, data = d))
probe("Regression", "Robust SE regression", estimatr::lm_robust(mpg ~ wt, d))
probe("Regression", "Multivariate linear", lm(cbind(mpg, hp) ~ wt, d))
probe("Regression", "Nonlinear", nls(mpg ~ a * wt^b, d, start = list(a = 40, b = -0.5)))
probe("Regression", "LOESS", loess(mpg ~ wt, d))
probe("Regression", "Generalized least squares", nlme::gls(mpg ~ wt, d))
probe("Regression", "Beta regression", betareg::betareg(I(mpg/40) ~ wt, d))
probe("Regression", "Zero inflated count", pscl::zeroinfl(carb ~ wt | 1, data = transform(d, carb = carb - 1)))
probe("Regression", "RMS OLS", rms::ols(mpg ~ wt, data = d))
probe("Regression", "Rank deficient lm", lm(mpg ~ wt + I(2 * wt), d))
probe("Regression", "Intercept-free null", lm(mpg ~ 0, d))
probe("Grouped", "Random intercept", lme4::lmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy))
probe("Grouped", "Satterthwaite mixed", lmerTest::lmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy))
probe("Grouped", "Mixed logistic", lme4::glmer(cbind(incidence, size - incidence) ~ period + (1 | herd),
                                           data = lme4::cbpp, family = binomial()))
probe("Grouped", "NLME mixed", nlme::lme(Reaction ~ Days, random = ~ 1 | Subject, data = lme4::sleepstudy))
probe("Grouped", "TMB mixed", glmmTMB::glmmTMB(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy))
probe("Grouped", "GEE", geepack::geeglm(Reaction ~ Days, id = Subject, data = lme4::sleepstudy))
probe("Grouped", "Survey GLM", survey::svyglm(mpg ~ wt, design = survey::svydesign(~1, weights = ~hp, data = d)))
probe("Grouped", "Fixed effects", fixest::feols(mpg ~ wt | gear, d))
probe("Grouped", "Multiple fixest", fixest::feols(c(mpg, hp) ~ wt | gear, d))
probe("Grouped", "Panel model", plm::plm(mpg ~ wt, transform(d, t = seq_len(nrow(d))), index = c("gear","t")))
probe("Grouped", "Meta analysis", metafor::rma(yi = c(.1,.2,.5,.7), vi = c(.01,.02,.03,.02)))
probe("Grouped", "SEM", lavaan::cfa("visual =~ x1 + x2 + x3", data = lavaan::HolzingerSwineford1939))
probe("Grouped", "Matched cohort", MatchIt::matchit(am ~ wt, data = d))
probe("Grouped", "Propensity weights", WeightIt::weightit(am ~ wt, data = d))
surv <- survival::Surv
lung <- survival::lung
sf <- surv(time = lung$time, event = lung$status)
probe("Survival", "Cox PH", survival::coxph(survival::Surv(time, status) ~ age + sex, data = lung))
probe("Survival", "Parametric survival", survival::survreg(survival::Surv(time, status) ~ age, data = lung))
probe("Survival", "Kaplan-Meier", survival::survfit(survival::Surv(time, status) ~ sex, data = lung))
probe("Survival", "Log rank", survival::survdiff(survival::Surv(time, status) ~ sex, data = lung))
probe("Survival", "Cox diagnostics", survival::cox.zph(survival::coxph(survival::Surv(time,status) ~ age, data=lung)))
probe("Survival", "Competing risks", cmprsk::cuminc(lung$time, lung$status - 1, group = lung$sex))
probe("Survival", "Survival response", sf)
probe("Survival", "Survival plot with risk table", survminer::ggsurvplot(
  survival::survfit(survival::Surv(time, status) ~ sex, data = lung), data = lung, risk.table = TRUE))
probe("Inference", "Model summary", summary(fit))
probe("Inference", "GLM summary", summary(logit))
probe("Inference", "Estimated marginal means", emmeans::emmeans(fit, ~ gear))
probe("Inference", "EMM summary", summary(emmeans::emmeans(fit, ~ gear)))
probe("Inference", "Contrasts", pairs(emmeans::emmeans(fit, ~ gear)))
probe("Inference", "Average slopes", marginaleffects::avg_slopes(logit, variables = "wt"))
probe("Inference", "Robust coefficient test", lmtest::coeftest(fit, vcov. = sandwich::vcovHC(fit)))
probe("Inference", "Confidence interval", confint(fit))
probe("Inference", "Tidied coefficient table", broom::tidy(fit, conf.int = TRUE))
probe("Inference", "Predicted effects", ggeffects::ggpredict(fit, terms = "wt"))
probe("Inference", "ANOVA model", aov(mpg ~ gear, d))
probe("Inference", "ANOVA table", anova(fit))
probe("Inference", "Repeated measures ANOVA", aov(Reaction ~ Days + Error(Subject), lme4::sleepstudy))
probe("Inference", "MANOVA", manova(cbind(mpg, hp) ~ gear, d))
probe("Inference", "Tukey contrasts", TukeyHSD(aov(mpg ~ gear, d)))
probe("Inference", "t test", t.test(mpg ~ am, d))
probe("Inference", "Wilcoxon pairwise", pairwise.wilcox.test(d$mpg, d$gear, exact = FALSE))
probe("Inference", "Chi squared", chisq.test(matrix(c(20,30,40,50),2)))
probe("Inference", "Bootstrap", boot::boot(d$mpg, function(x,i) mean(x[i]), R = 50))
probe("Inference", "Pooled imputation", mice::pool(list(fit, fit)))
probe("Inference", "Posterior draws", posterior::as_draws_df(matrix(rnorm(100), ncol = 2,
  dimnames = list(NULL, c("alpha", "beta")))))
probe("Inference", "MCMC chain", coda::mcmc(matrix(rnorm(100), ncol=2)))
probe("Inference", "Stan GLM", rstanarm::stan_glm(mpg ~ wt, data = d, chains = 2, iter = 1200, refresh = 0, seed = 17))

probe("ML", "Classification tree", rpart::rpart(Species ~ ., iris))
probe("ML", "Random forest", randomForest::randomForest(Species ~ ., iris, ntree = 10))
probe("ML", "Ranger", ranger::ranger(Species ~ ., iris, num.trees = 10, num.threads = 1))
probe("ML", "XGBoost", xgboost::xgb.train(list(objective = "reg:squarederror", nthread = 1),
  xgboost::xgb.DMatrix(as.matrix(mtcars[, c("wt","hp")]), label = d$mpg), nrounds = 3))
probe("ML", "SVM", e1071::svm(Species ~ ., iris))
probe("ML", "Elastic net", glmnet::glmnet(as.matrix(mtcars[, c("wt","hp")]), d$mpg))
probe("ML", "CV elastic net", glmnet::cv.glmnet(as.matrix(mtcars[, c("wt","hp")]), d$mpg, nfolds = 4))
probe("ML", "Linear discriminant analysis", MASS::lda(Species ~ ., iris))
probe("ML", "Neural net", nnet::nnet(Species ~ ., iris, size = 2, trace = FALSE))
spec <- parsnip::set_engine(parsnip::linear_reg(), "lm")
probe("ML", "Parsnip fit", parsnip::fit(spec, mpg ~ wt, data = d))
probe("ML", "Tidymodels workflow", generics::fit(workflows::workflow(
  preprocessor = mpg ~ wt, spec = spec), data = d))
probe("ML", "Preprocessing recipe", recipes::recipe(mpg ~ wt, data = d))
probe("ML", "ROC", pROC::roc(d$am, fitted(logit), quiet = TRUE))
pred <- data.frame(truth = factor(d$am), predicted = factor(as.integer(fitted(logit) > .5)))
probe("ML", "Confusion matrix object", yardstick::conf_mat(pred, truth, predicted))
probe("ML", "Confusion table", table(pred))
probe("ML", "Metrics tibble", yardstick::metrics(pred, truth, predicted))
probe("ML", "PCA", prcomp(iris[,1:4]))
probe("ML", "K means", kmeans(iris[,1:4], centers = 3))
probe("ML", "Distance matrix", dist(iris[1:8,1:4]))
probe("ML", "Dendrogram fit", hclust(dist(iris[1:8,1:4])))
probe("ML", "Correlation test matrix", psych::corr.test(mtcars[,1:4]))
probe("ML", "Factor analysis", factanal(mtcars[,1:5], factors = 1))
probe("Time series", "Univariate ts", AirPassengers)
probe("Time series", "Plain matrix of stock values", EuStockMarkets[1:12,])
probe("Time series", "Indexed multivariate ts", window(EuStockMarkets, end = 1991.55))
probe("Time series", "Date-indexed xts", xts::xts(matrix(1:8,4), as.Date("2021-01-01") + 1:4))
probe("Time series", "Date-indexed zoo", zoo::zoo(1:8, as.Date("2021-01-01") + 1:8))
probe("Time series", "ARIMA", arima(log(AirPassengers), c(0,1,1)))
probe("Time series", "Forecast intervals", forecast::forecast(forecast::ets(AirPassengers), h=6))
probe("Time series", "Seasonal decomposition", stl(AirPassengers, "periodic"))
probe("Time series", "Autocorrelation", acf(AirPassengers, plot = FALSE))
probe("Time series", "Holt-Winters", HoltWinters(AirPassengers))
probe("Time series", "Vector autoregression", vars::VAR(EuStockMarkets[1:80,], p = 1))

probe("Plot", "ggplot scatter", p)
probe("Plot", "ggplot histogram", ggplot(d, aes(mpg)) + geom_histogram(bins = 6))
probe("Plot", "ggplot boxplot", ggplot(d, aes(gear, mpg)) + geom_boxplot())
probe("Plot", "ggplot violin", ggplot(d, aes(gear, mpg)) + geom_violin())
probe("Plot", "ggplot facets", p + facet_wrap(~gear))
probe("Plot", "ggplot smoother", p + geom_smooth(method = "lm", formula = y ~ x))
probe("Plot", "ggplot heat map", ggplot(d, aes(gear, cyl, fill = mpg)) + geom_tile())
probe("Plot", "ggplot with repel", p + ggrepel::geom_text_repel(aes(label = gear), max.iter = 20))
probe("Plot", "ggplot list", list(p, p + facet_wrap(~gear)))
probe("Plot", "Patchwork", patchwork::wrap_plots(p, p))
probe("Plot", "GGally pairs", GGally::ggpairs(iris[1:12,1:3]))
probe("Plot", "Cowplot grid", cowplot::plot_grid(p, p))
probe("Plot", "Ggplot grob", ggplotGrob(p))
probe("Plot", "Grid grob", grid::textGrob("Test"))
probe("Plot", "GridExtra arranged", gridExtra::arrangeGrob(p, p))
probe("Plot", "Pheatmap heat map", pheatmap::pheatmap(as.matrix(mtcars[1:5,1:4]), silent = TRUE))
probe("Plot", "Forest plot", forestplot::forestplot(c("a","b"), mean = c(1,2), lower = c(.5,1), upper = c(2,3)))
probe("Plot", "Lattice", lattice::xyplot(mpg ~ wt, d))
probe("Plot", "Base recorded", { plot(d$wt, d$mpg); recordPlot() })
probe("Plot", "Base histogram object", hist(d$mpg, plot = FALSE))
probe("Plot", "Base density object", density(d$mpg))
probe("Plot", "Bayesplot", bayesplot::mcmc_areas(matrix(rnorm(100), ncol=2, dimnames=list(NULL,c("a","b")))))
probe("Plot", "Animated ggplot", p + gganimate::transition_states(gear))
probe("Plot", "Interactive plotly", plotly::ggplotly(p))
probe("Plot", "DT", DT::datatable(head(d)))
probe("Plot", "Reactable", reactable::reactable(head(d)))
probe("Plot", "Leaflet", leaflet::addMarkers(leaflet::leaflet(), lng=2, lat=48))
probe("Plot", "Dygraphs", dygraphs::dygraph(AirPassengers))
probe("Plot", "Vega-Lite", vegawidget::as_vegaspec(list(
  "$schema" = "https://vega.github.io/schema/vega-lite/v5.json",
  data = list(values = list(list(x = 1, y = 2))), mark = "point",
  encoding = list(x = list(field = "x",type = "quantitative"), y = list(field = "y",type = "quantitative")))))
probe("Plot", "DAG", dagitty::dagitty("dag { a -> b -> c }"))
probe("Plot", "Igraph", igraph::make_ring(5))
probe("Plot", "Ggraph", ggraph::ggraph(igraph::make_ring(5), layout = "circle") + ggraph::geom_edge_link())
probe("Plot", "SF geometry", sf::st_as_sf(data.frame(x = 1:3,y = 1:3), coords = c("x","y"), crs=4326))
probe("Plot", "Terra raster", terra::rast(nrows=2, ncols=2, vals=1:4))
probe("Plot", "HTML tag", htmltools::tags$div("Example"))
probe("Plot", "Shiny application", shiny::shinyApp(shiny::fluidPage("Example"), function(input,output) {}))

probe("Table", "Data frame", head(d))
probe("Table", "Data table", data.table::as.data.table(head(d)))
probe("Table", "Grouped tibble", dplyr::group_by(head(d), gear))
probe("Table", "GT", gt::gt(head(d)))
probe("Table", "GT summary", gtsummary::tbl_summary(iris))
probe("Table", "Flextable", flextable::flextable(head(d)))
probe("Table", "Tinytable", tinytable::tt(head(d)))
probe("Table", "Modelsummary", modelsummary::modelsummary(list(fit,logit), output = "tinytable"))
probe("Table", "Huxtable", huxtable::as_hux(head(d)))
probe("Table", "Knitr HTML", knitr::kable(head(d), format = "html"))
probe("Table", "KableExtra", kableExtra::kbl(head(d), format="html"))
probe("Table", "Table1", table1::table1(~ mpg + wt | gear, data = d))
probe("Table", "Framework show_table", show_table(head(d)))
probe("Table", "Named vector", coef(fit))
probe("Table", "Factor", d$gear)
probe("Table", "Scalar", 42)
probe("Table", "Numeric matrix", cor(mtcars))
probe("Table", "Sparse matrix", Matrix::sparseMatrix(i=1:2, j=1:2, x=c(2,5)))
probe("Table", "Three dimensional array", array(1:8, c(2,2,2)))
probe("Table", "Three dimensional contingency table", table(d$gear,d$am,d$cyl))
probe("Table", "Nested data frame", data.frame(a=1:2,b=I(data.frame(x=3:4,y=5:6))))
probe("Table", "List column", tibble::tibble(id=1:2, items=list(1:3, 4:6)))
probe("Table", "Date and time", data.frame(day=as.Date("2020-01-01"),time=as.POSIXct("2020-01-01",tz="UTC")))
probe("Table", "Integer64", data.frame(id=bit64::as.integer64("9007199254740993")))
probe("Table", "Arrow table", arrow::Table$create(head(d)))
probe("Table", "Multiple models", list(linear=fit, binary=logit))
probe("Table", "Named list", list(rows=3, mean=1.5))
probe("Table", "Function", mean)
probe("Table", "Formula", mpg ~ wt)
# Check payloads where exporting a file alone can be misleading.
# These observations describe the current release. Review them on change.
read_result <- function(x, slug, ...) {
  publish(x, to = "local", slug = slug, ...)
  jsonlite::read_json(file.path("site", slug, "representation.json"))
}
sentinel <- data.frame(site = rep(c("sentinel-level", "a", "b"), each = 5),
                       y = seq_len(15) + sin(seq_len(15)))
slice <- read_result(sentinel, "slice", rows = 0)
model <- read_result(lm(y ~ site, sentinel), "model")
stopifnot(slice$tables[[1]]$row_count == 0,
          grepl("sentinel-level", jsonlite::toJSON(slice$tables[[1]]$columns)),
          grepl("sentinel-level", jsonlite::toJSON(model$variables)))
series <- xts::xts(matrix(1:8, 4), as.Date("2021-01-01") + 1:4)
dates <- read_result(series, "xts")
stopifnot(grepl("2021-01-02", jsonlite::toJSON(dates)))
raw <- posterior::as_draws_df(matrix(1:12, ncol = 2, dimnames = list(NULL, c("a", "b"))))
draws <- read_result(raw, "draws")$tables[[1]]
stopifnot(draws$row_count == 6L, identical(vapply(draws$rows, function(r) r[[1]], numeric(1)), as.numeric(raw$a)))
# Test the conversion recipes separately from the direct object inventory.
recipes <- TRUE
check_recipe <- function(value, slug, expected) {
  publish(value, to = "local", slug = slug)
  dir <- file.path("site", slug)
  meta <- jsonlite::read_json(file.path(dir, "artifact.json"))
  stopifnot(identical(describe(file.path(dir, meta$original)), expected),
            identical(publish(value, to = "cloud", slug = slug), expected))
}
check_recipe(coef(summary(MASS::rlm(mpg ~ wt, d))), "robust", "table")
check_recipe(summary(pairs(emmeans::emmeans(fit, ~ gear))), "contrasts", "table")
check_recipe(modelsummary::modelsummary(list(fit, logit), output = "gt"), "comparison", "html")
check_recipe(data.frame(date = zoo::index(series), zoo::coredata(series), row.names = NULL),
             "indexed", "table")
stopifnot(grepl("2021-01-02", paste(readLines("site/indexed/representation.json", warn = FALSE),
                                   collapse = "")))
km <- survival::survfit(survival::Surv(time, status) ~ sex, data = lung)
check_recipe(broom::tidy(km), "km-rows", "table")
grDevices::pdf("km.pdf")
print(survminer::ggsurvplot(km, data = lung, risk.table = TRUE))
grDevices::dev.off()
check_recipe("km.pdf", "km-report", "pdf")
grDevices::pdf("grob.pdf")
grid::grid.draw(grid::textGrob("Example"))
grDevices::dev.off()
check_recipe("grob.pdf", "grob-report", "pdf")
grDevices::dev.off()

# Exercise both publishing paths with enough subjects to expose accidental
# serialization of the frame, patient IDs or individual random effects.
local({
  testthat::local_mocked_bindings(
    .fw_cloud_publish = function(source, ...) {
      stopifnot(basename(source) == "model.json")
      readBin(source, "raw", file.size(source))
    }, .package = "framework"
  )
  set.seed(123)
  for (n in c(250L, 5000L)) {
    id <- rep(seq_len(n), each = 10)
    data <- data.frame(person = factor(sprintf("PRIVATE-SUBJECT-%06d", id)), x = rnorm(n * 10))
    data$y <- 1.3 + 2 * data$x + rnorm(n)[id] + rnorm(n * 10)
    rownames(data) <- paste0("PRIVATE-ROW-", seq_len(nrow(data)))
    mixed <- lme4::lmer(y ~ x + (1 | person), data)
    attr(mixed, "private") <- "PRIVATE-ATTRIBUTE"

    slug <- paste0("model-", n)
    suppressMessages(publish(mixed, to = "local", slug = slug))
    sent <- suppressMessages(publish(mixed, to = "cloud", slug = slug))
    folder <- file.path("site", slug)
    files <- list.files(folder, recursive = TRUE, full.names = TRUE)
    path <- file.path(folder, "model.json")
    contains_id <- function(file) any(grepl("PRIVATE-", readLines(file, warn = FALSE)))
    stopifnot(identical(sent, readBin(path, "raw", file.size(path))),
              file.size(path) < 5000,
              !any(tools::file_ext(files) %in% c("rds", "csv", "RData")),
              !any(vapply(files, contains_id, logical(1))))
    doc <- jsonlite::fromJSON(rawToChar(sent), simplifyVector = FALSE)
    group <- Filter(function(z) identical(z$role, "group"), doc$variables)[[1]]
    stopifnot(group$summary$distinct == n, !length(group$levels),
              isTRUE(all.equal(doc$tables[[1]]$rows[[2]][[2]], unname(lme4::fixef(mixed)[2]))))
    cat(nrow(data), "rows", n, "subjects", as.numeric(object.size(mixed)),
        "object bytes", length(sent), "payload bytes\n")
  }
})
report <- do.call(rbind, results)
stopifnot(!anyDuplicated(report$label), !any(report$folder == "fixture failed"),
          identical(report$folder, sub(" live$", "", report$cloud)))
report$result <- ifelse(report$folder == "rejected", "Rejected", "Exported")
write.csv(report, output, row.names = FALSE)
print(table(report$result))
# Make any changed refusal or silent regression a reason to review the inventory.
expected <- c("Preprocessing recipe",
              "Distance matrix", "Animated ggplot", "Igraph", "SF geometry", "Terra raster",
              "HTML tag", "Shiny application", "Named vector", "Factor", "Scalar", "Sparse matrix",
              "Three dimensional array", "List column", "Arrow table", "Named list", "Function", "Formula")
stopifnot(setequal(report$label[report$result == "Rejected"], expected))
