# Exercise the README and output guide with local data and actual renderers.
# Run from a clean Rscript --vanilla process with the release on R_LIBS.
library(framework)
root <- tempfile("framework example ")
dir.create(root)
setwd(root)
Sys.setenv(FW_CONFIG_HOME = file.path(root, "config"), FW_CLOUD_TOKEN = "",
           FW_PROJECT_TOKEN = "", FW_TOKEN_FILE = file.path(root, "absent"),
           FW_CLOUD_URL = "http://127.0.0.1:9", FW_LEDGER = "off")
dirs <- list(notebooks = "notebooks", scripts = "scripts", functions = "functions",
             inputs_raw = "inputs/raw", inputs_intermediate = "inputs/intermediate",
             inputs_final = "inputs/final", cache = "outputs/cache")
for (path in dirs) dir.create(path, recursive = TRUE)
yaml::write_yaml(list(default = list(project_name = "Example", project_type = "project",
                                     directories = dirs, packages = list())), "settings.yml")
writeLines("example_function <- function() 42", "functions/fit.R")
scaffold()
stopifnot(example_function() == 42)
paths <- c(make_notebook("exploration"), make_qmd("bp-ldl", title = "BP and LDL"),
           make_rmd("report"), make_revealjs("slides"), make_script("process-data"),
           make_notebook("survey.ipynb"), make_presentation("quarterly-review"))
stopifnot(length(paths) == 7L, all(file.size(paths) > 0))
df <- data.frame(id = seq_len(4), score = c(11, 23, 32, 45))
data_save(df, "inputs.raw.survey", type = "csv", locked = TRUE)
data_save(df, "inputs.intermediate.cleaned_data")
data_save(df, "inputs.final.cohort", type = "csv")
haven::write_dta(df, "inputs/raw/stata_file.dta")
haven::write_sav(df, "inputs/raw/spss_file.sav")
haven::write_xpt(df, "inputs/raw/sas_file.xpt")
haven::write_sav(df, "inputs/raw/spss_file.zsav", compress = "zsav")
readr::write_tsv(df, "inputs/raw/survey.tsv")
for (path in c("inputs.raw.survey", "inputs.intermediate.cleaned_data",
               list.files("inputs/raw", full.names = TRUE))) {
  stopifnot(identical(data_read(path)$score, df$score))
}
model <- cache_remember("model_v2", stats::lm(score ~ id, data = data_read("inputs.final.cohort")),
                        depends_on = list("inputs.final.cohort", "functions/fit.R", k = 4))
stopifnot(identical(cache_remember("model_v2", stop("unexpected cache miss")), model))
save_model(model, "regression_model")
stopifnot(identical(coef(load_model("regression_model")), coef(model)))
for (format in c("csv", "rds", "parquet", "xlsx")) {
  path <- save_table(df, "summary", format = format)
  stopifnot(identical(data_read(path)$score, df$score))
}
plot <- ggplot2::ggplot(df, ggplot2::aes(id, score)) +
  ggplot2::geom_point() + ggplot2::theme_minimal()
formats <- c("png", "pdf", "svg", "eps", "jpg", "jpeg", "tiff", "emf")
figures <- save_figure(plot, "journal/figure_2", format = formats, width = 4, height = 3, dpi = 96)
stopifnot(identical(tools::file_ext(figures), formats), all(file.size(figures) > 0))
writeLines(c("---", "title: Example", "---", "", "Example result", "",
             "```{r}", "sum(15, 27)", "```"), "notebooks/analysis.qmd")
for (format in c("html", "docx", "pdf")) {
  path <- save_notebook("notebooks/analysis.qmd", "nested/analysis", format = format)
  stopifnot(file.size(path) > 0)
  if (format == "html") {
    stopifnot(any(grepl("[1] 42", readLines(path, warn = FALSE), fixed = TRUE)))
    copy <- save_report(path, "quarterly_report")
    stopifnot(identical(unname(tools::md5sum(copy)), unname(tools::md5sum(path))))
  }
}
stopifnot(nrow(result_list()) == 17L)
cat("README and output workflows passed\n")
