# Run selected guide blocks verbatim in disposable projects. No production
# accounts, browser windows or listening servers are involved.
library(framework)
guides <- normalizePath("docs/site/guides")
block <- function(guide, contains) {
  lines <- readLines(file.path(guides, paste0(guide, ".md")), warn = FALSE)
  starts <- grep("^```r$", lines)
  sections <- lapply(starts, function(start) {
    end <- min(which(seq_along(lines) > start & lines == "```"))
    lines[seq.int(start + 1L, end - 1L)]
  })
  hits <- vapply(sections, function(x) any(grepl(contains, x, fixed = TRUE)), logical(1))
  stopifnot(sum(hits) == 1L)
  sections[[which(hits)]]
}
run_block <- function(guide, contains) {
  eval(parse(text = block(guide, contains)), envir = parent.frame())
}
root <- tempfile("guide-")
dir.create(root)
setwd(root)
Sys.setenv(FW_CONFIG_HOME = file.path(root, "config"), FW_CLOUD_TOKEN = "",
           FW_PROJECT_TOKEN = "", FW_TOKEN_FILE = file.path(root, "absent"),
           FW_CLOUD_URL = "http://127.0.0.1:9", FW_LEDGER = "off")
new_course("stats-101", "course", browse = FALSE, offline = TRUE)
setwd("course/modules")
for (key in c("intro-to-r", "assignment-01", "syllabus", "week-01-exercises")) {
  stopifnot(file.exists(run_block("course-teaching", key)))
}
stopifnot(file.exists("week-01-exercises.qmd"), file.exists("../slides/week-01/intro-to-r.qmd"))
setwd(root)
new_project("Study", "study", browse = FALSE, offline = TRUE)
setwd("study")
stopifnot(identical(run_block("settings-yml", "missing.key"), "none"))
run_block("quarto", "exploration")
run_block("quarto", "HbA1c")
run_block("quarto", "quarterly-review")
stopifnot(file.exists("notebooks/analysis/modeling.qmd"), file.exists("slides/week-01.qmd"))
run_block("templates", "stubs_publish()")
stopifnot(file.exists(run_block("templates", "minimal")))
df <- data.frame(x = 1:4, y = c(3, 5, 7, 9))
run_block("saving-work", "regression_v1")
stopifnot(identical(coef(model), coef(restored)))
data_save(df, "inputs.raw.visits", type = "csv")
writeLines(c("library(targets)", "library(framework)", block("project-types", "tar_option_set")), "_targets.R")
targets::tar_make(callr_function = NULL, reporter = "silent")
stopifnot(nrow(data_read(targets::tar_read(visits_table))) == nrow(df))
data_save(df[1:2, ], "inputs.raw.visits")
targets::tar_make(callr_function = NULL, reporter = "silent")
stopifnot(nrow(data_read(targets::tar_read(visits_table))) == 2L)
cat("Course, Quarto, templates, model and targets examples passed\n")
setwd(root)
dir.create("app")
setwd("app")
app <- run_block("shiny-app", "shinyApp(ui")
stopifnot(inherits(app, "shiny.appobj"))
shiny::testServer(server, {
  session$setInputs(n = 80)
  stopifnot(startsWith(output$plot$src, "data:image/png"))
})
writeLines(block("plumber-api", "@apiTitle"), "plumber.R")
router <- plumber::plumb("plumber.R")
request <- function(path, query = "") {
  req <- new.env()
  req$REQUEST_METHOD <- "GET"
  req$PATH_INFO <- path
  req$QUERY_STRING <- query
  req$rook.input <- list(read = function(...) raw())
  res <- router$call(req)
  stopifnot(res$status == 200)
  jsonlite::fromJSON(res$body)
}
stopifnot(request("/health")$status == "ok", request("/echo", "msg=sample")$msg == "sample")
cat("Shiny and Plumber starter examples passed\n")
