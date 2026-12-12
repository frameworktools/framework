# Run from the checkout, with the release installed first on R_LIBS.
# Rscript --vanilla scripts/check-features.R /path/to/coverage.csv
# Instrument this process only. Run the uninstrumented release checks too.
library(testthat)
output <- commandArgs(trailingOnly = TRUE)[1]
stopifnot(!is.na(output), file.exists("DESCRIPTION"))
ns <- loadNamespace("framework")
stopifnot(as.character(getNamespaceVersion(ns)) == read.dcf("DESCRIPTION")[1, "Version"])
exports <- sort(getNamespaceExports(ns))
coverage <- new.env(parent = emptyenv())
coverage$file <- "setup"
coverage$calls <- coverage$returns <- setNames(integer(length(exports)), exports)
coverage$files <- setNames(vector("list", length(exports)), exports)
coverage$failed <- new.env(parent = emptyenv())
files <- R6::R6Class("Files", inherit = Reporter, public = list(
  start_file = function(filename) coverage$file <- filename
))
record_call <- function(name) {
  coverage$calls[name] <- coverage$calls[name] + 1L
  coverage$files[[name]] <- union(coverage$files[[name]], coverage$file)
}
record_return <- function(name, value) {
  if (!identical(value, coverage$failed)) {
    coverage$returns[name] <- coverage$returns[name] + 1L
  }
}
for (name in exports) {
  enter <- substitute(record(name), list(record = record_call, name = name))
  leave <- substitute(record(name, returnValue(failed)), list(
    record = record_return, name = name, failed = coverage$failed
  ))
  suppressMessages(trace(name, tracer = enter, exit = leave, print = FALSE, where = ns))
}
reporters <- MultiReporter$new(list(files$new(), SummaryReporter$new()))
res <- test_dir("tests/testthat", load_package = "installed", package = "framework",
                reporter = reporters, stop_on_failure = FALSE)
report <- data.frame(
  export = exports, calls = unname(coverage$calls), returns = unname(coverage$returns),
  tests = vapply(coverage$files, paste, collapse = " ", FUN.VALUE = character(1))
)
write.csv(report, output, row.names = FALSE)
print(subset(report, returns == 0, select = 1:3))
totals <- colSums(as.data.frame(res)[c("failed", "skipped", "error", "warning", "passed")])
print(totals)
stopifnot(all(totals[c("failed", "error", "warning")] == 0), all(report$returns > 0))
