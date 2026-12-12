# Regression tests from the 2026-11-05 audit: data and cache paths resolve
# from the project root, the catalog keeps relative paths, and the CSV
# delimiter is honoured.

local_data_project <- function(env = parent.frame()) {
  cleanup <- setup_isolated_config()
  withr::defer(cleanup(), envir = env)
  withr::local_envvar(FW_CACHE_DIR = NA, FW_PROJECT_TOKEN = NA, FW_LEDGER = NA, .local_envir = env)
  dir <- create_test_project(withr::local_tempdir(.local_envir = env))
  withr::local_dir(dir, .local_envir = env)
  suppressMessages(framework:::.ensure_framework_db(dir))
  dir
}

stored_path <- function(name) {
  con <- DBI::dbConnect(RSQLite::SQLite(), file.path(framework:::.find_project_root(getwd()), "framework.db"))
  on.exit(DBI::dbDisconnect(con))
  DBI::dbGetQuery(con, "SELECT path FROM data WHERE name = ?", list(name))$path
}

test_that("data_save() writes the delimiter it records, and data_read() reads it back", {
  local_data_project()
  df <- data.frame(a = c(1.5, 2), b = c("x", "y"))
  suppressMessages(data_save(df, "inputs.intermediate.semi", type = "csv", delimiter = "semicolon"))
  expect_identical(readLines("inputs/intermediate/semi.csv")[1], "a;b")
  back <- suppressMessages(data_read("inputs.intermediate.semi"))
  expect_identical(names(back), c("a", "b"))
  expect_equal(nrow(back), 2)

  suppressMessages(data_save(df, "inputs.intermediate.tabbed", type = "csv", delimiter = "tab"))
  expect_identical(readLines("inputs/intermediate/tabbed.csv")[1], "a\tb")
})

test_that("data_read() keeps the stored path relative to the project root", {
  local_data_project()
  suppressMessages(data_save(data.frame(a = 1:3), "inputs.raw.small", type = "csv"))
  expect_identical(stored_path("inputs.raw.small"), "inputs/raw/small.csv")
  suppressMessages(data_read("inputs.raw.small"))
  expect_identical(stored_path("inputs.raw.small"), "inputs/raw/small.csv")
})

test_that("data_save(), data_read() and data_verify() work from notebooks/", {
  root <- local_data_project()
  withr::local_dir(file.path(root, "notebooks"))
  suppressMessages(data_save(mtcars, "inputs.raw.from_nb"))
  expect_true(file.exists(file.path(root, "inputs/raw/from_nb.rds")))
  expect_false(dir.exists(file.path(root, "notebooks/inputs")))
  expect_identical(stored_path("inputs.raw.from_nb"), "inputs/raw/from_nb.rds")
  expect_equal(nrow(suppressMessages(data_read("inputs.raw.from_nb"))), nrow(mtcars))
  expect_message(data_verify("inputs.raw.from_nb"), "Verified against framework.db")
})

test_that("data_verify() says so when there is nothing to compare", {
  root <- local_data_project()
  saveRDS(iris, "inputs/raw/iris.rds")
  cfg <- yaml::read_yaml("settings.yml")
  cfg$default$data <- list(inputs = list(raw = list(iris = list(path = "inputs/raw/iris.rds", type = "rds"))))
  yaml::write_yaml(cfg, "settings.yml")
  msgs <- capture.output(result <- data_verify("inputs.raw.iris"), type = "message")
  expect_true(result)
  expect_true(any(grepl("Not verified", msgs)))
  expect_false(any(grepl("\\[ok\\] Verified", msgs)))
})

test_that("db_connect() opens the project's framework.db from notebooks/", {
  root <- local_data_project()
  writeLines(c("connections:", "  databases:", "    framework:", "      driver: sqlite",
               "      database: framework.db"), "settings/connections.yml")
  withr::local_dir(file.path(root, "notebooks"))
  con <- db_connect("framework")
  on.exit(DBI::dbDisconnect(con))
  expect_true("data" %in% DBI::dbListTables(con))
  expect_false(file.exists(file.path(root, "notebooks", "framework.db")))
})

test_that("FW_CACHE_DIR is used for reads, writes and deletes", {
  root <- local_data_project()
  env_cache <- withr::local_tempdir()
  withr::local_envvar(FW_CACHE_DIR = env_cache)
  suppressMessages(cache("env_cached", 42))
  expect_true(file.exists(file.path(env_cache, "env_cached.rds")))
  expect_identical(suppressMessages(cache_get("env_cached")), 42)
  suppressMessages(cache_forget("env_cached"))
  expect_false(file.exists(file.path(env_cache, "env_cached.rds")))
})

test_that("the cache folder is relative to the project root", {
  root <- local_data_project()
  withr::local_dir(file.path(root, "notebooks"))
  suppressMessages(cache("from_nb", 1:3))
  expect_false(dir.exists(file.path(root, "notebooks", "outputs")))
  expect_true(file.exists(file.path(root, "outputs/private/cache/from_nb.rds")))
  expect_identical(suppressMessages(cache_get("from_nb")), 1:3)
})

test_that("cache_remember() hits a cached NULL and works before scaffold()", {
  dir <- create_test_project(withr::local_tempdir())
  cleanup <- setup_isolated_config(); on.exit(cleanup(), add = TRUE)
  withr::local_dir(dir)
  withr::local_envvar(FW_CACHE_DIR = NA)
  # No framework.db yet: cache_list() must not create one
  unlink("framework.db")
  expect_equal(nrow(cache_list()), 0)
  expect_false(file.exists("framework.db"))

  runs <- 0
  for (i in 1:2) suppressMessages(cache_remember("nothing", { runs <- runs + 1; NULL }))
  expect_identical(runs, 1)
  for (i in 1:2) suppressMessages(cache_remember("value", { runs <- runs + 1; "v" }))
  expect_identical(runs, 2)
})

test_that("cache_flush() removes custom-file caches too", {
  root <- local_data_project()
  suppressMessages(cache("custom", 1, file = "outputs/private/custom-cache.rds"))
  expect_true(file.exists("outputs/private/custom-cache.rds"))
  suppressMessages(cache_flush())
  expect_false(file.exists("outputs/private/custom-cache.rds"))
})

test_that("data_info() finds a bare file name and calls .tsv files tsv", {
  root <- local_data_project()
  write.csv(iris, "iris.csv", row.names = FALSE)
  writeLines("a\tb\n1\t2", "inputs/raw/t.tsv")
  expect_false(is.null(suppressMessages(data_info("iris.csv"))))
  expect_identical(suppressMessages(data_info("inputs/raw/t.tsv"))$type, "tsv")
})

test_that("data_verify() accepts the path data_save() recorded", {
  root <- local_data_project()
  dir.create("outputs/public", recursive = TRUE, showWarnings = FALSE)
  suppressMessages(data_save(data.frame(a = 1:3), "outputs/public/summary.csv"))
  expect_message(data_verify("outputs/public/summary.csv"), "Verified against framework.db")

  writeLines("a\n9", "outputs/public/summary.csv")
  expect_warning(suppressMessages(data_verify("outputs/public/summary.csv")), "Integrity mismatch")
  expect_error(data_verify("outputs/public/missing.csv"), "No data catalog entry or file")
})

test_that("data_save() never writes relative to the working directory", {
  root <- local_data_project()
  withr::local_dir(file.path(root, "notebooks"))
  df <- data.frame(a = 1:2)

  # A dot name ending in an extension is a catalog name saved as that type
  suppressMessages(data_save(df, "inputs.final.x.csv"))
  expect_true(file.exists(file.path(root, "inputs/final/x.csv")))
  expect_false(file.exists(file.path(root, "notebooks/inputs.final.x.csv")))
  expect_identical(stored_path("inputs.final.x"), "inputs/final/x.csv")
  expect_error(data_save(df, "inputs.final.y.csv", type = "rds"), "ends in .csv")

  # A bare file name is an error
  expect_error(data_save(df, "x.csv"), "has no directory")
  expect_false(file.exists(file.path(root, "notebooks/x.csv")))

  # A relative path with a slash starts at the project root
  suppressMessages(data_save(df, "inputs/intermediate/z.csv"))
  expect_true(file.exists(file.path(root, "inputs/intermediate/z.csv")))
  expect_false(dir.exists(file.path(root, "notebooks/inputs")))
  expect_equal(nrow(suppressMessages(data_read("inputs/intermediate/z.csv"))), 2)
})

test_that("cache cleanup removes only unchanged registered files", {
  local_data_project()
  withr::local_envvar(FW_CACHE_DIR = "inputs/raw")
  saveRDS(1, "inputs/raw/other.rds")
  suppressMessages(cache_forget("missing", file = "inputs/raw/other.rds"))
  expect_true(file.exists("inputs/raw/other.rds"))
  suppressMessages(cache("custom", 2, file = "outputs/custom.rds"))
  suppressMessages(cache_forget("custom"))
  expect_false(file.exists("outputs/custom.rds"))
  suppressMessages(cache("changed", 1))
  saveRDS(3, "inputs/raw/changed.rds")
  suppressMessages(cache("nested/key", 4))
  suppressMessages(cache_flush())
  expect_false(file.exists("inputs/raw/nested/key.rds"))
  expect_true(file.exists("inputs/raw/other.rds"))
  expect_true(file.exists("inputs/raw/changed.rds"))
  expect_equal(nrow(cache_list()), 0L)
})

test_that("refresh cannot remove locked data or discard a good result on error", {
  local_data_project()
  path <- "inputs/raw/locked.rds"
  suppressMessages(data_save(data.frame(x = 1), path, locked = TRUE))
  expect_warning(suppressMessages(cache_remember("locked", 2, file = path, refresh = TRUE)), "locked data")
  expect_identical(readRDS(path), data.frame(x = 1))
  suppressMessages(cache("good", 1))
  expect_error(suppressMessages(cache_remember("good", stop("failed"), refresh = TRUE)), "failed")
  expect_identical(suppressMessages(cache_get("good")), 1)
})

test_that("cache refresh retains file dependencies and validates refresh callbacks", {
  local_data_project()
  writeLines("first", "input.txt")
  suppressMessages(cache("derived", 1, depends_on = "input.txt"))
  expect_equal(suppressMessages(cache_remember("derived", 2, refresh = TRUE)), 2)
  expect_warning(expect_equal(cache_remember("derived", 3, refresh = function() NA), 2), "boolean")
  writeLines("second", "input.txt")
  expect_warning(expect_null(cache_get("derived")), "older than")
})

test_that("expired entries and missing inputs retain their dependencies", {
  local_data_project()
  writeLines("first", "input.txt")
  suppressMessages(cache("derived", 1, depends_on = "input.txt", expire_after = 1))
  expect_equal(cache_list()$status, "active")
  con <- DBI::dbConnect(RSQLite::SQLite(), "framework.db")
  DBI::dbExecute(con, "UPDATE cache SET expire_at = 1")
  DBI::dbDisconnect(con)
  expect_equal(cache_list()$status, "expired")
  expect_equal(suppressMessages(cache_remember("derived", 2)), 2)
  unlink("input.txt")
  expect_warning(expect_equal(cache_remember("derived", 3), 3), "older than")
  writeLines("first", "input.txt")
  expect_warning(expect_null(cache_get("derived")), "older than")
})

test_that("a failed cache record update leaves the old file and dependencies intact", {
  local_data_project()
  suppressMessages(cache("answer", 42, depends_on = list(k = 1)))
  con <- DBI::dbConnect(RSQLite::SQLite(), "framework.db")
  DBI::dbExecute(con, paste(
    "CREATE TRIGGER fail_update BEFORE UPDATE ON meta",
    "BEGIN SELECT RAISE(ABORT, 'no changes'); END"
  ))
  DBI::dbDisconnect(con)
  expect_error(cache("answer", 43, depends_on = list(k = 2)), "no changes")
  expect_equal(cache_remember("answer", 44, depends_on = list(k = 1)), 42)
})

test_that("checking locks does not create a database", {
  withr::local_dir(withr::local_tempdir())
  writeLines("project_name: fresh", "settings.yml")
  expect_null(.fw_locked_data_at("new.rds"))
  expect_false(file.exists("framework.db"))
})

test_that("a cache path cannot replace the active project database", {
  local_data_project()
  suppressMessages(cache("original", 1))
  expect_error(cache("new", 2, file = "outputs/../framework.db"), "project database")
  expect_identical(readBin("framework.db", "raw", 15), charToRaw("SQLite format 3"))
})

test_that("an implicit cache path cannot leave its directory", {
  local_data_project()
  withr::local_envvar(FW_CACHE_DIR = "outputs/private/cache")
  saveRDS(42, "outputs/private/data.rds")
  expect_error(cache("../data", 0), "cache name")
  expect_identical(readRDS("outputs/private/data.rds"), 42)
})

test_that("checking an expired cache does not discard its dependency history", {
  local_data_project()
  writeLines("a", "source.txt")
  suppressMessages(cache("derived", 1, expire_after = 0, depends_on = "source.txt"))
  expect_null(suppressMessages(cache_get("derived")))
  expect_equal(suppressMessages(cache_remember("derived", 2)), 2)
  writeLines("b", "source.txt")
  expect_warning(expect_null(cache_get("derived")), "older than")
})

test_that("direct saves identify each file by its final extension", {
  local_data_project()
  df <- data.frame(a = 1)
  suppressMessages(data_save(df, "inputs/raw/records", type = "csv", locked = TRUE))
  suppressMessages(data_save(df, "inputs/raw/records", type = "rds"))
  expect_true(file.exists("inputs/raw/records.rds"))
  expect_identical(stored_path("inputs/raw/records.csv"), "inputs/raw/records.csv")
  expect_error(data_save(data.frame(a = 2), "inputs/raw/records.csv"), "locked data")
})

test_that("direct CSV reads preserve saved delimiters across reads and overrides", {
  local_data_project()
  df <- data.frame(a = 1, b = 2)
  for (locked in c(FALSE, TRUE)) {
    file <- paste0("inputs/raw/values-", locked, ".csv")
    suppressMessages(data_save(df, file, delimiter = "semicolon", locked = locked))
    expect_identical(names(data_read(file)), names(df))
    expect_identical(ncol(data_read(file, delim = "comma")), 1L)
    expect_identical(names(data_read(normalizePath(file))), names(df))
    info <- data_info(file, columns = TRUE)
    expect_identical(info$locked, locked)
    expect_identical(info$columns$name, names(df))
  }
})

test_that("reports cannot move or replace locked files", {
  local_data_project()
  file <- file.path(.output_dir("reports"), "protected.csv")
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  suppressMessages(data_save(data.frame(a = 1), file, locked = TRUE))
  writeLines("different", "candidate.csv")
  expect_error(save_report("candidate.csv", "protected"), "locked data")
  expect_identical(readLines(file), c("a", "1"))
  expect_error(save_report(file, "moved", move = TRUE), "locked data")
  expect_true(file.exists(file))
})

test_that("report moves require a file destination within the output folder", {
  local_data_project()
  reports <- .output_dir("reports")
  dir.create(file.path(reports, "taken.html"), recursive = TRUE)
  writeLines("content", "source.html")
  expect_error(save_report("source.html", "taken", move = TRUE), "directory")
  expect_true(file.exists("source.html"))
  expect_error(save_table(iris, "../outside"), "path component")
  expect_error(save_model(iris, "..\\outside"), "path component")
  path <- suppressMessages(save_report("source.html", "nested/report"))
  expect_identical(readLines(path), "content")
  expect_error(save_report(path, "nested/report"), "same file")
  expect_identical(readLines(path), "content")
})

test_that("unreadable lock records do not permit a destructive write", {
  local_data_project()
  writeLines("invalid database", "framework.db")
  writeLines("original", "inputs/raw/existing.csv")
  expect_error(data_save(iris, "inputs/raw/existing.csv"), "check data locks")
  expect_identical(readLines("inputs/raw/existing.csv"), "original")
})

test_that("output checks cover each format and protect the project database", {
  local_data_project()
  figures <- .output_dir("figures")
  dir.create(file.path(figures, "plot.pdf"), recursive = TRUE)
  plot <- structure(list(), class = "recordedplot")
  expect_error(save_figure(plot, "plot", format = c("png", "pdf")), "directory")
  expect_false(file.exists(file.path(figures, "plot.png")))
  expect_error(save_report("framework.db", move = TRUE), "project database")
  expect_true(file.exists("framework.db"))
})

test_that("output subfolders cannot redirect a write through a symlink", {
  skip_on_os("windows")
  local_data_project()
  tables <- .output_dir("tables")
  dir.create(tables, recursive = TRUE, showWarnings = FALSE)
  expect_true(file.symlink(normalizePath("inputs/raw"), file.path(tables, "alias")))
  expect_error(save_table(iris, "alias/outside"), "symbolic link")
  expect_false(file.exists("inputs/raw/outside.csv"))
})

test_that("verification resolves mixed and shorthand data catalog entries", {
  local_data_project()
  cfg <- yaml::read_yaml("settings.yml")
  cfg$default$data <- list(inputs = list(raw.survey = "inputs/raw/survey.csv"))
  yaml::write_yaml(cfg, "settings.yml")
  suppressMessages(data_save(iris, "inputs/raw/survey.csv"))
  expect_true(suppressMessages(data_verify("inputs.raw.survey")))
  writeLines("changed", "inputs/raw/survey.csv")
  expect_warning(expect_false(suppressMessages(data_verify("inputs.raw.survey"))), "Integrity mismatch")
})
