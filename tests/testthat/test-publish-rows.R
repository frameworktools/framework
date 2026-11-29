# publish(df, rows = ): some of a data frame's rows, with counts and column
# summaries over all of them

slice_table <- function(object, rows) {
  stage <- withr::local_tempdir(.local_envir = parent.frame())
  path <- framework:::.fw_artifact_file(framework:::.fw_table_slice(object, rows), stage, cloud = TRUE)
  jsonlite::fromJSON(path, simplifyVector = FALSE)
}

test_that("rows sends the first rows and keeps the full count and summaries", {
  data <- data.frame(id = 1:100, name = paste("participant", 1:100))
  document <- slice_table(data, 20)
  expect_identical(document$kind, "table")
  expect_identical(document$source$class, list("data.frame"))
  table <- document$tables[[1]]
  expect_length(table$rows, 20L)
  expect_identical(table$row_count, 20L)
  expect_identical(table$total_rows, 100L)
  expect_identical(table$slice, list(first = 20L))
  expect_identical(table$rows[[20]], list(20L, "participant 20"))
  expect_identical(table$columns[[1]]$summary$count, 100L)
  expect_identical(table$columns[[1]]$summary$max, 100L)
  expect_identical(table$columns[[2]]$summary$distinct, 100L)
})

test_that("rows sends both ends, the last rows, or none", {
  data <- data.frame(id = 1:100)
  both <- slice_table(data, c(first = 3, last = 3))$tables[[1]]
  expect_identical(both$slice, list(first = 3L, last = 3L))
  expect_identical(vapply(both$rows, function(row) row[[1]], integer(1)), c(1:3, 98:100))
  expect_identical(both$row_count, 6L)
  listed <- slice_table(data, list(first = 3, last = 3))$tables[[1]]
  expect_identical(listed$slice, both$slice)

  last <- slice_table(data, c(last = 5))$tables[[1]]
  expect_identical(last$slice, list(last = 5L))
  expect_identical(vapply(last$rows, function(row) row[[1]], integer(1)), 96:100)

  profile <- slice_table(data, 0)$tables[[1]]
  expect_identical(profile$slice, list(first = 0L))
  expect_identical(profile$rows, list())
  expect_identical(profile$row_count, 0L)
  expect_identical(profile$total_rows, 100L)
  expect_identical(profile$columns[[1]]$summary$count, 100L)
})

test_that("a slice that covers every row sends the whole table", {
  data <- data.frame(id = 1:5)
  expect_identical(framework:::.fw_table_slice(data, 5), data)
  expect_identical(framework:::.fw_table_slice(data, c(first = 3, last = 3)), data)
  expect_null(framework:::.fw_rows_slice(NULL, 5))
  short <- framework:::.fw_rows_slice(c(first = 4, last = 4), 6)
  expect_null(short)
  expect_null(framework:::.fw_rows_slice(c(first = 4, last = 4), 7))
  expect_identical(framework:::.fw_rows_slice(c(first = 4, last = 4), 9), list(first = 4L, last = 4L))
  expect_identical(framework:::.fw_rows_slice(c(first = 20), 9), NULL)
})

test_that("rows rejects counts it can't read and objects that aren't tables", {
  data <- data.frame(id = 1:5)
  bad <- list(-1, 1.5, NA, NA_real_, "3", TRUE, c(1, 2), Inf, list(3), c(middle = 2), c(first = 1, first = 2),
              c(first = 1, 2), c(first = TRUE), list(first = TRUE, last = 2), list(first = 1, middle = NULL),
              list(first = "3"), list(first = c(1, 2)), list(first = NULL), list(last = -1), list(),
              stats::setNames(numeric(), character()), factor(3))
  for (rows in bad) {
    expect_error(framework:::.fw_table_slice(data, rows), "`rows`.*rows = 20", info = deparse(rows))
  }
  expect_identical(framework:::.fw_rows_slice(list(first = 1L, last = 2), 10), list(first = 1L, last = 2L))
  expect_identical(framework:::.fw_rows_slice(c(last = 2), 10), list(first = 0L, last = 2L))
  expect_identical(framework:::.fw_rows_slice(3L, 10), list(first = 3L, last = 0L))
  expect_error(framework:::.fw_table_slice(stats::lm(mpg ~ wt, data = mtcars), 3), "applies to data frames")
  expect_error(framework:::.fw_table_slice(anova(stats::lm(mpg ~ wt, data = mtcars)), 3), "applies to data frames")
  expect_error(publish(tempfile(), rows = 3), "Source not found|not files")
})

test_that("matrices and row names slice like data frames", {
  matrix <- matrix(1:20, nrow = 10, dimnames = list(letters[1:10], c("a", "b")))
  table <- slice_table(matrix, c(last = 2))$tables[[1]]
  expect_identical(vapply(table$columns, `[[`, character(1), "name"), c("row", "a", "b"))
  expect_identical(table$rows[[2]], list("j", 10L, 20L))
  expect_identical(table$total_rows, 10L)
})

test_that("a folder destination bundles the slice and its CSV holds the sent rows", {
  dir <- withr::local_tempdir()
  withr::local_dir(dir)
  yaml::write_yaml(list(default = list(project_name = "Test", publish = list(default = "site", destinations = list(
    site = list(driver = "folder", path = "site", visibility = "public"))))), "settings.yml")
  testthat::local_mocked_bindings(.fw_project_token = function(...) NULL)
  suppressMessages(publish(data.frame(id = 1:50), slug = "ids", rows = c(first = 2, last = 2)))
  files <- list.files("site/ids", recursive = TRUE)
  json <- files[basename(files) == "table.json"][1]
  table <- jsonlite::fromJSON(file.path("site/ids", json), simplifyVector = FALSE)$tables[[1]]
  expect_identical(table$slice, list(first = 2L, last = 2L))
  expect_identical(table$total_rows, 50L)
  csv <- files[basename(files) == "data.csv"][1]
  expect_identical(utils::read.csv(file.path("site/ids", csv))$id, c(1L, 2L, 49L, 50L))
  manifest <- jsonlite::fromJSON(file.path("site/ids", files[basename(files) == "artifact.json"][1]), simplifyVector = FALSE)
  expect_identical(manifest$source$class, list("data.frame"))
})

test_that("a sensitive project still confirms a slice and a profile", {
  dir <- withr::local_tempdir()
  withr::local_dir(dir)
  yaml::write_yaml(list(default = list(project_name = "Test", security = list(sensitive = TRUE))), "settings.yml")
  testthat::local_mocked_bindings(.fw_project_token = function(...) NULL)
  for (rows in list(3, 0)) {
    expect_warning(
      expect_error(publish(data.frame(n = 1:10), slug = "counts", rows = rows), "include_private = TRUE"),
      "this data frame can show it"
    )
  }
})

test_that("a wide table summarizes its first 200 columns, as Python does", {
  wide <- as.data.frame(stats::setNames(replicate(205, 1:10, simplify = FALSE), paste0("v", 1:205)))
  table <- slice_table(wide, 0)$tables[[1]]
  has <- vapply(table$columns, function(column) !is.null(column$summary), logical(1))
  expect_identical(sum(has), 200L)
  expect_true(all(has[1:200]))
  expect_identical(table$columns[[200]]$summary$count, 10L)
})

test_that("a storage bucket refuses rows, since its CSV can't record the cut", {
  dir <- withr::local_tempdir()
  withr::local_dir(dir)
  yaml::write_yaml(list(default = list(project_name = "Test", connections = list(storage_buckets = list(
    lab = list(bucket = "b", region = "us-east-1", default = TRUE))))), "settings.yml")
  testthat::local_mocked_bindings(.fw_project_token = function(...) NULL, .fw_has_storage_buckets = function(...) TRUE)
  expect_error(publish(data.frame(id = 1:10), rows = 3, to = "bucket"),
               "works with Framework Cloud and bundle destinations")
  expect_error(publish(data.frame(id = 1:10), rows = 3), "works with Framework Cloud and bundle destinations")
})
