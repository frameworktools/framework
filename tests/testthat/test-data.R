test_that("data_save creates data file and updates database", {
  test_dir <- create_test_project()
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    cleanup_test_dir(test_dir)
  })

  setwd(test_dir)

  # Create test data
  test_data <- data.frame(x = 1:5, y = letters[1:5])

  # Save as CSV using direct path (force = TRUE to create directory structure)
  suppressMessages(data_save(test_data, "outputs/public/sample.csv", force = TRUE))

  # Check file was created
  expect_true(file.exists("outputs/public/sample.csv"))

  # Check database record was created
  conn <- DBI::dbConnect(RSQLite::SQLite(), "framework.db")
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  record <- DBI::dbGetQuery(conn, "SELECT * FROM data WHERE name = 'outputs/public/sample.csv'")
  expect_equal(nrow(record), 1)
  expect_equal(record$type, "csv")
  expect_false(is.na(record$hash))
})

test_that("data_save creates RDS files", {
  test_dir <- create_test_project()
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    cleanup_test_dir(test_dir)
  })

  setwd(test_dir)

  test_data <- data.frame(x = 1:5, y = letters[1:5])

  # Use direct path for RDS file
  suppressMessages(data_save(test_data, "outputs/private/rds_data.rds", force = TRUE))

  expect_true(file.exists("outputs/private/rds_data.rds"))
})

test_that("data_read reads saved CSV data", {
  test_dir <- create_test_project()
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    cleanup_test_dir(test_dir)
  })

  setwd(test_dir)

  # Create directory and save test data using direct path
  dir.create("inputs/raw", recursive = TRUE, showWarnings = FALSE)
  original_data <- data.frame(x = 1:5, y = letters[1:5])
  suppressMessages(data_save(original_data, "inputs/raw/csv_load.csv"))

  # Add to config for catalog lookup
  config <- settings_read()
  config$data$inputs <- list(
    raw = list(
      csv_load = list(
        path = "inputs/raw/csv_load.csv",
        type = "csv",
        delimiter = "comma",
        locked = FALSE,
        encrypted = FALSE
      )
    )
  )
  settings_write(config)

  # Load it back using catalog name
  loaded_data <- suppressWarnings(data_read("inputs.raw.csv_load"))

  expect_equal(nrow(loaded_data), 5)
  expect_equal(loaded_data$x, 1:5)
})

test_that("data_read reads saved RDS data", {
  test_dir <- create_test_project()
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    cleanup_test_dir(test_dir)
  })

  setwd(test_dir)

  # Create directory and save test data using direct path
  dir.create("inputs/intermediate", recursive = TRUE, showWarnings = FALSE)
  original_data <- data.frame(x = 1:5, y = letters[1:5])
  suppressMessages(data_save(original_data, "inputs/intermediate/rds_load.rds"))

  # Add to config for catalog lookup
  config <- settings_read()
  config$data$inputs <- list(
    intermediate = list(
      rds_load = list(
        path = "inputs/intermediate/rds_load.rds",
        type = "rds",
        locked = FALSE,
        encrypted = FALSE
      )
    )
  )
  settings_write(config)

  # Load it back using catalog name
  loaded_data <- suppressWarnings(data_read("inputs.intermediate.rds_load"))

  expect_equal(loaded_data, original_data)
})

test_that("data_read reads direct file paths", {
  test_dir <- create_test_project()
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    cleanup_test_dir(test_dir)
  })

  setwd(test_dir)

  # Create a CSV file directly
  dir.create("data/direct", recursive = TRUE)
  test_data <- data.frame(a = 1:3, b = 4:6)
  write.csv(test_data, "data/direct/file.csv", row.names = FALSE)

  # Load using direct path
  loaded <- data_read("data/direct/file.csv")

  expect_equal(nrow(loaded), 3)
  expect_true("a" %in% names(loaded))
})

test_that("data_read fails for non-existent file", {
  test_dir <- create_test_project()
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    cleanup_test_dir(test_dir)
  })

  setwd(test_dir)

  expect_error(data_read("nonexistent.file.csv"))
})

test_that("data_spec_get retrieves data specification from config", {
  test_dir <- create_test_project()
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    cleanup_test_dir(test_dir)
  })

  setwd(test_dir)

  config <- settings_read()
  config$data$inputs <- list(
    raw = list(
      test = list(
        path = "inputs/raw/test.csv",
        type = "csv",
        delimiter = "comma"
      )
    )
  )
  settings_write(config)

  expect_warning(spec <- data_spec_get("inputs.raw.test"), "deprecated")

  expect_type(spec, "list")
  # Path is normalized to absolute, so check it ends with the expected relative path
  expect_true(endsWith(spec$path, "inputs/raw/test.csv"))
  expect_equal(spec$type, "csv")
  expect_equal(spec$delimiter, "comma")
})

test_that("data_read reads Excel files directly", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("writexl")
  
  test_dir <- create_test_project()
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    cleanup_test_dir(test_dir)
  })

  setwd(test_dir)

  # Create an Excel file
  dir.create("data/excel", recursive = TRUE)
  test_data <- data.frame(x = 1:5, y = letters[1:5], z = 10:14)
  writexl::write_xlsx(test_data, "data/excel/test.xlsx")

  # Load using direct path
  loaded <- data_read("data/excel/test.xlsx")

  expect_equal(nrow(loaded), 5)
  expect_equal(loaded$x, 1:5)
  expect_equal(loaded$y, letters[1:5])
  expect_equal(loaded$z, 10:14)
})

test_that("data_read reads Excel files from config", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("writexl")
  
  test_dir <- create_test_project()
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    cleanup_test_dir(test_dir)
  })

  setwd(test_dir)

  # Create an Excel file
  test_data <- data.frame(name = c("Alice", "Bob"), age = c(25, 30))
  writexl::write_xlsx(test_data, "inputs/raw/people.xlsx")

  # Add to config
  config <- settings_read()
  config$data$inputs <- list(
     raw = list(
      people = list(
        path = "inputs/raw/people.xlsx",
        type = "excel",
        locked = FALSE,
        encrypted = FALSE
      )
    )
  )
  settings_write(config)

  # Load it back
  loaded <- suppressWarnings(data_read("inputs.raw.people"))

  expect_equal(nrow(loaded), 2)
  expect_equal(loaded$name, c("Alice", "Bob"))
  expect_equal(loaded$age, c(25, 30))
})

test_that("data_spec_get detects Excel file type", {
  test_dir <- create_test_project()
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    cleanup_test_dir(test_dir)
  })

  setwd(test_dir)

  # Create a fake Excel file
  dir.create("data/excel", recursive = TRUE)
  file.create("data/excel/test.xlsx")

  # Get spec by direct path
  expect_warning(spec <- data_spec_get("data/excel/test.xlsx"), "deprecated")

  expect_equal(spec$type, "excel")
  expect_null(spec$delimiter)
})

# New path resolution tests
test_that("data_save resolves dot notation to configured directories", {
  test_dir <- create_test_project()
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    cleanup_test_dir(test_dir)
  })

  setwd(test_dir)

  # Create inputs/intermediate directory
  dir.create("inputs/intermediate", recursive = TRUE, showWarnings = FALSE)

  # Create test data
  test_data <- data.frame(x = 1:5, y = letters[1:5])

  # Save using 3-part dot notation (inputs.intermediate.filename)
  suppressMessages(data_save(test_data, "inputs.intermediate.test_file"))

  # Should resolve to inputs/intermediate/test_file.rds
  expect_true(file.exists("inputs/intermediate/test_file.rds"))
})

test_that("data_save accepts direct file paths", {
  test_dir <- create_test_project()
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    cleanup_test_dir(test_dir)
  })

  setwd(test_dir)

  # Create directory
  dir.create("inputs/intermediate", recursive = TRUE, showWarnings = FALSE)

  # Create test data
  test_data <- data.frame(x = 1:5, y = letters[1:5])

  # Save using direct path
  suppressMessages(data_save(test_data, "inputs/intermediate/direct_path.csv"))

  # Should save to exact path
  expect_true(file.exists("inputs/intermediate/direct_path.csv"))
})

test_that("data_save auto-detects type from file extension", {
  test_dir <- create_test_project()
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    cleanup_test_dir(test_dir)
  })

  setwd(test_dir)

  dir.create("inputs/intermediate", recursive = TRUE, showWarnings = FALSE)
  test_data <- data.frame(x = 1:5)

  # CSV extension
  suppressMessages(data_save(test_data, "inputs/intermediate/file1.csv"))
  expect_true(file.exists("inputs/intermediate/file1.csv"))

  # RDS extension
  suppressMessages(data_save(test_data, "inputs/intermediate/file2.rds"))
  expect_true(file.exists("inputs/intermediate/file2.rds"))
})

test_that("data_save errors when directory doesn't exist without force", {
  test_dir <- create_test_project()
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    cleanup_test_dir(test_dir)
  })

  setwd(test_dir)

  test_data <- data.frame(x = 1:5)

  # Should error because inputs/nonexistent doesn't exist
  expect_error(
    data_save(test_data, "inputs/nonexistent/file.csv"),
    "Directory.*does not exist.*force = TRUE"
  )
})

test_that("data_save creates directory with force = TRUE", {
  test_dir <- create_test_project()
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    cleanup_test_dir(test_dir)
  })

  setwd(test_dir)

  test_data <- data.frame(x = 1:5)

  # Should create directory and save
  suppressMessages(
    data_save(test_data, "inputs/new_dir/file.rds", force = TRUE)
  )

  expect_true(dir.exists("inputs/new_dir"))
  expect_true(file.exists("inputs/new_dir/file.rds"))
})

test_that("data_save errors for simple filename without directory", {
  test_dir <- create_test_project()
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    cleanup_test_dir(test_dir)
  })

  setwd(test_dir)

  test_data <- data.frame(x = 1:5)

  # Should error - no directory specified
  expect_error(
    data_save(test_data, "just_a_filename"),
    "has no directory.*dot notation.*path from the project root"
  )
})

test_that("data_save updates database with normalized name", {
  test_dir <- create_test_project()
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    cleanup_test_dir(test_dir)
  })

  setwd(test_dir)

  dir.create("inputs/intermediate", recursive = TRUE, showWarnings = FALSE)
  test_data <- data.frame(x = 1:5)

  # Save with 3-part dot notation
  suppressMessages(data_save(test_data, "inputs.intermediate.my_data"))

  # Check database record uses original path as name
  conn <- DBI::dbConnect(RSQLite::SQLite(), "framework.db")
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  record <- DBI::dbGetQuery(conn, "SELECT * FROM data WHERE name = 'inputs.intermediate.my_data'")
  expect_equal(nrow(record), 1)
  # Path may be absolute or relative depending on the platform, and may use backslashes on Windows
  path_normalized <- gsub("\\\\", "/", record$path)
  expect_true(grepl("inputs/intermediate/my_data\\.rds$", path_normalized))
  expect_equal(record$type, "rds")
})

# data_add tests
test_that("data_add registers existing CSV file", {
  test_dir <- create_test_project()
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    cleanup_test_dir(test_dir)
  })

  setwd(test_dir)

  # Create a CSV file manually (simulating external data)
  dir.create("inputs/raw", recursive = TRUE, showWarnings = FALSE)
  test_data <- data.frame(x = 1:5, y = letters[1:5])
  write.csv(test_data, "inputs/raw/external_data.csv", row.names = FALSE)

  # Add it to the catalog
  suppressMessages(
    data_add("inputs/raw/external_data.csv", name = "raw.external_data")
  )

  # Check database record was created
  conn <- DBI::dbConnect(RSQLite::SQLite(), "framework.db")
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  record <- DBI::dbGetQuery(conn, "SELECT * FROM data WHERE name = 'raw.external_data'")
  expect_equal(nrow(record), 1)
  expect_equal(record$type, "csv")
  expect_false(is.na(record$hash))
})

test_that("data_add auto-detects file type from extension", {
  test_dir <- create_test_project()
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    cleanup_test_dir(test_dir)
  })

  setwd(test_dir)

  # Create an RDS file manually
  dir.create("inputs/intermediate", recursive = TRUE, showWarnings = FALSE)
  test_data <- data.frame(x = 1:5)
  saveRDS(test_data, "inputs/intermediate/processed.rds")

  # Add without specifying type
  suppressMessages(
    data_add("inputs/intermediate/processed.rds", name = "intermediate.processed")
  )

  # Check type was auto-detected
  conn <- DBI::dbConnect(RSQLite::SQLite(), "framework.db")
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  record <- DBI::dbGetQuery(conn, "SELECT * FROM data WHERE name = 'intermediate.processed'")
  expect_equal(record$type, "rds")
})

test_that("data_add errors for non-existent file", {
  test_dir <- create_test_project()
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    cleanup_test_dir(test_dir)
  })

  setwd(test_dir)

  expect_error(
    data_add("nonexistent/file.csv", name = "test.data"),
    "File not found"
  )
})

test_that("data_add allows reading via data_read after registration", {
  test_dir <- create_test_project()
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    cleanup_test_dir(test_dir)
  })

  setwd(test_dir)

  # Create a CSV file
  dir.create("inputs/raw", recursive = TRUE, showWarnings = FALSE)
  original_data <- data.frame(a = 1:3, b = c("x", "y", "z"))
  write.csv(original_data, "inputs/raw/readable.csv", row.names = FALSE)

  # Register with data_add
  suppressMessages(
    data_add("inputs/raw/readable.csv", name = "raw.readable")
  )

  # Now read it using data_read with dot notation
  loaded <- suppressWarnings(data_read("raw.readable"))

  expect_equal(nrow(loaded), 3)
  expect_equal(loaded$a, 1:3)
})

test_that("data_add respects locked parameter", {
  test_dir <- create_test_project()
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    cleanup_test_dir(test_dir)
  })

  setwd(test_dir)

  dir.create("inputs/raw", recursive = TRUE, showWarnings = FALSE)
  write.csv(data.frame(x = 1), "inputs/raw/locked.csv", row.names = FALSE)

  # Add with locked = FALSE
  suppressMessages(
    data_add("inputs/raw/locked.csv", name = "raw.locked_file", locked = FALSE)
  )

  conn <- DBI::dbConnect(RSQLite::SQLite(), "framework.db")
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  record <- DBI::dbGetQuery(conn, "SELECT * FROM data WHERE name = 'raw.locked_file'")
  expect_equal(record$locked, 0)  # SQLite stores FALSE as 0
})

test_that("data_add can skip config update", {
  test_dir <- create_test_project()
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    cleanup_test_dir(test_dir)
  })

  setwd(test_dir)

  dir.create("inputs/raw", recursive = TRUE, showWarnings = FALSE)
  write.csv(data.frame(x = 1), "inputs/raw/no_config.csv", row.names = FALSE)

  # Add without updating config
  suppressMessages(
    data_add("inputs/raw/no_config.csv", name = "raw.no_config", update_config = FALSE)
  )

  # Database should have record
  conn <- DBI::dbConnect(RSQLite::SQLite(), "framework.db")
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  record <- DBI::dbGetQuery(conn, "SELECT * FROM data WHERE name = 'raw.no_config'")
  expect_equal(nrow(record), 1)

  # But config should NOT have the spec
  expect_warning(spec <- tryCatch(data_spec_get("raw.no_config"), error = function(e) NULL), "deprecated")
  expect_null(spec)
})

test_that("data_add records project-relative paths, even from a subfolder", {
  test_dir <- create_test_project()
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    cleanup_test_dir(test_dir)
  })
  setwd(test_dir)
  dir.create("inputs/raw", recursive = TRUE, showWarnings = FALSE)
  write.csv(data.frame(x = 1), "inputs/raw/moved.csv", row.names = FALSE)
  dir.create("notebooks", showWarnings = FALSE)
  setwd("notebooks")

  spec <- suppressMessages(data_add(file.path(test_dir, "inputs/raw/moved.csv"), name = "raw.moved"))
  expect_identical(spec$path, "inputs/raw/moved.csv")
})

test_that("data_add() names files in any configured inputs directory", {
  test_dir <- create_test_project()
  withr::defer(cleanup_test_dir(test_dir))
  withr::local_dir(test_dir)
  settings <- yaml::read_yaml("settings.yml")
  settings$default$directories$inputs_private_raw <- "inputs/private/raw"
  settings$default$directories$inputs_public_final <- "inputs/public/final"
  yaml::write_yaml(settings, "settings.yml")
  for (d in c("inputs/raw", "inputs/private/raw", "inputs/public/final")) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  write.csv(data.frame(x = 1), "inputs/private/raw/participants.csv", row.names = FALSE)
  write.csv(data.frame(x = 1), "inputs/public/final/summary.csv", row.names = FALSE)
  write.csv(data.frame(x = 1), "inputs/raw/visits.csv", row.names = FALSE)

  suppressMessages(data_add("inputs/private/raw/participants.csv"))
  suppressMessages(data_add("inputs/public/final/summary.csv"))
  suppressMessages(data_add("inputs/raw/visits.csv"))

  conn <- DBI::dbConnect(RSQLite::SQLite(), "framework.db")
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  names <- DBI::dbGetQuery(conn, "SELECT name FROM data")$name
  expect_setequal(names, c("inputs.private.raw.participants", "inputs.public.final.summary", "inputs.raw.visits"))
})

test_that("data_save() records a path in one clean project-relative form", {
  test_dir <- create_test_project()
  withr::defer(cleanup_test_dir(test_dir))
  withr::local_dir(test_dir)

  df <- data.frame(x = 1:3)
  suppressMessages(data_save(df, "./outputs/public/bp_preview.csv"))
  suppressMessages(data_save(df, "outputs//public/./bp_preview.csv"))
  suppressMessages(data_save(df, "outputs/private/../public/bp_preview.csv"))

  conn <- DBI::dbConnect(RSQLite::SQLite(), "framework.db")
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  names <- DBI::dbGetQuery(conn, "SELECT name FROM data")$name
  expect_identical(names, "outputs/public/bp_preview.csv")

  expect_message(data_verify("./outputs/public/bp_preview.csv"), "matches local framework.db record")
  withr::with_dir("notebooks", {
    expect_message(data_verify("outputs/public/bp_preview.csv"), "matches local framework.db record")
  })
})

test_that(".fw_lexical_path() resolves . and .. without the disk", {
  lexical <- framework:::.fw_lexical_path
  expect_identical(lexical("./a/b.csv"), "a/b.csv")
  expect_identical(lexical("a/./b/../c.csv"), "a/c.csv")
  expect_identical(lexical("a\\b\\c.csv"), "a/b/c.csv")
  expect_identical(lexical("../x.csv"), "../x.csv")
  expect_identical(lexical("/a/../../b"), "/b")
  expect_identical(lexical("C:/a/./b"), "C:/a/b")
})

test_that("data_read() trims whitespace in CSV and TSV files unless trim_ws = FALSE", {
  test_dir <- create_test_project()
  withr::local_dir(test_dir)
  on.exit(cleanup_test_dir(test_dir), add = TRUE)

  writeLines(c(" id , name ", "    1,  hi ", "2 , NA "), "inputs/raw/padded.csv")
  writeLines(c("id\tname", "  3\t there "), "inputs/raw/padded.tsv")

  csv <- data_read("inputs/raw/padded.csv")
  expect_equal(names(csv), c("id", "name"))
  expect_true(is.numeric(csv$id))
  expect_equal(csv$id, c(1, 2))
  expect_equal(csv$name, c("hi", NA))

  tsv <- data_read("inputs/raw/padded.tsv")
  expect_true(is.numeric(tsv$id))
  expect_equal(tsv$name, "there")

  kept <- data_read("inputs/raw/padded.csv", trim_ws = FALSE)
  expect_equal(names(kept), c(" id ", " name "))
  expect_type(kept[[1]], "character")
  expect_equal(kept[[2]][1], "  hi ")
})

test_that("data_read() names a missing file by its path from the project root", {
  test_dir <- create_test_project()
  on.exit(cleanup_test_dir(test_dir), add = TRUE)
  root <- normalizePath(test_dir, winslash = "/")
  withr::local_dir(file.path(test_dir, "notebooks"))

  err <- tryCatch(data_read("outputs/tables/incidence.csv"), error = function(e) conditionMessage(e))
  expect_equal(
    err,
    paste0(
      "File not found: outputs/tables/incidence.csv\nLooked for: ",
      root, "/outputs/tables/incidence.csv"
    )
  )
  expect_equal(
    data_info("outputs/tables/incidence.csv")$path,
    file.path(root, "outputs/tables/incidence.csv")
  )

  settings <- yaml::read_yaml(file.path(test_dir, "settings.yml"))
  settings$default$data <- list(gone = "inputs/raw/gone.csv")
  yaml::write_yaml(settings, file.path(test_dir, "settings.yml"))
  err <- tryCatch(data_read("gone"), error = function(e) conditionMessage(e))
  expect_equal(
    err,
    paste0("File not found for 'gone': inputs/raw/gone.csv\nLooked for: ", root, "/inputs/raw/gone.csv")
  )
})

test_that("data_info() finds a file that is only under the working directory", {
  test_dir <- create_test_project()
  on.exit(cleanup_test_dir(test_dir), add = TRUE)
  root <- normalizePath(test_dir, winslash = "/")
  dir.create(file.path(test_dir, "notebooks/local"), recursive = TRUE)
  writeLines(c("a", "1"), file.path(test_dir, "notebooks/local/x.csv"))
  withr::local_dir(file.path(test_dir, "notebooks"))

  expect_equal(data_info("local/x.csv")$path, file.path(root, "notebooks/local/x.csv"))
  expect_equal(data_read("local/x.csv")$a, 1)
})

test_that("data_save() saves unlocked by default, so a second save replaces the data", {
  test_dir <- create_test_project()
  withr::local_dir(test_dir)
  on.exit(cleanup_test_dir(test_dir), add = TRUE)

  # By path: no lock recorded, a second save with new contents passes
  suppressMessages(data_save(data.frame(x = 1:3), "inputs/intermediate/scratch.csv"))
  expect_no_warning(expect_no_error(suppressMessages(
    data_save(data.frame(x = 7:9), "inputs/intermediate/scratch.csv")
  )))
  expect_equal(suppressMessages(data_read("inputs/intermediate/scratch.csv"))$x, 7:9)
  conn <- DBI::dbConnect(RSQLite::SQLite(), "framework.db")
  locks <- DBI::dbGetQuery(conn, "SELECT name, locked FROM data")
  DBI::dbDisconnect(conn)
  expect_equal(locks$locked[locks$name == "inputs/intermediate/scratch.csv"], 0)

  # By name: the catalog entry has no locked: true
  suppressMessages(data_save(data.frame(x = 1:3), "inputs.intermediate.cohort"))
  expect_null(settings("data.inputs.intermediate.cohort")$locked)
  expect_no_error(suppressMessages(data_save(data.frame(x = 4:6), "inputs.intermediate.cohort")))
  expect_equal(suppressMessages(data_read("inputs.intermediate.cohort"))$x, 4:6)

  # data_add() registers unlocked too
  utils::write.csv(data.frame(id = 1:3), "inputs/intermediate/visits.csv", row.names = FALSE)
  suppressMessages(data_add("inputs/intermediate/visits.csv", name = "inputs.intermediate.visits"))
  expect_null(settings("data.inputs.intermediate.visits")$locked)
})

test_that("data_save() refuses to change locked data and leaves the file as it was", {
  test_dir <- create_test_project()
  withr::local_dir(test_dir)
  on.exit(cleanup_test_dir(test_dir), add = TRUE)

  df <- data.frame(x = 1:3)
  suppressMessages(data_save(df, "inputs/intermediate/cohort.csv", locked = TRUE))
  first <- .calculate_file_hash("inputs/intermediate/cohort.csv")

  # The same contents save silently, and the lock stays without locked = TRUE
  expect_no_warning(suppressMessages(data_save(df, "inputs/intermediate/cohort.csv")))

  err <- tryCatch(
    suppressMessages(data_save(data.frame(x = 4:6), "inputs/intermediate/cohort.csv")),
    error = function(e) conditionMessage(e)
  )
  expect_equal(err, paste0(
    "data_save() does not overwrite locked data.\n",
    "  dataset: inputs/intermediate/cohort.csv (saved with locked = TRUE)\n",
    "  file:    inputs/intermediate/cohort.csv\n",
    "Save the data under another name, or pass unlock = TRUE to replace it.\n",
    "The new file is then unlocked. Add locked = TRUE to keep it locked."
  ))
  expect_equal(.calculate_file_hash("inputs/intermediate/cohort.csv"), first)
  expect_length(list.files("inputs/intermediate", pattern = "^fw-save-"), 0)

  # unlock = TRUE, locked = TRUE replaces it and keeps the lock
  expect_message(
    data_save(data.frame(x = 4:6), "inputs/intermediate/cohort.csv", unlock = TRUE, locked = TRUE),
    "Replacing locked data 'inputs/intermediate/cohort.csv' (unlock = TRUE).",
    fixed = TRUE
  )
  expect_equal(suppressMessages(data_read("inputs/intermediate/cohort.csv"))$x, 4:6)
  expect_error(
    suppressMessages(data_save(df, "inputs/intermediate/cohort.csv")),
    "does not overwrite locked data"
  )

  # unlock = TRUE alone replaces it unlocked; later saves replace it
  suppressMessages(data_save(df, "inputs/intermediate/cohort.csv", unlock = TRUE))
  expect_no_error(suppressMessages(
    data_save(data.frame(x = 7:9), "inputs/intermediate/cohort.csv")
  ))
})

test_that("data_save() refuses a locked catalog entry by name or by path", {
  test_dir <- create_test_project()
  withr::local_dir(test_dir)
  on.exit(cleanup_test_dir(test_dir), add = TRUE)

  dir.create("inputs/raw", recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(data.frame(id = 1:3), "inputs/raw/survey.csv", row.names = FALSE)
  suppressMessages(data_add("inputs/raw/survey.csv", name = "inputs.raw.survey", locked = TRUE))
  before <- .calculate_file_hash("inputs/raw/survey.csv")
  new <- data.frame(id = 9)

  for (target in c("inputs/raw/survey.csv", "inputs.raw.survey.csv", "inputs.raw.survey")) {
    expect_error(
      suppressMessages(data_save(new, target)),
      "dataset: inputs.raw.survey (locked: true in the data catalog)",
      fixed = TRUE
    )
  }
  expect_equal(.calculate_file_hash("inputs/raw/survey.csv"), before)
  # The save by name to .rds did not repoint the entry or write a file
  expect_false(file.exists("inputs/raw/survey.rds"))
  expect_equal(settings("data.inputs.raw.survey")$path, "inputs/raw/survey.csv")

  # Registering it again without locked keeps the lock
  suppressMessages(data_add("inputs/raw/survey.csv", name = "inputs.raw.survey"))
  expect_true(settings("data.inputs.raw.survey")$locked)

  # A dot name saved twice with locked = TRUE: the same contents pass and
  # keep the lock, new ones stop
  suppressMessages(data_save(data.frame(x = 1:3), "inputs.intermediate.cohort", locked = TRUE))
  expect_no_error(suppressMessages(data_save(data.frame(x = 1:3), "inputs.intermediate.cohort")))
  expect_true(settings("data.inputs.intermediate.cohort")$locked)
  expect_error(
    suppressMessages(data_save(data.frame(x = 4:6), "inputs.intermediate.cohort")),
    "dataset: inputs.intermediate.cohort (locked: true in the data catalog)",
    fixed = TRUE
  )

  # unlock = TRUE replaces it and drops locked: true from the catalog
  suppressMessages(data_save(data.frame(x = 4:6), "inputs.intermediate.cohort", unlock = TRUE))
  expect_null(settings("data.inputs.intermediate.cohort")$locked)
  expect_no_error(suppressMessages(data_save(data.frame(x = 7:9), "inputs.intermediate.cohort")))
})

test_that("cache(), save_table(), and save_model() never write over locked data", {
  test_dir <- create_test_project()
  withr::local_dir(test_dir)
  on.exit(cleanup_test_dir(test_dir), add = TRUE)

  suppressMessages(data_save(data.frame(x = 1:3), "inputs.intermediate.cohort", locked = TRUE))
  before <- .calculate_file_hash("inputs/intermediate/cohort.rds")
  expect_error(
    suppressMessages(cache("cohort", 1, file = "inputs/intermediate/cohort.rds")),
    "cache() does not overwrite locked data.",
    fixed = TRUE
  )
  expect_equal(.calculate_file_hash("inputs/intermediate/cohort.rds"), before)

  dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
  suppressMessages(save_table(data.frame(x = 1), "summary"))
  table_file <- list.files("outputs", pattern = "^summary\\.csv$", recursive = TRUE, full.names = TRUE)
  suppressMessages(data_add(table_file, name = "outputs.summary", locked = TRUE))
  expect_error(
    suppressMessages(save_table(data.frame(x = 2), "summary")),
    "save_table() does not overwrite locked data.",
    fixed = TRUE
  )

  # A locked entry set to locked: false in the settings is unlocked
  settings_file <- if (file.exists("settings/data.yml")) "settings/data.yml" else "settings.yml"
  writeLines(sub("locked: true", "locked: false", readLines(settings_file)), settings_file)
  expect_no_error(suppressMessages(data_save(data.frame(x = 4:6), "inputs.intermediate.cohort")))
})

test_that("data_info(columns = TRUE) summarizes columns without showing values", {
  test_dir <- create_test_project()
  withr::local_dir(test_dir)
  on.exit(cleanup_test_dir(test_dir), add = TRUE)

  frame <- data.frame(
    mrn = c("A-1001", "A-1002", NA),
    age = c(34L, 51L, 47L),
    bmi = c(22.5, NA, NA),
    smoker = c(TRUE, FALSE, TRUE),
    site = factor(c("east", "west", "east")),
    seen = as.POSIXct(c("2020-01-02 10:00:00", NA, "2020-03-04 11:00:00"), tz = "UTC"),
    dob = as.Date(c("1990-01-01", "1975-06-30", NA)),
    stringsAsFactors = FALSE
  )
  frame$wait <- as.difftime(c(1, 2, NA), units = "hours")
  frame$ord <- factor(c("lo", "hi", "lo"), levels = c("lo", "hi"), ordered = TRUE)
  frame$blob <- I(list(1, "a", NULL))
  # Synthetic identifiers: data_save() warns about them outside private/
  suppressWarnings(suppressMessages(data_save(frame, "inputs.raw.patients")))
  before <- DBI::dbGetQuery(
    con <- .get_db_connection(), "SELECT name, hash, updated_at FROM data ORDER BY name"
  )
  DBI::dbDisconnect(con)

  info <- data_info("inputs.raw.patients", columns = TRUE)
  expect_equal(info$rows, 3L)
  expect_equal(info$columns, data.frame(
    name = c("mrn", "age", "bmi", "smoker", "site", "seen", "dob", "wait", "ord", "blob"),
    type = c("character", "integer", "double", "logical", "factor", "datetime",
             "date", "duration", "factor", "other"),
    missing = c(1L, 0L, 2L, 0L, 0L, 1L, 1L, 1L, 0L, 1L),
    stringsAsFactors = FALSE
  ))
  shown <- paste(capture.output(print(info)), collapse = "\n")
  for (value in c("A-1001", "east", "22.5", "2020-01-02", "1990")) {
    expect_false(grepl(value, shown, fixed = TRUE))
  }

  # Summarizing is not a read: framework.db is unchanged
  after <- DBI::dbGetQuery(
    con <- .get_db_connection(), "SELECT name, hash, updated_at FROM data ORDER BY name"
  )
  DBI::dbDisconnect(con)
  expect_equal(after, before)
  expect_null(data_info("inputs.raw.patients")$columns)

  # An hms time of day, built without the hms package
  expect_equal(.fw_column_type(structure(60, units = "secs", class = c("hms", "difftime"))), "time")

  # CSV files read through readr
  writeLines(c("id,when", "1,2020-01-02", "2,"), "inputs/raw/visits.csv")
  info <- data_info("inputs/raw/visits.csv", columns = TRUE)
  expect_equal(info$columns$type, c("double", "date"))
  expect_equal(info$columns$missing, c(0L, 1L))
})

test_that("data_info(columns = TRUE) errors for a missing file", {
  test_dir <- create_test_project()
  withr::local_dir(test_dir)
  on.exit(cleanup_test_dir(test_dir), add = TRUE)

  expect_error(
    data_info("inputs/raw/none.csv", columns = TRUE),
    "File not found: inputs/raw/none.csv",
    fixed = TRUE
  )
  # Without columns it still describes where the file would be
  expect_equal(data_info("inputs/raw/none.csv")$type, "csv")
})

test_that("data_save creates a missing settings folder, or one inside it, without force", {
  test_dir <- create_test_project()
  withr::local_dir(test_dir)
  settings <- yaml::read_yaml("settings.yml")
  settings$default$directories$inputs_private_intermediate <- "inputs/private/intermediate"
  yaml::write_yaml(settings, "settings.yml")
  on.exit(cleanup_test_dir(test_dir), add = TRUE)

  test_data <- data.frame(x = 1:5)
  expect_false(dir.exists("inputs/private/intermediate"))
  suppressMessages(data_save(test_data, "inputs.private.intermediate.built", locked = FALSE))
  expect_true(file.exists("inputs/private/intermediate/built.rds"))
  suppressMessages(data_save(test_data, "inputs/private/intermediate/nested/built.csv", locked = FALSE))
  expect_true(file.exists("inputs/private/intermediate/nested/built.csv"))
  expect_error(data_save(test_data, "elsewhere/built.csv"), "isn't a settings folder")
})

test_that("locked = FALSE does not remove a lock without unlock = TRUE", {
  test_dir <- create_test_project()
  withr::local_dir(test_dir)
  on.exit(cleanup_test_dir(test_dir), add = TRUE)

  df <- data.frame(a = 1:3)
  suppressMessages(data_save(df, "inputs/raw/y.csv", locked = TRUE))
  # Saving the same contents with locked = FALSE errors and keeps the lock
  expect_error(
    suppressMessages(data_save(df, "inputs/raw/y.csv", locked = FALSE)),
    "data_save() does not remove a lock with locked = FALSE.",
    fixed = TRUE
  )
  expect_error(
    suppressMessages(data_save(data.frame(a = 4:6), "inputs/raw/y.csv")),
    "does not overwrite locked data"
  )
  expect_equal(suppressMessages(data_read("inputs/raw/y.csv"))$a, 1:3)

  # data_add() likewise
  suppressMessages(data_save(df, "inputs.raw.z", locked = TRUE))
  expect_error(
    suppressMessages(data_add("inputs/raw/z.rds", name = "inputs.raw.z", locked = FALSE)),
    "data_add() does not remove a lock with locked = FALSE.",
    fixed = TRUE
  )
  expect_true(settings("data.inputs.raw.z")$locked)

  # unlock = TRUE removes it
  suppressMessages(data_add("inputs/raw/z.rds", name = "inputs.raw.z", locked = FALSE, unlock = TRUE))
  expect_null(settings("data.inputs.raw.z")$locked)
  suppressMessages(data_save(df, "inputs/raw/y.csv", locked = FALSE, unlock = TRUE))
  expect_no_error(suppressMessages(data_save(data.frame(a = 4:6), "inputs/raw/y.csv")))
})

test_that("a save by path to a locked catalog entry's file updates the entry", {
  test_dir <- create_test_project()
  withr::local_dir(test_dir)
  on.exit(cleanup_test_dir(test_dir), add = TRUE)

  suppressMessages(data_save(data.frame(a = 1:3), "inputs.raw.x", locked = TRUE))
  suppressMessages(data_save(data.frame(a = 4:6), "inputs/raw/x.rds", unlock = TRUE))
  expect_null(settings("data.inputs.raw.x")$locked)
  expect_equal(suppressMessages(data_read("inputs.raw.x"))$a, 4:6)

  # Kept locked: the entry and its record carry the new hash
  suppressMessages(data_save(data.frame(a = 1:3), "inputs.raw.w", locked = TRUE))
  suppressMessages(data_save(data.frame(a = 7:9), "inputs/raw/w.rds", unlock = TRUE, locked = TRUE))
  expect_true(settings("data.inputs.raw.w")$locked)
  expect_equal(suppressMessages(data_read("inputs.raw.w"))$a, 7:9)
})

test_that("data_read prints a catalog description only when print_description_on_read is on", {
  test_dir <- create_test_project()
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    cleanup_test_dir(test_dir)
  })
  setwd(test_dir)

  utils::write.csv(data.frame(x = 1:3), "inputs/raw/described.csv", row.names = FALSE)
  config <- settings_read()
  config$data$inputs <- list(raw = list(described = list(
    path = "inputs/raw/described.csv",
    type = "csv",
    description = "Three rows of x."
  )))
  settings_write(config)

  messages <- character()
  withCallingHandlers(
    data_read("inputs.raw.described"),
    message = function(m) {
      messages <<- c(messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    },
    warning = function(w) invokeRestart("muffleWarning")
  )
  expect_false(any(grepl("Three rows of x.", messages, fixed = TRUE)))

  config <- settings_read()
  config$scaffold <- list(print_description_on_read = TRUE)
  settings_write(config)

  expect_message(
    suppressWarnings(data_read("inputs.raw.described")),
    "Note: inputs.raw.described: Three rows of x.",
    fixed = TRUE
  )
})

test_that("path saves use catalog delimiters and preserve locks on recreation", {
  withr::local_dir(create_test_project(withr::local_tempdir()))
  df <- data.frame(a = 1:2, b = 2:3)
  for (locked in c(FALSE, TRUE)) {
    key <- if (locked) "inputs.raw.held" else "inputs.raw.free"
    path <- if (locked) "inputs/raw/held.csv" else "inputs/raw/free.csv"
    suppressMessages(data_save(df, key, type = "csv", delimiter = "semicolon", locked = locked))
    suppressMessages(data_save(df + 1, path, unlock = locked, locked = locked))
    for (ref in c(key, path)) {
      expect_equal(as.data.frame(data_read(ref)), df + 1)
    }
    expect_error(data_save(df, path, delimiter = "comma", unlock = TRUE), "semicolon")
    expect_identical(readLines(path), c("a;b", "2;3", "3;4"))
    for (ref in c(key, path)) {
      expect_true(file.remove(path))
      suppressMessages(data_save(df, ref))
      expect_identical(data_info(key)$locked, locked)
      expect_equal(as.data.frame(data_read(key)), df)
    }
  }
})

test_that("a save cannot approve an external edit to a locked file", {
  withr::local_dir(create_test_project(withr::local_tempdir()))
  for (registered in c(TRUE, FALSE)) {
    path <- if (registered) "inputs/raw/held.csv" else "inputs/raw/direct.csv"
    key <- if (registered) "inputs.raw.held" else path
    suppressMessages(data_save(data.frame(x = 1), key, type = "csv", locked = TRUE))
    # A CRLF edit differs from the LF bytes data_save() would write.
    crlf <- charToRaw("x\r\n2\r\n")
    writeBin(crlf, path)
    expect_error(data_save(data.frame(x = 2), path), "does not overwrite locked data")
    expect_identical(readBin(path, "raw", n = length(crlf) + 1L), crlf)

    # Match the proposed bytes on every OS. The trusted hash must still win.
    readr::write_delim(data.frame(x = 2), path, delim = ",")
    expect_error(data_read(path), "Hash mismatch")
    expect_error(data_save(data.frame(x = 2), path), "Hash mismatch")
    expect_error(data_read(key), "Hash mismatch")
    if (registered) {
      suppressMessages(data_add(path, name = key))
    } else {
      suppressMessages(data_save(data.frame(x = 2), path, unlock = TRUE, locked = TRUE))
    }
    expect_equal(data_read(key)$x, 2)
    expect_error(data_save(data.frame(x = 3), key), "locked")
  }
})
