# Public entry points used in the README, tutorials and reference manual.
local_example_project <- function(env = parent.frame()) {
  withr::local_envvar(FW_CONFIG_HOME = withr::local_tempdir(.local_envir = env),
                      FW_LEDGER = "off", .local_envir = env)
  withr::local_dir(create_test_project(withr::local_tempdir(.local_envir = env)), .local_envir = env)
}

test_that("the three quick-start shortcuts create the requested project", {
  withr::local_envvar(FW_CONFIG_HOME = withr::local_tempdir())
  root <- withr::local_tempdir()
  create <- function(fn, name) {
    location <- file.path(root, name)
    suppressMessages(capture.output(fn(name, location, browse = FALSE, offline = TRUE)))
    settings_read(file.path(location, "settings.yml"))
  }
  expect_true(create(new_project_sensitive, "medical-study")$security$sensitive)
  expect_identical(create(new_presentation, "quarterly-review")$project_type, "presentation")
  expect_identical(create(new_course, "stats-101")$project_type, "course")
})

test_that("published stubs support customization and explicit replacement", {
  local_example_project()
  expect_identical(stubs_path(), stubs_path("framework"))
  published <- suppressMessages(stubs_publish("scripts"))
  expect_identical(published, file.path("stubs", "script-default.R"))
  expect_identical(stubs_path(), stubs_path("user"))
  writeLines("# {filename} on {date}", published)
  expect_length(suppressMessages(stubs_publish("scripts")), 0L)
  path <- suppressMessages(make_script("analysis"))
  expect_identical(readLines(path), paste("# analysis on", Sys.Date()))
  suppressMessages(stubs_publish(stubs = "default", overwrite = TRUE))
  expect_identical(readLines(published), readLines(file.path(stubs_path("framework"), "script-default.R")))
})

test_that("driver, database, storage and package listings describe the project", {
  local_example_project()
  yaml::write_yaml(list(connections = list(
    databases = list(local = list(driver = "sqlite", database = "framework.db")),
    storage_buckets = list(archive = list(provider = "s3", bucket = "example-data"))
  )), "settings/connections.yml")
  drivers <- db_drivers_status(quiet = TRUE)
  expect_true("RSQLite" %in% drivers$package[drivers$installed])
  expect_message(db_drivers_install("sqlite"), "already installed")
  expect_message(db_list(), "local.*SQLITE")
  expect_message(connections_list(), "example-data")
  cfg <- yaml::read_yaml("settings.yml")
  cfg$default$packages <- list(default_packages = list("DBI"))
  yaml::write_yaml(cfg, "settings.yml")
  expect_message(packages_list(), "DBI.*CRAN")
  expect_true(suppressMessages(packages_install()))
})

test_that("renv package operations forward options and keep the lockfile when disabled", {
  skip_if_not_installed("renv")
  local_example_project()
  writeLines("enabled", ".framework_renv_enabled")
  writeLines("{}", "renv.lock")
  calls <- list()
  testthat::local_mocked_bindings(
    snapshot = function(prompt) calls$snapshot <<- prompt,
    restore = function(prompt) calls$restore <<- prompt,
    update = function(packages) calls$update <<- packages,
    deactivate = function() calls$deactivate <<- TRUE,
    .package = "renv"
  )
  expect_true(packages_snapshot())
  expect_true(packages_restore())
  expect_true(suppressMessages(packages_update("DBI")))
  expect_true(suppressMessages(renv_disable()))
  expect_identical(calls, list(snapshot = FALSE, restore = FALSE, update = "DBI", deactivate = TRUE))
  expect_false(renv_enabled())
  expect_true(file.exists("renv.lock"))
})

test_that("capturing output preserves the caller's message destination on success and error", {
  original <- getConnection(sink.number(type = "message"))
  con <- textConnection("outer", "w", local = TRUE)
  sink(con, type = "message")
  on.exit({ sink(original, type = "message"); close(con) })
  captured <- framework::capture_output({ cat("out\n"); message("notice"); 42 })
  expect_true(captured$status)
  expect_identical(captured$result, 42)
  expect_identical(captured$console_output, c("out", "notice"))
  failed <- framework::capture_output(stop("expected"))
  expect_false(failed$status)
  expect_s3_class(failed$result, "error")
  expect_identical(sink.number(type = "message"), as.integer(con))
})

test_that("settings sync preserves edits, detects unchanged mirrors and pushes the correct revision", {
  local_example_project()
  paths <- .fw_sync_paths()
  yaml::write_yaml(list(theme = "personal"), paths$document)
  remote <- list(revision = 1L, document = list(theme = "server"))
  testthat::local_mocked_bindings(
    .fw_require_token = function(...) "test",
    .fw_api = function(path, token, method = "GET", body = NULL, ...) {
      stopifnot(path == "/api/v1/settings", token == "test")
      if (method == "PUT") {
        stopifnot(body$base_revision == remote$revision)
        remote <<- list(revision = remote$revision + 1L, document = body$document)
      }
      remote
    }
  )
  expect_identical(cloud_settings(), remote)
  expect_identical(suppressMessages(cloud_sync("pull")), 1L)
  backups <- Sys.glob(paste0(paths$document, ".backup-*"))
  expect_length(backups, 1L)
  if (length(backups)) expect_identical(yaml::read_yaml(backups[1])$theme, "personal")
  expect_identical(suppressMessages(cloud_sync()), 1L)
  yaml::write_yaml(list(theme = "edited"), paths$document)
  expect_identical(suppressMessages(cloud_sync()), 2L)
  expect_identical(remote$document$theme, "edited")
  expect_identical(suppressMessages(cloud_sync()), 2L)
})

test_that("ledger_push uploads a digest once and skips an unchanged entry", {
  local_example_project()
  suppressMessages(.ensure_framework_db(getwd()))
  suppressMessages(data_save(iris, "inputs/raw/iris.rds"))
  entries <- list()
  testthat::local_mocked_bindings(
    .fw_project_token = function(...) "test",
    .fw_api = function(path, token, method = "GET", body = NULL, ...) {
      stopifnot(path == "/api/v1/ledger", token == "test")
      if (method == "POST") {
        entries <<- list(list(sequence = 1L, name = body$name, hash = body$hash))
      }
      list(entries = entries)
    }
  )
  expect_identical(suppressMessages(ledger_push())$pushed, 1L)
  expect_identical(ledger_list()$name, "inputs/raw/iris.rds")
  expect_identical(ledger_list()$hash, paste0(.calculate_file_hash("inputs/raw/iris.rds")))
  expect_identical(suppressMessages(ledger_push()), list(pushed = 0L, up_to_date = 1L))
})

test_that("a failed settings backup stops the pull before replacing local edits", {
  local_example_project()
  paths <- .fw_sync_paths()
  skip_on_os("windows")
  writeLines("theme: original", paths$document)
  yaml::write_yaml(list(revision = 1L, hash = "edited"), paths$state)
  testthat::local_mocked_bindings(
    .fw_require_token = function(...) "test",
    .fw_api = function(...) list(revision = 2L, document = list(theme = "new"))
  )
  dir <- dirname(paths$document)
  withr::defer(Sys.chmod(dir, "0700"))
  Sys.chmod(dir, "0555")
  skip_if(file.access(dir, 2) == 0, "can write to a read-only directory")
  expect_error(suppressWarnings(cloud_sync("pull")), "Could not back up")
  expect_identical(readLines(paths$document), "theme: original")
})

test_that("the viewing guide generates real HTML for tables, lists and plots", {
  skip_on_cran()
  for (pkg in c("prismjs", "htmltools", "DT", "ggplot2")) skip_if_not_installed(pkg)
  local_example_project()
  opened <- NULL
  local_mocked_bindings(browseURL = function(url, ...) opened <<- url, .package = "utils")
  plot <- ggplot2::ggplot(mtcars, ggplot2::aes(mpg, hp)) + ggplot2::geom_point()
  for (object in list(mtcars, list(a = 1, b = list(c = "example")), plot)) {
    opened <- NULL
    suppressMessages(view(object, title = "Example viewer"))
    expect_true(file.exists(opened))
    html <- readLines(opened, warn = FALSE)
    expect_true(any(grepl("Example viewer", html, fixed = TRUE)))
  }
})
