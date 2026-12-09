test_that("framework.db connections wait for another process's lock", {
  dir <- create_test_project()
  on.exit(cleanup_test_dir(dir))
  con <- framework:::.get_db_connection(dir)
  on.exit(DBI::dbDisconnect(con), add = TRUE, after = FALSE)
  expect_equal(DBI::dbGetQuery(con, "PRAGMA busy_timeout")[[1]], 30000)
  # RSQLite defaults to synchronous = OFF (0)
  expect_equal(DBI::dbGetQuery(con, "PRAGMA synchronous")[[1]], 0)
})

test_that("a connection in a project that never ran scaffold() creates the tables", {
  dir <- create_test_project()
  on.exit(cleanup_test_dir(dir))
  unlink(file.path(dir, "framework.db"))
  con <- framework:::.get_db_connection(dir)
  on.exit(DBI::dbDisconnect(con), add = TRUE, after = FALSE)
  expect_true(all(c("data", "results", "cache", "meta") %in% DBI::dbListTables(con)))
})

test_that("a connection and a write wait for a lock another process holds", {
  skip_if_not_installed("callr")
  dir <- create_test_project()
  on.exit(cleanup_test_dir(dir))
  db <- file.path(dir, "framework.db")
  DBI::dbDisconnect(framework:::.get_db_connection(dir))
  flag <- tempfile()
  on.exit(unlink(flag), add = TRUE)
  # Hold an exclusive lock in another process for 1 second. An exclusive
  # lock blocks both writes and the PRAGMA synchronous a new connection sets.
  holder <- callr::r_bg(function(db, flag) {
    con <- DBI::dbConnect(RSQLite::SQLite(), db)
    DBI::dbExecute(con, "BEGIN EXCLUSIVE")
    writeLines("locked", flag)
    Sys.sleep(1)
    DBI::dbExecute(con, "COMMIT")
    DBI::dbDisconnect(con)
  }, args = list(db, flag))
  on.exit({
    holder$kill()
    holder$wait()
  }, add = TRUE, after = FALSE)
  for (i in 1:300) {
    if (file.exists(flag)) break
    Sys.sleep(0.05)
  }
  expect_true(file.exists(flag))

  expect_no_warning(con <- framework:::.get_db_connection(dir))
  on.exit(DBI::dbDisconnect(con), add = TRUE, after = FALSE)
  expect_equal(
    framework:::.fw_db_write(con, {
      DBI::dbExecute(con, "INSERT INTO meta (key, value) VALUES ('waited', 'yes')")
    }),
    1
  )
})

test_that("a failed write transaction rolls back", {
  dir <- create_test_project()
  on.exit(cleanup_test_dir(dir))
  con <- framework:::.get_db_connection(dir)
  on.exit(DBI::dbDisconnect(con), add = TRUE, after = FALSE)
  expect_error(framework:::.fw_db_write(con, {
    DBI::dbExecute(con, "INSERT INTO meta (key, value) VALUES ('partial', 'x')")
    stop("failed after the insert")
  }), "failed after the insert")
  expect_equal(nrow(DBI::dbGetQuery(con, "SELECT 1 FROM meta WHERE key = 'partial'")), 0)
  # The connection remains usable because no transaction was left open.
  expect_equal(framework:::.fw_db_write(con, 1), 1)
})
