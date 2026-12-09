#' Connect to a SQLite database
#'
#' @param config Connection configuration from settings.yml
#' @return A SQLite database connection
#' @keywords internal
.connect_sqlite <- function(config) {
  if (is.null(config$database)) {
    stop("SQLite configuration must include 'database' path")
  }

  # Validate database path
  db_path <- normalizePath(config$database, mustWork = FALSE)
  db_dir <- dirname(db_path)

  if (!dir.exists(db_dir)) {
    stop(sprintf("Database directory does not exist: %s", db_dir))
  }

  # read_only: true opens the file with SQLITE_RO, so a file without write
  # permission (chmod 444) opens, and every write fails
  read_only <- isTRUE(config$read_only)
  if (read_only && !file.exists(db_path)) {
    stop(sprintf("Read-only database does not exist: %s", db_path))
  }
  if (!read_only && file.exists(db_path) && file.access(db_path, 2) != 0) {
    stop(sprintf(
      "No write permission for database: %s. Add read_only: true to the connection to open it read-only.",
      db_path
    ))
  }

  flags <- if (read_only) RSQLite::SQLITE_RO else RSQLite::SQLITE_RWC
  con <- tryCatch(
    {
      # Match .fw_db_connect(): RSQLite sets PRAGMA synchronous during
      # dbConnect() before a busy timeout exists. Defer synchronous = OFF
      # until after setting busy_timeout.
      DBI::dbConnect(RSQLite::SQLite(), db_path, flags = flags, synchronous = NULL)
    },
    error = \(e) stop(sprintf("Failed to connect to SQLite database: %s", e$message))
  )
  # Other processes, such as parallel workers, can hold the file's lock
  tryCatch({
    DBI::dbExecute(con, "PRAGMA busy_timeout = 30000")
    # PRAGMA synchronous only affects writes. A read-only connection does
    # not write.
    if (!read_only) DBI::dbExecute(con, "PRAGMA synchronous = OFF")
  }, error = function(e) {
    DBI::dbDisconnect(con)
    stop(sprintf("Failed to connect to SQLite database: %s", e$message))
  })
  con
}

#' Whether a connection was opened read-only
#'
#' SQLite connections opened with `read_only: true` (SQLITE_RO) and DuckDB
#' connections opened with `read_only: true`.
#'
#' @param con A DBI connection
#' @return TRUE or FALSE
#' @keywords internal
.fw_connection_read_only <- function(con) {
  if (inherits(con, "SQLiteConnection")) {
    flags <- as.integer(con@flags)
    return(bitwAnd(flags, 1L) == 1L && bitwAnd(flags, 2L) == 0L)
  }
  if (inherits(con, "duckdb_connection")) {
    return(isTRUE(tryCatch(con@driver@read_only, error = function(e) FALSE)))
  }
  FALSE
}

#' Refuse a write on a read-only connection
#'
#' The message says where the read-only mode came from: the connection's
#' settings, which a call can't override, or `read_only = TRUE` in the call.
#'
#' @param con A DBI connection
#' @param name The connection's name, or NULL
#' @param what The function that needs to write, such as "db_execute()"
#' @return NULL invisibly; an error when `con` is read-only
#' @keywords internal
.fw_require_writable <- function(con, name, what) {
  if (!.fw_connection_read_only(con)) return(invisible(NULL))
  source <- attr(con, "framework_read_only", exact = TRUE)
  if (is.null(name)) name <- attr(con, "framework_name", exact = TRUE)
  label <- if (is.null(name)) "This connection" else sprintf("Connection '%s'", name)
  message <- if (identical(source, "settings")) {
    sprintf(paste(
      "%s is read-only (read_only: true in its settings). %s needs a writable connection,",
      "from a connection entry without read_only: true."
    ), label, what)
  } else if (identical(source, "call") && !is.null(name)) {
    sprintf(
      "%s is read-only (read_only = TRUE in this call). %s needs a writable connection: db_connect('%s').",
      label, what, name
    )
  } else {
    sprintf("%s is read-only. %s needs a writable connection.", label, what)
  }
  stop(message, call. = FALSE)
}

#' Check if a SQLite database exists
#'
#' @param config Connection configuration from settings.yml
#' @return TRUE if database exists, FALSE otherwise
#' @keywords internal
.check_sqlite_exists <- function(config) {
  if (is.null(config$database)) {
    return(FALSE)
  }

  normalizePath(config$database, mustWork = FALSE) |>
    file.exists()
}

#' Create a new SQLite database
#'
#' @param config Connection configuration from settings.yml
#' @return TRUE if successful
#' @keywords internal
.create_sqlite_db <- function(config) {
  if (is.null(config$database)) {
    stop("SQLite configuration must include 'database' path")
  }

  db_path <- normalizePath(config$database, mustWork = FALSE)
  db_dir <- dirname(db_path)

  # Create directory if it doesn't exist
  if (!dir.exists(db_dir)) {
    dir.create(db_dir, recursive = TRUE)
  }

  # Check if we can create the file
  if (file.exists(db_path) && file.access(db_path, 2) != 0) {
    stop(sprintf("No write permission for database: %s", db_path))
  }

  tryCatch(
    {
      DBI::dbConnect(RSQLite::SQLite(), db_path) |>
        (\(con) {
          DBI::dbDisconnect(con)
          TRUE
        })()
    },
    error = \(e) stop(sprintf("Failed to create SQLite database: %s", e$message))
  )
}
