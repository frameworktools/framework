# Only delete files that still match their cache record. A cache folder can
# be shared with other projects, and a file may since have become locked data.
.remove_cache <- function(name = NULL, file = NULL) {
  root <- .find_project_root(getwd()) %||% getwd()
  if (!file.exists(file.path(root, "framework.db"))) return(invisible(NULL))
  con <- .get_db_connection()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  if (!DBI::dbExistsTable(con, "cache")) return(invisible(NULL))

  .fw_db_write(con, {
    rows <- if (is.null(name)) {
      DBI::dbGetQuery(con, "SELECT * FROM cache")
    } else {
      DBI::dbGetQuery(con, "SELECT * FROM cache WHERE name = ?", list(name))
    }
    for (i in seq_len(nrow(rows))) {
      stored <- rows$file_path[i]
      path <- if (length(stored) && !is.na(stored) && nzchar(stored)) {
        .fw_project_path(stored)
      } else {
        # Databases created before file_path was added
        .cache_file_path(rows$name[i], file)
      }
      if (!file.exists(path) || dir.exists(path)) next
      if (!is.null(file) && !.fw_same_file(path, .fw_project_path(file))) next
      if (!is.null(.fw_locked_data_at(path))) next
      hash <- .calculate_file_hash(path)
      if (isTRUE(hash == rows$hash[i]) && unlink(path, expand = FALSE) != 0L) {
        stop("Could not remove cache file: ", path, call. = FALSE)
      }
    }
    if (is.null(name)) {
      DBI::dbExecute(con, "DELETE FROM cache")
    } else {
      DBI::dbExecute(con, "DELETE FROM cache WHERE name = ?", list(name))
    }
    .fw_depends_forget(con, name)
  })
}

#' Remove a cached value
#' @param name The cache name to remove
#' @param file Optional path to match before deleting the file. Defaults to
#'   the path recorded when the entry was saved.
#' @return Invisibly returns NULL.
#' @export
cache_forget <- function(name, file = NULL) {
  # Validate arguments
  checkmate::assert_string(name, min.chars = 1)
  checkmate::assert_string(file, min.chars = 1, null.ok = TRUE)

  .remove_cache(name, file)
  invisible(NULL)
}

#' Clear all cached values
#'
#' Removes registered entries and their unchanged, unlocked files. Untracked
#' files in the cache folder are left alone.
#' @return Invisibly returns NULL.
#' @export
cache_flush <- function() {
  .remove_cache()
  invisible(NULL)
}
