# Keep rendered tables out of the file-path branch. Only accept known HTML
# outputs. show_table carries its formatted cells, never the original data.
.fw_display_source <- function(x) {
  if (!is.character(x) || !is.null(dim(x))) return(x)
  if (inherits(x, "framework_table") && is.data.frame(attr(x, "cells", exact = TRUE))) {
    return(structure(list(cells = attr(x, "cells"), caption = attr(x, "caption")),
                     class = "framework_display_table"))
  }
  if ((inherits(x, "knitr_kable") && identical(attr(x, "format"), "html")) || inherits(x, "table1")) {
    return(structure(list(html = paste(as.character(x), collapse = "\n")), class = "framework_html_table"))
  }
  if (inherits(x, c("knit_asis", "knitr_kable", "html", "framework_table"))) {
    stop("Publish the underlying data frame or save the formatted output to an HTML file first.", call. = FALSE)
  }
  x
}

.fw_html_table <- function(x, directory) {
  path <- file.path(directory, "table.html")
  if (inherits(x, "tinytable")) {
    if (!requireNamespace("tinytable", quietly = TRUE)) stop("Install tinytable to publish this table.", call. = FALSE)
    tinytable::save_tt(x, output = path, overwrite = TRUE)
  } else {
    if (inherits(x, "huxtable")) {
      if (!requireNamespace("huxtable", quietly = TRUE)) stop("Install huxtable to publish this table.", call. = FALSE)
      html <- huxtable::to_html(x)
    } else {
      html <- x$html
    }
    if (!any(grepl("<table[[:space:]>]", html, ignore.case = TRUE))) {
      stop("No HTML table found. Publish the underlying data frame.", call. = FALSE)
    }
    writeLines(c('<!doctype html><html><head><meta charset="utf-8"><title>Table</title></head><body>',
                 html, "</body></html>"), path, useBytes = TRUE)
  }
  path
}
