#' Capture console output and errors from an expression
#' @param expr Expression to evaluate
#' @return List containing status (boolean), console_output (character vector), and result (return value or error)
#' @export
capture_output <- function(expr) {
  # Message sinks do not stack. Restore the caller's connection explicitly,
  # including when a nested capture fails or the expression is interrupted.
  previous <- getConnection(sink.number(type = "message"))
  depth <- sink.number()
  output <- character()
  con <- textConnection("output", "w", local = TRUE)
  result <- tryCatch({
    sink(con, type = "output")
    sink(con, type = "message")
    tryCatch(eval(expr), error = identity)
  }, finally = {
    sink(previous, type = "message")
    while (sink.number() > depth) sink(type = "output")
    close(con)
  })

  list(status = !inherits(result, "error"), console_output = output, result = result)
}
