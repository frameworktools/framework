# Validate signatures without executing examples that install software, publish
# files or act on a user's accounts. Run with the checked package on R_LIBS.
ns <- loadNamespace("framework")
stopifnot(as.character(getNamespaceVersion(ns)) == read.dcf("DESCRIPTION")[1, "Version"])
exports <- getNamespaceExports(ns)
seen <- character()
references <- list()
issues <- character()
calls <- 0L
blocks <- 0L
inspect <- function(x, source) {
  if (!is.call(x) && !is.expression(x)) return()
  if (is.call(x)) {
    name <- paste(deparse(x[[1]]), collapse = "")
    explicit <- startsWith(name, "framework::")
    name <- sub("^framework::", "", name)
    if (explicit && !name %in% exports) {
      issues <<- c(issues, paste(source, "unknown export", name))
    }
    if (name %in% exports) {
      seen <<- union(seen, name)
      calls <<- calls + 1L
      references[[source]] <<- union(references[[source]], name)
      tryCatch({
        fun <- getExportedValue("framework", name)
        matched <- match.call(fun, x)
        args <- formals(fun)
        required <- names(args)[vapply(args, identical, logical(1), quote(expr = ))]
        absent <- setdiff(required, c(names(matched), "..."))
        if (length(absent)) stop("missing ", paste(absent, collapse = ", "))
      }, error = function(e) {
        issues <<- c(issues, paste(source, name, conditionMessage(e)))
      })
    }
  }
  for (i in seq_along(x)) inspect(x[[i]], source)
}
check_block <- function(lines, source) {
  blocks <<- blocks + 1L
  references[[source]] <<- character()
  code <- tryCatch(parse(text = lines, keep.source = FALSE), error = function(e) {
    issues <<- c(issues, paste(source, conditionMessage(e)))
    NULL
  })
  inspect(code, source)
}
rd <- tools::Rd_db("framework")
aliases <- unlist(lapply(rd, function(topic) {
  unlist(lapply(Filter(function(x) identical(attr(x, "Rd_tag"), "\\alias"), topic), as.character))
}))
stopifnot(all(exports %in% trimws(aliases)))
for (topic in names(rd)) {
  tags <- vapply(rd[[topic]], function(x) attr(x, "Rd_tag"), character(1))
  if (!"\\examples" %in% tags) next
  text <- capture.output(tools::Rd2ex(rd[[topic]], commentDontrun = FALSE))
  check_block(text, topic)
}
cat(blocks, "help examples\n")
for (path in c("README.md", list.files("docs/site/guides", "[.]md$", full.names = TRUE))) {
  lines <- readLines(path, warn = FALSE)
  for (start in grep("^```(r|\\{r.*\\}) *$", lines, ignore.case = TRUE)) {
    end <- min(which(seq_along(lines) > start & grepl("^``` *$", lines)))
    check_block(lines[seq.int(start + 1L, end - 1L)], paste0(path, ":", start))
  }
}
cat(blocks, "total blocks,", calls, "framework calls,", length(seen), "distinct exports\n")
output <- commandArgs(trailingOnly = TRUE)[1]
if (!is.na(output)) {
  write.csv(data.frame(source = names(references), exports = vapply(references, paste,
    collapse = " ", FUN.VALUE = character(1))), output, row.names = FALSE)
}
if (length(issues)) stop(paste(issues, collapse = "\n"), call. = FALSE)
