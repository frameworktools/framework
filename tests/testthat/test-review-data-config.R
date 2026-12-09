# Data, config, and settings fixes from the 2026-12-09 review

local_review_project <- function(env = parent.frame()) {
  dir <- create_test_project()
  withr::defer(cleanup_test_dir(dir), envir = env)
  withr::local_dir(dir, .local_envir = env)
  normalizePath(dir)
}

set_settings <- function(fn) {
  cfg <- yaml::read_yaml("settings.yml")
  cfg <- fn(cfg)
  yaml::write_yaml(cfg, "settings.yml")
}

# 5 ---------------------------------------------------------------------------

test_that("data_save() from a subfolder writes the split data file at the project root", {
  root <- local_review_project()
  set_settings(function(cfg) { cfg$default$data <- "settings/data.yml"; cfg })
  writeLines("data: {}", "settings/data.yml")
  withr::local_dir("notebooks")
  suppressMessages(data_save(data.frame(a = 1:2), "inputs.raw.sub"))
  expect_false(file.exists(file.path(root, "notebooks", "settings", "data.yml")))
  data <- yaml::read_yaml(file.path(root, "settings", "data.yml"))$data
  expect_identical(data$inputs$raw$sub$path, "inputs/raw/sub.rds")
})

# 7 ---------------------------------------------------------------------------

test_that("upgrade() migrates inline connections in every environment and keeps the default", {
  dir <- withr::local_tempdir()
  writeLines(c(
    "default:",
    "  project_name: Envs",
    "  project_type: project",
    "  options:",
    "    default_connection: warehouse",
    "  connections:",
    "    warehouse:",
    "      driver: postgres",
    "      host: dev.example.org",
    "production:",
    "  connections:",
    "    warehouse:",
    "      driver: postgres",
    "      host: prod.example.org"
  ), file.path(dir, "settings.yml"))
  suppressMessages(upgrade(dir, dry_run = FALSE, backup = FALSE))
  settings <- yaml::read_yaml(file.path(dir, "settings.yml"))
  expect_identical(settings$default$connections$default_database, "warehouse")
  expect_identical(settings$default$connections$databases$warehouse$host, "dev.example.org")
  expect_identical(settings$production$connections$databases$warehouse$host, "prod.example.org")
  expect_null(settings$production$connections$warehouse)
  again <- suppressMessages(upgrade(dir))
  expect_false("connections" %in% again$actions$step)
})

# 8 ---------------------------------------------------------------------------

test_that("add_project_to_config() stops on an unreadable registry instead of replacing it", {
  home <- withr::local_tempdir()
  withr::local_envvar(FW_CONFIG_HOME = home)
  writeLines("author:\n  name: Someone", file.path(home, "settings.yml"))
  bad <- "projects:\n  - id: 1\n    path: [unclosed"
  writeLines(bad, file.path(home, "projects.yml"))
  project <- withr::local_tempdir()
  expect_error(suppressMessages(add_project_to_config(project)), "projects.yml")
  expect_identical(readLines(file.path(home, "projects.yml")), strsplit(bad, "\n")[[1]])

  writeLines("projects: []", file.path(home, "projects.yml"))
  writeLines("author: [unclosed", file.path(home, "settings.yml"))
  expect_error(suppressMessages(add_project_to_config(project)), "settings.yml")
  expect_identical(readLines(file.path(home, "settings.yml")), "author: [unclosed")
})

test_that("init_global_config() copies a legacy config only when R's settings are absent", {
  home <- withr::local_tempdir()
  config <- file.path(home, "fw")
  dir.create(config)
  withr::local_envvar(FW_CONFIG_HOME = config, HOME = home)
  dir.create(file.path(home, ".config", "framework"), recursive = TRUE)
  writeLines("author:\n  name: Other Tool", file.path(home, ".config", "framework", "settings.yml"))
  mine <- c("author:", "  name: ''", "  email: me@example.org")
  writeLines(mine, file.path(config, "settings.yml"))
  local_mocked_bindings(.fw_interactive = function() TRUE)
  suppressMessages(init_global_config())
  expect_identical(readLines(file.path(config, "settings.yml")), mine)
})

# 9 ---------------------------------------------------------------------------

test_that("data_read() by path checks the lock a catalog entry puts on the file", {
  local_review_project()
  writeLines("a,b\n1,2", "inputs/raw/locked.csv")
  suppressMessages(data_add("inputs/raw/locked.csv", name = "inputs.raw.locked", locked = TRUE))
  writeLines("a,b\n1,3", "inputs/raw/locked.csv")
  expect_error(suppressMessages(data_read("inputs/raw/locked.csv")), "Hash mismatch")
  expect_error(suppressMessages(data_read("inputs.raw.locked")), "Hash mismatch")
})

# 10 --------------------------------------------------------------------------

test_that(".calculate_file_hash() streams the file and keeps the same hash", {
  file <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("a,b", "1,2"), file)
  expected <- as.character(openssl::sha256(readBin(file, "raw", n = file.size(file))))
  expect_identical(.calculate_file_hash(file), expected)
})

test_that(".calculate_file_hash() hashes a file over 2 GB", {
  skip_on_cran()
  skip_if_not(identical(Sys.getenv("FW_TEST_LARGE_FILES"), "true"), "Set FW_TEST_LARGE_FILES=true to run")
  file <- withr::local_tempfile()
  con <- file(file, "wb")
  seek(con, 2^31 + 10, rw = "write")
  writeBin(as.raw(1), con)
  close(con)
  expect_match(.calculate_file_hash(file), "^[0-9a-f]{64}$")
})

# 11 --------------------------------------------------------------------------

test_that("env() in settings takes single quotes and defaults with commas", {
  withr::local_envvar(FW_REVIEW_SET = "set-value", FW_REVIEW_NOPE = NA)
  expect_identical(.eval_expressions("env('FW_REVIEW_SET')"), "set-value")
  expect_identical(.eval_expressions("env(\"FW_REVIEW_NOPE\", \"a,b\")"), "a,b")
  expect_identical(.eval_expressions("env('FW_REVIEW_NOPE', 'x')"), "x")
  expect_identical(.eval_expressions("env(\"FW_REVIEW_SET\")"), "set-value")
  expect_identical(.eval_expressions("env(\"FW_REVIEW_NOPE\")"), "")
})

# 13 --------------------------------------------------------------------------

test_that("data_read() honors delim for .txt and .dat files", {
  local_review_project()
  writeLines(c("a,b", "1,2"), "inputs/raw/comma.txt")
  writeLines(c("a,b", "1,2"), "inputs/raw/comma.dat")
  expect_identical(names(suppressMessages(data_read("inputs/raw/comma.txt", delim = "comma"))), c("a", "b"))
  expect_identical(names(suppressMessages(data_read("inputs/raw/comma.dat", delim = ","))), c("a", "b"))
  writeLines(c("a\tb", "1\t2"), "inputs/raw/tab.txt")
  expect_identical(names(suppressMessages(data_read("inputs/raw/tab.txt"))), c("a", "b"))
})

test_that("data_save() to a type: tsv entry writes tabs", {
  local_review_project()
  set_settings(function(cfg) {
    cfg$default$data <- list(inputs = list(raw = list(table = list(path = "inputs/raw/table.txt", type = "tsv"))))
    cfg
  })
  suppressMessages(data_save(data.frame(a = 1:2, b = 3:4), "inputs.raw.table"))
  expect_identical(readLines("inputs/raw/table.txt")[1], "a\tb")
  expect_identical(nrow(suppressMessages(data_read("inputs.raw.table"))), 2L)
})

test_that("data_add() does not repoint an entry to a file with the same name in another folder", {
  local_review_project()
  dir.create("inputs/raw/2024")
  dir.create("inputs/raw/2025")
  writeLines("a\n1", "inputs/raw/2024/survey.csv")
  writeLines("a\n2", "inputs/raw/2025/survey.csv")
  suppressMessages(data_add("inputs/raw/2024/survey.csv"))
  expect_error(suppressMessages(data_add("inputs/raw/2025/survey.csv")), "2024/survey.csv")
  expect_identical(
    normalizePath(data_info("inputs.raw.survey")$path, winslash = "/"),
    normalizePath("inputs/raw/2024/survey.csv", winslash = "/")
  )
  # Adding the same file again is fine
  expect_no_error(suppressMessages(data_add("inputs/raw/2024/survey.csv")))
  # A name given on purpose repoints
  suppressMessages(data_add("inputs/raw/2025/survey.csv", name = "inputs.raw.survey"))
  expect_match(data_info("inputs.raw.survey")$path, "2025/survey.csv$")
})

# 15 --------------------------------------------------------------------------

test_that("pull_skills() refreshes only the exact Skills heading", {
  root <- withr::local_tempdir()
  writeLines(c("# Project", "", "## Skills and tools", "", "Mine, keep this.", "",
               "## Skills", "", "old table", "", "## Notes", "", "Keep."), file.path(root, "AGENTS.md"))
  .skill_pull_refresh_agents(root, list(ai = list(canonical_file = "AGENTS.md")),
                             skills = "framework-data", skills_dir = ".agents/skills")
  lines <- readLines(file.path(root, "AGENTS.md"))
  expect_true("Mine, keep this." %in% lines)
  expect_true("## Skills and tools" %in% lines)
  expect_false("old table" %in% lines)
  expect_true(any(grepl("framework-data", lines)))
  expect_true("Keep." %in% lines)

  writeLines(c("# Project", "", "## Skills and tools", "", "Mine."), file.path(root, "AGENTS.md"))
  expect_false(.skill_pull_refresh_agents(root, list(), skills = "framework-data", skills_dir = ".agents/skills"))
  expect_true("Mine." %in% readLines(file.path(root, "AGENTS.md")))
})

# 16 --------------------------------------------------------------------------

test_that("save_report() stops when the copy fails", {
  local_review_project()
  writeLines("<p>x</p>", "report.html")
  skip_on_os("windows")
  # A folder that can't be written makes file.copy() fail
  reports <- .output_dir("reports", FALSE)
  dir.create(reports, recursive = TRUE, showWarnings = FALSE)
  Sys.chmod(reports, "0555")
  withr::defer(Sys.chmod(reports, "0755"))
  skip_if(file.access(reports, 2) == 0, "running as a user who can write anywhere")
  expect_error(suppressWarnings(suppressMessages(save_report("report.html"))), "could not copy")
})

# 17 --------------------------------------------------------------------------

test_that("a whole-file settings rewrite keeps numbers as written", {
  text <- paste(c("big: 5000000000", "version: 1.10", "hex: 0x1F", "octal: 017", "neg: -3",
                  "list: [1, 2.50]", "flow: {a: 1}"), collapse = "\n")
  out <- .fw_yaml_set_text(text, c("flow", "a"), 2)
  lines <- strsplit(out, "\n")[[1]]
  expect_true("big: 5000000000" %in% lines)
  expect_true("version: 1.10" %in% lines)
  expect_true("hex: 0x1F" %in% lines)
  expect_true("octal: 017" %in% lines)
  expect_true("neg: -3" %in% lines)
  expect_true("- 2.50" %in% lines)
  expect_equal(suppressWarnings(yaml::yaml.load(out))$flow$a, 2)
})

# 18 --------------------------------------------------------------------------

test_that("typed secrets round-trip through .env", {
  values <- c("ab\"cd", "it's", "a b", "x #y", "plain", "both ' and \"", "'quoted'")
  for (value in values) {
    file <- withr::local_tempfile(fileext = ".env")
    line <- .fw_dotenv_line("KEY", value)
    if (is.null(line)) {
      expect_identical(value, "both ' and \"")
      next
    }
    writeLines(line, file)
    expect_identical(unname(.fw_read_dotenv(file)[["KEY"]]), value)
  }
})

# 19 --------------------------------------------------------------------------

test_that("SQL Server's TrustServerCertificate is a connection option", {
  seen <- NULL
  local_mocked_bindings(.require_driver = function(...) invisible(TRUE))
  local_mocked_bindings(dbConnect = function(drv, ...) { seen <<- list(...); "conn" }, .package = "DBI")
  config <- list(host = "db.example.org", database = "app", user = "u", password = "p",
                 odbc_driver = "ODBC Driver 18 for SQL Server")
  .connect_sqlserver(config)
  expect_identical(seen$TrustServerCertificate, "no")
  .connect_sqlserver(c(config, trust_server_certificate = TRUE))
  expect_identical(seen$TrustServerCertificate, "yes")
  .connect_sqlserver(c(config, trust_server_certificate = FALSE))
  expect_identical(seen$TrustServerCertificate, "no")
  expect_identical(.sqlserver_trust_certificate(list(trust_server_certificate = "yes")), "yes")
  expect_error(.sqlserver_trust_certificate(list(trust_server_certificate = "maybe")), "trust_server_certificate")
})

# Low-severity crashes ------------------------------------------------------

test_that("publish() takes a data frame with a nested data-frame column", {
  df <- data.frame(a = 1:2)
  df$b <- data.frame(x = 3:4, y = c("p", "q"))
  doc <- .fw_artifact_structured(df)
  table <- doc$tables[[1]]
  expect_identical(vapply(table$columns, `[[`, "", "name"), c("a", "b.x", "b.y"))
  expect_identical(table$rows[[2]], list(2L, 4L, "q"))
})

test_that("status() lists several function folders", {
  local_review_project()
  set_settings(function(cfg) {
    cfg$default$directories$functions <- list("functions", "helpers")
    cfg$default$packages <- NULL
    cfg
  })
  out <- capture_messages(status())
  expect_true(any(grepl("functions -> functions, helpers", out, fixed = TRUE)))
})

test_that("settings_write(section = ) replaces a section that holds a list of values", {
  local_review_project()
  set_settings(function(cfg) { cfg$default$tags <- list("a", "b"); cfg })
  settings_write(list("c", "d", "e"), section = "tags")
  expect_identical(unlist(yaml::read_yaml("settings.yml")$default$tags), c("c", "d", "e"))
})

test_that("scratch_capture() names a long inline expression and writes under the project root", {
  root <- local_review_project()
  expect_no_error(path <- suppressMessages(scratch_capture(
    data.frame(a_long_column_name = 1:3, another_long_column_name = 4:6, yet_another_long_column = 7:9,
               and_one_more_long_column_name = 10:12)
  )))
  withr::local_dir("notebooks")
  suppressMessages(scratch_capture(mtcars, name = "cars"))
  expect_false(dir.exists(file.path(root, "notebooks", "outputs")))
  expect_true(file.exists(file.path(root, "outputs", "private", "scratch", "cars.tsv")))
})

test_that("view() shows a model", {
  skip_if_not_installed("prismjs")
  skip_if_not_installed("htmltools")
  opened <- NULL
  local_mocked_bindings(browseURL = function(url, ...) opened <<- url, .package = "utils")
  fit <- stats::lm(mpg ~ wt, data = mtcars)
  expect_no_error(suppressMessages(view(fit)))
  expect_true(file.exists(opened))
})

test_that("a function in depends_on hashes the same once byte-compiled", {
  # Without source references, as in a package or with keep.source = FALSE.
  # A closure's environment is hashed too, so keep it fixed.
  f <- eval(parse(text = "function(x) { y <- x + 1; y * 2 }", keep.source = FALSE), baseenv())
  before <- .fw_value_hash(list(fit = f))
  compiled <- compiler::cmpfun(f)
  expect_identical(.fw_value_hash(list(fit = compiled)), before)
  expect_identical(.fw_value_hash(list(list(fit = compiled))), .fw_value_hash(list(list(fit = f))))
})

test_that("cache_remember() evaluates its expression once and keeps a quoted call as the value", {
  local_review_project()
  runs <- 0
  value <- suppressMessages(cache_remember("quoted_call", {
    runs <- runs + 1
    quote(stop("evaluated twice"))
  }))
  expect_identical(runs, 1)
  expect_identical(value, quote(stop("evaluated twice")))
})

test_that("ai_regenerate_context() reads a legacy config.yml", {
  dir <- withr::local_tempdir()
  writeLines(c("default:", "  project_type: project", "  packages:", "    default_packages:",
               "      - name: dplyr", "      - name: tidyr"),
             file.path(dir, "config.yml"))
  writeLines(c("# P", "", "## Installed Packages <!-- @framework:regenerate -->", "", "old", ""),
             file.path(dir, "AGENTS.md"))
  suppressMessages(ai_regenerate_context(dir, sections = "packages"))
  text <- paste(readLines(file.path(dir, "AGENTS.md")), collapse = "\n")
  expect_match(text, "dplyr")
  expect_match(text, "tidyr")
})

test_that("presentation.qmd keeps a project name with quotes", {
  dir <- withr::local_tempdir()
  suppressMessages(.create_stub_files(dir, "presentation", "The \"Big\" \\ Talk", list(name = "A")))
  lines <- readLines(file.path(dir, "presentation.qmd"))
  front <- lines[2:(which(lines == "---")[2] - 1)]
  expect_identical(yaml::yaml.load(paste(front, collapse = "\n"))$title, "The \"Big\" \\ Talk")
})

test_that("names with no ASCII letters still give file names", {
  expect_identical(.to_kebab_case("数据"), "project")
  expect_identical(.to_kebab_case("My Study"), "my-study")
  expect_identical(.fw_file_stem("数据"), "project")
  dir <- withr::local_tempdir()
  suppressMessages(.create_vscode_workspace("数据", dir))
  expect_true(file.exists(file.path(dir, "project.code-workspace")))
  expect_error(.normalize_notebook_name("数据"), "letters or digits")
  expect_error(.normalize_notebook_name("数据.qmd"), "letters or digits")
})

test_that("bootstrap_project_init() does not overwrite init.R", {
  dir <- withr::local_tempdir()
  withr::local_dir(dir)
  writeLines("# mine", "init.R")
  expect_error(suppressMessages(bootstrap_project_init()), "already exists")
  expect_identical(readLines("init.R"), "# mine")
  suppressMessages(bootstrap_project_init(overwrite = TRUE))
  expect_false(identical(readLines("init.R"), "# mine"))
})

test_that("the PostgreSQL splitter keeps E'' strings with escaped quotes whole", {
  sql <- "INSERT INTO t VALUES (E'it\\'s; one');\nSELECT 2;\nSELECT e'a\\\\';\nSELECT 'x''y;z';"
  parts <- vapply(.fw_sql_split(sql, "postgres"), `[[`, "", "sql")
  expect_length(parts, 4)
  expect_match(parts[1], "it\\\\'s; one", fixed = FALSE)
  # In a plain string a backslash is text
  expect_length(.fw_sql_split("SELECT 'a\\'; SELECT 2;", "postgres"), 2)
})
