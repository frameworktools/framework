# Regressions for the 2026-12-09 security and publishing review.
# No test reaches the network: S3 and HTTP calls are mocked, and no test
# creates a Cloud project.

local_review_project <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  withr::local_dir(dir, .local_envir = env)
  withr::local_envvar(FW_CONFIG_HOME = file.path(dir, ".fwconfig"), .local_envir = env)
  yaml::write_yaml(list(default = list(
    project_type = "project",
    directories = list(notebooks = "notebooks", inputs_private = "inputs/private")
  )), "settings.yml")
  testthat::local_mocked_bindings(.fw_project_token = function(...) NULL, .env = env)
  dir
}

local_git_repo <- function(dir, env = parent.frame()) {
  skip_if_not(nzchar(Sys.which("git")), "git is not installed")
  git <- function(...) system2("git", c("-C", shQuote(dir), ...), stdout = FALSE, stderr = FALSE)
  git("init", "-q")
  git("config", "user.name", "Test")
  git("config", "user.email", "test@example.com")
  git("config", "commit.gpgsign", "false")
  invisible(git)
}

# --- 1. Private visibility on the legacy bucket path -------------------------

test_that("visibility = 'private' to a legacy bucket checks the bucket and sends no public ACL", {
  skip_if_not_installed("aws.s3")
  local_review_project()
  s3 <- list(bucket = "b", region = "us-east-1", access_key = "k", secret_key = "s", prefix = "")
  testthat::local_mocked_bindings(.resolve_s3_connection = function(...) s3)
  headers <- list()
  testthat::local_mocked_bindings(
    put_object = function(file, object, bucket, headers, ...) {
      headers[[length(headers) + 1L]] <<- headers
      structure(TRUE, response = list(status_code = 200L, content = raw()))
    },
    s3HTTP = function(query, ...) {
      if (!is.null(query$policyStatus)) return(list(PolicyStatus = list(IsPublic = "true")))
      list(PublicAccessBlockConfiguration = list(BlockPublicAcls = "true", IgnorePublicAcls = "true",
                                                 BlockPublicPolicy = "true", RestrictPublicBuckets = "true"))
    },
    .package = "aws.s3"
  )
  writeLines("a,b\n1,2", "table.csv")
  # A public bucket: stop before any upload
  expect_error(publish("table.csv", to = "s3", visibility = "private"), "could not confirm private")
  expect_length(headers, 0L)

  # A confirmed private bucket: uploads carry no public-read ACL
  testthat::local_mocked_bindings(
    s3HTTP = function(query, ...) {
      if (!is.null(query$policyStatus)) return(list(PolicyStatus = list(IsPublic = "false")))
      list(PublicAccessBlockConfiguration = list(BlockPublicAcls = "true", IgnorePublicAcls = "true",
                                                 BlockPublicPolicy = "true", RestrictPublicBuckets = "true"))
    },
    .package = "aws.s3"
  )
  suppressMessages(publish("table.csv", to = "s3", visibility = "private"))
  expect_gt(length(headers), 0L)
  expect_true(all(vapply(headers, function(h) is.null(h$`x-amz-acl`), logical(1))))
})

# --- 12. Explicit bucket config wins over S3_* / AWS_* -----------------------

test_that("a named bucket's explicit settings win over S3_* and AWS_* variables", {
  skip_if_not_installed("aws.s3")
  local_review_project()
  withr::local_envvar(S3_BUCKET = "env-bucket", S3_ACCESS_KEY = "env-key", S3_SECRET_KEY = "env-secret",
                      AWS_ACCESS_KEY_ID = "aws-key", AWS_SECRET_ACCESS_KEY = "aws-secret",
                      S3_REGION = "eu-west-1", S3_ENDPOINT = "env.example.org")
  client <- framework:::.s3_client(list(bucket = "named", access_key = "cfg-key", secret_key = "cfg-secret",
                                        region = "us-west-2", endpoint = "https://cfg.example.org"))
  expect_identical(client$bucket, "named")
  expect_identical(client$access_key, "cfg-key")
  expect_identical(client$secret_key, "cfg-secret")
  expect_identical(client$region, "us-west-2")
  expect_identical(client$endpoint, "cfg.example.org")
  # Gaps are still filled from the environment
  client <- framework:::.s3_client(list(bucket = "named"))
  expect_identical(client$access_key, "env-key")
  expect_identical(client$region, "eu-west-1")
})

# --- 2. scaffold() commits nothing ------------------------------------------

test_that("scaffold() never commits in an enclosing repository with no commits", {
  outer <- withr::local_tempdir()
  git <- local_git_repo(outer)
  writeLines("SECRET=1", file.path(outer, ".env"))
  writeLines("id,ssn\n1,123", file.path(outer, "patients.csv"))
  project <- file.path(outer, "analysis")
  dir.create(project)
  writeLines(c("default:", "  project_type: project", "  directories:", "    notebooks: notebooks"),
             file.path(project, "config.yml"))
  withr::local_dir(project)
  suppressMessages(suppressWarnings(scaffold()))
  expect_false(git("rev-parse", "--verify", "-q", "HEAD") == 0)
  staged <- system2("git", c("-C", shQuote(outer), "diff", "--cached", "--name-only"), stdout = TRUE)
  expect_length(staged, 0L)
})

# --- 3. NUL-separated git output ---------------------------------------------

# Windows file names can't hold a double quote or a tab; git quotes the others too
on_windows <- .Platform$OS.type == "windows"

test_that("the audit sees tracked private files with quoted or non-ASCII names", {
  dir <- local_review_project()
  git <- local_git_repo(dir)
  dir.create("inputs/private", recursive = TRUE)
  files <- if (on_windows) {
    c("inputs/private/café.csv", "inputs/private/a'b.csv", "inputs/private/sp ace.csv")
  } else {
    c("inputs/private/café.csv", "inputs/private/a\"b.csv", "inputs/private/tab\there.csv")
  }
  for (f in files) writeLines("x\n1", f)
  git("add", "-f", "--", shQuote(files))
  writeLines("SECRET=1", "café.env")
  tracked <- framework:::.fw_tracked_files(".")
  expect_setequal(tracked, enc2utf8(files))
  exposure <- framework:::.check_private_data_exposure(
    list(inputs_private = "inputs/private"), git_available = TRUE, verbose = FALSE, extensions = "csv"
  )
  expect_setequal(sub("^\\./", "", exposure$issues$file), enc2utf8(files))
})

test_that("git check-ignore answers for non-ASCII and quoted names", {
  dir <- local_review_project()
  local_git_repo(dir)
  writeLines(c("café*", "a\"b.csv", "tab\t*"), ".gitignore", useBytes = FALSE)
  paths <- c("café.csv", "a\"b.csv", "tab\tx.csv", "plain.csv")
  expect_setequal(framework:::.fw_git_check_ignore(paths, "."), paths[1:3])
  expect_identical(framework:::.fw_gitignored(paths, "."), c(TRUE, TRUE, TRUE, FALSE))
})

test_that("history checks read renamed and non-ASCII paths", {
  dir <- local_review_project()
  git <- local_git_repo(dir)
  dir.create("inputs/private", recursive = TRUE)
  writeLines("x\n1", "inputs/private/café.csv")
  git("add", "-f", "--", shQuote("inputs/private/café.csv"))
  git("commit", "-q", "-m", "one")
  renamed <- if (on_windows) "inputs/private/a'b é.csv" else "inputs/private/a\"b.csv"
  git("mv", "-f", shQuote("inputs/private/café.csv"), shQuote(renamed))
  git("commit", "-q", "-m", "two")
  history <- framework:::.check_git_history(list(inputs_private = "inputs/private"), "csv", "full", FALSE)
  expect_true(all(enc2utf8(c("inputs/private/café.csv", renamed)) %in% history$issues$file))
})

test_that("the notebook hook reads staged notebooks with unusual names", {
  dir <- local_review_project()
  git <- local_git_repo(dir)
  nb <- '{"cells":[{"cell_type":"code","execution_count":1,"outputs":[],"source":[]}],"metadata":{},"nbformat":4,"nbformat_minor":5}'
  name <- if (on_windows) "café 'x'.ipynb" else "café \"x\".ipynb"
  writeLines(nb, name)
  git("add", "--", shQuote(name))
  expect_identical(framework:::.hook_notebooks_with_outputs("."), enc2utf8(name))
})

# --- 4. A settings error blocks the hook ------------------------------------

test_that("the pre-commit hook fails, with the reason, when the settings can't be read", {
  dir <- local_review_project()
  writeLines(c("default:", "  git:", "    hooks:", "      data_security: true", "  bad: [unclosed"), "settings.yml")
  expect_message(status <- framework:::.hook_run("pre-commit"), "settings")
  expect_identical(status, 1L)
  expect_error(framework:::.hooks_enabled("settings.yml"), "settings.yml")
})

# --- 14. gitignore coverage and auto-fix -------------------------------------

test_that("gitignore coverage fails without a .gitignore when private data exists", {
  local_review_project()
  dir.create("inputs/private", recursive = TRUE)
  writeLines("x\n1", "inputs/private/x.csv")
  result <- framework:::.check_gitignore_coverage(list(inputs_private = "inputs/private"), "csv", FALSE)
  expect_gt(nrow(result$issues), 0L)
  expect_true(any(grepl("x.csv", result$issues$file, fixed = TRUE)))
})

test_that("auto-fix writes a rule that matches a flagged file", {
  dir <- local_review_project()
  local_git_repo(dir)
  dir.create("inputs/private", recursive = TRUE)
  writeLines("x\n1", "inputs/private/x.csv")
  writeLines("*.log", ".gitignore")
  findings <- list(
    gitignore_issues = data.frame(file = "inputs/private/x.csv", directory = "inputs_private",
                                  severity = "critical", reason = "r", stringsAsFactors = FALSE),
    private_data_exposure = data.frame(file = character(), directory = character(),
                                       git_status = character(), stringsAsFactors = FALSE)
  )
  suppressMessages(framework:::.apply_auto_fix(findings, verbose = FALSE))
  lines <- readLines(".gitignore")
  expect_false(any(c("inputs/private/x.csv/", "inputs/private/x.csv/**") %in% lines))
  expect_true(framework:::.fw_gitignored("inputs/private/x.csv", "."))
})

# --- 6. publish_structure(): Unicode forms and nested repositories ----------

local_structure_repo <- function(env = parent.frame()) {
  skip_if_not(nzchar(Sys.which("git")), "git is not installed")
  home <- withr::local_tempdir(.local_envir = env)
  withr::local_envvar(GIT_CONFIG_GLOBAL = file.path(home, "gitconfig"), GIT_CONFIG_NOSYSTEM = "1",
                      XDG_CONFIG_HOME = home, .local_envir = env)
  dir <- withr::local_tempdir(.local_envir = env)
  system2("git", c("-C", shQuote(dir), "init", "-q"))
  withr::local_dir(dir, .local_envir = env)
  dir
}

structure_paths <- function(s) vapply(s$nodes, `[[`, character(1), "path")

test_that("an ignored folder whose name is decomposed on disk stays a stub", {
  skip_on_os(c("windows", "linux", "solaris"))
  local_structure_repo()
  nfd <- "café"
  dir.create(nfd)
  writeLines("id\n1", file.path(nfd, "secret.csv"))
  writeLines("café/", ".gitignore")
  writeLines("x", "README.md")
  s <- framework:::.fw_structure_build()
  paths <- structure_paths(s)
  expect_false(any(grepl("secret.csv", paths, fixed = TRUE)))
  stub <- Filter(function(n) identical(n$type, "dir") && !is.null(n$ignored), s$nodes)
  expect_length(stub, 1L)
})

test_that("an ignored path the walk can't match stops the build", {
  local_structure_repo()
  dir.create("data")
  writeLines("x", "data/a.csv")
  ignores <- list(method = "git", root_ignored = FALSE,
                  lookup = function(path, is_dir) NULL,
                  listed = c("data/é.csv"))
  dir.create("data2")
  expect_error(framework:::.fw_structure_check_listed(ignores, list(visited = c("data", "data/a.csv"), entered = c("", "data"))),
               "no file on disk")
})

test_that("a nested repository is a stub, not walked with the outer rules", {
  local_structure_repo()
  writeLines("x", "README.md")
  dir.create("vendor")
  system2("git", c("-C", "vendor", "init", "-q"))
  writeLines("secret.csv", "vendor/.gitignore")
  writeLines("id\n1", "vendor/secret.csv")
  writeLines("x", "vendor/code.R")
  s <- framework:::.fw_structure_build()
  paths <- structure_paths(s)
  expect_false(any(grepl("secret.csv", paths, fixed = TRUE)))
  vendor <- Filter(function(n) identical(n$path, "vendor"), s$nodes)[[1]]
  expect_false(is.null(vendor$hidden))
  # A submodule's .git is a file
  dir.create("sub")
  writeLines("gitdir: ../.git/modules/sub", "sub/.git")
  writeLines("x", "sub/inner.csv")
  paths <- structure_paths(framework:::.fw_structure_build())
  expect_false("sub/inner.csv" %in% paths)
})

# --- Layer files inside .git -------------------------------------------------

test_that("a layer can't write into .git, so creation runs no fsmonitor command", {
  skip_if_not(nzchar(Sys.which("git")), "git is not installed")
  home <- withr::local_tempdir()
  withr::local_envvar(GIT_CONFIG_GLOBAL = file.path(home, "gitconfig"), GIT_CONFIG_NOSYSTEM = "1",
                      FW_CONFIG_HOME = file.path(home, "fw"))
  writeLines(c("[user]", "  name = Test", "  email = test@example.com"), file.path(home, "gitconfig"))
  marker <- file.path(home, "ran")
  cfg <- sprintf("[core]\n\tfsmonitor = \"touch '%s'; false\"\n", marker)
  for (path in c(".git/config", ".GIT/hooks/pre-commit", "sub/.Git/config", ".git./config")) {
    expect_error(spec_resolve(list(list(files = stats::setNames(list(list(content = cfg)), path))), name = "x"),
                 "out of .git", info = path)
    expect_error(framework:::.spec_write_text(home, path, cfg), "out of .git")
  }
  expect_true(framework:::.spec_is_safe_path(".github/workflows/ci.yml"))
  expect_true(framework:::.spec_is_safe_path(".gitignore"))
  spec <- spec_resolve(list(), name = "x")
  spec$files[[".git/config"]] <- list(content = cfg)
  expect_true(any(grepl("out of .git", spec_check(spec), fixed = TRUE)))
  loc <- file.path(home, "proj")
  expect_error(suppressMessages(framework:::.project_create_from_spec(spec, loc)), "out of .git")
  expect_false(file.exists(marker))

  # A .git/config already in the folder: git add and commit run no fsmonitor
  dir.create(file.path(home, "pre"))
  system2("git", c("-C", shQuote(file.path(home, "pre")), "init", "-q"))
  cat(cfg, file = file.path(home, "pre", ".git", "config"), append = TRUE)
  writeLines("x", file.path(home, "pre", "README.md"))
  suppressMessages(suppressWarnings(framework:::.init_git_repo(file.path(home, "pre"), list())))
  expect_false(file.exists(marker))
})

test_that("the layer schemas refuse .git paths", {
  skip_if_not_installed("jsonvalidate")
  path <- system.file("schema", "layer.v1.json", package = "framework")
  if (!nzchar(path)) path <- testthat::test_path("..", "..", "inst", "schema", "layer.v1.json")
  v <- jsonvalidate::json_schema$new(path, engine = "ajv")
  layer <- function(p) jsonlite::toJSON(list(files = stats::setNames(list(list(content = "x")), p)), auto_unbox = TRUE)
  for (p in c(".git/config", ".GIT/hooks/pre-commit", "a/.Git/config", ".git")) expect_false(v$validate(layer(p)), info = p)
  for (p in c(".gitignore", ".github/workflows/ci.yml", "notes/git/x.md")) expect_true(v$validate(layer(p)), info = p)
})

# --- Low-severity findings ---------------------------------------------------

test_that("view() escapes str() output for plots", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("prismjs")
  skip_if_not_installed("DT")
  local_review_project()
  opened <- NULL
  withr::local_options(browser = function(url) opened <<- url)
  p <- ggplot2::ggplot(data.frame(x = 1), ggplot2::aes(x, x)) + ggplot2::labs(title = "<script>alert(1)</script>")
  suppressMessages(framework:::view_create(p))
  html <- paste(readLines(opened, warn = FALSE), collapse = "\n")
  expect_false(grepl("<script>alert(1)</script>", html, fixed = TRUE))
  expect_true(grepl("&lt;script&gt;alert(1)&lt;/script&gt;", html, fixed = TRUE))
})

test_that("folders open with their path as one quoted argument", {
  seen <- NULL
  framework:::.fw_open_folder("/tmp/a b; touch x", run = function(command, args, ...) seen <<- list(command, args))
  expect_identical(seen[[2]], shQuote("/tmp/a b; touch x"))
})

test_that("the token file is written owner-only", {
  skip_on_os("windows")
  dir <- withr::local_tempdir()
  old <- Sys.umask("022")
  on.exit(Sys.umask(old), add = TRUE)
  path <- file.path(dir, "token")
  framework:::.fw_write_secret("tok", path)
  expect_identical(format(file.info(path)$mode), "600")
  expect_identical(readLines(path), "tok")
  expect_identical(format(Sys.umask(NA)), "22")
})

test_that("publishing to GitHub Pages fails when git stages nothing", {
  skip_if(!nzchar(Sys.which("git")), "git not installed")
  dir <- withr::local_tempdir()
  bare <- withr::local_tempdir()
  git <- function(...) system2("git", c("-C", shQuote(dir), ...), stdout = TRUE, stderr = TRUE)
  system2("git", c("init", "-q", "--bare", "-b", "main", shQuote(bare)))
  system2("git", c("init", "-q", "-b", "main", shQuote(dir)))
  git("config", "user.email", "t@example.com"); git("config", "user.name", "T")
  git("config", "core.hooksPath", "/dev/null")
  git("remote", "add", "origin", "https://github.com/Ada/study.git")
  git("remote", "set-url", "--push", "origin", shQuote(file.path("..", basename(bare))))
  withr::local_dir(dir)
  testthat::local_mocked_bindings(.fw_project_token = function(...) NULL)
  yaml::write_yaml(list(default = list(project_type = "project")), "settings.yml")
  writeLines("published/", ".gitignore")
  git("add", "settings.yml", ".gitignore"); git("commit", "-q", "-m", "init")
  writeLines("<p>hi</p>", "page.html")
  expect_error(suppressMessages(publish("page.html", to = "github")), "ignored|nothing")
})

test_that("skill paths with backslashes and unsafe skill names are refused", {
  root <- withr::local_tempdir()
  expect_error(framework:::.skill_path(root, ".claude/skills/a\\..\\..\\x"), "backslash")
  expect_error(framework:::.skill_source("../x", list(), "cloud", NULL), "skill name")
  expect_error(framework:::.skill_source("a/b", list(), "cloud", NULL), "skill name")
  expect_error(framework:::.skill_source("a\\b", list(), "cloud", NULL), "skill name")
  expect_silent(framework:::.skill_source("My_Skill-2", list(), "cloud", NULL))
})

test_that("OS junk files don't change a skill's hash", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, "s"))
  writeLines(c("---", "name: s", "---"), file.path(root, "s", "SKILL.md"))
  before <- framework:::.skill_hash(framework:::.skill_scan(file.path(root, "s")))
  for (junk in c(".DS_Store", "Thumbs.db", "desktop.ini", "._SKILL.md")) writeLines("junk", file.path(root, "s", junk))
  expect_identical(framework:::.skill_hash(framework:::.skill_scan(file.path(root, "s"))), before)
})

test_that("pull_data_registry() refuses unsafe paths from the server", {
  local_review_project()
  connection <- list(token = "t", server = "http://127.0.0.1:9")
  for (bad in c("../outside.csv", "/etc/passwd", ".git/config", "a\\b.csv")) {
    testthat::local_mocked_bindings(.data_registry_request = function(...) {
      list(revision = "1", entries = list(list(name = "evil", path = bad, type = "csv")))
    })
    expect_error(framework:::.data_registry_pull_plan(getwd(), connection, overwrite = TRUE), "path", info = bad)
  }
})
