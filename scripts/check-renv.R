# Run in its own Rscript --vanilla session with the built package on R_LIBS.
# Supply its source archive so renv can restore an unpublished version.
archive <- normalizePath(commandArgs(trailingOnly = TRUE)[1], mustWork = TRUE)
version <- as.character(utils::packageVersion("framework"))
stopifnot(basename(archive) == paste0("framework_", version, ".tar.gz"))
root <- tempfile("renv-workflow-")
dir.create(root)
setwd(root)
cellar <- tempfile("cellar-")
dir.create(cellar)
stopifnot(file.copy(archive, cellar))
Sys.setenv(
  FW_CONFIG_HOME = file.path(root, "config"), FW_CLOUD_TOKEN = "",
  FW_PROJECT_TOKEN = "", FW_TOKEN_FILE = file.path(root, "absent"),
  FW_CLOUD_URL = "http://127.0.0.1:9", RENV_PATHS_CELLAR = cellar,
  RENV_PATHS_ROOT = file.path(tempdir(), "renv-cache"),
  RENV_CONFIG_AUTOLOADER_ENABLED = "FALSE", RENV_CONFIG_CACHE_ENABLED = "FALSE",
  RENV_CONFIG_SANDBOX_ENABLED = "FALSE", RENV_CONFIG_SYNCHRONIZED_CHECK = "FALSE",
  RENV_CONFIG_PAK_ENABLED = "FALSE", RENV_CONFIG_PPM_ENABLED = "FALSE"
)
options(repos = c(CRAN = "https://cloud.r-project.org"), renv.config.consent = TRUE)
library(framework)
writeLines("library(framework)", "analysis.R")
renv_enable(sync = FALSE)
stopifnot(renv_enabled(), file.exists("renv.lock"))
stopifnot(packages_snapshot(prompt = FALSE))
lock <- jsonlite::read_json("renv.lock")
stopifnot(identical(lock$Packages$framework$Version, version))

# Only move the copy inside this disposable project. A no-op restore
# would not prove that the recorded source is actually usable.
installed <- normalizePath(file.path(.libPaths()[1], "framework"), winslash = "/", mustWork = TRUE)
stopifnot(startsWith(installed, paste0(normalizePath(root, winslash = "/"), "/")))
stopifnot(file.rename(installed, tempfile("before-restore-")))
stopifnot(packages_restore(prompt = FALSE))
stopifnot(read.dcf(file.path(installed, "DESCRIPTION"))[1, "Version"] == version)
packages_status()
stopifnot(renv_disable(), !renv_enabled(), file.exists("renv.lock"))
cat("Real renv round trip passed\n")
