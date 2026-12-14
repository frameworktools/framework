# framework 2.2.0

## Changes since CRAN 2.0.0

This release fixes cases where a save or cache refresh could replace locked
data. It also keeps project credentials scoped to their configured server,
improves database concurrency, and adds checks for unsafe publishing paths.
Publishing now builds local summaries for additional statistical models and
plots. Random-effect variable profiles omit group identifiers.
NEWS.md lists the intervening releases and the migration details for the
project skills lock format.

Framework Cloud is opt-in. Tests of Cloud calls use mocks. Integration tests
that require database or object storage servers are skipped on CRAN.

## Checks on 2.2.0

* macOS 27.0.1, ARM64, R 4.6.1. R CMD check --as-cran with all suggested
  packages installed, including the PDF and HTML manuals, returned 0 errors,
  0 warnings, and 0 notes.
* The local integration suite passed against PostgreSQL, MySQL, MariaDB,
  SQL Server, and an S3-compatible SeaweedFS server.

## Additional checks on the preceding 2.1.11 build

* Debian, x86-64 under emulation, R 4.6.2 and R-devel r91037. Both passed
  R CMD check --no-manual with _R_CHECK_FORCE_SUGGESTS_=false.
* Debian 12, ARM64, R 4.2.2. Source installation and smoke tests for caching,
  expiry, dependency tracking, locked data, and site-root publishing passed.

## Reverse dependencies

The CRAN package index listed no reverse dependencies on December 12, 2026.
