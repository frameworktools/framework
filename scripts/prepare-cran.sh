#!/bin/bash
# Build and check the exact release archive named by DESCRIPTION.
set -euo pipefail

cd "$(dirname "$0")/.."
Rscript -e 'devtools::document()'
tarball=$(Rscript -e 'd <- read.dcf("DESCRIPTION"); cat(sprintf("%s_%s.tar.gz", d[1,"Package"], d[1,"Version"]))')
R CMD build .
test -s "$tarball"

# Keep the full check log for diagnosis. A NOTE needs review too.
_R_CHECK_FORCE_SUGGESTS_=true R CMD check --as-cran "$tarball"
if ! grep -qx 'Status: OK' framework.Rcheck/00check.log; then
    echo "Review framework.Rcheck/00check.log before submission." >&2
    exit 1
fi
echo "CRAN checks passed for $PWD/$tarball"
