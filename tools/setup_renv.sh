#!/usr/bin/env bash
# One-off: set up the renv project library for building the book.
# Run detached: tools/launch.sh renv-setup bash tools/setup_renv.sh
# Packages come from DESCRIPTION (Imports); renv snapshot type "explicit" locks exactly those.
#
# Binary packages preferred (fast, no compiler needed): first reuse what the user library already
# has (hydrate), then install the rest as CRAN binaries. Source builds work on this Mac since
# 2026-12-10 (C++ fixed), but Fortran source builds do not yet (see CLAUDE.md, gfortran note).
set -euo pipefail
cd "$(dirname "$0")/.."

if [[ ! -f renv/activate.R ]]; then
    echo "== renv::init (bare)"
    Rscript -e 'renv::init(bare = TRUE, restart = FALSE, settings = list(snapshot.type = "explicit"))'
fi

# New R sessions: .Rprofile now activates the project library.
echo "== renv::hydrate (copy from user library)"
Rscript -e 'renv::hydrate(prompt = FALSE)'
echo "== install missing packages as binaries"
Rscript -e '
deps <- read.dcf("DESCRIPTION", fields = "Imports")[1, 1]
deps <- trimws(strsplit(deps, ",")[[1]])
missing <- deps[!vapply(deps, requireNamespace, logical(1), quietly = TRUE)]
cat("missing:", if (length(missing)) missing else "none", "\n")
if (length(missing)) renv::install(missing, type = "binary", prompt = FALSE)
'
echo "== renv::snapshot"
Rscript -e 'renv::snapshot(prompt = FALSE); renv::status()'
