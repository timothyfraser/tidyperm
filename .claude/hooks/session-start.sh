#!/bin/bash
# SessionStart hook for tidyperm: install R, system libs needed by igraph,
# and the CRAN packages tidyperm depends on (as binary debs from Ubuntu's
# r-cran-* repo so installs are fast and offline-friendly).
set -euo pipefail

# Only run in the remote (Claude Code on the web) sandbox.
if [ "${CLAUDE_CODE_REMOTE:-}" != "true" ]; then
  exit 0
fi

export DEBIAN_FRONTEND=noninteractive

# Some preinstalled third-party PPAs return 403 in this sandbox - disable
# them so apt-get update doesn't fail.
for f in /etc/apt/sources.list.d/deadsnakes-* /etc/apt/sources.list.d/ondrej-*; do
  [ -e "$f" ] && mv "$f" "$f.disabled"
done

NEEDED_APTS=(
  r-base r-base-dev build-essential pkg-config
  libxml2-dev libssl-dev libcurl4-openssl-dev libgit2-dev
  libglpk-dev libgmp3-dev libxslt1-dev pandoc
  r-cran-rcpp r-cran-dplyr r-cran-tidyr r-cran-tibble
  r-cran-broom r-cran-purrr r-cran-magrittr r-cran-igraph
  r-cran-tidygraph r-cran-rlang r-cran-testthat r-cran-devtools
)

# Install only what's missing.
MISSING=()
for pkg in "${NEEDED_APTS[@]}"; do
  if ! dpkg -s "$pkg" >/dev/null 2>&1; then
    MISSING+=("$pkg")
  fi
done

if [ ${#MISSING[@]} -gt 0 ]; then
  apt-get update -qq
  apt-get install -y --no-install-recommends "${MISSING[@]}"
fi

# Sanity check from R's side.
Rscript - <<'RSCRIPT'
pkgs <- c(
  "Rcpp", "dplyr", "tidyr", "tibble", "broom", "purrr", "magrittr",
  "igraph", "tidygraph", "rlang", "testthat", "devtools"
)
ok <- vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)
if (!all(ok)) {
  stop("Missing R packages: ", paste(pkgs[!ok], collapse = ", "))
}
cat("All tidyperm dependencies present.\n")
RSCRIPT

# Pre-build tidyperm so the first test run is fast.
if [ -n "${CLAUDE_PROJECT_DIR:-}" ] \
   && [ -f "$CLAUDE_PROJECT_DIR/DESCRIPTION" ] \
   && grep -q "^Package: tidyperm" "$CLAUDE_PROJECT_DIR/DESCRIPTION"; then
  Rscript -e "Rcpp::compileAttributes('$CLAUDE_PROJECT_DIR'); install.packages('$CLAUDE_PROJECT_DIR', repos = NULL, type = 'source')" || \
    echo "tidyperm pre-build failed; tests can still install manually." >&2
fi
