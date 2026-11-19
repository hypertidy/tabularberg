#!/bin/sh
# Build the CRAN source tarball: vendor the Rust crates (tools/vendor.R), then
# R CMD build. A maintainer tool: not in the built package (.Rbuildignore).
# Run from the package root:
#
#   sh tools/cran-build.sh           # writes <pkg>_<version>.tar.gz
#   sh tools/cran-build.sh --check   # and R CMD check --as-cran it
#
# The tarball carries src/rust/vendor.tar.xz, so it builds offline (cargo
# --offline -j 2), as CRAN requires. A git checkout has no vendor tarball and
# builds online, as r-universe does.
set -eu
[ -f DESCRIPTION ] && [ -f tools/vendor.R ] || { echo "run from the package root" >&2; exit 1; }
# a CRAN-mode build: offline, -j 2, target dir cleaned (tools/config.R)
unset NOT_CRAN DEBUG
Rscript tools/vendor.R
R CMD build .
pkg=$(sed -n 's/^Package: //p' DESCRIPTION)
ver=$(sed -n 's/^Version: //p' DESCRIPTION)
tb="${pkg}_${ver}.tar.gz"
tar -tzf "$tb" | grep -qx "${pkg}/src/rust/vendor.tar.xz" ||
  { echo "src/rust/vendor.tar.xz is missing from $tb" >&2; exit 1; }
ls -l "$tb"
if [ "${1:-}" = "--check" ]; then
  # Suggests that aren't installed locally shouldn't stop the check
  _R_CHECK_FORCE_SUGGESTS_=${_R_CHECK_FORCE_SUGGESTS_:-false} R CMD check --as-cran "$tb"
fi
