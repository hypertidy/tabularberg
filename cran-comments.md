## tabularberg 0.2.0

First CRAN submission.

## R CMD check results

Local `R CMD check --as-cran` of the built tarball (Linux, R 4.6.2):
0 errors | 0 warnings | 1 note

* NOTE: "New submission"; size of tarball 13.8 MB (see Comments).

Also checked: win-builder (R-devel) and mac-builder (R-devel, arm64) with
the vendored crates, and R-hub (linux, windows, macos-arm64, donttest,
ubuntu-next, nosuggests) and r-universe (Linux, macOS, Windows, x86_64 and
arm64). The only failure was R-hub's nosuggests container, which
has no 'rmarkdown' installed and so cannot rebuild the vignettes; examples
and tests passed there.

## Comments

* The package binds the 'Icechunk' Rust library (Earthmover PBC, Apache-2.0)
  via extendr. SystemRequirements lists Cargo and rustc.

* The source tarball vendors the Rust crates (src/rust/vendor.tar.xz), so it
  builds offline, with `cargo --offline -j 2`, and cleans its target
  directory afterwards. The tarball is larger than the 10 MB guideline
  (13.8 MB, of which the vendored crates are 12.7 MB). The vendored set is already reduced: only the crates
  the default build compiles on CRAN platforms are kept in full, the others
  are manifest-only stubs that Cargo needs to resolve Cargo.lock, and
  tests, benchmarks and unused platform sources are removed
  (tools/vendor.R in the repository shows exactly how). I could not reduce it
  further without removing functionality (TLS via aws-lc-rs, and the S3, GCS
  and Azure object stores), and would welcome advice on an exception.

* aws-lc-sys ships prebuilt NASM objects (builder/prebuilt-nasm/*.obj)
  that are linked on Windows when NASM is absent; these are kept as shipped
  by the crate.

* The authors and copyright holders of the vendored crates are listed in
  inst/AUTHORS, referenced from Authors@R and the Copyright field. The
  'Icechunk' authors (Earthmover PBC) are listed explicitly.

* On WebAssembly (webR) the package installs without the Rust library, as
  Icechunk's network stack cannot be compiled for that target.

* Examples and tests that need the network are not run by default.
