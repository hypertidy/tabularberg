# tabularberg 0.2.0

First CRAN release. The Rust crates are vendored in the source tarball, so
it builds offline. WebAssembly (webR) installs without the Rust library (no
network stack there). `'Icechunk'` is cited in DESCRIPTION, with an
`inst/CITATION`; copyright holders are listed in `Authors@R`.

# tabularberg 0.1.0

First release (GitHub and r-universe; not yet on CRAN). Binds the Rust
`icechunk` crate 2.3.1.

## Repositories and versions

* Storage on the local file system, in memory, over HTTP(S), and on S3, GCS
  and Azure (`ic_storage_*()`), with credentials from `ic_cred_*()`.
* Repositories: create, open, check for and save configuration
  (`ic_repo_*()`). Virtual chunk containers are declared and authorised
  explicitly (`ic_repo_containers()`, `authorize =`).
* Branches, tags and history: `ic_branch_*()`, `ic_tag_*()`,
  `ic_ancestry()`, `ic_diff()`.
* Sessions: read-only and writable, commit, amend, rebase with conflict
  resolution, fork and merge, and handed to other native code as bytes
  (`ic_session_bytes()`, `ic_session_from_bytes()`).
* Zarr keys and chunk bytes: `ic_get()`, `ic_get_many()`, `ic_set()`,
  `ic_list()`, `ic_delete()`, `ic_exists()`.

## Chunk references as tables

* Virtual references: `ic_set_virtual_ref()`, `ic_set_virtual_refs()`,
  `ic_virtual_locations()`.
* `ic_chunk_refs()` reads every chunk's reference of a snapshot as a table;
  `chunks =` reads one slab of one array. `ic_refs_arrow()` streams them as
  Arrow, with concurrent manifest prefetch (`ic_manifest_concurrency()`).
* Byterefs tables both ways: `ic_to_byterefs()`, `ic_byterefs_read()`,
  `ic_repo_from_byterefs()`, `ic_write_byterefs()`, `ic_byterefs_compare()`.
* A DBI backend, `Icechunk()`: byterefs tables queried with SQLite or duckdb,
  transactions as sessions, `dbCommit(rebase = TRUE)`, and dbplyr pushdown.
* `ic_pizzarr_store()` gives pizzarr's pure-R reader a session to read from.

## Examples and builds

* `ic_example_repo()`, and `ic_example_oisst()`: ten days of NOAA OISST as
  virtual references to NOAA's https archive or its s3 bucket. Runnable
  examples on every help page.
* Builds on Linux, macOS and Windows with rustc >= 1.89. Storage tiers are
  chosen at build time with `ICECHUNK_FEATURES` (`minimal`, `cloud`, `full`);
  `ic_compiled_features()` reports a build's tier. WebAssembly installs
  without the Rust library.
* Under `R CMD check` the runtime uses 2 worker threads (`ICECHUNK_R_THREADS`
  overrides). A child forked by `parallel::mclapply()` after the package was
  used stops with an error instead of hanging.
