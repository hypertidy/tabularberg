# Vendor the Rust crates for a CRAN source tarball. A maintainer tool: not in
# the built package (.Rbuildignore). Run from the package root:
#
#   Rscript tools/vendor.R            # then R CMD build (tools/cran-build.sh)
#   Rscript tools/vendor.R --no-check # skip the offline test build
#
# Writes src/rust/vendor.tar.xz and src/rust/vendor-config.toml (both
# .gitignored), which src/Makevars{,.win} use when present: cargo then builds
# offline from them. Needs cargo, tar and xz.
#
# CRAN policy prefers vendored sources to downloads, and asks that source
# tarballs "should if possible not exceed 10MB". A plain `cargo vendor` of
# Cargo.lock is ~32 MB compressed: every feature tier and every platform. So:
#
# 1. `cargo vendor --locked --versioned-dirs`: every crate in Cargo.lock.
# 2. Resolve the crates the feature tier (ICECHUNK_FEATURES, default "cloud")
#    compiles on the platforms CRAN builds for (`cargo tree` per target).
# 3. Every other locked crate becomes a stub. Cargo resolves the whole lock
#    graph before it selects features or targets, so each locked package must
#    be present, but it never reads one it does not build. A stub keeps its
#    Cargo.toml, licence files and the .crate checksum Cargo.lock records, with
#    an empty lib, a `fn main() {}` build script if the manifest declares one
#    (crates with `links` must have one) and empty [[bin]] targets (cargo
#    checks their paths).
# 4. The crates that are built are pruned:
#    - tests/, benches/, fuzz/, Cargo.toml.orig, Cargo.lock and changelogs
#      (not examples/: crates such as winnow include_str! from it)
#    - aws-lc-sys: only the CRAN platforms' C/assembly sources, generated-src
#      and bindings
#    - windows-sys: only the API modules the build enables
#    Per-file checksums are then emptied (files were removed); the package
#    checksum is kept.
# 5. tar + xz -9e (a 64 MiB dictionary: BusyBox's xz, Alpine's tar, refuses
#    larger ones).
# 6. A test build: `cargo check --offline` with an empty CARGO_HOME against the
#    unpacked tarball, on this machine's platform. The other platforms are
#    checked by CI building the tarball (the Windows half of step 4 included).
#
# Kept as is, and disclosed in cran-comments.md: aws-lc-sys's prebuilt NASM
# objects (builder/prebuilt-nasm/*.obj), linked on Windows when NASM is absent.

args <- commandArgs(trailingOnly = TRUE)
do_check <- !"--no-check" %in% args
features <- Sys.getenv("ICECHUNK_FEATURES", "cloud")
targets <- c("x86_64-unknown-linux-gnu", "aarch64-unknown-linux-gnu",
             "x86_64-apple-darwin", "aarch64-apple-darwin", "x86_64-pc-windows-gnu")
# aws-lc-sys: the per-platform source lists in its builder, its generated-src
# directories and its bindings, for the targets above
awslc_lists <- c("universal", "linux_x86_64", "linux_aarch64", "apple_x86_64", "apple_aarch64", "win_x86_64")
# (aws-lc names Apple arm64's generated assembly "ios-aarch64", not "mac-aarch64":
# leaving it out builds a library missing aes_hw_* etc., which only fails at
# dlopen on macOS arm64, as R links with -undefined dynamic_lookup.)
awslc_gen <- c("linux-x86_64", "linux-aarch64", "mac-x86_64", "ios-aarch64", "win-x86_64")
awslc_bind <- c("universal", gsub("-", "_", targets))

stopifnot(file.exists("DESCRIPTION"), file.exists("src/rust/Cargo.lock"))
pkg_root <- normalizePath(".")
work <- normalizePath(tempfile("tabularberg-vendor-"), mustWork = FALSE)
dir.create(work)
on.exit(unlink(work, recursive = TRUE), add = TRUE)

run <- function(cmd, args, wd = work, env = character()) {
  old <- setwd(wd); on.exit(setwd(old))
  out <- suppressWarnings(system2(cmd, args, stdout = TRUE, stderr = TRUE, env = env))
  st <- attr(out, "status")
  if (!is.null(st) && st != 0) stop(cmd, " ", paste(args, collapse = " "), " failed:\n",
                                    paste(utils::tail(out, 30), collapse = "\n"))
  out
}
# removals only ever inside the work directory
rm_in_work <- function(p) {
  p <- normalizePath(p, mustWork = FALSE)
  stopifnot(startsWith(p, paste0(work, .Platform$file.sep)))
  unlink(p, recursive = TRUE)
}
copy_crate_src <- function(to) {
  dir.create(to)
  file.copy(file.path("src/rust", c("Cargo.toml", "Cargo.lock", "build.rs")), to)
  file.copy("src/rust/src", to, recursive = TRUE)
}
write_source_config <- function(file, dir) {
  dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
  writeLines(c('[source.crates-io]', 'replace-with = "vendored-sources"', '',
               '[source.vendored-sources]', sprintf('directory = "%s"', dir)), file)
}
checksum <- function(dir, pkg) {
  writeLines(jsonlite::toJSON(list(files = setNames(list(), character()), package = pkg),
                              auto_unbox = TRUE, null = "null"),
             file.path(dir, ".cargo-checksum.json"))
}
# the [section] a manifest line belongs to, for each line
sections <- function(lines) {
  hdr <- ifelse(grepl("^\\[", lines), sub("\\s*(#.*)?$", "", lines), NA_character_)
  hdr[1] <- if (is.na(hdr[1])) "" else hdr[1]
  for (i in seq_along(hdr)[-1]) if (is.na(hdr[i])) hdr[i] <- hdr[i - 1]
  hdr
}
# the first `key = "value"` among lines (one manifest section)
toml_str <- function(lines, key) {
  hit <- grep(sprintf('^%s\\s*=\\s*"', key), lines, value = TRUE)
  if (length(hit)) sub(sprintf('^%s\\s*=\\s*"([^"]*)".*', key), "\\1", hit[1]) else NA_character_
}

src <- file.path(work, "src-rust")
invisible(copy_crate_src(src))

message("cargo vendor (", basename(pkg_root), ", features = ", features, ") ...")
invisible(run("cargo", c("vendor", "--locked", "--versioned-dirs", "vendor"), wd = src))
write_source_config(file.path(src, ".cargo", "config.toml"), "vendor")
all_dirs <- list.files(file.path(src, "vendor"))

tree <- function(target, extra = character()) {
  run("cargo", c("tree", "--offline", "--locked", "--target", target, "--no-default-features",
                 "--features", features, "--prefix", "none", extra), wd = src)
}
needed <- unique(unlist(lapply(targets, function(t) {
  x <- tree(t, c("-e", "normal,build", "--format", "{p}"))
  x <- x[grepl("^[A-Za-z0-9_-]+ v[0-9]", x)]
  x <- x[!grepl("^tabularberg ", x)]
  sub("^([A-Za-z0-9_-]+) v([^ ]+).*", "\\1-\\2", x)
})))
missing <- setdiff(needed, all_dirs)
if (length(missing)) stop("not vendored: ", paste(missing, collapse = ", "))

out <- file.path(work, "out", "vendor")
dir.create(out, recursive = TRUE)
vd <- file.path(src, "vendor")

# 3. stubs
stubs <- setdiff(all_dirs, needed)
for (d in stubs) {
  from <- file.path(vd, d); to <- file.path(out, d)
  dir.create(to)
  man <- readLines(file.path(from, "Cargo.toml"), warn = FALSE)
  file.copy(file.path(from, "Cargo.toml"), to)
  lic <- list.files(from, pattern = "^(LICEN[CS]E|COPYING|NOTICE|UNLICENSE)", ignore.case = TRUE)
  file.copy(file.path(from, lic), to)
  sec <- sections(man)
  pk <- man[sec == "[package]"]
  build <- toml_str(pk, "build")
  if (is.na(build) && any(grepl("^links\\s*=", pk)) && !any(grepl("^build\\s*=\\s*false", pk))) build <- "build.rs"
  lib <- toml_str(man[sec == "[lib]"], "path")
  bins <- vapply(split(man, cumsum(grepl("^\\[", man))), function(s) {
    if (!grepl("^\\[\\[bin\\]\\]", s[1])) return(NA_character_)
    toml_str(s, "path")
  }, "")
  files <- list(lib = if (is.na(lib)) "src/lib.rs" else lib)
  for (f in c(build, bins[!is.na(bins)])) if (!is.na(f)) files[[length(files) + 1]] <- f
  for (i in seq_along(files)) {
    f <- file.path(to, files[[i]])
    dir.create(dirname(f), showWarnings = FALSE, recursive = TRUE)
    writeLines(if (i == 1) character() else "fn main() {}", f)
  }
  orig <- jsonlite::fromJSON(file.path(from, ".cargo-checksum.json"))
  checksum(to, orig$package)
}

# 4. the crates that are built
winsys_features <- function(version) {
  x <- tree("x86_64-pc-windows-gnu", c("-e", "features", "-i", paste0("windows-sys@", version)))
  unique(sub('.*windows-sys feature "([^"]+)".*', "\\1", grep('windows-sys feature "', x, value = TRUE)))
}
for (d in needed) {
  file.copy(file.path(vd, d), out, recursive = TRUE)
  to <- file.path(out, d)
  top <- list.files(to, all.files = TRUE, no.. = TRUE)
  junk <- top[top %in% c("tests", "benches", "fuzz", "Cargo.toml.orig", "Cargo.lock") |
                grepl("^(CHANGELOG|CHANGES|RELEASES)", top, ignore.case = TRUE)]
  junk <- junk[!dir.exists(file.path(to, junk)) | junk %in% c("tests", "benches", "fuzz")]
  for (j in junk) rm_in_work(file.path(to, j))

  if (startsWith(d, "aws-lc-sys-")) {
    keep <- unique(unlist(lapply(awslc_lists, function(l) {
      txt <- readLines(file.path(to, "builder", "cc_builder", paste0(l, ".rs")), warn = FALSE)
      unlist(regmatches(txt, gregexpr('(?<=")[^"]+(?=")', txt, perl = TRUE)))
    })))
    base <- file.path(to, "aws-lc")
    rel <- list.files(base, recursive = TRUE)
    gen_dir <- ifelse(startsWith(rel, "generated-src/"), sub("^generated-src/([^/]+).*", "\\1", rel), NA)
    test_re <- "(_test\\.(cc|c|h)$|/test/|/testdata/|test_vectors|_tests?\\.txt$)"
    drop <- (grepl("\\.(S|asm)$", rel) & !rel %in% keep) |
      (!is.na(gen_dir) & !gen_dir %in% c(awslc_gen, "err_data.c")) |
      grepl(test_re, rel)
    for (f in rel[drop]) rm_in_work(file.path(base, f))
    # every non-test source the kept platforms' builders list must survive the
    # pruning (aws-lc-sys's builder skips missing files without a word)
    listed <- keep[grepl("\\.(S|asm|c|cc)$", keep) & !grepl(test_re, keep)]
    gone <- listed[!file.exists(file.path(base, listed))]
    if (length(gone)) stop("aws-lc-sys: pruned files its builder lists, e.g. ", paste(head(gone, 3), collapse = ", "), call. = FALSE)
    b <- list.files(file.path(to, "src"), pattern = "_crypto\\.rs$")
    for (f in b[!sub("_crypto\\.rs$", "", b) %in% awslc_bind]) rm_in_work(file.path(to, "src", f))
  }
  if (startsWith(d, "windows-sys-")) {
    feats <- winsys_features(sub("^windows-sys-", "", d))
    base <- file.path(to, "src", "Windows")
    mods <- list.dirs(base, full.names = FALSE, recursive = TRUE)
    mods <- mods[nzchar(mods)]
    mods <- mods[order(nchar(mods))]  # parents first
    for (m in mods) {
      if (!dir.exists(file.path(base, m))) next  # parent already removed
      if (!gsub("/", "_", m) %in% feats) rm_in_work(file.path(base, m))
    }
  }
  orig <- jsonlite::fromJSON(file.path(to, ".cargo-checksum.json"))
  checksum(to, orig$package)
}

# 5. the archive
tarball <- file.path(work, "vendor.tar")
gnu_tar <- any(grepl("GNU tar", run("tar", "--version")))
tar_args <- c(if (gnu_tar) c("--sort=name", "--mtime=@0", "--owner=0", "--group=0", "--numeric-owner"),
              "-cf", tarball, "vendor")
invisible(run("tar", tar_args, wd = file.path(work, "out")))
invisible(run("xz", c("-9e", "-T1", "-f", tarball)))
dest <- file.path(pkg_root, "src", "rust")
invisible(file.copy(paste0(tarball, ".xz"), file.path(dest, "vendor.tar.xz"), overwrite = TRUE))
# config for CARGO_HOME=src/.cargo (Makevars): paths are relative to src/
write_source_config(file.path(dest, "vendor-config.toml"), "rust/vendor")
size <- file.size(file.path(dest, "vendor.tar.xz"))
message(sprintf("src/rust/vendor.tar.xz: %.1f MB (%d crates built, %d stubs)",
                size / 2^20, length(needed), length(stubs)))

# 6. offline test build against the archive, this platform only
if (do_check) {
  chk <- file.path(work, "check")
  invisible(copy_crate_src(chk))
  invisible(run("tar", c("-xf", file.path(dest, "vendor.tar.xz")), wd = chk))
  write_source_config(file.path(chk, ".cargo", "config.toml"), "vendor")
  home <- file.path(work, "cargo-home"); dir.create(home)
  message("offline test build (cargo check, empty CARGO_HOME) ...")
  run("cargo", c("check", "--offline", "--locked", "--ignore-rust-version", "--no-default-features",
                 "--features", features, "--lib", "--target-dir", file.path(work, "target")),
      wd = chk, env = c(paste0("CARGO_HOME=", home), "CARGO_NET_OFFLINE=true"))
  message("offline test build: OK")
}
