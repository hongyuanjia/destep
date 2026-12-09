#!/usr/bin/env Rscript

# Stage a clean copy of the repository excluding local-only paths (.git/,
# .git/info/exclude entries, .scratch/, inst/validation/, build outputs) before
# running R CMD build and R CMD check --no-manual --no-vignettes.

args <- commandArgs(trailingOnly = TRUE)
no_tests <- "--no-tests" %in% args

tmp_root <- tempfile("destep-clean-check-")
src_dir <- file.path(tmp_root, "src")
out_dir <- file.path(tmp_root, "out")
dir.create(src_dir, recursive = TRUE)
dir.create(out_dir, recursive = TRUE)
on.exit(unlink(tmp_root, recursive = TRUE), add = TRUE)

rsync_bin <- Sys.which("rsync")
if (!nzchar(rsync_bin)) {
    stop("rsync is required by tools/check-clean.R.", call. = FALSE)
}

rsync_args <- c(
    "-a",
    "--exclude=.scratch",
    "--exclude=.git",
    "--exclude=inst/validation",
    "--exclude=*.Rcheck",
    "--exclude=destep_*.tar.gz",
    if (file.exists(".git/info/exclude")) "--exclude-from=.git/info/exclude",
    "./",
    paste0(src_dir, "/")
)

rsync_status <- system2(rsync_bin, args = rsync_args)
if (rsync_status != 0L) {
    quit(status = rsync_status)
}

r_bin <- file.path(R.home("bin"), "R")
old_wd <- getwd()
on.exit(setwd(old_wd), add = TRUE)
setwd(out_dir)

build_status <- system2(
    r_bin,
    args = c("CMD", "build", "--no-build-vignettes", src_dir)
)
if (build_status != 0L) {
    quit(status = build_status)
}

tarballs <- list.files(
    out_dir,
    pattern = "^destep_.*\\.tar\\.gz$",
    full.names = TRUE
)
if (length(tarballs) != 1L) {
    stop(
        sprintf("Expected 1 built tarball, found %d.", length(tarballs)),
        call. = FALSE
    )
}

check_args <- c(
    "CMD",
    "check",
    "--no-manual",
    "--no-vignettes",
    if (no_tests) "--no-tests",
    "-o",
    out_dir,
    tarballs[[1L]]
)
check_status <- system2(r_bin, args = check_args)
quit(status = check_status)
