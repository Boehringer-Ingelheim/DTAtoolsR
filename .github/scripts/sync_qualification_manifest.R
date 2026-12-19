#!/usr/bin/env Rscript
# Keep the installed-file manifest that the installation qualification checks.
#
# The IQ stage compares the files it finds in the installed package against
# this manifest, so that a deployment can prove the bytes on the target machine
# are the bytes that were released. That claim only means something if the
# manifest is generated from the repository rather than from the installation
# it is meant to check, which is what this script does.
#
#   Rscript .github/scripts/sync_qualification_manifest.R            # write
#   Rscript .github/scripts/sync_qualification_manifest.R --check    # verify
#
# `--check` is what the r-style workflow runs: it fails, and does not fix, so
# that a change to inst/ arrives together with the manifest describing it.

args <- commandArgs(trailingOnly = TRUE)
check_only <- "--check" %in% args

manifest_path <- "inst/qualification/baseline/inst-files.sha256"

# sha256 only. R < 4.5 has no tools::sha256sum, and a manifest written there
# with md5 would quietly replace the released baseline, so stop instead.
if (!exists("sha256sum", asNamespace("tools"))) {
  stop(
    "sync_qualification_manifest.R needs tools::sha256sum (R >= 4.5); this is R ",
    getRversion(), ".",
    call. = FALSE
  )
}
hash_fun <- get("sha256sum", asNamespace("tools"))
algorithm <- "sha256"

# Hidden files are pinned too, since R CMD build ships most of them (.hidden,
# .lintr, .github/..., a nested .cfg/...). It does not ship all of them, and a
# manifest line for a file the installed package lacks fails IQ-ENV-016 there
# although `--check` here passes. So a file R CMD build leaves out is refused,
# by name, rather than pinned.
#
# The manifest cannot describe itself. Everything else under baseline/ is
# measured on the machine that runs the qualification rather than released
# with the package, so the whole directory is excluded.
paths <- list.files(
  "inst",
  recursive = TRUE, all.files = TRUE, include.dirs = TRUE
)
paths <- paths[!startsWith(paths, "qualification/baseline/")]
is_dir <- dir.exists(file.path("inst", paths))
files <- paths[!is_dir]

# R's own rule for what R CMD build removes: the block of
# tools:::.build_packages() (R 4.5.1) that starts `exclude <- inRbuildignore(
# allfiles, pkgdir)`, with R's own lists. It is the default patterns plus this
# package's .Rbuildignore, the version-control directories, and fixed names
# such as .gitignore, .gitattributes, .Rhistory, .Renviron, .Rprofile and
# .htaccess. A directory that is removed takes everything under it along.
build_removes <- function(paths, is_dir) {
  tools_ns <- asNamespace("tools")
  needed <- c("inRbuildignore", ".hidden_file_exclusions", ".vc_dir_names")
  have <- vapply(needed, exists, logical(1), envir = tools_ns, inherits = FALSE)
  if (!all(have)) {
    stop(
      "R has no tools:::", paste(needed[!have], collapse = ", tools:::"),
      "; update build_removes() in sync_qualification_manifest.R.",
      call. = FALSE
    )
  }
  allfiles <- file.path("inst", paths)
  bases <- basename(allfiles)
  removed <- get("inRbuildignore", tools_ns)(allfiles, ".") |
    (is_dir & (bases %in% c("check", "chm", get(".vc_dir_names", tools_ns)))) |
    (is_dir & grepl("([Oo]ld|\\.Rcheck)$", bases)) |
    bases %in% c("Read-and-delete-me", "GNUMakefile") |
    startsWith(bases, "._") |
    endsWith(allfiles, "inst/doc/.Rinstignore") |
    endsWith(allfiles, "inst/doc/.build.timestamp") |
    bases %in% get(".hidden_file_exclusions", tools_ns)
  gone <- paste0(allfiles[removed & is_dir], "/")
  if (length(gone) == 0) {
    return(removed)
  }
  removed | vapply(
    allfiles,
    function(p) any(startsWith(p, gone)),
    logical(1),
    USE.NAMES = FALSE
  )
}
left_out <- paths[build_removes(paths, is_dir) & !is_dir]
if (length(left_out) > 0) {
  stop(
    "R CMD build leaves these out of the package, so the installed copy would not have them: ",
    paste(file.path("inst", left_out), collapse = ", "),
    ". Remove them from inst/.",
    call. = FALSE
  )
}
# Radix ordering, so the file is byte-identical whatever locale it was written
# in. The default collation on this project's development machines is not the
# C collation continuous integration uses.
files <- sort(files, method = "radix")

hashes <- unname(vapply(file.path("inst", files), hash_fun, character(1)))
# sha256sum() gives NA for a file it cannot read. Written as a line, the NA
# would be reproduced by `--check` on the same machine and pass.
if (anyNA(hashes)) {
  stop(
    "could not hash: ", paste(files[is.na(hashes)], collapse = ", "),
    call. = FALSE
  )
}
lines <- c(
  sprintf(
    "# %s of every file under inst/, except qualification/baseline/.",
    algorithm
  ),
  "# Regenerate with: Rscript .github/scripts/sync_qualification_manifest.R",
  sprintf("%s  %s", hashes, files)
)

if (check_only) {
  if (!file.exists(manifest_path)) {
    cat("sync_qualification_manifest.R: the manifest does not exist.\n")
    cat("Create it with: Rscript .github/scripts/sync_qualification_manifest.R\n")
    quit(status = 1)
  }
  current <- readLines(manifest_path, warn = FALSE)
  if (!identical(current, lines)) {
    old <- setdiff(current, lines)
    new <- setdiff(lines, current)
    cat("sync_qualification_manifest.R: the manifest is out of date.\n\n")
    if (length(old)) {
      cat("No longer matching:\n")
      cat(paste0("  ", utils::head(old, 20), "\n"), sep = "")
    }
    if (length(new)) {
      cat("Now expected:\n")
      cat(paste0("  ", utils::head(new, 20), "\n"), sep = "")
    }
    cat("\nRegenerate with: Rscript .github/scripts/sync_qualification_manifest.R\n")
    quit(status = 1)
  }
  cat(sprintf(
    "sync_qualification_manifest.R: OK -- %d files match the manifest.\n",
    length(files)
  ))
} else {
  dir.create(dirname(manifest_path), recursive = TRUE, showWarnings = FALSE)
  # Through a binary connection, so the file is LF on every platform. A text
  # connection on Windows writes CRLF, which .gitattributes then normalises in
  # the index -- leaving a working copy that differs from what was committed
  # and a `mixed-line-ending` hook that rejects the commit. `.github/scripts/
  # style.R` repairs the same thing after styler for the same reason.
  con <- file(manifest_path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeLines(lines, con, sep = "\n")
  close(con)
  cat(sprintf(
    "sync_qualification_manifest.R: wrote %s (%d files, %s).\n",
    manifest_path, length(files), algorithm
  ))
}
