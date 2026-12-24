# Installation qualification for the installed system and environment.
# REQ-ENV-001 .. REQ-ENV-025.
#
# Every other stage calls into one particular copy of the package on one
# particular machine and trusts that copy to be what it claims to be. This
# file is what earns that trust: it is the only stage that looks at the
# installation itself rather than at the behaviour of the code inside it, so
# it is where a wrong version, a missing dependency, an unsupported R, or a
# file quietly altered after release would first become visible.

# No portable base-R accessor reports free disk space, so this asks the one
# platform tool that ships everywhere R does. NA when it gives no number.
qa_env_free_disk_bytes <- function(path) {
  free <- tryCatch(
    {
      if (.Platform$OS.type == "windows") {
        drive <- substr(normalizePath(path, winslash = "/", mustWork = FALSE), 1, 2)
        command <- sprintf("([System.IO.DriveInfo]'%s').AvailableFreeSpace", drive)
        as.numeric(system2(
          "powershell", c("-NoProfile", "-NonInteractive", "-Command", shQuote(command)),
          stdout = TRUE, stderr = FALSE
        ))
      } else {
        out <- system2("df", c("-Pk", shQuote(path)), stdout = TRUE)
        as.numeric(strsplit(trimws(out[[2]]), "\\s+")[[1]][[4]]) * 1024
      }
    },
    error = function(e) NA_real_,
    warning = function(w) NA_real_
  )
  if (length(free) != 1) NA_real_ else free
}

# The entries of one DESCRIPTION field ("pkg (>= 1.0), other") that this
# installation does not meet. Compared here with base R, so that no helper of
# the package decides whether the package is satisfied.
qa_unmet <- function(declared) {
  entries <- trimws(strsplit(declared, ",")[[1]])
  entries <- entries[nzchar(entries)]
  met <- vapply(entries, function(entry) {
    name <- trimws(sub("\\(.*$", "", entry))
    version <- if (name == "R") getRversion() else tryCatch(utils::packageVersion(name), error = function(e) NULL)
    if (is.null(version)) {
      return(FALSE)
    }
    if (!grepl("(", entry, fixed = TRUE)) {
      return(TRUE)
    }
    version >= package_version(sub("^.*\\(\\s*>=\\s*([0-9.-]+)\\s*\\).*$", "\\1", entry))
  }, logical(1))
  as.character(entries[!met])
}

test_that("IQ-ENV-001 | installed Version matches the suite's declared package_version | REQ-ENV-001", {
  installed <- as.character(utils::packageVersion("DTAtools"))
  index <- qual_read_index(qa_suite_root())
  qa_step(
    "the installed Version equals _index.yaml's package_version",
    index$package_version, installed
  )
})

test_that("IQ-ENV-002 | build, packaging and source-revision fields are recorded | REQ-ENV-002", {
  desc <- utils::packageDescription("DTAtools")
  sha <- desc$RemoteSha %||% desc$GithubSHA1 %||% NA_character_
  qa_check(
    "the Built field is recorded when present",
    TRUE,
    detail = desc$Built %||% "not present (not an R CMD INSTALL build)"
  )
  qa_check(
    "the Packaged field is recorded when present",
    TRUE,
    detail = desc$Packaged %||% "not present"
  )
  qa_check(
    "the source revision (RemoteSha or GithubSHA1) is recorded when present",
    TRUE,
    detail = if (is.na(sha)) "not present (not a remotes/pak GitHub install)" else sha
  )
})

test_that("IQ-ENV-003 | the running R version satisfies the package's declared minimum | REQ-ENV-003", {
  depends <- trimws(strsplit(utils::packageDescription("DTAtools")$Depends, ",")[[1]])
  r_entry <- depends[grepl("^R\\s*\\(>=", depends)]
  qa_step("one Depends: R (>= ...) entry is declared", 1L, length(r_entry))
  qa_step(
    sprintf("the running R (%s) meets %s", getRversion(), r_entry[[1]]),
    character(0), qa_unmet(r_entry)
  )
})

test_that("IQ-ENV-004 | the platform, OS and architecture are recorded | REQ-ENV-004", {
  qa_check(
    "the R platform triple is recorded",
    nzchar(R.version$platform),
    detail = R.version$platform
  )
  qa_check(
    "the CPU architecture is recorded",
    nzchar(R.version$arch),
    detail = R.version$arch
  )

  os <- utils::osVersion
  qa_check(
    "the operating system version string is recorded",
    !is.na(os) && nzchar(os),
    detail = if (is.na(os)) "unavailable" else os
  )
})

# The verdict qual_dependency_check() writes into the evidence, by package.
qa_recorded <- function(field) {
  rows <- qual_dependency_check()
  rows <- rows[rows$field == field, ]
  stats::setNames(rows$satisfied, rows$package)
}
qa_entries <- function(declared) {
  entries <- trimws(strsplit(declared, ",")[[1]])
  entries <- entries[nzchar(entries)]
  stats::setNames(entries, trimws(sub("\\(.*$", "", entries)))
}

test_that("IQ-ENV-005 | every Depends package is installed and satisfies its minimum version | REQ-ENV-005 | tags: white-box", {
  declared <- utils::packageDescription("DTAtools")$Depends
  qa_check("at least the R and S7 Depends entries are declared", length(strsplit(declared, ",")[[1]]) >= 2)
  qa_step("every Depends package is installed and meets its declared minimum", character(0), qa_unmet(declared))
  # The comparison has to be able to say no.
  qa_step(
    "a minimum nothing meets, and a package that is not there, are named",
    c("stats (>= 999.0)", "noSuchPackage"), qa_unmet("stats (>= 999.0), utils, noSuchPackage")
  )
  packages <- names(qa_entries(declared))
  qa_step(
    "the record that goes into the evidence calls each of them satisfied",
    stats::setNames(rep(TRUE, length(packages)), packages), qa_recorded("Depends")
  )
})

test_that("IQ-ENV-006 | every Imports package is installed and satisfies its minimum version | REQ-ENV-006 | tags: white-box", {
  declared <- utils::packageDescription("DTAtools")$Imports
  qa_check("at least one Imports entry is declared", !is.null(declared) && nzchar(declared))
  qa_step("every Imports package is installed and meets its declared minimum", character(0), qa_unmet(declared))
  entries <- qa_entries(declared)
  qa_step(
    "the record that goes into the evidence calls each of them satisfied",
    stats::setNames(rep(TRUE, length(entries)), names(entries)), qa_recorded("Imports")
  )

  # That record has to be able to say no: every package version is read as
  # 0.0.1, which is below any declared minimum.
  # Only while the record is made: qual_safe() also serves the run itself.
  as_old <- testthat::with_mocked_bindings(
    qa_recorded("Imports"),
    qual_safe = function(expr, default = NA) "0.0.1", .package = "DTAtools"
  )
  has_minimum <- grepl("(", entries, fixed = TRUE)
  qa_check("at least one Imports entry declares a minimum", any(has_minimum))
  qa_step(
    "then exactly the entries with a minimum are recorded as not satisfied",
    stats::setNames(!has_minimum, names(entries)), as_old
  )
})

test_that("IQ-ENV-007 | the Suggests package inventory is recorded without requiring presence | REQ-ENV-007", {
  deps <- qual_dependency_check()
  rows <- deps[deps$field == "Suggests", , drop = FALSE]
  declared <- trimws(sub("\\(.*$", "", strsplit(utils::packageDescription("DTAtools")$Suggests, ",")[[1]]))
  qa_check("at least one Suggests package is declared", length(declared[nzchar(declared)]) > 0)
  qa_step("every declared Suggests package is in the inventory", declared[nzchar(declared)], rows$package)

  inventory <- paste(
    sprintf("%s(%s)", rows$package, ifelse(rows$installed, "present", "absent")),
    collapse = ", "
  )
  qa_check(
    "presence or absence of every Suggests package is recorded",
    TRUE,
    detail = inventory
  )
})

test_that("IQ-ENV-008 | locale, time zone and native encoding are recorded | REQ-ENV-008", {
  loc <- Sys.getlocale()
  qa_check("the process locale is recorded", nzchar(loc), detail = loc)

  tz <- qual_safe(Sys.timezone(), NA_character_)
  qa_check(
    "the system time zone is recorded",
    !is.na(tz) && nzchar(tz),
    detail = if (is.na(tz)) "unavailable" else tz
  )

  # Read through the package helper rather than from l10n_info() directly:
  # the native encoding is reported under `codeset` on Unix and `codepage` on
  # Windows, and a check that knows only one of them records "unknown" on half
  # the systems this package is deployed to.
  enc <- qual_native_encoding()
  qa_check(
    "the native encoding is recorded",
    length(enc) == 1 && !is.na(enc) && nzchar(enc),
    detail = enc
  )
})

test_that("IQ-ENV-009 | the Arrow version in use is recorded | REQ-ENV-009", {
  version <- as.character(arrow::arrow_info()$version)
  qa_check(
    "the Arrow C++ library version is recorded",
    length(version) == 1 && nzchar(version),
    detail = version
  )
})

test_that("IQ-ENV-010 | Arrow provides the dataset, acero and gzip capabilities the package relies on | REQ-ENV-010", {
  caps <- arrow::arrow_info()$capabilities
  qa_check("the dataset capability is available", isTRUE(caps[["dataset"]]))
  qa_check("the acero compute capability is available", isTRUE(caps[["acero"]]))
  qa_check("the gzip codec is available", isTRUE(caps[["gzip"]]))
})

test_that("IQ-ENV-011 | set_dta_compute_threads() round-trips a thread count | REQ-ENV-011", {
  qa_requires("arrow")
  original <- arrow::cpu_count()
  target <- if (identical(original, 3L)) 4L else 3L

  previous <- set_dta_compute_threads(target)
  qa_step("the previously active thread count is returned", original, previous)
  qa_step("the thread count is updated to the requested value", target, arrow::cpu_count())

  set_dta_compute_threads(previous)
  qa_step("the thread count is restored to its original value", original, arrow::cpu_count())
})

test_that("IQ-ENV-012 | the DTAtools namespace loads | REQ-ENV-012", {
  qa_check("the DTAtools namespace reports itself loaded", isNamespaceLoaded("DTAtools"))

  ns <- tryCatch(getNamespace("DTAtools"), error = function(e) NULL)
  qa_check("the namespace environment is reachable", is.environment(ns))
})

test_that("IQ-ENV-013 | every create_example_* constructor builds its class | REQ-ENV-013", {
  # Discovered from the frozen export list rather than hand-listed, so a
  # constructor added later is exercised without this file being edited to
  # know its name.
  api <- qual_read_api(qa_suite_root())
  ctors <- sort(grep("^create_example_", api, value = TRUE))
  qa_check("at least one create_example_* constructor is exported", length(ctors) > 0)

  for (ctor in ctors) {
    expected_class <- paste0("DTAtools::", sub("^create_example_", "", ctor))
    built <- tryCatch(do.call(ctor, list()), error = function(e) e)
    qa_check(
      sprintf("%s() builds an instance of %s", ctor, expected_class),
      !inherits(built, "error") && inherits(built, expected_class)
    )
  }
})

test_that("IQ-ENV-014 | the exported API matches the frozen manifest | REQ-ENV-014", {
  api <- qual_read_api(qa_suite_root())
  exports <- getNamespaceExports("DTAtools")
  qa_step(
    "getNamespaceExports(\"DTAtools\") equals the frozen _api.yaml list",
    sort(api, method = "radix"), sort(exports, method = "radix")
  )
})

test_that("IQ-ENV-015 | installed files match their recorded MD5 checksums | REQ-ENV-015", {
  # An installed library holds an MD5 file only when the installation wrote
  # one. R writes it when `R CMD INSTALL --build` packages a binary on Windows,
  # and a package installed from such a binary carries it. A source install
  # does not otherwise -- on Linux and macOS not even with --build -- and
  # neither does a tarball built with `R CMD build --md5`: that manifest stays
  # in the tarball. The absence therefore says nothing about whether the
  # installation is sound, only that this check has nothing to compare against;
  # IQ-ENV-016 checks the installed inst/ tree against its own manifest.
  result <- tools::checkMD5sums("DTAtools")
  if (is.na(result)) {
    testthat::skip(paste(
      "no MD5 manifest in the installed library: R writes one for a Windows",
      "binary or `R CMD INSTALL --build` on Windows only. IQ-ENV-016 checks",
      "the installed inst/ tree against its own manifest (R 4.5 or later)."
    ))
  }
  qa_check("tools::checkMD5sums(\"DTAtools\") reports every file intact", isTRUE(result))
})

test_that("IQ-ENV-016 | installed inst/ files match the baseline sha256 manifest | REQ-ENV-016", {
  manifest_path <- file.path(qa_suite_root(), "baseline", "inst-files.sha256")
  lines <- if (file.exists(manifest_path)) readLines(manifest_path, warn = FALSE) else character(0)
  # The manifest names the algorithm it was written with in its header. Hash
  # with that one: an R without sha256sum (< 4.5) must not compare md5 against
  # sha256 and report every file as altered.
  algo <- sub("^# ([a-z0-9]+) of .*$", "\\1", grep("^# [a-z0-9]+ of ", lines, value = TRUE)[1])
  # The manifest is the whole evidence base of this check. Losing it, or the
  # header that says how it was written, is a failure and never a skip:
  # otherwise damaging one file would switch the integrity check off.
  readable <- qa_check(
    "baseline/inst-files.sha256 is installed and its header names its hash algorithm",
    algo %in% c("sha256", "md5")
  )
  if (!readable) {
    return(invisible())
  }
  if (identical(algo, "sha256") && !qual_has_sha256()) {
    testthat::skip("the baseline manifest is sha256 and this R (< 4.5) has no tools::sha256sum")
  }
  lines <- lines[!startsWith(lines, "#") & nzchar(lines)]
  # A manifest cut down to its header would otherwise report that all 0 files match.
  qa_check("the manifest lists files", length(lines) > 0)
  expected_hash <- sub("  .*$", "", lines)
  rel_path <- sub("^[0-9a-f]+  ", "", lines)

  resolved <- vapply(rel_path, function(p) system.file(p, package = "DTAtools"), character(1))
  missing <- rel_path[!nzchar(resolved)]
  qa_step("every manifest path resolves to an installed file", character(0), missing)

  present <- nzchar(resolved)
  actual_hash <- rep(NA_character_, length(resolved))
  actual_hash[present] <- vapply(resolved[present], qual_hash_one, character(1), algo = algo)
  mismatched <- rel_path[present][expected_hash[present] != actual_hash[present]]
  qa_step(
    sprintf("all %d manifest-listed files under inst/ match their recorded hash", sum(present)),
    character(0), mismatched
  )
})

# The files under `dir`, the installed `tree`, that the manifest does not list.
qa_unlisted_files <- function(dir, tree, listed) {
  setdiff(sprintf("%s/%s", tree, list.files(dir, recursive = TRUE, all.files = TRUE)), listed)
}

test_that("IQ-ENV-025 | the installed shiny/ and extdata/ trees hold no file the manifest does not list | REQ-ENV-025", {
  manifest_path <- file.path(qa_suite_root(), "baseline", "inst-files.sha256")
  lines <- if (file.exists(manifest_path)) readLines(manifest_path, warn = FALSE) else character(0)
  listed <- sub("^[0-9a-f]+  ", "", lines[!startsWith(lines, "#")])
  for (tree in c("shiny", "extdata")) {
    dir <- system.file(tree, package = "DTAtools")
    qa_check(sprintf("the %s/ tree is installed", tree), nzchar(dir))
    qa_step(
      sprintf("%s/ holds no file the manifest does not list", tree),
      character(0), qa_unlisted_files(dir, tree, listed)
    )
  }

  # The comparison has to be able to find one.
  planted <- qa_tempdir()
  writeLines("x", file.path(planted, "listed.R"))
  writeLines("x", file.path(planted, ".added.R"))
  qa_step(
    "a file added to a tree is named, a hidden one too",
    "shiny/.added.R", qa_unlisted_files(planted, "shiny", "shiny/listed.R")
  )
})

test_that("IQ-ENV-018 | every exported symbol has a documented alias | REQ-ENV-018", {
  db <- tryCatch(tools::Rd_db("DTAtools"), error = function(e) NULL)
  if (is.null(db) || length(db) == 0) {
    testthat::skip("no installed Rd database available (source or development install)")
  }

  rd_tags <- get("RdTags", envir = asNamespace("tools"))
  aliases <- unique(unlist(lapply(db, function(rd) {
    tags <- rd_tags(rd)
    vapply(rd[tags == "\\alias"], function(x) as.character(x[[1]]), character(1))
  })))
  exports <- getNamespaceExports("DTAtools")
  undocumented <- setdiff(exports, aliases)
  qa_step(
    "every exported symbol has a help alias in tools::Rd_db(\"DTAtools\")",
    character(0), undocumented
  )
})

test_that("IQ-ENV-019 | at least one vignette is installed | REQ-ENV-019", {
  # An installation made straight from a source directory builds no vignette and
  # fails here: install the built package.
  n <- NROW(vignette(package = "DTAtools")$results)
  qa_check(sprintf("%d vignette(s) are installed", n), n > 0)
})

test_that("IQ-ENV-020 | documented package options are in force at their defaults | REQ-ENV-020 | tags: white-box", {
  # Names and defaults pinned by reading every getOption("DTAtools....") call
  # under R/ directly (see REQ-ENV-020's source field for file:line), not
  # copied from documentation that could itself have drifted from the code.
  defaults <- list(
    DTAtools.stream = "auto",
    DTAtools.stream_threshold = 512 * 1024^2,
    DTAtools.stream_block_size = 8388608L,
    DTAtools.transcode_block_bytes = 4194304L,
    DTAtools.stream_batch_rows = 131072L,
    DTAtools.max_errors = 10000L,
    DTAtools.benchmark = FALSE,
    DTAtools.use_arrow_compute = FALSE,
    DTAtools.arrow_min_rows = 100000L,
    DTAtools.stream_arrow_numeric = TRUE,
    DTAtools.stream_arrow_numeric_min_rows = 20000L,
    DTAtools.stream_arrow_unique = TRUE,
    DTAtools.progress_seconds = 30,
    DTAtools.container_max_members = 10000L,
    DTAtools.container_max_bytes = 1e13,
    DTAtools.container_max_member_bytes = 1e13,
    DTAtools.container_max_ratio = 1100
  )
  # The observed side is the default the installed package code itself
  # supplies, not the pinned value: with the option unset, every
  # getOption(<name>, <default>) call site in the package namespace (function
  # bodies and argument defaults) is read and its default evaluated. A changed
  # package default therefore no longer passes by echoing this test back.
  ns <- asNamespace("DTAtools")
  site_defaults <- function(name) {
    found <- list()
    walk <- function(e) {
      if (is.call(e) && identical(e[[1]], quote(getOption)) && length(e) >= 3 &&
        identical(e[[2]], name)) {
        found[[length(found) + 1L]] <<- eval(e[[3]], ns)
      }
      # The arguments of a nested function are a pairlist, not a call. lapply,
      # so an empty argument (x[1, ]) arrives as a missing one.
      if (is.call(e) || is.pairlist(e)) {
        lapply(as.list(e), function(el) if (!missing(el)) walk(el))
      }
    }
    # Functions, plus the S7 methods registered on each generic (stored in
    # nested environments hanging off the generic, not in the namespace).
    visit <- function(obj) {
      if (is.environment(obj)) {
        return(lapply(mget(ls(obj, all.names = TRUE), obj), visit))
      }
      if (!is.function(obj)) {
        return(invisible())
      }
      walk(body(obj))
      lapply(as.list(formals(obj)), function(a) if (!missing(a)) walk(a))
      if (is.environment(attr(obj, "methods"))) visit(attr(obj, "methods"))
      invisible()
    }
    for (obj in mget(ls(ns, all.names = TRUE), ns, ifnotfound = list(NULL))) visit(obj)
    found
  }
  # The list above is complete: every option the package reads is in it, or is
  # one of the two that have no default (unset, temporary files go to tempdir()
  # and no qualification is running).
  # Every string and name that begins "DTAtools.", in bodies and arguments,
  # nested functions included, so that options()[[...]], options()$... and a
  # name pasted onto the prefix are seen as getOption() is. A name assembled
  # from smaller pieces is not.
  read <- character(0)
  collect <- function(e) {
    if (is.character(e) || is.name(e)) {
      text <- as.character(e)
      read <<- union(read, text[!is.na(text) & startsWith(text, "DTAtools.")])
    }
    if (is.call(e) || is.pairlist(e)) {
      lapply(as.list(e), function(el) if (!missing(el)) collect(el))
    }
  }
  scan <- function(obj) {
    if (is.environment(obj)) {
      return(lapply(mget(ls(obj, all.names = TRUE), obj), scan))
    }
    if (!is.function(obj)) {
      return(invisible())
    }
    collect(body(obj))
    lapply(as.list(formals(obj)), function(a) if (!missing(a)) collect(a))
    if (is.environment(attr(obj, "methods"))) scan(attr(obj, "methods"))
    invisible()
  }
  for (obj in mget(ls(ns, all.names = TRUE), ns, ifnotfound = list(NULL))) scan(obj)
  qa_step(
    "the package reads exactly the options listed here",
    sort(c(names(defaults), "DTAtools.temp_dir", "DTAtools.qualification"), method = "radix"),
    sort(read, method = "radix")
  )
  withr::local_options(DTAtools.temp_dir = NULL)
  qa_step("unset, DTAtools.temp_dir leaves temporary files in tempdir()", tempdir(), dta_temp_dir())

  for (name in names(defaults)) {
    withr::local_options(stats::setNames(list(NULL), name))
    sites <- site_defaults(name)
    qa_check(sprintf("%s has at least one getOption() site in the package", name), length(sites) > 0)
    qa_step(
      sprintf("%s is in force at its documented default", name),
      defaults[[name]], unique(sites)[[1]]
    )
    qa_step(
      sprintf("%s has the same default at every call site", name),
      1L, length(unique(sites))
    )
  }
})

test_that("IQ-ENV-021 | the output directory and tempdir() are writable | REQ-ENV-021", {
  out_dir <- qa_tempdir()
  probe <- file.path(out_dir, "write-probe.txt")
  wrote_out <- isTRUE(tryCatch(
    {
      writeLines("qualification write probe", probe)
      file.exists(probe)
    },
    error = function(e) FALSE
  ))
  qa_check("a fresh output directory accepts a written file", wrote_out)

  tmp_probe <- file.path(tempdir(), paste0("qa-env-write-probe-", Sys.getpid(), ".txt"))
  on.exit(unlink(tmp_probe), add = TRUE)
  wrote_tmp <- isTRUE(tryCatch(
    {
      writeLines("qualification write probe", tmp_probe)
      file.exists(tmp_probe)
    },
    error = function(e) FALSE
  ))
  qa_check("tempdir() accepts a written file", wrote_tmp)
})

test_that("IQ-ENV-022 | free disk space is recorded | REQ-ENV-022", {
  free_bytes <- qa_env_free_disk_bytes(tempdir())
  qa_skip_unless_recorded(free_bytes, paste("the free disk space of", tempdir()))
  qa_check(
    "free disk space at the write location is recorded",
    free_bytes > 0,
    detail = sprintf("%.1f GB free", free_bytes / 1024^3)
  )
})

test_that("IQ-ENV-023 | pandoc and a headless browser are recorded without being required | REQ-ENV-023", {
  pandoc_ok <- isTRUE(qual_safe(rmarkdown::pandoc_available(), FALSE))
  qa_check(
    "pandoc availability is recorded",
    TRUE,
    detail = if (pandoc_ok) {
      paste("available, version", as.character(qual_safe(rmarkdown::pandoc_version(), NA)))
    } else {
      "not available"
    }
  )

  browser <- NA_character_
  if (requireNamespace("chromote", quietly = TRUE)) {
    found <- qual_safe(chromote::find_chrome(), NA_character_)
    if (length(found) == 1 && !is.na(found) && nzchar(found)) browser <- found
  }
  qa_check(
    "a browser for the application's browser tests is recorded",
    TRUE,
    detail = if (is.na(browser)) "not available" else browser
  )
})

test_that("IQ-ENV-024 | a PDF export backend is recorded without being required | REQ-ENV-024", {
  # Unguarded: an error from the probe fails the case.
  backend <- dta_pdf_backend()
  qa_check(
    "dta_pdf_backend() reports NULL, or a list naming the first of the backends it found",
    is.null(backend) || (
      is.list(backend) && isTRUE(backend$name %in% c("word", "libreoffice", "tinytex", "pandoc")) &&
        identical(backend$name, backend$available[[1]])
    ),
    detail = if (is.null(backend)) "no PDF backend available" else backend$name
  )
})
