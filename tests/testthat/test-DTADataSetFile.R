test_that("DTADataSetFile validates readable, non-empty files", {
  path <- tempfile(fileext = ".txt")
  writeLines("hello world", path)

  ds <- DTADataSetFile(id = "notes", paths = path)
  ds <- check(ds, quiet = TRUE)

  status <- validation_status(ds)
  expect_equal(status$table, basename(path))
  expect_equal(status$status, "validated")
  expect_true(status$ok)

  res <- results(ds)
  expect_equal(nrow(res), 1)
  expect_equal(res$target, basename(path))
  expect_equal(res$status, "validated")

  msgs <- messages(ds, as_tibble = FALSE)
  expect_equal(nrow(msgs), 0)
})

test_that("DTADataSetFile reports missing or unreadable files", {
  path <- tempfile(fileext = ".txt")
  if (file.exists(path)) {
    unlink(path)
  }

  ds <- DTADataSetFile(id = "missing_file", paths = path)
  ds <- check(ds, quiet = TRUE)

  status <- validation_status(ds)
  expect_equal(status$status, "validated")
  expect_false(status$ok)

  res <- results(ds)
  expect_equal(res$n_rule_errors, 1)
  expect_equal(res$status, "failed")

  msgs <- messages(ds, as_tibble = FALSE)
  expect_equal(nrow(msgs), 1)
  expect_equal(msgs$source, "rule")
  # The old alternation "not found|readable|empty" could not tell the three
  # distinct failure reasons apart. This scenario is specifically a missing
  # file, so pin that reason.
  expect_match(msgs$message, "not found")
})

test_that("DTADataSetFile flags an existing but empty file", {
  path <- tempfile(fileext = ".txt")
  file.create(path)
  on.exit(unlink(path), add = TRUE)

  ds <- check(DTADataSetFile(id = "empty_file", paths = path), quiet = TRUE)

  status <- validation_status(ds)
  expect_false(status$ok)

  msgs <- messages(ds, as_tibble = FALSE)
  expect_equal(nrow(msgs), 1)
  expect_match(msgs$message, "empty")
})

test_that("DTADataSetFile keeps two paths that share a basename apart", {
  dir_a <- file.path(tempdir(), "dta-basename-a")
  dir_b <- file.path(tempdir(), "dta-basename-b")
  dir.create(dir_a, showWarnings = FALSE)
  dir.create(dir_b, showWarnings = FALSE)
  on.exit(unlink(c(dir_a, dir_b), recursive = TRUE), add = TRUE)

  present <- file.path(dir_a, "same.txt")
  writeLines("content", present)
  absent <- file.path(dir_b, "same.txt")

  ds <- check(
    DTADataSetFile(id = "collision", paths = c(present, absent)),
    quiet = TRUE
  )

  status <- validation_status(ds)

  expect_equal(nrow(status), 2)
  expect_setequal(status$ok, c(TRUE, FALSE))

  # Exactly one message, for the absent file, and inspect() must resolve it
  # back to the full path it came from.
  msgs <- messages(ds, as_tibble = FALSE)
  expect_equal(nrow(msgs), 1)
  expect_match(msgs$message, "not found")

  details <- inspect(ds, as_tibble = FALSE)
  expect_equal(nrow(details), 1)
  expect_equal(details$file_path, absent)
})

test_that("dta_file_target_keys disambiguates only where it has to", {
  expect_equal(
    dta_file_target_keys(c("a/one.txt", "b/two.txt")),
    c("one.txt", "two.txt")
  )
  expect_equal(
    dta_file_target_keys(c("a/same.txt", "b/same.txt")),
    c("a/same.txt", "b/same.txt")
  )
  # Identical paths cannot be told apart by path either, so fall back to a
  # suffix rather than silently dropping one.
  expect_equal(length(unique(dta_file_target_keys(c("a/x.txt", "a/x.txt")))), 2)
  expect_equal(dta_file_target_keys(character()), character())
})

test_that("DTA results and messages combine tabular and file datasets", {
  path <- system.file("extdata", "clinical_dta.yaml", package = "DTAtools")
  dta <- read_dta_from_yaml(path)
  dta <- load_file(
    dta,
    1,
    file = system.file("extdata", "clinical_data.csv", package = "DTAtools")
  )

  missing_path <- tempfile(fileext = ".txt")
  if (file.exists(missing_path)) {
    unlink(missing_path)
  }

  file_ds <- DTADataSetFile(id = "attachment", paths = missing_path)
  dta@datasets[["attachment"]] <- file_ds

  dta <- check(dta, persist = FALSE, quiet = TRUE)

  res <- results(dta)
  expect_true(all(c("clinical_data", "attachment") %in% res$dataset))
  expect_equal(nrow(res), 2)
  expect_equal(length(unique(res$validation_run)), 1)
  expect_equal(res$status[res$dataset == "clinical_data"], "validated")
  expect_equal(res$status[res$dataset == "attachment"], "failed")
  expect_false(any(is.na(res$run_id)))

  msgs <- messages(dta, as_tibble = FALSE)
  expect_true(any(msgs$dataset == "attachment"))
  expect_false(any(msgs$dataset == "clinical_data"))
})


# ---------------------------------------------------------------------------
# load_file() for DTADataSetFile -- section 4 of the implementation notes
# ---------------------------------------------------------------------------

test_that("load_file() binds a path and records the key as basename WITH extension", {
  path <- tempfile(fileext = ".txt")
  writeLines("content", path)
  on.exit(unlink(path), add = TRUE)

  ds <- DTADataSetFile(id = "delivery", paths = character())
  # No paths yet; add a handler first
  ds@files <- list(DTAFileAny(filename = basename(path)))
  ds <- load_file(ds, file = path, handler_index = 1)

  expect_equal(ds@file_paths, path)
  # The key used by validation_status() must be the basename WITH extension
  ds <- check(ds, quiet = TRUE)
  status <- validation_status(ds)
  expect_equal(status$table, basename(path))
  expect_true(status$ok)
})

test_that("load_file() via DTA-level call reaches a DTADataSetFile dataset", {
  # This is the exact call shape the Shiny app uses.
  # It used to abort with 'This method needs to be implemented in derived classes'.
  path <- tempfile(fileext = ".txt")
  writeLines("content", path)
  on.exit(unlink(path), add = TRUE)

  h <- DTAFileAny(filename = basename(path))
  ds <- DTADataSetFile(id = "file_ds", files = list(h))
  dta <- DTA(datasets = list(file_ds = ds))

  dta2 <- load_file(dta, dataset = "file_ds", file = path, handler_index = 1)
  expect_s3_class(dta2, "DTAtools::DTA")
  ds2 <- datasets(dta2, "file_ds")
  expect_equal(ds2@file_paths, path)
})

test_that("a DTA-level load without an explicit name still replaces, not appends", {
  # The DTA method used to default `name` to file_path_sans_ext(basename(file)),
  # the shape a TABULAR dataset keys by. A file dataset keys by the full file
  # name, so that default matched no existing entry and every re-delivery
  # appended: @file_paths grew without bound and dta_file_target_keys() then
  # disambiguated the duplicates into "<path>_1", "<path>_2". The DTA method now
  # leaves the default to whichever dataset method it dispatches to.
  path <- tempfile(fileext = ".txt")
  writeLines("content", path)
  on.exit(unlink(path), add = TRUE)

  ds <- DTADataSetFile(
    id = "file_ds",
    files = list(DTAFileAny(filename = basename(path)))
  )
  dta <- DTA(datasets = list(file_ds = ds))

  for (i in 1:3) {
    dta <- load_file(dta, dataset = "file_ds", file = path, handler_index = 1)
  }

  bound <- datasets(dta, "file_ds")@file_paths
  expect_length(bound, 1L)
  expect_equal(bound, path)
  expect_equal(dta_file_target_keys(bound), basename(path))
})

test_that("a DTA-level load into a tabular dataset still names the table without its extension", {
  # The other half of the contract above: removing the DTA-level default must
  # not change what a tabular dataset calls its table.
  file <- system.file("extdata", "clinical_data.csv", package = "DTAtools")
  ds <- DTADataSetTabular(
    id = "tab",
    specs = create_example_DTAColumnSpecCollection(1),
    files = list(DTAFileCSV(filename = "clinical_data.csv"))
  )
  dta <- DTA(datasets = list(tab = ds))

  dta <- load_file(dta, dataset = "tab", file = file, handler_index = 1)

  expect_equal(names(tables(datasets(dta, "tab"))), "clinical_data")
})

test_that("re-loading the same name replaces rather than appends", {
  dir1 <- file.path(tempdir(), "dta-replace-a")
  dir2 <- file.path(tempdir(), "dta-replace-b")
  dir.create(dir1, showWarnings = FALSE)
  dir.create(dir2, showWarnings = FALSE)
  on.exit(unlink(c(dir1, dir2), recursive = TRUE), add = TRUE)

  fname <- "same.txt"
  path1 <- file.path(dir1, fname)
  path2 <- file.path(dir2, fname)
  writeLines("v1", path1)
  writeLines("v2", path2)

  h <- DTAFileAny(filename = fname)
  ds <- DTADataSetFile(id = "delivery", files = list(h))
  ds <- load_file(ds, file = path1, handler_index = 1)
  ds <- check(ds, quiet = TRUE)

  # should have one validated entry
  expect_equal(nrow(validation_status(ds)), 1)
  expect_true(validation_status(ds)$ok)

  # re-bind with different path but SAME basename key
  ds <- load_file(ds, file = path2, handler_index = 1)

  # stale verdict must have been cleared
  expect_identical(validation_status(ds)$status, "not_validated")
  # and there is still only one path
  expect_equal(length(ds@file_paths), 1)
  expect_equal(ds@file_paths, path2)
})

test_that("load_file() aborts on a non-matching filename", {
  h <- DTAFileAny(filename = "expected.txt")
  ds <- DTADataSetFile(id = "delivery", files = list(h))

  expect_error(
    load_file(ds, file = "/some/dir/other.txt", handler_index = 1),
    "does not match the filename or pattern"
  )
})

test_that("load_file() refuses a directory", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "any.txt")
  writeLines("x", path)
  sub <- file.path(dir, "sub.txt")
  dir.create(sub)

  ds <- DTADataSetFile(id = "delivery", files = list(DTAFileAny(filename = ".*", pattern = TRUE)))
  expect_error(
    load_file(ds, file = sub, handler_index = 1),
    class = "dta_file_is_directory"
  )
  # A directory named like an archive is a directory, not a container.
  zipdir <- file.path(dir, "x.zip")
  dir.create(zipdir)
  expect_error(
    load_file(ds, file = zipdir, handler_index = 1),
    class = "dta_file_is_directory"
  )

  ds <- load_file(ds, file = path, handler_index = 1)
  expect_equal(ds@file_paths, path)
})

test_that("load_file() aborts on an out-of-range handler_index", {
  h <- DTAFileAny(filename = "any.txt")
  ds <- DTADataSetFile(id = "delivery", files = list(h))

  expect_error(
    load_file(ds, file = "/dir/any.txt", handler_index = 5),
    "Invalid handler_index"
  )
  expect_error(
    load_file(ds, file = "/dir/any.txt", handler_index = 0),
    "Invalid handler_index"
  )
})

# ---------------------------------------------------------------------------
# clear_validation() for DTADataSetFile -- section 5
# ---------------------------------------------------------------------------

test_that("clear_validation() clears a single target and leaves others", {
  dir_tmp <- tempfile()
  dir.create(dir_tmp)
  on.exit(unlink(dir_tmp, recursive = TRUE), add = TRUE)

  p1 <- file.path(dir_tmp, "a.txt")
  p2 <- file.path(dir_tmp, "b.txt")
  writeLines("a", p1)
  writeLines("b", p2)

  ds <- check(
    DTADataSetFile(id = "two_files", paths = c(p1, p2)),
    quiet = TRUE
  )
  expect_equal(nrow(validation_status(ds)), 2)

  ds2 <- clear_validation(ds, tables = "a.txt")
  vs <- validation_status(ds2)
  # only the cleared one has lost its verdict
  expect_identical(vs$status[vs$table == "a.txt"], "not_validated")
  expect_identical(vs$status[vs$table == "b.txt"], "validated")
})

test_that("clear_validation() with no tables clears all", {
  path <- tempfile(fileext = ".txt")
  writeLines("x", path)
  on.exit(unlink(path), add = TRUE)

  ds <- check(DTADataSetFile(id = "d", paths = path), quiet = TRUE)
  expect_equal(nrow(validation_status(ds)), 1)

  ds2 <- clear_validation(ds)
  expect_identical(validation_status(ds2)$status, "not_validated")
})

test_that("clear_validation(remove_artifacts=TRUE) unlinks the artifact file", {
  path <- tempfile(fileext = ".txt")
  writeLines("content", path)
  on.exit(unlink(path), add = TRUE)

  art_dir <- tempfile()
  dir.create(art_dir)
  on.exit(unlink(art_dir, recursive = TRUE), add = TRUE)

  ds <- check(
    DTADataSetFile(id = "d", paths = path),
    persist = TRUE,
    artifact_dir = art_dir,
    quiet = TRUE
  )
  entry <- ds@validation_index[[basename(path)]]
  artifact <- entry$artifact_path

  # The artifact has to exist for its removal to mean anything.
  expect_true(file.exists(artifact))

  clear_validation(ds, remove_artifacts = TRUE)
  expect_false(file.exists(artifact))
})

# ---------------------------------------------------------------------------
# validation_status() returns zero-row frame when no targets -- section 6
# ---------------------------------------------------------------------------

test_that("validation_status() on an empty DTADataSetFile is a zero-row data.frame", {
  ds <- DTADataSetFile(id = "empty_ds", paths = character())
  vs <- validation_status(ds)

  expect_true(is.data.frame(vs))
  expect_equal(nrow(vs), 0)
  expect_true("table" %in% names(vs))
})

test_that("check() on a DTA with an empty DTADataSetFile does not error", {
  ds <- DTADataSetFile(id = "empty_ds", paths = character())
  dta <- DTA(datasets = list(empty_ds = ds))

  # Must not error even though there is nothing to validate ...
  res <- NULL
  expect_no_error(res <- check(dta, quiet = TRUE))
  # ... and a dataset that holds no target at all was not checked, so it is
  # counted as undelivered and the run is no pass.
  expect_equal(attr(res, "last_validation_summary")$n_undelivered, 1L)
  expect_false(attr(res, "last_validation_ok"))
})

# ---------------------------------------------------------------------------
# DTADataSetFile(paths=...) builds DTAFileAny handlers -- section 7
# ---------------------------------------------------------------------------

test_that("DTADataSetFile(paths=f)@files[[1]] is a DTAFileAny", {
  path <- tempfile(fileext = ".txt")
  writeLines("x", path)
  on.exit(unlink(path), add = TRUE)

  ds <- DTADataSetFile(id = "d", paths = path)
  expect_s3_class(ds@files[[1]], "DTAtools::DTAFileAny")
})

test_that("DTADataSetFile coerces a reader handler (DTAFileCSV) into a DTAFileAny", {
  # A file dataset never parses anything, so a reader handler is meaningless
  # here -- it used to construct successfully and then abort deep inside
  # check() with "This method is not implemented", naming the wrong problem.
  ds <- DTADataSetFile(id = "d", files = list(DTAFileCSV(filename = "a.csv")))

  expect_s3_class(ds@files[[1]], "DTAtools::DTAFileAny")
  expect_false(inherits(ds@files[[1]], "DTAtools::DTAFileCSV"))
  expect_equal(ds@files[[1]]@filename, "a.csv")
})

test_that("DTADataSetFile coerces a bare DTAFile into a DTAFileAny", {
  ds <- DTADataSetFile(id = "d", files = list(DTAFile(filename = "a.txt")))

  expect_s3_class(ds@files[[1]], "DTAtools::DTAFileAny")
  expect_equal(ds@files[[1]]@filename, "a.txt")
})

# ---------------------------------------------------------------------------
# check() reports every declared target -- not just what was delivered
# ---------------------------------------------------------------------------

test_that("check() reports undelivered declared targets as failures, not a clean pass", {
  # Before the fix, dta_file_dataset_targets() returned x@file_paths verbatim
  # whenever anything at all had been delivered, so one bound file out of
  # three declared handlers reported as a single, clean PASS -- the other two
  # targets vanished from the report entirely.
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  path <- file.path(dir, "report.pdf")
  writeLines("content", path)

  ds <- DTADataSetFile(
    id = "deliverables",
    files = list(
      DTAFileAny(filename = "report.pdf"),
      DTAFileAny(filename = "audit.log"),
      DTAFileAny(filename = "raw.zip")
    )
  )
  ds <- load_file(ds, file = path, handler_index = 1)
  ds <- check(ds, quiet = TRUE, persist = FALSE)

  status <- validation_status(ds)
  expect_equal(nrow(status), 3)
  expect_setequal(status$table, c("report.pdf", "audit.log", "raw.zip"))
  expect_true(status$ok[status$table == "report.pdf"])
  expect_false(status$ok[status$table == "audit.log"])
  expect_false(status$ok[status$table == "raw.zip"])

  # results() returns one row per target, with n_targets/n_valid/n_invalid
  # repeated on every row -- check the (single) recycled value each carries.
  res <- results(ds)
  expect_equal(nrow(res), 3)
  expect_equal(unique(res$n_targets), 3)
  expect_equal(unique(res$n_valid), 1)
  expect_equal(unique(res$n_invalid), 2)
})

test_that("a declared filename is never resolved against the working directory", {
  # Before the fix, an undelivered target's declared NAME (e.g. "report.pdf")
  # was itself treated as the path to stat. A real file happening to sit under
  # that name in the current working directory made an UNDELIVERED target
  # validate as present.
  dir <- tempfile()
  dir.create(dir)
  writeLines("content", file.path(dir, "report.pdf"))

  old_wd <- getwd()
  setwd(dir)
  on.exit(
    {
      setwd(old_wd)
      unlink(dir, recursive = TRUE)
    },
    add = TRUE
  )

  # Nothing has been delivered -- `paths` is empty -- but the cwd happens to
  # contain a real file with the declared name.
  ds <- DTADataSetFile(id = "d", files = list(DTAFileAny(filename = "report.pdf")))
  ds <- check(ds, quiet = TRUE, persist = FALSE)

  status <- validation_status(ds)
  expect_equal(nrow(status), 1)
  expect_false(status$ok)
})

test_that("check() does not crash on a handler declaring several file names", {
  # Before the fix, dta_file_dataset_targets() built its target list with
  # vapply(x@files, function(h) h@filename, character(1)) whenever nothing had
  # been delivered -- which aborts with a "values must be length 1" error the
  # moment a handler's `filename` carries more than one name.
  ds <- DTADataSetFile(
    id = "d",
    files = list(
      DTAFileAny(filename = c("a.pdf", "b.pdf"), pattern = TRUE, number_of_files = 2)
    )
  )

  expect_no_error({
    ds <- check(ds, quiet = TRUE, persist = FALSE)
  })

  status <- validation_status(ds)
  expect_equal(nrow(status), 2)
  expect_setequal(status$table, c("a.pdf", "b.pdf"))
  expect_false(any(status$ok))
})

test_that("check() still reports the undelivered name when only one of a handler's two names arrives", {
  # Before the fix, a handler was "satisfied" (and so contributed nothing to
  # the missing list) as soon as ANY delivered path matched ANY one of its
  # declared names -- so delivering a.pdf hid a still-missing b.pdf entirely.
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  path_a <- file.path(dir, "a.pdf")
  writeLines("content", path_a)

  ds <- DTADataSetFile(
    id = "d",
    files = list(
      DTAFileAny(filename = c("a.pdf", "b.pdf"), pattern = TRUE, number_of_files = 2)
    )
  )
  ds <- load_file(ds, file = path_a, handler_index = 1)
  ds <- check(ds, quiet = TRUE, persist = FALSE)

  status <- validation_status(ds)
  expect_equal(nrow(status), 2)
  expect_setequal(status$table, c("a.pdf", "b.pdf"))
  expect_true(status$ok[status$table == "a.pdf"])
  expect_false(status$ok[status$table == "b.pdf"])
})

test_that("check() reports both names ok once a handler declaring two names gets both delivered", {
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  path_a <- file.path(dir, "a.pdf")
  path_b <- file.path(dir, "b.pdf")
  writeLines("content", path_a)
  writeLines("content", path_b)

  ds <- DTADataSetFile(
    id = "d",
    files = list(
      DTAFileAny(filename = c("a.pdf", "b.pdf"), pattern = TRUE, number_of_files = 2)
    )
  )
  ds <- load_file(ds, file = path_a, handler_index = 1)
  ds <- load_file(ds, file = path_b, handler_index = 1)
  ds <- check(ds, quiet = TRUE, persist = FALSE)

  status <- validation_status(ds)
  expect_equal(nrow(status), 2)
  expect_true(all(status$ok))
})

# ---------------------------------------------------------------------------
# load_file() key handling
# ---------------------------------------------------------------------------

test_that("load_file() aborts when 'name' diverges from the delivered file's own name", {
  path <- file.path(tempdir(), "report.pdf")
  writeLines("content", path)
  on.exit(unlink(path), add = TRUE)

  h <- DTAFileAny(filename = "report.pdf")
  ds <- DTADataSetFile(id = "d", files = list(h))

  expect_error(
    load_file(ds, file = path, handler_index = 1, name = "different.pdf"),
    "must equal the delivered file's own name"
  )
})

test_that("redelivering one of two colliding-basename bound paths replaces, not appends", {
  # Before the fix, the replace-vs-append decision was made by matching `name`
  # (a bare basename) against dta_file_target_keys(x@file_paths) alone. Once
  # two bound paths collided on basename, those keys become full paths, so a
  # basename could never match either one -- every redelivery appended, and
  # repeated redeliveries minted phantom "x.pdf_1", "x.pdf_2", ... targets.
  dir_a <- file.path(tempdir(), "dta-collision-a")
  dir_b <- file.path(tempdir(), "dta-collision-b")
  dir.create(dir_a, showWarnings = FALSE)
  dir.create(dir_b, showWarnings = FALSE)
  on.exit(unlink(c(dir_a, dir_b), recursive = TRUE), add = TRUE)

  path_a <- file.path(dir_a, "x.pdf")
  path_b <- file.path(dir_b, "x.pdf")
  writeLines("a", path_a)
  writeLines("b", path_b)

  h <- DTAFileAny(filename = "x.pdf")
  ds <- DTADataSetFile(id = "d", files = list(h))
  # Simulate two already-bound files sharing a basename.
  ds@file_paths <- c(path_a, path_b)

  ds <- load_file(ds, file = path_a, handler_index = 1)

  expect_length(ds@file_paths, 2)
  expect_equal(ds@file_paths, c(path_a, path_b))
})

# ---------------------------------------------------------------------------
# handler_index validation
# ---------------------------------------------------------------------------

test_that("handler_index resolves a character index numerically, not via string comparison", {
  # The guard this replaces was `handler_index < 1 || handler_index > length(...)`,
  # run directly on a character value -- so "2" > 12 is a STRING comparison,
  # true, and a perfectly valid index was rejected.
  handlers <- lapply(1:12, function(i) DTAFileAny(filename = paste0("f", i, ".txt")))

  expect_equal(dta_resolve_file_handler_index("2", handlers), 2L)
})

test_that("handler_index aborts on NULL, NA, or a length-2 value", {
  handlers <- list(DTAFileAny(filename = "a.txt"), DTAFileAny(filename = "b.txt"))

  abort_text <- "must be a single, non-missing character or numeric value"
  expect_error(
    dta_resolve_file_handler_index(NULL, handlers),
    abort_text,
    fixed = TRUE, class = "rlang_error"
  )
  expect_error(
    dta_resolve_file_handler_index(NA, handlers),
    abort_text,
    fixed = TRUE, class = "rlang_error"
  )
  expect_error(
    dta_resolve_file_handler_index(c(1, 2), handlers),
    abort_text,
    fixed = TRUE, class = "rlang_error"
  )
})

# ---------------------------------------------------------------------------
# check() accepts the tabular scan controls and ignores them
# ---------------------------------------------------------------------------

test_that("check() on a file dataset accepts and ignores the tabular scan controls", {
  # check() on a DTA forwards one argument list to every dataset it holds. A
  # file dataset reads no rows, so all five are meaningless here -- but the
  # call must not have to branch on the dataset's class, and an argument this
  # method did not declare died on R's own "unused argument".
  path <- withr::local_tempfile(fileext = ".txt")
  writeLines("content", path)

  ds <- check(
    DTADataSetFile(id = "delivery", paths = path),
    quiet = TRUE, persist = FALSE,
    batch_rows = 10L, max_errors = 1L,
    fail_fast = TRUE, on_missing_column = "stop", use_threads = FALSE
  )

  expect_equal(nrow(validation_status(ds)), 1)
  expect_true(validation_status(ds)$ok)
})

# ---------------------------------------------------------------------------
# Braces in a delivered or declared name are data, not cli syntax
# ---------------------------------------------------------------------------

# Console output of one expression, whitespace-normalised: cli wraps to the
# terminal width, so raw output can break in the middle of a matched phrase.
dsf_console <- function(expr) {
  gsub("[[:space:]]+", " ", paste(testthat::capture_messages(expr), collapse = " "))
}

test_that("a file name containing braces checks without aborting", {
  # cli parses `{...}` in the string it is handed, so a delivered `a{b}.txt`
  # aborted every non-quiet check() with "Could not evaluate cli `{}`
  # expression" -- on the success line, and on the failure line for a target
  # that was declared but never arrived.
  dir <- withr::local_tempdir()
  delivered <- file.path(dir, "a{b}.txt")
  writeLines("content", delivered)

  ds <- DTADataSetFile(
    id = "delivery",
    paths = delivered,
    files = list(DTAFileAny(filename = "a{b}.txt"), DTAFileAny(filename = "c{d}.txt"))
  )

  out <- dsf_console(ds <- check(ds, persist = FALSE, quiet = FALSE))

  expect_match(out, "a{b}.txt", fixed = TRUE)
  expect_match(out, "c{d}.txt", fixed = TRUE)

  status <- validation_status(ds)
  expect_equal(nrow(status), 2)
  expect_setequal(status$table, c("a{b}.txt", "c{d}.txt"))
  expect_equal(sum(status$ok), 1)
})

test_that("print() and print_short_info() survive braces in the dataset's own name", {
  # DTADataSetFile has no print()/print_short_info() of its own -- both are
  # inherited from DTADataSet -- so the fix to that parent method (a name
  # spliced into `{.field ...}` markup with paste0()/str_c() before reaching
  # cli) must also hold for this subclass.
  dir <- withr::local_tempdir()
  path <- file.path(dir, "delivered.txt")
  writeLines("content", path)

  ds <- DTADataSetFile(id = "d{x}", paths = path)

  out <- dsf_console(expect_invisible(print(ds)))
  expect_match(out, "d{x}", fixed = TRUE)

  short <- dsf_console(expect_invisible(print_short_info(ds)))
  expect_match(short, "d{x}", fixed = TRUE)
})

# ---------------------------------------------------------------------------
# A vanished artifact directory does not freeze the object
# ---------------------------------------------------------------------------

test_that("a restored dataset whose artifact directory is gone can still be used", {
  # check(persist = TRUE) records where it wrote, and that directory is
  # temporary by default. Requiring it to exist made S7's revalidation abort
  # every later property assignment on a restored object: it could no longer be
  # loaded into, cleared, or even checked with persist = FALSE -- the exact
  # object a user saves at the end of a session and reopens the next morning.
  dir <- withr::local_tempdir()
  artifact_dir <- file.path(dir, "artifacts")
  path <- file.path(dir, "delivered.txt")
  writeLines("content", path)

  ds <- check(
    DTADataSetFile(id = "delivery", paths = path),
    quiet = TRUE, persist = TRUE, artifact_dir = artifact_dir
  )
  expect_equal(ds@validation_artifact_dir, artifact_dir)

  rds <- file.path(dir, "delivery.rds")
  saveRDS(ds, rds)
  unlink(artifact_dir, recursive = TRUE)
  restored <- readRDS(rds)
  expect_false(dir.exists(artifact_dir))

  cleared <- clear_validation(restored)
  expect_identical(validation_status(cleared)$status, "not_validated")

  rechecked <- check(restored, persist = FALSE, quiet = TRUE)
  expect_true(validation_status(rechecked)$ok)

  reloaded <- load_file(restored, file = path, handler_index = 1)
  expect_equal(reloaded@file_paths, path)

  # What the validator still rejects is a value that is not a single path.
  expect_error(
    {
      restored@validation_artifact_dir <- c("a", "b")
    },
    "single directory path"
  )
})

# ---- stale 'not delivered' rows and declared file counts --------------------

delivery_dir_for_counts <- function() {
  dir <- tempfile("delivery")
  dir.create(dir)
  dir
}

touch_delivery <- function(dir, name) {
  path <- file.path(dir, name)
  writeLines("x", path)
  path
}

test_that("a pattern's 'not delivered' row disappears once a file satisfies it", {
  dir <- delivery_dir_for_counts()
  ds <- DTADataSetFile(
    id = "r",
    files = list(DTAFileAny("^report_.*[.]pdf$", pattern = TRUE))
  )
  ds <- check(ds, quiet = TRUE, persist = FALSE)
  status <- validation_status(ds)
  expect_identical(status$table, "^report_.*[.]pdf$")
  expect_false(status$ok)
  # A regex is not a file name, and the message must not say it is.
  expect_match(messages(ds)$message, "matching pattern", fixed = TRUE)

  ds <- load_file(ds, file = touch_delivery(dir, "report_1.pdf"))
  ds <- check(ds, quiet = TRUE, persist = FALSE)
  status <- validation_status(ds)
  expect_identical(status$table, "report_1.pdf")
  expect_true(all(status$ok))
  expect_identical(names(ds@validation_index), "report_1.pdf")
})

test_that("min and max number of files are enforced against the delivery", {
  dir <- delivery_dir_for_counts()
  handler <- DTAFileAny(
    "^report_.*[.]pdf$",
    pattern = TRUE,
    min_number_of_files = 3,
    max_number_of_files = 3
  )
  ds <- DTADataSetFile(id = "r", files = list(handler))
  ds <- load_file(ds, file = touch_delivery(dir, "report_1.pdf"))
  ds <- check(ds, quiet = TRUE, persist = FALSE)

  status <- validation_status(ds)
  expect_false(all(status$ok))
  expect_match(messages(ds)$message, "Expected 3 file(s)", fixed = TRUE)
  expect_match(messages(ds)$message, "got 1", fixed = TRUE)

  ds <- load_file(ds, file = touch_delivery(dir, "report_2.pdf"))
  ds <- load_file(ds, file = touch_delivery(dir, "report_3.pdf"))
  ds <- check(ds, quiet = TRUE, persist = FALSE)
  expect_true(all(validation_status(ds)$ok))
  expect_identical(nrow(validation_status(ds)), 3L)

  # Over the maximum fails too, and with a message naming the count.
  ds <- load_file(ds, file = touch_delivery(dir, "report_4.pdf"))
  ds <- check(ds, quiet = TRUE, persist = FALSE)
  expect_false(all(validation_status(ds)$ok))
  expect_match(messages(ds)$message, "got 4", fixed = TRUE)
})

test_that("an open-ended minimum fails only below it", {
  dir <- delivery_dir_for_counts()
  handler <- DTAFileAny("^r_.*[.]txt$", pattern = TRUE, min_number_of_files = 2)
  ds <- DTADataSetFile(id = "r", files = list(handler))
  ds <- load_file(ds, file = touch_delivery(dir, "r_1.txt"))
  expect_false(all(validation_status(check(ds, quiet = TRUE, persist = FALSE))$ok))
  ds <- load_file(ds, file = touch_delivery(dir, "r_2.txt"))
  ds <- load_file(ds, file = touch_delivery(dir, "r_3.txt"))
  expect_true(all(validation_status(check(ds, quiet = TRUE, persist = FALSE))$ok))
})

# --- The file count follows routing --------------------------------------------

test_that("each pattern entry counts the files routed to it, not every file its name matches", {
  # Two entries that differ only in their container: by name both match both
  # PDFs, so a name-based count says 2 for each against a limit of 1.
  dta <- DTA(datasets = list(DTADataSetFile(id = "docs", files = list(
    DTAFileAny("[.]pdf$", pattern = TRUE, number_of_files = 1, container = "sdtm.zip"),
    DTAFileAny("[.]pdf$", pattern = TRUE, number_of_files = 1, container = "adam.zip")
  ))))
  d <- suppressMessages(load_delivery(dta, c(
    cont_zip(list("csdrg.pdf" = "%PDF-1.4 a"), name = "sdtm.zip"),
    cont_zip(list("adrg.pdf" = "%PDF-1.4 b"), name = "adam.zip")
  )))
  ds <- datasets(d, "docs")
  expect_identical(ds@file_handlers, c(1L, 2L))
  expect_true(all(validation_status(check(ds, quiet = TRUE, persist = FALSE))$ok))

  # An over-count of one entry is still reported.
  ds <- load_file(ds, file = cont_write("extra.pdf", "%PDF"), handler_index = 1)
  ck <- check(ds, quiet = TRUE, persist = FALSE)
  expect_false(all(validation_status(ck)$ok))
  expect_match(messages(ck)$message, "got 2", fixed = TRUE)
})

test_that("a literal entry beside a pattern entry takes its file out of the pattern count", {
  mk <- function() {
    DTADataSetFile(id = "docs", files = list(
      DTAFileAny("[.]pdf$", pattern = TRUE, number_of_files = 1),
      DTAFileAny("define.pdf")
    ))
  }
  dir <- delivery_dir_for_counts()
  guide <- touch_delivery(dir, "guide.pdf")
  define <- touch_delivery(dir, "define.pdf")
  ok <- function(ds) all(validation_status(check(ds, quiet = TRUE, persist = FALSE))$ok)

  # Routed by load_delivery().
  routed <- suppressMessages(load_delivery(DTA(datasets = list(mk())), c(guide, define)))
  expect_true(ok(datasets(routed, "docs")))

  # Two manual calls, each naming its entry.
  ds <- load_file(load_file(mk(), file = guide, handler_index = 1), file = define, handler_index = 2)
  expect_identical(ds@file_handlers, c(1L, 2L))
  expect_true(ok(ds))

  # Out of step (a legacy object, or paths edited directly): the name test
  # still lets the literal entry win.
  ds@file_handlers <- integer()
  expect_true(ok(ds))
  ds@file_handlers <- c(1L, NA_integer_)
  expect_true(ok(ds))

  # More files than the pattern entry allows are still caught on the fallback.
  ds@file_handlers <- integer()
  ds <- load_file(ds, file = touch_delivery(dir, "second.pdf"), handler_index = 1)
  ds@file_handlers <- integer()
  expect_false(ok(ds))
})

# Regression (round-2 review): entries reordered or removed after load_file()
# left recorded indices pointing at another entry, which the count believed.
test_that("a recorded entry that no longer takes the file is not believed", {
  dir <- delivery_dir_for_counts()
  files <- c(
    touch_delivery(dir, "guide.pdf"), touch_delivery(dir, "define.pdf"),
    touch_delivery(dir, "define.xml")
  )
  ok <- function(ds) all(validation_status(check(ds, quiet = TRUE, persist = FALSE))$ok)
  pdf <- DTAFileAny("[.]pdf$", pattern = TRUE, number_of_files = 2)
  xml <- DTAFileAny("[.]xml$", pattern = TRUE, number_of_files = 1)
  ds <- DTADataSetFile(id = "docs", files = list(pdf, xml))
  for (i in seq_along(files)) ds <- load_file(ds, file = files[[i]], handler_index = if (i < 3) 1 else 2)
  expect_identical(ds@file_handlers, c(1L, 1L, 2L))
  expect_true(ok(ds))

  # Swapped entries: every recorded index now names the wrong entry.
  swapped <- ds
  swapped@files <- list(xml, pdf)
  expect_true(ok(swapped))
  # An index past the last entry.
  short <- ds
  short@file_handlers <- c(1L, 1L, 9L)
  expect_true(ok(short))
})

test_that("an entry with a minimum of zero is optional", {
  dir <- delivery_dir_for_counts()
  report <- touch_delivery(dir, "report.pdf")
  mk <- function(min) {
    DTADataSetFile(id = "f", paths = report, files = list(
      DTAFileAny("report.pdf"),
      DTAFileAny("^annex_.*[.]pdf$", pattern = TRUE, min_number_of_files = min, max_number_of_files = 3)
    ))
  }
  ok <- function(ds) all(validation_status(check(ds, quiet = TRUE, persist = FALSE))$ok)
  expect_true(ok(mk(0)))
  expect_false(ok(mk(1)))
})

# ---------------------------------------------------------------------------
# A LITERAL entry that lists several names: alternatives for ONE file
# ---------------------------------------------------------------------------
# Decision Q6: `filename: [report.pdf, listing.pdf]` with `pattern: false` means
# one file under ANY of the names satisfies the entry; how many files the entry
# takes is governed by min_number_of_files / max_number_of_files, which a
# literal entry fixes at 1. Whoever needs two files writes two entries.
# Every test above that gives a handler two names does it with pattern = TRUE,
# where each name is a regular expression of its own; none of them reaches the
# literal branch, which is what these tests are for. The expected values come
# from the sentences above, never from a run.

alt_entry <- function(...) DTAFileAny(filename = c("report.pdf", "listing.pdf"), ...)

# `delivered`: the file names to deliver; `entries`: the entry each is loaded for.
alt_status <- function(delivered, files = list(alt_entry()), entries = rep(1L, length(delivered))) {
  dir <- delivery_dir_for_counts()
  ds <- DTADataSetFile(id = "d", files = files)
  for (i in seq_along(delivered)) {
    ds <- load_file(ds, file = touch_delivery(dir, delivered[[i]]), handler_index = entries[[i]])
  }
  ds <- check(ds, quiet = TRUE, persist = FALSE)
  list(status = validation_status(ds), messages = messages(ds, as_tibble = FALSE))
}

test_that("a literal entry with two names is satisfied by one file under either name", {
  for (nm in c("report.pdf", "listing.pdf")) {
    got <- alt_status(nm)
    expect_identical(got$status$table, nm)
    expect_true(all(got$status$ok), info = nm)
    expect_equal(nrow(got$messages), 0L, info = nm)
  }
})

test_that("a literal entry with two names and a count of 1 fails when BOTH names are delivered", {
  # Today this is a silent pass: both targets validate and no count is judged.
  got <- alt_status(c("report.pdf", "listing.pdf"))

  expect_identical(
    sort(got$status$table, method = "radix"),
    sort(c("report.pdf", "listing.pdf", "report.pdf | listing.pdf"), method = "radix")
  )
  expect_identical(got$status$table[!got$status$ok], "report.pdf | listing.pdf")
  expect_equal(sum(got$status$ok), 2L)
  expect_match(got$messages$message, "Expected 1 file(s)", fixed = TRUE)
  expect_match(got$messages$message, "got 2", fixed = TRUE)
})

test_that("a literal entry with two names and nothing delivered is ONE missing entry, not two missing files", {
  got <- alt_status(character())

  expect_equal(nrow(got$status), 1L)
  expect_identical(got$status$table, "report.pdf | listing.pdf")
  expect_false(got$status$ok)
  expect_equal(nrow(got$messages), 1L)
  # The text must tell the reader that EITHER file would do.
  expect_match(got$messages$message, "report.pdf", fixed = TRUE)
  expect_match(got$messages$message, "listing.pdf", fixed = TRUE)
  expect_match(got$messages$message, "one of", fixed = TRUE)
})

test_that("a literal entry with a single name still reports that name when it is not delivered", {
  got <- alt_status(character(), files = list(DTAFileAny("report.pdf")))

  expect_identical(got$status$table, "report.pdf")
  expect_false(got$status$ok)
  expect_match(got$messages$message, "Expected file 'report.pdf' was not delivered.", fixed = TRUE)
})

test_that("two literal entries, one name each, are how to ask for two files", {
  both <- list(DTAFileAny("report.pdf"), DTAFileAny("listing.pdf"))

  only_one <- alt_status("report.pdf", files = both)
  expect_identical(only_one$status$table[!only_one$status$ok], "listing.pdf")
  expect_identical(only_one$status$table[only_one$status$ok], "report.pdf")

  other <- alt_status(c("report.pdf", "listing.pdf"), files = both, entries = c(1L, 2L))
  expect_true(all(other$status$ok))
  expect_equal(nrow(other$status), 2L)
})

test_that("a literal entry with two names beside a pattern entry still counts its own files", {
  # The entry is the literal one; the pattern entry takes what the literal one
  # does not name. Two files under the literal entry's names fail the LITERAL
  # entry's count, whichever pattern also matches them.
  files <- list(alt_entry(), DTAFileAny("[.]xml$", pattern = TRUE, number_of_files = 1))
  dir <- delivery_dir_for_counts()
  ds <- DTADataSetFile(id = "d", files = files)
  for (nm in c("report.pdf", "listing.pdf")) ds <- load_file(ds, file = touch_delivery(dir, nm), handler_index = 1)
  ds <- load_file(ds, file = touch_delivery(dir, "define.xml"), handler_index = 2)
  st <- validation_status(check(ds, quiet = TRUE, persist = FALSE))

  expect_identical(st$table[!st$ok], "report.pdf | listing.pdf")
})

test_that("load_delivery() binds both names to the one literal entry, so the delivery fails on the count", {
  dir <- delivery_dir_for_counts()
  both <- c(touch_delivery(dir, "report.pdf"), touch_delivery(dir, "listing.pdf"))
  mk <- function() DTA(datasets = list(d = DTADataSetFile(id = "d", files = list(alt_entry()))))

  one <- suppressMessages(load_delivery(mk(), both[[1]]))
  expect_true(all(validation_status(check(datasets(one, "d"), quiet = TRUE, persist = FALSE))$ok))

  two <- suppressMessages(load_delivery(mk(), both))
  expect_identical(datasets(two, "d")@file_handlers, c(1L, 1L))
  st <- validation_status(check(datasets(two, "d"), quiet = TRUE, persist = FALSE))
  expect_identical(st$table[!st$ok], "report.pdf | listing.pdf")
})

test_that("a literal entry that must arrive inside a container names the entry, not each name", {
  got <- alt_status(character(), files = list(alt_entry(container = "docs.zip")))

  expect_identical(got$status$table, "report.pdf | listing.pdf")
  expect_match(got$messages$message, "docs.zip", fixed = TRUE)
  expect_match(got$messages$message, "one of", fixed = TRUE)
})

test_that("a literal entry that sets only a minimum of 1 still takes ONE file", {
  # `min_number_of_files = 1` alone is accepted for a literal entry, and its
  # maximum would otherwise be no bound: two files under its names would pass.
  entry <- DTAFileAny(filename = c("report.pdf", "listing.pdf"), min_number_of_files = 1)
  expect_null(entry@max_number_of_files)

  got <- alt_status(c("report.pdf", "listing.pdf"), files = list(entry))

  expect_identical(got$status$table[!got$status$ok], "report.pdf | listing.pdf")
  expect_match(got$messages$message, "Expected 1 file(s)", fixed = TRUE)
})

test_that("literal entries that name a file in common compete for it and are not counted", {
  # Two identical entries [report.pdf, listing.pdf]: load_delivery() hands both
  # files to the first entry, which a count of 1 would fail although each entry
  # could be given a file. As before this change, neither is counted.
  twice <- list(alt_entry(), alt_entry())
  dir <- delivery_dir_for_counts()
  both <- c(touch_delivery(dir, "report.pdf"), touch_delivery(dir, "listing.pdf"))

  delivered <- suppressMessages(load_delivery(DTA(datasets = list(d = DTADataSetFile(id = "d", files = twice))), both))
  st <- validation_status(check(datasets(delivered, "d"), quiet = TRUE, persist = FALSE))

  expect_identical(datasets(delivered, "d")@file_handlers, c(1L, 1L))
  expect_true(all(st$ok))
  expect_equal(nrow(st), 2L)
})
