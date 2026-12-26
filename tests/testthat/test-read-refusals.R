# A delimited file the package cannot read is refused with a condition class
# of its own, so that a caller can tell "this archive is cut short" and "this
# file has no readable header" from every other failure without matching text
# (REQ-ROBUST-015). Arrow's words reach the caller as the same unclassed
# `rlang_error` out of the in-memory reader and `simpleError` out of a scan for
# all of them; the classes are the package's, the message is Arrow's and stays
# the condition's `parent`.
#
# Bytes that are not valid in the file's encoding have their own class and are
# pinned in test-encoding-invalid.R; the cases here must not carry it.

rr_specs <- function() {
  DTAColumnSpecCollection(
    columns = list(
      ID = DTAColumnSpec(id = "ID", type = "SAS Char", length = 16, nullable = FALSE),
      AGE = DTAColumnSpec(id = "AGE", type = "SAS Num", nullable = TRUE)
    )
  )
}

# What a caller meets, whichever of load_file() and check() refuses: the
# condition, or NULL when the delivery was read and validated.
rr_refusal <- function(path, stream) {
  tryCatch(
    {
      ds <- DTADataSetTabular(
        id = "rr", specs = rr_specs(), files = list(DTAFileCSV(filename = basename(path)))
      )
      ds <- load_file(ds, file = path, handler_index = 1, stream = stream)
      check(ds, persist = FALSE, quiet = TRUE)
      NULL
    },
    error = function(e) e
  )
}

rr_truncated_archive <- function(dir) {
  whole <- file.path(dir, "whole.csv.gz")
  con <- gzfile(whole, "wb")
  writeLines(c("ID,AGE", sprintf("A%07d,%d", seq_len(20000L), seq_len(20000L) %% 100L)), con)
  close(con)
  archive <- readBin(whole, "raw", n = file.size(whole))
  cut <- file.path(dir, "truncated.csv.gz")
  writeBin(archive[seq_len(floor(length(archive) / 2))], cut)
  list(whole = whole, truncated = cut)
}

test_that("a truncated archive is refused with dta_archive_truncated on every route that reads it", {
  dir <- withr::local_tempdir()
  withr::local_options(DTAtools.stream_block_size = 1024L)
  files <- rr_truncated_archive(dir)

  # In memory the whole archive is read at load time; lazily the first block is
  # readable, so the cut is met by the scan that check() runs.
  for (stream in c("never", "always")) {
    err <- rr_refusal(files$truncated, stream)
    expect_s3_class(err, "dta_archive_truncated")
    expect_false(inherits(err, "dta_encoding_invalid"), info = stream)
    expect_match(conditionMessage(err), "truncated.csv.gz", fixed = TRUE)

    # The uncut archive is read and validated: the class is not a verdict on
    # compressed files.
    expect_null(rr_refusal(files$whole, stream))
  }

  # validate_file_stream() scans the same way.
  direct <- tryCatch(
    validate_file_stream(rr_specs(), files$truncated, verbose = FALSE),
    error = function(e) e
  )
  expect_s3_class(direct, "dta_archive_truncated")
  expect_match(conditionMessage(direct), "truncated.csv.gz", fixed = TRUE)
})

test_that("a file whose header cannot be read is refused with dta_header_unreadable", {
  dir <- withr::local_tempdir()

  # Every byte value, three times over: a binary file with a delimited-text
  # name.
  binary <- file.path(dir, "binary.csv")
  writeBin(as.raw(rep(0:255, 3L)), binary)
  # A row with a field too many inside the first block, where the header is
  # read, and the same row holding bytes that are not valid text: Arrow quotes
  # them in the message the refusal is read from.
  ragged <- file.path(dir, "ragged.csv")
  writeLines(c("ID,AGE", "A1,30", "A2,31,EXTRA", "A3,32"), ragged)
  ragged_bytes <- file.path(dir, "ragged-bytes.csv")
  writeBin(
    c(charToRaw("ID,AGE\nA1,30\nA2,"), as.raw(c(0xff, 0xfe)), charToRaw(",31,EXTRA\nA3,32\n")),
    ragged_bytes
  )
  # No header line at all.
  empty <- file.path(dir, "empty.csv")
  file.create(empty)

  # A binary file is named for what it holds before its header is asked for.
  for (stream in c("never", "always")) {
    expect_s3_class(rr_refusal(binary, stream), "dta_nul_byte")
  }

  for (path in c(ragged, ragged_bytes, empty)) {
    for (stream in c("never", "always")) {
      label <- paste(basename(path), stream)
      # Arrow's own error handling greps the message it quotes the bad bytes
      # in and warns about it; that is not ours to assert on.
      err <- suppressWarnings(rr_refusal(path, stream))
      expect_s3_class(err, "dta_header_unreadable")
      expect_false(inherits(err, "dta_encoding_invalid"), info = label)
      expect_match(conditionMessage(err), basename(path), fixed = TRUE, info = label)
      # The refusal is the package's own, not a base-R error out of reading
      # Arrow's message.
      expect_s3_class(err, "rlang_error")
    }
  }

  # The hint names a cause only where Arrow's message supports it, and says so
  # for a ragged row that holds invalid bytes as for one that does not.
  err <- suppressWarnings(rr_refusal(ragged_bytes, "never"))
  expect_match(conditionMessage(err), "different number of fields", fixed = TRUE)
})

test_that("a file that is not there is refused with dta_file_not_found by load_file() and read_dta_from_yaml()", {
  dir <- withr::local_tempdir()
  missing_csv <- file.path(dir, "nope.csv")
  ds <- DTADataSetTabular(
    id = "rr", specs = rr_specs(), files = list(DTAFileCSV(filename = "nope.csv"))
  )
  for (stream in c("never", "always")) {
    err <- tryCatch(
      load_file(ds, file = missing_csv, handler_index = 1, stream = stream),
      error = function(e) e
    )
    expect_s3_class(err, "dta_file_not_found")
    expect_match(conditionMessage(err), "nope.csv", fixed = TRUE)
  }

  err <- tryCatch(read_dta_from_yaml(file.path(dir, "nope.yaml")), error = function(e) e)
  expect_s3_class(err, "dta_file_not_found")
  expect_match(conditionMessage(err), "nope.yaml", fixed = TRUE)
})

test_that("validate_file_stream() and cache_as_parquet() refuse a path that is not there with dta_file_not_found", {
  dir <- withr::local_tempdir()
  expect_error(
    cache_as_parquet(rr_specs(), file.path(dir, "nope.csv")),
    class = "dta_file_not_found"
  )
  expect_error(
    validate_file_stream(rr_specs(), file.path(dir, "nope.csv"), verbose = FALSE),
    class = "dta_file_not_found"
  )
})
