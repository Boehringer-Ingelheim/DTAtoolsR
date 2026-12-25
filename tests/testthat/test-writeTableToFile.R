# write_table_to_file() had no direct tests; two behaviours fixed in the
# streaming-stability pass are pinned here, alongside the gzip branch and the
# crash-safety guarantee the CHANGELOG documents for both branches: a write
# that cannot finish leaves the previous contents exactly as they were.

test_that("write_table_to_file() preserves non-syntactic column names", {
  # write.table()'s internal data.frame() coercion used to rewrite the header
  # ("Subject ID" -> "Subject.ID"), so an exported file no longer matched the
  # specs its dataset validated against.
  ds <- DTADataSetTabular(
    id = "d",
    specs = specs_from_list(NULL),
    files = list(DTAFileCSV(filename = "x.csv")),
    tables = list(t1 = data.frame(
      `Subject ID` = c("A", "B"),
      `2024 VAL` = c(1, 2),
      check.names = FALSE
    ))
  )
  out <- file.path(tempdir(), "wt_names.tsv")
  on.exit(unlink(out), add = TRUE)

  write_table_to_file(
    ds, "t1", out,
    quiet = TRUE, get_md5sum = FALSE, write_md5sum_to_file = FALSE
  )
  expect_identical(readLines(out, n = 1), "Subject ID\t2024 VAL")
})

test_that("write_table_to_file() refuses to overwrite unless told to", {
  # The signature default said TRUE while the docs said FALSE, so the
  # file.exists guard never fired and existing exports were silently
  # clobbered. FALSE -- the documented, safe default -- now wins.
  ds <- DTADataSetTabular(
    id = "d",
    specs = specs_from_list(NULL),
    files = list(DTAFileCSV(filename = "x.csv")),
    tables = list(t1 = data.frame(A = c("x", "y")))
  )
  out <- file.path(tempdir(), "wt_overwrite.tsv")
  on.exit(unlink(out), add = TRUE)

  write_table_to_file(
    ds, "t1", out,
    quiet = TRUE, get_md5sum = FALSE, write_md5sum_to_file = FALSE
  )
  expect_error(
    write_table_to_file(
      ds, "t1", out,
      quiet = TRUE, get_md5sum = FALSE, write_md5sum_to_file = FALSE
    ),
    regexp = "already exists"
  )

  write_table_to_file(
    ds, "t1", out,
    overwrite = TRUE,
    quiet = TRUE, get_md5sum = FALSE, write_md5sum_to_file = FALSE
  )
  expect_identical(readLines(out, n = 1), "A")
})

test_that("write_table_to_file() writes a genuinely gzip-compressed file", {
  # The gzip branch had zero coverage: nothing in this file exercised
  # compression = "gzip" at all. A file merely named *.gz proves nothing --
  # read the magic bytes back to confirm the bytes on disk are actually
  # compressed, then decompress and re-read the table to confirm compression
  # didn't corrupt the content.
  ds <- DTADataSetTabular(
    id = "d",
    specs = specs_from_list(NULL),
    files = list(DTAFileCSV(filename = "x.csv")),
    tables = list(t1 = data.frame(A = c("x", "y"), B = c(1, 2)))
  )
  out <- file.path(tempdir(), "wt_gzip.tsv.gz")
  on.exit(unlink(out), add = TRUE)

  write_table_to_file(
    ds, "t1", out,
    compression = "gzip",
    quiet = TRUE, get_md5sum = FALSE, write_md5sum_to_file = FALSE
  )

  # RFC 1952: every gzip member starts with 0x1f 0x8b.
  expect_identical(readBin(out, "raw", n = 2), as.raw(c(0x1f, 0x8b)))

  back <- read.table(gzfile(out), sep = "\t", header = TRUE, stringsAsFactors = FALSE)
  expect_identical(back$A, c("x", "y"))
  expect_equal(back$B, c(1, 2))
})

test_that("write_table_to_file() leaves what is already there untouched when the export cannot be installed", {
  # The rewrite this pins: both branches write to a *.part file beside the
  # destination and only put it in place once the whole table has converted,
  # specifically so that a write that cannot finish leaves the previous
  # contents exactly as they were (CHANGELOG, Unreleased).
  #
  # Failing the install step portably is the difficulty. Holding the
  # destination open fails the rename on Windows only: POSIX renames over an
  # open file quite happily, so that mechanism passed here and failed on
  # macOS and Linux. Making the directory unwritable is no good either -- the
  # *.part file is created beside the destination, so that fails the
  # conversion instead, which is a different step. A destination that is a
  # NON-EMPTY DIRECTORY fails `file.rename()` everywhere, and only after the
  # *.part file has been written in full, which is exactly the step under
  # test. What is already at the destination is then the directory's
  # contents, and they must survive byte for byte.
  ds <- DTADataSetTabular(
    id = "d",
    specs = specs_from_list(NULL),
    files = list(DTAFileCSV(filename = "x.csv")),
    tables = list(t1 = data.frame(A = c("new1", "new2")))
  )
  out <- file.path(tempdir(), "wt_install_blocked")
  unlink(out, recursive = TRUE)
  dir.create(out)
  on.exit(unlink(out, recursive = TRUE), add = TRUE)

  kept <- file.path(out, "previous_export.tsv")
  writeLines("A\r\noriginal1\r\noriginal2", kept, sep = "")
  original_bytes <- readBin(kept, "raw", n = file.info(kept)$size)

  # Compared before and after rather than asserted to be empty: the *.part
  # file lands in dirname(out), which is the session-wide tempdir(), and
  # another test's leftovers there are none of this test's business.
  part_before <- list.files(dirname(out), pattern = "[.]part$")

  # file.rename() warns about the OS-level reason on its way to returning
  # FALSE; that is the expected side effect of the blocked install, not the
  # thing under test, so it is suppressed rather than left in the test log.
  expect_error(
    suppressWarnings(write_table_to_file(
      ds, "t1", out,
      overwrite = TRUE,
      quiet = TRUE, get_md5sum = FALSE, write_md5sum_to_file = FALSE
    )),
    regexp = "Could not move the finished export into place"
  )

  # Read the bytes back rather than trusting file.exists(): a corrupt partial
  # replacement would still exist.
  expect_identical(readBin(kept, "raw", n = file.info(kept)$size), original_bytes)

  # And the abandoned *.part file is not left behind beside the destination.
  expect_identical(list.files(dirname(out), pattern = "[.]part$"), part_before)
})

test_that("write_table_to_file() aborts with a clear message when the rename fails", {
  # Companion to the byte-preservation test above, focused on the abort
  # itself rather than the outcome: file.rename() returning FALSE must not
  # pass silently, and the message must tell the caller their old file is
  # safe, not just that something went wrong.
  ds <- DTADataSetTabular(
    id = "d",
    specs = specs_from_list(NULL),
    files = list(DTAFileCSV(filename = "x.csv")),
    tables = list(t1 = data.frame(A = c("new1", "new2")))
  )
  out <- file.path(tempdir(), "wt_install_blocked_msg")
  unlink(out, recursive = TRUE)
  dir.create(out)
  on.exit(unlink(out, recursive = TRUE), add = TRUE)
  writeLines("A", file.path(out, "previous_export.tsv"))

  err <- expect_error(
    suppressWarnings(write_table_to_file(
      ds, "t1", out,
      overwrite = TRUE,
      quiet = TRUE, get_md5sum = FALSE, write_md5sum_to_file = FALSE
    )),
    regexp = "Could not move the finished export into place"
  )

  # The second half of the message is the half that matters to whoever is
  # holding a delivery they cannot afford to lose.
  expect_match(conditionMessage(err), "are unchanged", fixed = TRUE)
})

test_that("a gzip export whose conversion fails leaves the previous file as it was", {
  # The install step above is not the only one that can fail. write.table()
  # writes the header before it converts the cells, so a branch that wrote
  # straight into the destination would truncate it on a failing conversion.
  assign("as.character.wt_poison", function(x, ...) stop("wt_poison"), envir = globalenv())
  on.exit(rm("as.character.wt_poison", envir = globalenv()), add = TRUE)
  ds <- DTADataSetTabular(
    id = "d",
    specs = specs_from_list(NULL),
    tables = list(t1 = data.frame(A = structure(1:2, class = "wt_poison")))
  )
  dir <- file.path(tempdir(), "wt_gzip_conversion")
  unlink(dir, recursive = TRUE)
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  out <- file.path(dir, "previous.tsv.gz")
  con <- gzfile(out, "wb")
  writeBin(charToRaw("A\noriginal\n"), con)
  close(con)
  original_bytes <- readBin(out, "raw", n = file.size(out))

  expect_error(
    write_table_to_file(
      ds, "t1", out,
      arrange_by = NULL, compression = "gzip", overwrite = TRUE, quiet = TRUE
    ),
    regexp = "wt_poison"
  )

  expect_identical(readBin(out, "raw", n = file.size(out)), original_bytes)
  expect_identical(list.files(dir, all.files = TRUE, no.. = TRUE), "previous.tsv.gz")
})

test_that("a destination another process holds open is not replaced (Windows)", {
  # The everyday Windows form of the failure above, kept because it is the one
  # users actually meet: Windows refuses to rename onto a path that is open
  # elsewhere. The guard is on platform semantics, not on anything about the
  # machine, so it cannot quietly stop being true the way an environment probe
  # can -- on POSIX the rename simply succeeds, and there is nothing here to
  # assert.
  skip_if(
    .Platform$OS.type != "windows",
    "POSIX allows renaming over an open file, so the install step cannot fail this way"
  )

  ds <- DTADataSetTabular(
    id = "d",
    specs = specs_from_list(NULL),
    files = list(DTAFileCSV(filename = "x.csv")),
    tables = list(t1 = data.frame(A = c("new1", "new2")))
  )
  out <- file.path(tempdir(), "wt_locked.tsv")
  on.exit(unlink(out), add = TRUE)
  writeLines("A\r\noriginal1\r\noriginal2", out, sep = "")
  original_bytes <- readBin(out, "raw", n = file.info(out)$size)

  con <- file(out, open = "rb")
  on.exit(try(close(con), silent = TRUE), add = TRUE)

  expect_error(
    suppressWarnings(write_table_to_file(
      ds, "t1", out,
      overwrite = TRUE,
      quiet = TRUE, get_md5sum = FALSE, write_md5sum_to_file = FALSE
    )),
    regexp = "Could not move the finished export into place"
  )

  close(con)
  expect_identical(readBin(out, "raw", n = file.info(out)$size), original_bytes)
})

test_that("write_table_to_file() refuses unquoted values that would corrupt the file", {
  make <- function(value) {
    DTADataSetTabular(
      id = "d",
      specs = specs_from_list(NULL),
      files = list(DTAFileCSV(filename = "x.csv")),
      tables = list(t1 = data.frame(A = c("ok", value)))
    )
  }
  for (value in c("a\tb", "a\nb", "a\rb", "\"hi\" there")) {
    out <- file.path(tempdir(), "wt_unquoted.tsv")
    unlink(out)
    expect_error(
      write_table_to_file(
        make(value), "t1", out,
        quiet = TRUE, get_md5sum = TRUE, write_md5sum_to_file = TRUE
      ),
      "without quoting",
      info = deparse(value)
    )
    # Nothing is written -- no corrupt file and no sidecar vouching for one.
    expect_false(file.exists(out), info = deparse(value))
    expect_length(Sys.glob(paste0(out, "*")), 0L)
  }

  # With quoting the same values are written, and read back intact.
  out <- file.path(tempdir(), "wt_quoted.tsv")
  on.exit(unlink(out), add = TRUE)
  write_table_to_file(
    make("a\tb"), "t1", out,
    quote = TRUE, arrange_by = NULL, quiet = TRUE,
    get_md5sum = FALSE, write_md5sum_to_file = FALSE
  )
  back <- utils::read.delim(out, stringsAsFactors = FALSE)
  expect_identical(back$A, c("ok", "a\tb"))
})

test_that("write_table_to_file() writes a mid-cell quote that reads back, and accepts sep = ''", {
  make <- function(values) {
    DTADataSetTabular(
      id = "d",
      specs = specs_from_list(NULL),
      files = list(DTAFileCSV(filename = "x.csv")),
      tables = list(t1 = data.frame(A = values))
    )
  }
  out <- tempfile(fileext = ".tsv")
  on.exit(unlink(out), add = TRUE)

  write_table_to_file(
    make(c("5\" pipe", "say \"hi\"")), "t1", out,
    arrange_by = NULL, quiet = TRUE,
    get_md5sum = FALSE, write_md5sum_to_file = FALSE
  )
  back <- as.data.frame(arrow::read_delim_arrow(
    out,
    delim = "\t",
    col_types = arrow::schema(A = arrow::utf8())
  ))
  expect_identical(back$A, c("5\" pipe", "say \"hi\""))

  # An empty separator is contained in every string under fixed matching; it
  # must not make every export abort.
  out2 <- tempfile(fileext = ".txt")
  on.exit(unlink(out2), add = TRUE)
  expect_no_error(write_table_to_file(
    make(c("a", "b")), "t1", out2,
    sep = "", arrange_by = NULL, quiet = TRUE,
    get_md5sum = FALSE, write_md5sum_to_file = FALSE
  ))
  # The file must hold the header and both rows, not merely exist.
  lines2 <- gsub("\"", "", readLines(out2, warn = FALSE), fixed = TRUE)
  expect_length(lines2, 3L)
  expect_identical(lines2[[1]], "A")
  expect_setequal(lines2[-1], c("a", "b"))
})

test_that("write_table_to_file() writes UTF-8 bytes whatever the session's locale", {
  # In a session whose native encoding is not UTF-8 (LC_CTYPE=C, or a Windows
  # code page) write.table() translated every string to the native encoding:
  # the C locale wrote "<U+00FC>" for a u-umlaut, a code page wrote its own
  # bytes, which the readers (UTF-8 by default) then refuse or misread.
  df <- data.frame(value = c("caf\u00e9", "\u03bc-test", "plain"), stringsAsFactors = FALSE)
  names(df) <- "n\u00e4me"
  ds <- DTADataSetTabular(
    id = "d",
    specs = specs_from_list(NULL),
    files = list(DTAFileCSV(filename = "x.csv")),
    tables = list(t1 = df)
  )
  # Written by hand from the UTF-8 table: n a-umlaut m e, caf e-acute, mu "-test".
  expected <- c(
    charToRaw("n"), as.raw(c(0xc3, 0xa4)), charToRaw("me\ncaf"), as.raw(c(0xc3, 0xa9)), charToRaw("\n"),
    as.raw(c(0xce, 0xbc)), charToRaw("-test\nplain\n")
  )
  without_cr <- function(bytes) bytes[bytes != as.raw(0x0d)]

  for (compression in c("none", "gzip")) {
    out <- withr::local_tempfile(fileext = ".tsv")
    withr::with_locale(
      c(LC_CTYPE = "C"),
      write_table_to_file(
        ds, "t1", out,
        arrange_by = NULL, compression = compression,
        quiet = TRUE, get_md5sum = FALSE, write_md5sum_to_file = FALSE
      )
    )
    bytes <- if (identical(compression, "gzip")) {
      con <- gzfile(out, "rb")
      on.exit(close(con), add = TRUE)
      readBin(con, "raw", 1000L)
    } else {
      readBin(out, "raw", 1000L)
    }
    expect_identical(without_cr(bytes), expected, info = compression)
  }
})

test_that("write_table_to_file() writes UTF-8 bytes for a factor and with quoting too", {
  df <- data.frame(g = factor(c("\u00fcber", "x")), stringsAsFactors = FALSE)
  ds <- DTADataSetTabular(
    id = "d",
    specs = specs_from_list(NULL),
    files = list(DTAFileCSV(filename = "x.csv")),
    tables = list(t1 = df)
  )
  out <- withr::local_tempfile(fileext = ".tsv")
  withr::with_locale(
    c(LC_CTYPE = "C"),
    write_table_to_file(
      ds, "t1", out,
      arrange_by = NULL, quote = TRUE,
      quiet = TRUE, get_md5sum = FALSE, write_md5sum_to_file = FALSE
    )
  )
  bytes <- readBin(out, "raw", 1000L)
  bytes <- bytes[bytes != as.raw(0x0d)]
  expect_identical(
    bytes,
    c(charToRaw("\"g\"\n\""), as.raw(c(0xc3, 0xbc)), charToRaw("ber\"\n\"x\"\n"))
  )
})

# A one-column table written under `locale` with the named file encoding;
# returns the bytes of the file (without the carriage returns Windows adds).
encoded_bytes <- function(df, fileEncoding, compression = "none", locale = NULL, quote = FALSE) {
  ds <- DTADataSetTabular(
    id = "d",
    specs = specs_from_list(NULL),
    files = list(DTAFileCSV(filename = "x.csv")),
    tables = list(t1 = df)
  )
  out <- withr::local_tempfile(fileext = ".tsv", .local_envir = parent.frame())
  write <- function() {
    write_table_to_file(
      ds, "t1", out,
      arrange_by = NULL, compression = compression, quote = quote, fileEncoding = fileEncoding,
      quiet = TRUE, get_md5sum = FALSE, write_md5sum_to_file = FALSE
    )
  }
  if (is.null(locale)) write() else withr::with_locale(locale, write())
  bytes <- if (identical(compression, "gzip")) {
    con <- gzfile(out, "rb")
    on.exit(close(con), add = TRUE)
    readBin(con, "raw", 1000L)
  } else {
    readBin(out, "raw", 1000L)
  }
  bytes[bytes != as.raw(0x0d)]
}

test_that("write_table_to_file() writes the encoding the caller names, in a UTF-8 session and in the C locale", {
  df <- data.frame(x = c("\u00e4", "caf\u00e9"), stringsAsFactors = FALSE)
  # Written by hand: a-umlaut is U+00E4 (byte E4 in latin1, C3 A4 in UTF-8),
  # e-acute is U+00E9 (E9; C3 A9).
  latin1 <- c(charToRaw("x\n"), as.raw(0xe4), charToRaw("\ncaf"), as.raw(0xe9), charToRaw("\n"))
  utf8 <- c(charToRaw("x\n"), as.raw(c(0xc3, 0xa4)), charToRaw("\ncaf"), as.raw(c(0xc3, 0xa9)), charToRaw("\n"))
  for (locale in list(NULL, c(LC_CTYPE = "C"))) {
    where <- if (is.null(locale)) "this session" else "the C locale"
    for (compression in c("none", "gzip")) {
      info <- paste(where, compression)
      expect_identical(encoded_bytes(df, "latin1", compression, locale), latin1, info = info)
      expect_identical(encoded_bytes(df, "UTF-8", compression, locale), utf8, info = info)
      expect_identical(encoded_bytes(df, "utf8", compression, locale), utf8, info = info)
    }
  }
  # the default is UTF-8 bytes too
  expect_identical(encoded_bytes(df, "UTF-8", locale = c(LC_CTYPE = "C"), quote = TRUE)[1:4], charToRaw("\"x\"\n"))
})

test_that("write_table_to_file() converts quoted text and a factor to the named encoding", {
  df <- data.frame(g = factor(c("\u00fcber", "x")), stringsAsFactors = FALSE)
  # a-umlaut's neighbour u-umlaut is U+00FC: byte FC in latin1.
  expect_identical(
    encoded_bytes(df, "latin1", quote = TRUE),
    c(charToRaw("\"g\"\n\""), as.raw(0xfc), charToRaw("ber\"\n\"x\"\n"))
  )
})

test_that("write_table_to_file() refuses text the named encoding cannot represent, and leaves the file as it was", {
  # U+1F600 has no place in latin1.
  df <- data.frame(x = c("fine", "smile \U0001F600"), stringsAsFactors = FALSE)
  ds <- DTADataSetTabular(
    id = "d",
    specs = specs_from_list(NULL),
    files = list(DTAFileCSV(filename = "x.csv")),
    tables = list(t1 = df)
  )
  out <- withr::local_tempfile(fileext = ".tsv")
  writeLines("previous", out)
  expect_error(
    write_table_to_file(
      ds, "t1", out,
      arrange_by = NULL, overwrite = TRUE, fileEncoding = "latin1",
      quiet = TRUE, get_md5sum = FALSE, write_md5sum_to_file = FALSE
    ),
    regexp = "line 3", class = "dta_encoding_unwritable"
  )
  expect_identical(readLines(out), "previous")
  expect_identical(list.files(dirname(out), pattern = "[.](part|enc)$"), character(0))
})

test_that("write_table_to_file() refuses a fileEncoding that is no encoding", {
  ds <- DTADataSetTabular(
    id = "d",
    specs = specs_from_list(NULL),
    files = list(DTAFileCSV(filename = "x.csv")),
    tables = list(t1 = data.frame(x = "a"))
  )
  # a "//" suffix would let iconv() replace or drop text without a word
  for (bad in list("no-such-encoding", "", NA_character_, c("UTF-8", "latin1"), 1, "latin1//TRANSLIT", "ASCII//IGNORE", "UTF-8//TRANSLIT")) {
    out <- withr::local_tempfile(fileext = ".tsv")
    expect_error(
      write_table_to_file(ds, "t1", out, arrange_by = NULL, fileEncoding = bad, quiet = TRUE),
      class = "dta_encoding_unwritable"
    )
    expect_false(file.exists(out))
  }
})

test_that("write_table_to_file() writes the named encoding in a Windows code-page session too", {
  old <- Sys.getlocale("LC_CTYPE")
  can_set <- nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", "German_Germany.1252")))
  Sys.setlocale("LC_CTYPE", old)
  skip_if_not(can_set, "no Windows code page 1252 locale on this machine")
  # R warns that a code page other than UTF-8 "may cause problems"; that is the
  # point of this session.
  df <- data.frame(x = "\U0001F600", stringsAsFactors = FALSE)
  # U+1F600 is F0 9F 98 80 in UTF-8; code page 1252 cannot hold it.
  bytes <- suppressWarnings(encoded_bytes(df, "UTF-8", locale = c(LC_CTYPE = "German_Germany.1252")))
  expect_identical(bytes, c(charToRaw("x\n"), as.raw(c(0xf0, 0x9f, 0x98, 0x80)), charToRaw("\n")))
})

test_that("write_table_to_file() writes a wide encoding, and a byte order mark only once, also past a block", {
  rows <- sprintf("row%02d", 1:30)
  df <- data.frame(x = rows, stringsAsFactors = FALSE)
  # a text-mode file on Windows ends its lines in CR LF
  eol <- if (.Platform$OS.type == "windows") "\r\n" else "\n"
  text <- paste0(c("x", rows, ""), collapse = eol)
  # ASCII text, so by hand: every letter is its byte and a zero byte, the zero
  # first in the big-endian form.
  le <- as.vector(rbind(charToRaw(text), as.raw(0)))
  be <- as.vector(rbind(as.raw(0), charToRaw(text)))
  expect_gt(length(le), 100L)
  # blocks of 8 bytes: a dozen of them
  real <- dta_transcode_file
  testthat::local_mocked_bindings(
    dta_transcode_file = function(path, to) real(path, to, block_bytes = 8L),
    .package = "DTAtools"
  )
  big <- function(df, enc) {
    ds <- DTADataSetTabular(
      id = "d", specs = specs_from_list(NULL), files = list(DTAFileCSV(filename = "x.csv")), tables = list(t1 = df)
    )
    out <- withr::local_tempfile(fileext = ".tsv", .local_envir = parent.frame())
    write_table_to_file(
      ds, "t1", out,
      arrange_by = NULL, quote = FALSE, fileEncoding = enc, quiet = TRUE, get_md5sum = FALSE, write_md5sum_to_file = FALSE
    )
    readBin(out, "raw", 5000L)
  }
  # UTF-16LE and UTF-16BE name their byte order: no mark at all
  expect_identical(big(df, "UTF-16LE"), le)
  expect_identical(big(df, "UTF-16BE"), be)
  # UTF-16 writes one mark, and the rest is the text in the order the mark names
  bom <- big(df, "UTF-16")
  head2 <- bom[1:2]
  expect_true(identical(head2, as.raw(c(0xff, 0xfe))) || identical(head2, as.raw(c(0xfe, 0xff))))
  expect_identical(bom[-(1:2)], if (identical(head2, as.raw(c(0xff, 0xfe)))) le else be)
})

test_that("write_table_to_file() refuses a table whose unreadable values are missing in it", {
  specs <- DTAColumnSpecCollection(columns = list(
    ID = DTAColumnSpec(id = "ID", type = "SAS Char", length = 4, nullable = FALSE),
    AGE = DTAColumnSpec(id = "AGE", type = "SAS Num", nullable = TRUE)
  ))
  # "x" is not a number: the typed table holds NA there, and a file written
  # from it would validate although the delivery did not.
  ds <- DTADataSetTabular(id = "d", specs = specs, tables = list(
    t1 = data.frame(ID = c("A1", "A2"), AGE = c("30", "x"), stringsAsFactors = FALSE)
  ))
  dir <- withr::local_tempdir()
  out <- file.path(dir, "out.csv")
  writeLines("OLD", out)

  for (compression in c("none", "gzip")) {
    for (arrange_by in list("all", NULL)) {
      expect_error(
        write_table_to_file(ds, "t1", out,
          sep = ",", arrange_by = arrange_by, compression = compression, overwrite = TRUE, quiet = TRUE
        ),
        class = "dta_import_values_lost"
      )
    }
  }
  expect_identical(readLines(out), "OLD")
  expect_identical(list.files(dir, all.files = TRUE, no.. = TRUE), "out.csv")

  # The way out the refusal names: a streamed load keeps the delivered text.
  delivered <- file.path(dir, "delivery.csv")
  writeLines(c("ID,AGE", "A1,30", "A2,x"), delivered)
  streamed <- load_file(
    DTADataSetTabular(id = "d", specs = specs, files = list(DTAFileCSV(filename = "delivery.csv"))),
    file = delivered, handler_index = 1, stream = "always"
  )
  write_table_to_file(
    streamed, names(tables(streamed))[[1]], out,
    sep = ",", arrange_by = NULL, overwrite = TRUE, quiet = TRUE, get_md5sum = FALSE
  )
  expect_identical(readLines(out), c("ID,AGE", "A1,30", "A2,x"))
})

test_that("write_table_to_file() writes a table whose missing values were missing in the delivery", {
  specs <- DTAColumnSpecCollection(columns = list(
    ID = DTAColumnSpec(id = "ID", type = "SAS Char", length = 4, nullable = FALSE),
    AGE = DTAColumnSpec(id = "AGE", type = "SAS Num", nullable = TRUE)
  ))
  ds <- DTADataSetTabular(id = "d", specs = specs, tables = list(
    t1 = data.frame(ID = c("A1", "A2"), AGE = c("30", " "), stringsAsFactors = FALSE)
  ))
  out <- withr::local_tempfile(fileext = ".csv")
  write_table_to_file(ds, "t1", out, sep = ",", arrange_by = NULL, quiet = TRUE, get_md5sum = FALSE)
  expect_identical(readLines(out), c("ID,AGE", "A1,30", "A2,"))
})

# A typed table with one unreadable value ("x" for A2), as a data set and as the
# data frame a user takes out of it to repair it. The record of the value stays
# on that frame through every edit below.
wt_lost <- function(third = "50") {
  specs <- DTAColumnSpecCollection(columns = list(
    ID = DTAColumnSpec(id = "ID", type = "SAS Char", length = 4, nullable = FALSE),
    AGE = DTAColumnSpec(id = "AGE", type = "SAS Num", nullable = TRUE)
  ))
  make <- function(frame) DTADataSetTabular(id = "d", specs = specs, tables = list(t1 = frame))
  ds <- make(data.frame(ID = c("A1", "A2", "A3"), AGE = c("30", "x", third), stringsAsFactors = FALSE))
  list(ds = ds, make = make, frame = as.data.frame(tables(ds)[["t1"]]))
}
wt_written <- function(ds, ...) {
  out <- withr::local_tempfile(fileext = ".csv")
  write_table_to_file(ds, "t1", out, sep = ",", quiet = TRUE, get_md5sum = FALSE, ...)
  readLines(out)
}
wt_refusal <- function(ds, ...) {
  cond <- expect_error(wt_written(ds, ...), class = "dta_import_values_lost")
  gsub("\\s+", " ", cli::ansi_strip(conditionMessage(cond)))
}
wt_assign <- function(ds, table) {
  ds@tables[["t1"]] <- table
  ds
}

test_that("write_table_to_file() writes a table whose unreadable value was repaired in R", {
  lost <- wt_lost()
  repaired <- c("ID,AGE", "A1,30", "A2,40", "A3,50")
  fixed <- lost$frame
  fixed$AGE[2] <- 40
  # The record is still on the frame, or the routes below would test nothing.
  expect_false(is.null(attr(fixed, "dta_import_lost")))

  expect_identical(wt_written(lost$make(fixed), arrange_by = NULL), repaired)
  expect_identical(wt_written(wt_assign(lost$ds, arrow::as_arrow_table(fixed)), arrange_by = NULL), repaired)
  mutated <- dplyr::mutate(lost$frame, AGE = ifelse(ID == "A2", 40, AGE))
  expect_identical(wt_written(lost$make(mutated), arrange_by = NULL), repaired)

  replaced <- lost$frame
  replaced$AGE <- c(1, 2, 3)
  expect_identical(wt_written(lost$make(replaced), arrange_by = NULL), c("ID,AGE", "A1,1", "A2,2", "A3,3"))
})

test_that("write_table_to_file() writes a table whose bad row or column was removed in R", {
  lost <- wt_lost()
  kept <- c("ID,AGE", "A1,30", "A3,50")

  subset <- lost$frame[-2, ]
  filtered <- dplyr::filter(lost$frame, ID != "A2")
  without <- dplyr::compute(dplyr::select(lost$ds@tables[["t1"]], ID))
  # Each still carries the record, or it would be written for want of one.
  for (table in list(subset, filtered, as.data.frame(without))) {
    expect_false(is.null(attr(table, "dta_import_lost")))
  }
  expect_identical(wt_written(lost$make(subset), arrange_by = NULL), kept)
  expect_identical(wt_written(lost$make(filtered), arrange_by = NULL), kept)
  expect_identical(wt_written(wt_assign(lost$ds, without), arrange_by = NULL), c("ID", "A1", "A2", "A3"))
})

test_that("write_table_to_file() still refuses while a recorded column has a missing value", {
  lost <- wt_lost()
  # Sorted, filtered keeping the bad row, and left missing on purpose.
  expect_match(wt_refusal(lost$ds, arrange_by = "AGE", arrange_desc = TRUE), '"x" in column AGE', fixed = TRUE)
  wt_refusal(lost$make(lost$frame[c(3, 2), ]))
  wt_refusal(lost$make(lost$frame))

  # Assigned to a data set that was built clean, so the data set itself holds
  # no import issue: the record is read from the table.
  clean <- lost$make(data.frame(ID = "A1", AGE = "1"))
  expect_length(clean@import_issues, 0L)
  wt_refusal(wt_assign(clean, lost$ds@tables[["t1"]]))

  # Repaired, but the column holds another blank: which one was "x" is unknown.
  other <- wt_lost(third = " ")
  fixed <- other$frame
  fixed$AGE[2] <- 40
  message <- wt_refusal(other$make(fixed))
  expect_match(message, "1 value could not be read", fixed = TRUE)
  expect_match(message, "Column AGE still has missing values", fixed = TRUE)
  expect_match(message, "remove the missing values of that column", fixed = TRUE)
  fixed$AGE[3] <- 50
  expect_identical(wt_written(other$make(fixed), arrange_by = NULL), c("ID,AGE", "A1,30", "A2,40", "A3,50"))

  # A missing date or 64-bit integer in the column counts as missing too.
  dates <- lost$frame
  dates$AGE <- as.Date(c("2024-01-01", NA, "2024-01-03"))
  wt_refusal(lost$make(dates))
  wide <- arrow::as_arrow_table(lost$frame)
  wide$AGE <- arrow::Array$create(c("5000000000", NA, "1"))$cast(arrow::int64())
  expect_s3_class(as.data.frame(wide)$AGE, "integer64")
  expect_false(is.null(attr(as.data.frame(wide), "dta_import_lost")))
  wt_refusal(wt_assign(lost$ds, wide))
})

test_that("write_table_to_file() counts the unreadable values of the columns still affected", {
  # A keeps only the first dta_import_max_rows_per_column records of its
  # unreadable values; the count must be the true one all the same.
  n <- dta_import_max_rows_per_column + 2L
  specs <- DTAColumnSpecCollection(columns = list(
    A = DTAColumnSpec(id = "A", type = "SAS Num", nullable = TRUE),
    B = DTAColumnSpec(id = "B", type = "SAS Num", nullable = TRUE)
  ))
  ds <- DTADataSetTabular(id = "d", specs = specs, tables = list(
    t1 = data.frame(A = rep("x", n), B = c("y", "z", "w", rep("1", n - 3L)))
  ))
  frame <- as.data.frame(tables(ds)[["t1"]])
  make <- function(frame) DTADataSetTabular(id = "d", specs = specs, tables = list(t1 = frame))

  expect_match(wt_refusal(ds), sprintf("%d values could not be read", n + 3L), fixed = TRUE)
  expect_match(wt_refusal(ds), "Columns A and B still have missing values", fixed = TRUE)
  b_repaired <- frame
  b_repaired$B[1:3] <- 1
  expect_match(wt_refusal(make(b_repaired)), sprintf("%d values could not be read", n), fixed = TRUE)
  a_repaired <- frame
  a_repaired$A <- 1
  expect_match(wt_refusal(make(a_repaired)), "3 values could not be read", fixed = TRUE)
})

test_that("write_table_to_file() refuses a spaced column and a matrix column alike", {
  dir <- withr::local_tempdir()
  writeLines(c("Subject ID,Body Weight", "A1,x", "A2,3"), file.path(dir, "s.csv"))
  specs <- DTAColumnSpecCollection(columns = list(
    DTAColumnSpec(id = "Subject ID", type = "SAS Char"),
    DTAColumnSpec(id = "Body Weight", type = "SAS Num", nullable = TRUE)
  ))
  ds <- DTADataSetTabular(id = "d", specs = specs, files = list(DTAFileCSV(filename = "s.csv")))
  ds <- load_file(ds, file = file.path(dir, "s.csv"), handler_index = 1, stream = "never", name = "t1")
  expect_match(wt_refusal(ds), "Column Body Weight still has missing values", fixed = TRUE)

  writeLines(c("\tS 1\tS2", "r1\t1\tx"), file.path(dir, "m.tsv"))
  matrix <- DTADataSetMatrix(
    id = "m",
    specs = DTAColumnSpecCollection(columns = list(
      ID = DTAColumnSpecRowLabel(DTAColumnSpec(id = "ID", type = "SAS Char", nullable = FALSE), header = "")
    )),
    matrix = list(cells = list(type = "SAS Num", nullable = TRUE)),
    files = list(DTAFileTSV(filename = "m.tsv"))
  )
  matrix <- load_file(matrix, file.path(dir, "m.tsv"), name = "t1", stream = "never")
  expect_match(wt_refusal(matrix), "Column S2 still has missing values", fixed = TRUE)
})

test_that("write_table_to_file() keeps what an earlier typing could not read", {
  specs <- DTAColumnSpecCollection(columns = list(
    A = DTAColumnSpec(id = "A", type = "SAS Num", nullable = TRUE),
    B = DTAColumnSpec(id = "B", type = "SAS Num", nullable = TRUE)
  ))
  make <- function(frame) DTADataSetTabular(id = "d", specs = specs, tables = list(t1 = frame))
  typed <- function(frame) as.data.frame(tables(make(frame))[["t1"]])

  # "y" in B, then a new bad value in A, which replaces what check() records.
  first <- typed(data.frame(A = c("x", "2"), B = c("1", "y")))
  first$A[1] <- "40 kg"
  again <- typed(first)
  again$A[1] <- 40
  message <- wt_refusal(make(again))
  expect_match(message, "1 value could not be read", fixed = TRUE)
  expect_match(message, '"y" in column B', fixed = TRUE)
  again$B[2] <- 7
  expect_identical(wt_written(make(again), arrange_by = NULL), c("A,B", "40,1", "2,7"))

  # The same column twice: both unreadable values are counted.
  once <- typed(data.frame(A = c("x", "2"), B = c("1", "3")))
  once$A[2] <- "zz"
  expect_match(wt_refusal(make(once)), "2 values could not be read", fixed = TRUE)
})

test_that("write_table_to_file() does not count a value twice when a column is typed again", {
  specs <- DTAColumnSpecCollection(columns = list(A = DTAColumnSpec(id = "A", type = "SAS Num", nullable = TRUE)))
  make <- function(frame) DTADataSetTabular(id = "d", specs = specs, tables = list(t1 = frame))
  typed <- function(frame) as.data.frame(tables(make(frame))[["t1"]])

  # x, y and z are unreadable; x is repaired and the text of the other two is
  # put back, so two values are unreadable now.
  frame <- typed(data.frame(A = c("x", "y", "z")))
  frame$A <- c("1", "y", "z")
  message <- wt_refusal(make(frame))
  expect_match(message, "2 values could not be read", fixed = TRUE)
  expect_match(message, '"y" in column A', fixed = TRUE)

  # One bad cell put back again and again stays one value.
  frame <- typed(data.frame(A = c("x", "2")))
  for (i in 1:3) {
    frame$A <- c("x", "2")
    frame <- typed(frame)
  }
  expect_match(wt_refusal(make(frame)), "1 value could not be read", fixed = TRUE)
})

test_that("write_table_to_file() takes blank text for a missing value", {
  lost <- wt_lost()
  for (blank in c("", "  ")) {
    for (as_column in list(identity, factor)) {
      frame <- lost$frame
      frame$AGE <- as_column(c("30", blank, "50"))
      wt_refusal(wt_assign(lost$ds, arrow::as_arrow_table(frame)))
    }
  }
})

# ---- line breaks and quotes inside values --------------------------------

wt_text <- function(values, stream = "never") {
  specs <- DTAColumnSpecCollection(columns = list(
    ID = DTAColumnSpec(id = "ID", type = "SAS Char"),
    V = DTAColumnSpec(id = "V", type = "SAS Char")
  ))
  frame <- data.frame(ID = as.character(seq_along(values)), V = values)
  list(
    specs = specs,
    ds = DTADataSetTabular(
      id = "d", specs = specs, files = list(DTAFileCSV(filename = "back.csv")),
      tables = list(t1 = frame)
    )
  )
}
# The bytes of the file, as text.
wt_bytes <- function(path, gzip = FALSE) {
  con <- if (gzip) gzfile(path, "rb") else file(path, "rb")
  on.exit(close(con))
  rawToChar(readBin(con, "raw", 1e5))
}
# What rows end with where the file was written.
wt_eol <- if (.Platform$OS.type == "windows") "\r\n" else "\n"

test_that("write_table_to_file() writes a line break inside a value as it is", {
  values <- c("a\nb", "c\r\nd", "e\rf")
  text <- wt_text(values)
  dir <- withr::local_tempdir()
  # By hand: only the row ends are the platform's.
  expected <- paste0(
    c("\"ID\",\"V\"", "\"1\",\"a\nb\"", "\"2\",\"c\r\nd\"", "\"3\",\"e\rf\""),
    wt_eol,
    collapse = ""
  )
  for (compression in c("none", "gzip")) {
    out <- file.path(dir, paste0(compression, ".csv"))
    write_table_to_file(text$ds, "t1", out,
      sep = ",", quote = TRUE, arrange_by = NULL, compression = compression, quiet = TRUE, get_md5sum = FALSE
    )
    expect_identical(wt_bytes(out, compression == "gzip"), expected, info = compression)
  }
  # Another separator, and another encoding: the same line breaks.
  out <- file.path(dir, "tab.tsv")
  write_table_to_file(text$ds, "t1", out, quote = TRUE, arrange_by = NULL, quiet = TRUE, get_md5sum = FALSE)
  expect_identical(wt_bytes(out), gsub(",", "\t", expected))
  out <- file.path(dir, "latin1.csv")
  write_table_to_file(text$ds, "t1", out,
    sep = ",", quote = TRUE, arrange_by = NULL, fileEncoding = "latin1", quiet = TRUE, get_md5sum = FALSE
  )
  expect_identical(wt_bytes(out), expected)

  # An eol of the caller's is written as given.
  rows <- c("\"ID\",\"V\"", "\"1\",\"a\nb\"", "\"2\",\"c\r\nd\"", "\"3\",\"e\rf\"")
  for (eol in c("\n", "\r\n")) {
    out <- file.path(dir, paste0("eol", nchar(eol), ".csv"))
    write_table_to_file(text$ds, "t1", out,
      sep = ",", quote = TRUE, arrange_by = NULL, eol = eol, quiet = TRUE, get_md5sum = FALSE
    )
    expect_identical(wt_bytes(out), paste0(rows, eol, collapse = ""))
  }
})

test_that("write_table_to_file() writes values with quotes and line breaks that read back", {
  values <- c("say \"hi\"", "\"lead", "trail\"", "back\\slash", "a,b", "a\nb", "c\r\nd")
  text <- wt_text(values)
  out <- file.path(withr::local_tempdir(), "back.csv")
  write_table_to_file(text$ds, "t1", out,
    sep = ",", quote = TRUE, arrange_by = NULL, quiet = TRUE, get_md5sum = FALSE
  )
  # RFC 4180: a quote inside a field is doubled.
  expect_match(wt_bytes(out), "\"say \"\"hi\"\"\"", fixed = TRUE)
  expect_match(wt_bytes(out), "\"\"\"lead\"", fixed = TRUE)
  for (stream in c("never", "always")) {
    loaded <- load_file(
      DTADataSetTabular(id = "d", specs = text$specs, files = list(DTAFileCSV(filename = "back.csv"))),
      file = out, handler_index = 1, stream = stream, name = "t1"
    )
    got <- as.data.frame(dplyr::collect(tables(loaded)[["t1"]]))
    expect_identical(got$V, values, info = stream)
  }
  # The caller's qmethod still wins.
  escaped <- file.path(dirname(out), "escaped.csv")
  write_table_to_file(text$ds, "t1", escaped,
    sep = ",", quote = TRUE, arrange_by = NULL, qmethod = "escape", quiet = TRUE, get_md5sum = FALSE
  )
  expect_match(wt_bytes(escaped), "\"say \\\"hi\\\"\"", fixed = TRUE)
})

# ---- append ---------------------------------------------------------------

test_that("write_table_to_file() refuses to append and leaves the file as it was", {
  ds <- wt_text("x")$ds
  dir <- withr::local_tempdir()
  out <- file.path(dir, "out.tsv")
  writeLines("EARLIER", out)
  for (compression in c("none", "gzip")) {
    for (overwrite in c(TRUE, FALSE)) {
      expect_error(
        write_table_to_file(ds, "t1", out, append = TRUE, overwrite = overwrite, compression = compression, quiet = TRUE),
        class = "dta_append_unsupported"
      )
    }
  }
  # By a prefix of the name and by position, as write.table() would take it.
  expect_error(
    do.call(write_table_to_file, list(
      ds, "t1", out, "all", FALSE, "\t", "", FALSE, FALSE, TRUE, "none", FALSE, FALSE, TRUE, "UTF-8", TRUE
    )),
    class = "dta_append_unsupported"
  )
  expect_error(write_table_to_file(ds, "t1", out, app = TRUE, overwrite = TRUE, quiet = TRUE), class = "dta_append_unsupported")
  expect_identical(readLines(out), "EARLIER")
  expect_identical(list.files(dir, all.files = TRUE, no.. = TRUE), "out.tsv")
  write_table_to_file(ds, "t1", out, append = FALSE, overwrite = TRUE, quiet = TRUE, get_md5sum = FALSE)
  expect_identical(readLines(out), c("ID\tV", "1\tx"))
})

# ---- arranging -------------------------------------------------------------

test_that("write_table_to_file() arranges a factor column by its text", {
  frame <- data.frame(ID = c("c", "a", "b"), F = factor(c("z", "y", "y"), levels = c("z", "y")))
  held <- function(table) {
    DTADataSetTabular(id = "d", specs = specs_from_list(NULL), files = list(DTAFileCSV(filename = "x.csv")), tables = list(t1 = table))
  }
  written <- function(table, ...) wt_written(held(table), ...)
  # "y" before "z", whatever the levels say; ties by the next column.
  all_up <- c("ID,F", "a,y", "b,y", "c,z")
  by_f <- c("ID,F", "a,y", "b,y", "c,z")
  holdings <- list(
    frame = frame,
    table = arrow::as_arrow_table(frame),
    query = dplyr::filter(arrow::as_arrow_table(frame), ID != "")
  )
  for (name in names(holdings)) {
    table <- holdings[[name]]
    expect_identical(written(table), all_up, info = name)
    expect_identical(written(table, arrange_desc = TRUE), c("ID,F", "c,z", "b,y", "a,y"), info = name)
    expect_identical(written(table, arrange_by = "F"), by_f, info = name)
    expect_identical(written(table, arrange_by = "F", arrange_desc = TRUE), c("ID,F", "c,z", "a,y", "b,y"), info = name)
  }
})

test_that("write_table_to_file() arranges every column type it can hold", {
  frame <- data.frame(
    lgl = c(TRUE, FALSE, NA),
    int64 = bit64::as.integer64(c("2", "10", "1")),
    wait = as.difftime(c(10, 2, 1), units = "secs"),
    clock = structure(c(30, 20, 10), class = c("hms", "difftime"), units = "secs"),
    none = NA_character_
  )
  ds <- DTADataSetTabular(id = "d", specs = specs_from_list(NULL), files = list(DTAFileCSV(filename = "x.csv")), tables = list(t1 = frame))
  expect_identical(wt_written(ds, arrange_by = "int64"), c(
    "lgl,int64,wait,clock,none",
    ",1,1,00:00:10,",
    "TRUE,2,10,00:00:30,",
    "FALSE,10,2,00:00:20,"
  ))
  expect_length(wt_written(ds), 4L)
})

test_that("write_table_to_file() sorts text by its bytes, not by the session's collation", {
  ds <- wt_text(c("b", "a", "B"))$ds
  expect_identical(wt_written(ds, arrange_by = "V"), c("ID,V", "3,B", "2,a", "1,b"))
})

# ---- renaming a column that lost a value ------------------------------------

test_that("write_table_to_file() refuses a renamed column that lost a value", {
  lost <- wt_lost()
  renamed <- lost$frame
  names(renamed)[2] <- "AGE2"
  by_dplyr <- dplyr::rename(lost$frame, AGE2 = AGE)
  held <- list(
    lost$make(renamed), lost$make(by_dplyr),
    wt_assign(lost$ds, arrow::as_arrow_table(renamed)),
    # The stored table itself, renamed lazily.
    wt_assign(lost$ds, dplyr::rename(lost$ds@tables[["t1"]], AGE2 = AGE))
  )
  for (ds in held) {
    message <- wt_refusal(ds)
    expect_match(message, "\"x\" in column AGE.", fixed = TRUE)
    expect_match(message, "Column AGE2 still has missing values", fixed = TRUE)
    expect_match(message, "AGE is no longer in the table", fixed = TRUE)
  }

  # Renamed and repaired: written. Dropped, with nothing new: written.
  renamed$AGE2[2] <- 40
  expect_identical(wt_written(lost$make(renamed), arrange_by = NULL), c("ID,AGE2", "A1,30", "A2,40", "A3,50"))
  expect_identical(wt_written(lost$make(lost$frame["ID"]), arrange_by = NULL), c("ID", "A1", "A2", "A3"))
  dropped <- lost$frame
  dropped$AGE <- NULL
  expect_identical(wt_written(lost$make(dropped), arrange_by = NULL), c("ID", "A1", "A2", "A3"))
  # A new column with a blank beside a dropped one cannot be told from a rename.
  dropped$NOTE <- c("", "n", "n")
  wt_refusal(lost$make(dropped))
  # A column the table had when the value was lost is not a new name for it.
  lost2 <- wt_lost(third = " ")
  frame <- lost2$frame
  frame$ID[1] <- NA
  frame$AGE <- NULL
  expect_identical(wt_written(lost2$make(frame), arrange_by = NULL), c("ID", "", "A2", "A3"))
})

test_that("write_table_to_file() keeps each record's column names through a later typing", {
  specs <- DTAColumnSpecCollection(columns = list(
    A = DTAColumnSpec(id = "A", type = "SAS Num", nullable = TRUE),
    B = DTAColumnSpec(id = "B", type = "SAS Num", nullable = TRUE)
  ))
  make <- function(frame) DTADataSetTabular(id = "d", specs = specs, tables = list(t1 = frame))
  typed <- function(frame) as.data.frame(tables(make(frame))[["t1"]])

  first <- typed(data.frame(A = c("1", "2"), B = c("y", "3")))
  names(first)[2] <- "B2"
  first$A <- c("x", "2")
  again <- typed(first)
  again$A[1] <- 5
  message <- wt_refusal(make(again))
  expect_match(message, "Column B2 still has missing values", fixed = TRUE)
})

# ---- the count of values that could not be read ------------------------------

test_that("write_table_to_file() does not count blanks of the column among the lost values", {
  specs <- DTAColumnSpecCollection(columns = list(A = DTAColumnSpec(id = "A", type = "SAS Num", nullable = TRUE)))
  make <- function(frame) DTADataSetTabular(id = "d", specs = specs, tables = list(t1 = frame))
  typed <- function(frame) as.data.frame(tables(make(frame))[["t1"]])

  frame <- typed(data.frame(A = c("x", "y", "3")))
  # Put back as text with x repaired and no blank cell: y is the only unread value.
  frame$A <- c("1", "y", "3")
  message <- wt_refusal(make(frame))
  expect_match(message, "x 1 value could not be read", fixed = TRUE)
  expect_no_match(message, "At most", fixed = TRUE)

  # Typed once more while cells are already blank, as NA or as text: they cannot
  # be told from the values lost before, so the count is a bound and says so.
  # "bad" and the lost y are unread, two values, and three is the bound.
  for (blank in c(NA, "", " ")) {
    frame <- typed(data.frame(A = c("x", "y", "", "")))
    frame$A <- c("bad", blank, blank, blank)
    expect_match(wt_refusal(make(frame)), "At most 3 values could not be read", fixed = TRUE, info = blank)
  }
})

# ---- a table whose file is gone ----------------------------------------------

test_that("write_table_to_file() says which file of a lazy table is gone", {
  dir <- withr::local_tempdir()
  specs <- DTAColumnSpecCollection(columns = list(A = DTAColumnSpec(id = "A", type = "SAS Char")))
  held <- function(dataset) {
    DTADataSetTabular(
      id = "d", specs = specs, files = list(DTAFileCSV(filename = "data.csv")), tables = list(t1 = dataset)
    )
  }
  local <- file.path(dir, "local")
  subtree <- file.path(dir, "subtree")
  for (path in c(local, subtree)) {
    dir.create(path)
    writeLines(c("A", "x"), file.path(path, "data.csv"))
  }
  fs <- arrow::SubTreeFileSystem$create(subtree, arrow::LocalFileSystem$create())
  sets <- list(
    local = held(arrow::open_dataset(file.path(local, "data.csv"), format = "csv")),
    subtree = held(arrow::open_dataset(fs$path(""), format = "csv"))
  )
  # Arrow holds a file it has read for a while, which Windows will not delete.
  invisible(gc())
  unlink(file.path(c(local, subtree), "data.csv"))
  out <- file.path(dir, "out.tsv")
  writeLines("OLD", out)
  for (name in names(sets)) {
    for (arrange_by in list("all", NULL)) {
      condition <- expect_error(
        write_table_to_file(sets[[name]], "t1", out, arrange_by = arrange_by, overwrite = TRUE, quiet = TRUE),
        class = "dta_file_not_found"
      )
      expect_match(cli::ansi_strip(conditionMessage(condition)), "data.csv", fixed = TRUE, info = name)
      # Arrow's own error is kept beneath it.
      expect_s3_class(condition$parent, "error")
    }
  }
  expect_identical(readLines(out), "OLD")
})

test_that("an argument write.table() does not have is refused and names no other file to write", {
  dir <- withr::local_tempdir()
  withr::local_dir(dir)
  writeLines("KEEP", "other.txt")
  writeLines("OLD", "out.tsv")
  ds <- create_example_DTADataSetTabular(2)
  table <- names(tables(ds))[[1]]
  for (extra in list(list(path = "other.txt"), list(data = 1), list(dta_pat = "other.txt"))) {
    args <- c(list(ds, table = table, filename = "out.tsv", overwrite = TRUE, quiet = TRUE), extra)
    expect_error(do.call(write_table_to_file, args))
    expect_identical(readLines("other.txt"), "KEEP")
    expect_identical(readLines("out.tsv"), "OLD")
  }
  expect_setequal(list.files(all.files = TRUE, no.. = TRUE), c("other.txt", "out.tsv"))
})

# ---- what cannot be arranged or written --------------------------------------

test_that("write_table_to_file() refuses to arrange by a name that is not a column", {
  dir <- withr::local_tempdir()
  out <- file.path(dir, "out.tsv")
  writeLines("OLD", out)
  ds <- create_example_DTADataSetTabular(2)
  table <- names(tables(ds))[[1]]
  # "table", "T" and "pi" are variables R would otherwise find.
  for (name in list("nowhere", "table", "T", "pi", c("STUDYID", "nowhere"))) {
    for (desc in c(FALSE, TRUE)) {
      expect_error(
        write_table_to_file(ds, table, out, arrange_by = name, arrange_desc = desc, overwrite = TRUE, quiet = TRUE),
        class = "dta_arrange_column_unknown"
      )
    }
  }
  expect_identical(readLines(out), "OLD")
})

test_that("write_table_to_file() refuses a column of lists and writes nothing", {
  dir <- withr::local_tempdir()
  out <- file.path(dir, "out.tsv")
  writeLines("OLD", out)
  frame <- data.frame(a = c(3, 1, 2))
  frame$l <- list(1:2, 3L, integer())
  nested <- data.frame(a = 1)
  nested$s <- data.frame(n = 1)
  nested$s$inner <- list(1:2)
  # The text inside a struct would be written without quotes.
  struct <- data.frame(a = 1)
  struct$s <- data.frame(txt = "x\ty")
  specs <- DTAColumnSpecCollection(columns = list(a = DTAColumnSpec(id = "a", type = "SAS Num")))
  for (given in list(frame, nested, struct)) {
    ds <- DTADataSetTabular(id = "d", specs = specs, tables = list(t1 = arrow::as_arrow_table(given)))
    for (arrange_by in list("all", "a", NULL)) {
      expect_error(
        write_table_to_file(ds, "t1", out, arrange_by = arrange_by, overwrite = TRUE, quiet = TRUE),
        class = "dta_list_column_unwritable"
      )
    }
  }
  expect_identical(readLines(out), "OLD")
})

test_that("write_table_to_file() takes no other table from its further arguments", {
  dir <- withr::local_tempdir()
  out <- file.path(dir, "out.tsv")
  writeLines("OLD", out)
  ds <- create_example_DTADataSetTabular(2)
  table <- names(tables(ds))[[1]]
  expect_error(write_table_to_file(ds, table, out, overwrite = TRUE, quiet = TRUE, x = data.frame(EVIL = 1), col.names = FALSE))
  expect_identical(readLines(out), "OLD")
})

test_that("write_table_to_file() does not count a renamed and retyped value twice as exact", {
  specs <- DTAColumnSpecCollection(columns = list(
    A = DTAColumnSpec(id = "A", type = "SAS Num", nullable = TRUE),
    Y = DTAColumnSpec(id = "Y", type = "SAS Num", nullable = TRUE)
  ))
  make <- function(frame) DTADataSetTabular(id = "d", specs = specs, tables = list(t1 = frame))
  frame <- as.data.frame(tables(make(data.frame(A = c("x", "2"))))[["t1"]])
  names(frame) <- "Y"
  frame$Y <- c("x", "2")
  # One value is unread; the records of A and of Y may both count it.
  expect_match(wt_refusal(make(frame)), "At most 2 values could not be read", fixed = TRUE)
})

test_that("write_table_to_file() names the delivery whose converted copy is gone", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "delivery.csv")
  writeBin(c(charToRaw("A,B\n1,"), as.raw(0xe4), charToRaw("\n")), path)
  specs <- DTAColumnSpecCollection(columns = list(
    A = DTAColumnSpec(id = "A", type = "SAS Num"), B = DTAColumnSpec(id = "B", type = "SAS Char")
  ))
  ds <- DTADataSetTabular(id = "d", specs = specs, files = list(DTAFileCSV(filename = "delivery.csv", encoding = "latin1")))
  ds <- load_file(ds, file = path, handler_index = 1, stream = "always")
  held <- tables(ds)[[1]]
  copy <- held$files
  ds@tables <- list(q = dplyr::filter(held, B != "zz"))
  invisible(gc())
  unlink(copy)
  expect_false(file.exists(copy))
  condition <- expect_error(
    write_table_to_file(ds, "q", file.path(dir, "out.tsv"), quiet = TRUE),
    class = "dta_file_not_found"
  )
  message <- cli::ansi_strip(conditionMessage(condition))
  expect_match(message, "delivery.csv", fixed = TRUE)
  # Arrow's own error, kept beneath, is the one place that names the copy.
  expect_no_match(cli::ansi_strip(condition$message), basename(copy), fixed = TRUE)
})

test_that("write_table_to_file() writes and arranges a POSIXlt column, which is a list too", {
  frame <- data.frame(a = c("b", "a"))
  frame$t <- strptime(c("2026-01-02 10:00:00", "2026-01-01 09:00:00"), "%Y-%m-%d %H:%M:%S", tz = "UTC")
  specs <- DTAColumnSpecCollection(columns = list(a = DTAColumnSpec(id = "a", type = "SAS Char")))
  ds <- DTADataSetTabular(id = "d", specs = specs, tables = list(t1 = frame))
  out <- file.path(withr::local_tempdir(), "out.tsv")
  written <- function(arrange_by) {
    write_table_to_file(ds, "t1", out, arrange_by = arrange_by, overwrite = TRUE, quiet = TRUE, get_md5sum = FALSE)
    readLines(out)
  }
  later <- "b\t2026-01-02 10:00:00"
  earlier <- "a\t2026-01-01 09:00:00"
  expect_identical(written(NULL), c("a\tt", later, earlier))
  expect_identical(written("t"), c("a\tt", earlier, later))
  expect_identical(written("all"), c("a\tt", earlier, later))
})

test_that("write_table_to_file() writes an hms value as a time of day, hms being loaded with the package", {
  # Without the import nothing loads hms, and the value is written as 1e+05.
  expect_true("hms" %in% names(getNamespaceImports("DTAtools")))
  frame <- data.frame(t = structure(100000, class = c("hms", "difftime"), units = "secs"))
  specs <- DTAColumnSpecCollection(columns = list(t = DTAColumnSpec(id = "t", type = "SAS Time")))
  ds <- DTADataSetTabular(id = "d", specs = specs, tables = list(t1 = frame))
  out <- file.path(withr::local_tempdir(), "out.tsv")
  write_table_to_file(ds, "t1", out, quiet = TRUE, get_md5sum = FALSE)
  expect_identical(readLines(out), c("t", "27:46:40"))
})

test_that("write_table_to_file() keeps the file it was to replace when compressing fails", {
  dir <- withr::local_tempdir()
  out <- file.path(dir, "out.tsv.gz")
  writeLines("OLD", out)
  # As gzip() does: a destination it is to overwrite is removed first.
  testthat::local_mocked_bindings(
    gzip = function(filename, destname, overwrite = FALSE, ...) {
      if (overwrite) unlink(destname)
      stop("no space left")
    },
    .package = "R.utils"
  )
  expect_error(
    write_table_to_file(wt_text("x")$ds, "t1", out, compression = "gzip", overwrite = TRUE, quiet = TRUE),
    "no space left"
  )
  expect_identical(readLines(out), "OLD")
  expect_identical(list.files(dir, all.files = TRUE, no.. = TRUE), "out.tsv.gz")
})

test_that("the refusal of lost values looks at each column once, and the column names are kept once", {
  n <- 20L
  old <- sprintf("C%02d", seq_len(n))
  new <- sprintf("N%02d", seq_len(n))
  specs <- DTAColumnSpecCollection(columns = stats::setNames(
    lapply(c(old, new), function(id) DTAColumnSpec(id = id, type = "SAS Num", nullable = TRUE)), c(old, new)
  ))
  make <- function(frame) DTADataSetTabular(id = "d", specs = specs, tables = list(t1 = frame))
  typed <- as.data.frame(tables(make(as.data.frame(stats::setNames(rep(list("x"), n), old))))[["t1"]])
  lost <- attr(typed, "dta_import_lost", exact = TRUE)
  expect_identical(nrow(lost), n)
  expect_identical(attr(lost, "known"), list(old))

  # Every column renamed and repaired, beside none with a blank: written.
  names(typed) <- new
  typed[] <- 1
  ds <- make(typed)
  looks <- 0L
  blank <- dta_is_blank_cell
  testthat::local_mocked_bindings(dta_is_blank_cell = function(x) {
    looks <<- looks + 1L
    blank(x)
  }, .package = "DTAtools")
  out <- file.path(withr::local_tempdir(), "out.tsv")
  write_table_to_file(ds, "t1", out, quiet = TRUE, get_md5sum = FALSE)
  expect_true(file.exists(out))
  expect_identical(looks, n)
})
