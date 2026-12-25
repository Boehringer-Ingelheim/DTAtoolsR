# Compression, edge-case files, and the stream/handler-routing mechanics of
# reading. REQ-FILE-010 .. REQ-FILE-024.

# ---- fixtures ---------------------------------------------------------------

# Writes `lines` as-is, in binary mode: several cases below depend on the
# exact bytes on disk (a truly empty line, CRLF, a raw quoted newline) and
# writeLines()'s own platform line-ending translation would erase the very
# thing being tested.
fr_write_raw <- function(lines, path, sep = "\n") {
  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeChar(paste0(paste(lines, collapse = sep), sep), con, eos = NULL, useBytes = TRUE)
  path
}

# Passed as `specs` to a bare read_file() wherever a case compares exact
# values: supplying ANY DTAColumnSpecCollection, even one declaring no
# columns, pins every column of the read result to text (see
# dta_delim_reader_plan()), so a numeric-looking value ("30") is read back as
# the string it is in the file rather than inferred as a number -- which is
# not what these particular cases are about.
fr_text_specs <- DTAColumnSpecCollection(columns = list())

# A small two-column specification used wherever a case needs a validation
# VERDICT rather than a bare read: REQ-FILE-011 and REQ-FILE-022 promise "the
# same verdict", which a raw table comparison cannot stand in for.
fr_specs <- function() {
  DTAColumnSpecCollection(columns = list(
    ID = DTAColumnSpec(id = "ID", type = "SAS Char", length = 8, nullable = FALSE),
    AGE = DTAColumnSpec(id = "AGE", type = "SAS Num", nullable = TRUE)
  ))
}

fr_verdict <- function(path, filename = basename(path), specs = fr_specs(), stream = "never") {
  ds <- DTADataSetTabular(
    id = "r", specs = specs,
    files = list(DTAFileCSV(filename = filename))
  )
  ds <- load_file(ds, file = path, handler_index = 1, stream = stream)
  ds <- check(ds, persist = FALSE, quiet = TRUE)
  validation_status(ds)
}

fr_verdict_fields <- function(status) {
  list(
    ok = status$ok,
    columnspec = as.integer(status$n_columnspec_errors),
    import = as.integer(status$n_import_errors)
  )
}

# ---- the .zip guard -----------------------------------------------------------------

test_that("OQ-FILE-020 | a .zip file is refused immediately with an actionable message | REQ-FILE-010", {
  dir <- qa_tempdir()
  p <- file.path(dir, "delivery.csv.zip")
  # The content does not matter -- the extension alone must be enough to
  # refuse the file before a single byte of it is parsed.
  writeLines("not really a zip, and it must not matter", p)

  err_read <- tryCatch(read_file(DTAFileCSV(filename = "delivery.csv.zip"), p), error = function(e) e)
  qa_check("read_file() raises a condition for a .zip file", inherits(err_read, "condition"))
  # REQ-FILE-010 still holds: the message names the reason and a supported
  # alternative, which is now a delivery (the archive is loaded as a whole and
  # each file inside it is matched to the specification).
  qa_step(
    "the message names the reason and a supported alternative, not an opaque parse failure",
    TRUE,
    grepl(".zip archives are not read by a file handler.", conditionMessage(err_read), fixed = TRUE)
  )

  err_open <- tryCatch(open_file(DTAFileCSV(filename = "delivery.csv.zip"), p), error = function(e) e)
  qa_check("open_file() refuses the same file before opening it", inherits(err_open, "condition"))
  qa_step(
    "with the identical message as read_file(), since both share one guard",
    conditionMessage(err_read),
    conditionMessage(err_open)
  )
})

# ---- compression --------------------------------------------------------------------

test_that("OQ-FILE-021 | every extension dta_compression_extensions() advertises reads to the same verdict as uncompressed | REQ-FILE-011", {
  dir <- qa_tempdir()
  exts <- dta_compression_extensions()

  # Asserted explicitly, not just looped over: if this package ever starts
  # advertising a second extension, this comparison fails loudly and says so,
  # rather than the loop below silently exercising only the ones it already
  # knew how to write.
  qa_step("the currently advertised set of auto-detected compression extensions", "gz", exts)

  frame <- data.frame(ID = c("A0000001", "A0000002"), AGE = c("30", "40"), stringsAsFactors = FALSE)
  p_plain <- file.path(dir, "plain.csv")
  qa_write_csv(frame, p_plain)
  plain_verdict <- fr_verdict_fields(fr_verdict(p_plain))

  for (ext in exts) {
    p_comp <- file.path(dir, paste0("comp.csv.", ext))
    # "gz" is the only member of `exts` today; gzip is the only compression
    # qa_write_csv() knows how to produce, which is what this end-to-end case
    # actually needs.
    qa_write_csv(frame, p_comp, gzip = identical(ext, "gz"))
    comp_verdict <- fr_verdict_fields(fr_verdict(p_comp, filename = basename(p_comp)))

    qa_step(
      sprintf("a '.%s'-compressed file reaches the same verdict as its uncompressed twin", ext),
      plain_verdict,
      comp_verdict
    )
  }
})

# ---- edge-case files ------------------------------------------------------------------

test_that("OQ-FILE-022 | an empty file is refused rather than read as zero rows | REQ-FILE-012", {
  dir <- qa_tempdir()
  p <- file.path(dir, "empty.csv")
  file.create(p)

  err_read <- tryCatch(read_file(DTAFileCSV(filename = "empty.csv"), p), error = function(e) e)
  qa_check("read_file() raises a condition for a zero-byte file", inherits(err_read, "condition"))

  err_open <- tryCatch(open_file(DTAFileCSV(filename = "empty.csv"), p), error = function(e) e)
  qa_check("open_file() raises a condition for the same file", inherits(err_open, "condition"))
})

test_that("OQ-FILE-023 | a header-only file reads as a valid table of zero rows | REQ-FILE-013", {
  dir <- qa_tempdir()
  p <- file.path(dir, "headeronly.csv")
  fr_write_raw(c("ID,VAL"), p)

  t <- read_file(DTAFileCSV(filename = "headeronly.csv"), p)

  qa_step("the declared columns are exposed", c("ID", "VAL"), names(t))
  qa_step("and there are no rows", 0L, nrow(t))
})

test_that("OQ-FILE-024 | a line with no content at all is dropped as a record separator | REQ-FILE-014", {
  dir <- qa_tempdir()
  p <- file.path(dir, "blankline.csv")
  # The middle line is genuinely empty -- zero characters between the two
  # newlines -- which is what LIM-001 is about. A row of comma-separated
  # empty fields ("," for two columns) is a different, NOT-dropped case,
  # covered by OQ-FILE-025.
  fr_write_raw(c("ID,AGE", "A001,30", "", "B002,50"), p)

  t <- read_file(DTAFileCSV(filename = "blankline.csv"), p, specs = fr_text_specs)

  qa_step("the blank line contributes no row: two rows remain, not three", 2L, nrow(t))
  qa_step(
    "the two surviving rows are the two non-blank lines",
    data.frame(ID = c("A001", "B002"), AGE = c("30", "50"), stringsAsFactors = FALSE),
    as.data.frame(t)
  )
})

test_that("OQ-FILE-025 | a row that is only partially empty survives intact | REQ-FILE-014", {
  dir <- qa_tempdir()
  p <- file.path(dir, "partial.csv")
  fr_write_raw(c("ID,AGE", "A001,30", ",40", "B002,"), p)

  t <- read_file(DTAFileCSV(filename = "partial.csv"), p, specs = fr_text_specs)

  qa_step("all three rows survive: a merely partial emptiness never drops a row", 3L, nrow(t))
  qa_step(
    "a leading empty field and a trailing empty field both become missing, not dropped",
    data.frame(ID = c("A001", NA, "B002"), AGE = c("30", "40", NA), stringsAsFactors = FALSE),
    as.data.frame(t)
  )
})

# The class of the condition an expression raises.
fr_class <- function(expr) {
  tryCatch(
    {
      force(expr)
      "no condition"
    },
    error = function(e) class(e)[[1L]]
  )
}

# A delivery loaded into a dataset of text columns, on one route.
fr_load <- function(path, ids, stream, encoding = "UTF-8", sep = ",") {
  columns <- stats::setNames(lapply(ids, function(i) {
    DTAColumnSpec(id = i, type = "SAS Char", length = 200, nullable = TRUE)
  }), ids)
  ds <- DTADataSetTabular(
    id = "d", specs = DTAColumnSpecCollection(columns = columns),
    files = list(DTAFileDelim(filename = basename(path), encoding = encoding, sep = sep))
  )
  load_file(ds, file = path, stream = stream)
}

fr_values <- function(ds, column = "V") as.data.frame(dplyr::collect(ds@tables[[1L]]))[[column]]

fr_bytes <- function(dir, name, bytes) {
  path <- file.path(dir, name)
  writeBin(if (is.character(bytes)) charToRaw(bytes) else bytes, path)
  path
}

fr_routes <- c("never", "always")

test_that("OQ-FILE-026 | an embedded newline in a quoted field is preserved | REQ-FILE-015", {
  dir <- qa_tempdir()
  p <- file.path(dir, "embedded_nl.csv")
  fr_write_raw(c("ID,NOTE", 'A001,"line1\nline2"', "A002,plain"), p)

  t <- read_file(DTAFileCSV(filename = "embedded_nl.csv"), p)

  qa_step(
    "the quoted value keeps its internal line break, and the row count is unaffected",
    data.frame(ID = c("A001", "A002"), NOTE = c("line1\nline2", "plain"), stringsAsFactors = FALSE),
    as.data.frame(t)
  )

  # A CR LF inside a value, with a block boundary put on its LF: the padding
  # rows make that position a block size larger than any row.
  text <- paste0(
    "ID,NOTE\r\n", paste0(sprintf("B%03d,pad\r\n", 1:30), collapse = ""),
    "A001,\"line1\r\nline2\"\r\nA002,plain\r\n"
  )
  lf_offset <- regexpr("\r\nline2", text, fixed = TRUE)[[1L]]
  p2 <- file.path(dir, "embedded_crlf.csv")
  writeBin(charToRaw(text), p2)
  written <- c(rep("pad", 30), "line1\r\nline2", "plain")
  handler <- DTAFileCSV(filename = "embedded_crlf.csv")
  for (bytes in c(lf_offset, 64L, 1048576L)) {
    withr::local_options(DTAtools.stream_block_size = bytes)
    qa_step(paste("in memory, block size", bytes), written, as.data.frame(read_file(handler, p2))$NOTE)
    qa_step(paste("streamed, block size", bytes), written, as.data.frame(open_file(handler, p2))$NOTE)
  }

  # Ten thousand CR LF pairs in one value: every block size from 16 to 4111
  # starts a block on one of their LFs.
  p3 <- file.path(dir, "no_block_fits.csv")
  writeBin(charToRaw(paste0("ID,NOTE\r\nA001,\"", strrep("\r\n", 10000), "\"\r\n")), p3)
  withr::local_options(DTAtools.stream_block_size = 16L)
  none <- DTAFileCSV(filename = "no_block_fits.csv")
  qa_step("in memory, no fitting block size is refused", "dta_block_size_unusable", fr_class(read_file(none, p3)))
  qa_step("streamed, no fitting block size is refused", "dta_block_size_unusable", fr_class(open_file(none, p3)))
})

test_that("OQ-FILE-027 | CRLF line endings read identically to LF | REQ-FILE-016", {
  dir <- qa_tempdir()
  lines <- c("ID,VAL", "A001,10", "A002,20")

  p_lf <- file.path(dir, "lf.csv")
  fr_write_raw(lines, p_lf, sep = "\n")
  p_crlf <- file.path(dir, "crlf.csv")
  fr_write_raw(lines, p_crlf, sep = "\r\n")

  t_lf <- as.data.frame(read_file(DTAFileCSV(filename = "lf.csv"), p_lf))
  t_crlf <- as.data.frame(read_file(DTAFileCSV(filename = "crlf.csv"), p_crlf))

  qa_step("CRLF and LF produce the identical table", t_lf, t_crlf)
})

test_that("OQ-FILE-028 | a data row with fewer fields than the header aborts the read | REQ-FILE-017", {
  dir <- qa_tempdir()
  p <- file.path(dir, "toofew.csv")
  fr_write_raw(c("A,B,C", "1,2,3", "4,5"), p)

  err_read <- tryCatch(read_file(DTAFileCSV(filename = "toofew.csv"), p), error = function(e) e)
  qa_check("the eager reader aborts rather than padding the short row", inherits(err_read, "condition"))

  # open_file() is meant to be schema-only and lazy, but a row-width problem
  # is caught at open time too -- pinned in REQ-FILE-017's notes as a
  # surprising edge, not smoothed away here.
  err_open <- tryCatch(open_file(DTAFileCSV(filename = "toofew.csv"), p), error = function(e) e)
  qa_check("the lazy opener aborts on the same file as well", inherits(err_open, "condition"))
})

test_that("OQ-FILE-029 | a data row with more fields than the header aborts the read | REQ-FILE-017", {
  dir <- qa_tempdir()
  p <- file.path(dir, "toomany.csv")
  fr_write_raw(c("A,B,C", "1,2,3", "6,7,8,9"), p)

  err <- tryCatch(read_file(DTAFileCSV(filename = "toomany.csv"), p), error = function(e) e)
  qa_check("the reader aborts rather than truncating the long row", inherits(err, "condition"))
})

test_that("OQ-FILE-030 | plain, quoted and padded headers all clean to the same column names | REQ-FILE-018", {
  dir <- qa_tempdir()
  frame <- data.frame(ID = "A1", VAL = "9", stringsAsFactors = FALSE)

  for (style in c("plain", "quoted", "padded")) {
    p <- file.path(dir, paste0("style_", style, ".csv"))
    qa_write_csv(frame, p, header_style = style)
    t <- read_file(DTAFileCSV(filename = basename(p)), p)
    qa_step(sprintf("header style '%s' cleans to the declared names", style), c("ID", "VAL"), names(t))
  }
})

test_that("OQ-FILE-031 | header names that collide only after cleaning abort with an identifying message | REQ-FILE-019", {
  dir <- qa_tempdir()
  p <- file.path(dir, "dup.csv")
  # "ID" and '" ID "' are two names to Arrow and one after trimming quotes and
  # surrounding whitespace -- the collision this case is about.
  fr_write_raw(c('ID," ID ",VAL', "1,2,3"), p)

  err <- tryCatch(read_file(DTAFileCSV(filename = "dup.csv"), p), error = function(e) e)

  qa_check("the read aborts rather than silently keeping one of the two columns", inherits(err, "condition"))
  qa_step(
    "the message identifies cleaning as the cause and names the colliding column",
    TRUE,
    grepl("left repeated column names", conditionMessage(err), fixed = TRUE) &&
      grepl("\"ID\"", conditionMessage(err), fixed = TRUE)
  )
})

test_that("OQ-FILE-032 | a path with spaces and non-ASCII characters reads correctly | REQ-FILE-020", {
  dir <- qa_tempdir()
  subdir <- file.path(dir, "sub dir éäß")
  dir.create(subdir)
  p <- file.path(subdir, "my file ü.csv")
  fr_write_raw(c("ID,VAL", "A001,10"), p)

  t <- read_file(DTAFileCSV(filename = basename(p)), p, specs = fr_text_specs)

  qa_step(
    "the file is read exactly as the same content would be under an all-ASCII path",
    data.frame(ID = "A001", VAL = "10", stringsAsFactors = FALSE),
    as.data.frame(t)
  )
})

test_that("OQ-FILE-033 | a file with 2000 columns reads correctly within seconds | REQ-FILE-021", {
  dir <- qa_tempdir()
  n_cols <- 2000L
  p <- file.path(dir, "wide.csv")
  fr_write_raw(c(
    paste0("C", seq_len(n_cols), collapse = ","),
    paste(seq_len(n_cols), collapse = ",")
  ), p)

  elapsed <- system.time(t <- read_file(DTAFileCSV(filename = "wide.csv"), p))[["elapsed"]]

  qa_step("every declared column is present", n_cols, ncol(t))
  qa_step("the one data row is read intact", as.character(seq_len(n_cols)), as.character(unlist(as.data.frame(t)[1, ])))
  qa_check(sprintf("2000 columns read within a generous bound (%.2fs elapsed, limit 30s)", elapsed), elapsed < 30)
})

test_that("OQ-FILE-034 | a single field of about 1 MB reads intact within seconds | REQ-FILE-021", {
  dir <- qa_tempdir()
  big_value <- paste(rep("x", 1e6), collapse = "")
  p <- file.path(dir, "bigfield.csv")
  fr_write_raw(c("A,B", paste0("1,\"", big_value, "\"")), p)

  elapsed <- system.time(t <- read_file(DTAFileCSV(filename = "bigfield.csv"), p))[["elapsed"]]

  qa_step("the megabyte-scale field is read back at its full length, unmangled", 1000000L, nchar(as.data.frame(t)$B[[1]]))
  qa_check(sprintf("a ~1MB field reads within a generous bound (%.2fs elapsed, limit 30s)", elapsed), elapsed < 30)
})

# ---- stream modes, handler routing, and lazy opening -----------------------------------

test_that("OQ-FILE-035 | stream = 'never', 'auto' and 'always' reach the identical verdict | REQ-FILE-022", {
  dir <- qa_tempdir()
  p <- file.path(dir, "verdict.csv")
  # AGE is unparseable in row 2, which gives the three modes something
  # non-trivial to agree on: an import error, not just a clean pass.
  fr_write_raw(c("ID,AGE", "A0000001,30", "A0000002,abc"), p)

  expected <- list(ok = FALSE, columnspec = 0L, import = 1L)

  for (mode in c("never", "auto", "always")) {
    actual <- fr_verdict_fields(fr_verdict(p, stream = mode))
    qa_step(sprintf("stream = '%s' reaches the expected verdict", mode), expected, actual)
  }
})

test_that("OQ-FILE-036 | handler_index routes a delivered file to the handler it names | REQ-FILE-023", {
  dir <- qa_tempdir()
  p_csv <- file.path(dir, "a.csv")
  fr_write_raw(c("ID,AGE", "A0000001,30"), p_csv)
  p_tsv <- file.path(dir, "b.tsv")
  fr_write_raw(c("ID\tAGE", "A0000002\t40"), p_tsv, sep = "\n")

  ds <- DTADataSetTabular(
    id = "multi", specs = fr_specs(),
    files = list(DTAFileCSV(filename = "a.csv"), DTAFileTSV(filename = "b.tsv"))
  )
  ds <- load_file(ds, file = p_csv, handler_index = 1, stream = "never")
  ds <- load_file(ds, file = p_tsv, handler_index = 2, stream = "never")

  qa_step("each delivered file lands under its own table name", c("a", "b"), sort(names(tables(ds))))
  # AGE comes back numeric, not text: load_file() (unlike a bare read_file())
  # coerces every declared column to its specified type, and fr_specs()
  # declares AGE as "SAS Num" -- this is real typing per the specification,
  # not the incidental inference a bare read without specs would apply.
  qa_step(
    "handler_index 1's table holds the CSV's content, AGE coerced to the declared numeric type",
    data.frame(ID = "A0000001", AGE = 30, stringsAsFactors = FALSE),
    as.data.frame(tables(ds)[["a"]])
  )
  qa_step(
    "handler_index 2's table holds the TSV's content, coerced the same way",
    data.frame(ID = "A0000002", AGE = 40, stringsAsFactors = FALSE),
    as.data.frame(tables(ds)[["b"]])
  )
})

test_that("OQ-FILE-037 | open_file returns a lazy dataset, never a materialised table | REQ-FILE-024", {
  dir <- qa_tempdir()
  p <- file.path(dir, "lazy.csv")
  fr_write_raw(c("A,B,C", "1,2,3"), p)

  ds <- open_file(DTAFileCSV(filename = "lazy.csv"), p)
  t <- read_file(DTAFileCSV(filename = "lazy.csv"), p)

  qa_step("the column names are known from the header alone", c("A", "B", "C"), names(ds))
  qa_check("open_file() returns a lazy Dataset object", inherits(ds, "Dataset"))
  qa_check("...unlike read_file(), which returns an already-materialised table", !inherits(t, "Dataset"))
})

test_that("OQ-FILE-055 | quote = \"\" declares a file with no quote character and keeps a literal double quote | REQ-FILE-032", {
  dir <- qa_tempdir()
  p <- file.path(dir, "noquote.psv")
  fr_write_raw(c("ID|NOTE", "1|5\" pipe", "2|plain"), p)

  handler <- DTAFileDelim(filename = "noquote.psv", sep = "|", quote = "")
  t <- as.data.frame(read_file(handler, p))

  qa_step("the value with a double quote is read as written", c("5\" pipe", "plain"), as.character(t$NOTE))
  qa_step("both rows are read", 2L, nrow(t))
})

test_that("OQ-FILE-056 | a UTF-16 file is refused with the same advice in every stream mode | REQ-FILE-033", {
  dir <- qa_tempdir()
  p <- file.path(dir, "wide.csv")
  # Written from the specification's own bytes, not through the package.
  writeBin(iconv("ID,AGE\nA1,30\n", from = "UTF-8", to = "UTF-16LE", toRaw = TRUE)[[1]], p)

  for (mode in c("never", "auto", "always")) {
    ds <- DTADataSetTabular(
      id = "w", specs = fr_specs(),
      files = list(DTAFileCSV(filename = "wide.csv", encoding = "UTF-16LE"))
    )
    msg <- tryCatch(
      load_file(ds, file = p, handler_index = 1, stream = mode),
      error = function(e) gsub("[[:space:]]+", " ", conditionMessage(e))
    )
    qa_check(
      paste0("stream = \"", mode, "\" refuses and says to convert to UTF-8 first"),
      is.character(msg) && grepl("Convert the file to UTF-8 first", msg, fixed = TRUE)
    )
  }
})

test_that("OQ-FILE-067 | a header row over 1 MiB of quoted labels is read whole, not aborted as a quoted line break | REQ-FILE-043", {
  dir <- qa_tempdir()
  labels <- paste0("\"label number ", seq_len(60000L), "\"", collapse = ",")
  path <- file.path(dir, "wide.csv")
  writeBin(charToRaw(paste0(labels, "\n", strrep("1,", 59999L), "1\n")), path)
  qa_check("the header row is longer than 1 MiB", file.size(path) > 1048576)

  handler <- DTAFileCSV(filename = "wide.csv")
  read <- read_file(handler, path)
  qa_step("read_file(): one row of 60000 columns", c(1L, 60000L), dim(as.data.frame(read)))
  qa_step(
    "the last column is named by the last label",
    "label number 60000", utils::tail(names(as.data.frame(read)), 1)
  )

  opened <- open_file(handler, path)
  qa_step("open_file(): the same 60000 columns", 60000L, length(names(opened)))
  qa_step("and the first and last labels", c("label number 1", "label number 60000"), names(opened)[c(1, 60000)])
})

test_that("OQ-FILE-068 | read_file(), open_file() and load_file() refuse a directory with class dta_file_is_directory and read nothing below it | REQ-FILE-044", {
  dir <- qa_tempdir()
  # A directory whose own name satisfies the handler, holding a member that is
  # a perfectly good file: the refusal must be about the directory, not about
  # a name or the content.
  target <- file.path(dir, "delivery.csv")
  dir.create(target)
  member <- "member_of_the_directory_7731.csv"
  writeLines(c("A,B", "1,2"), file.path(target, member))
  # A regular file beside it, which must still read.
  regular <- file.path(dir, "regular.csv")
  writeLines(c("A,B", "1,2"), regular)

  handler <- DTAFileCSV(filename = "delivery.csv")
  err_read <- tryCatch(read_file(handler, target), error = function(e) e)
  qa_check("read_file() raises dta_file_is_directory", inherits(err_read, "dta_file_is_directory"))
  qa_check("read_file()'s message names no file below the directory", !grepl(member, conditionMessage(err_read), fixed = TRUE))

  err_open <- tryCatch(open_file(handler, target), error = function(e) e)
  qa_check("open_file() raises dta_file_is_directory", inherits(err_open, "dta_file_is_directory"))
  qa_check("open_file()'s message names no file below the directory", !grepl(member, conditionMessage(err_open), fixed = TRUE))

  ds <- DTADataSetFile(id = "delivery", files = list(DTAFileAny(filename = ".*", pattern = TRUE)))
  err_load <- tryCatch(load_file(ds, file = target, handler_index = 1), error = function(e) e)
  qa_check("load_file() raises dta_file_is_directory", inherits(err_load, "dta_file_is_directory"))
  qa_check("load_file()'s message names no file below the directory", !grepl(member, conditionMessage(err_load), fixed = TRUE))

  # The same functions accept an ordinary file, so the refusal above is about
  # the directory.
  read <- read_file(DTAFileCSV(filename = "regular.csv"), regular)
  qa_step("a regular file still reads: one row", 1L, nrow(as.data.frame(read)))
  opened <- open_file(DTAFileCSV(filename = "regular.csv"), regular)
  qa_step("and opens with its two columns", c("A", "B"), names(opened))
  bound <- load_file(ds, file = regular, handler_index = 1)
  qa_step("and a regular file binds to the dataset", 1L, length(bound@file_paths))

  # A matrix dataset refuses a directory the same way.
  mx_dir <- file.path(dir, "m.tsv")
  dir.create(mx_dir)
  writeLines("a\tb", file.path(mx_dir, member))
  err_matrix <- tryCatch(load_file(mx_ds(), file = mx_dir), error = function(e) e)
  qa_check("load_file() on a matrix dataset raises dta_file_is_directory", inherits(err_matrix, "dta_file_is_directory"))
  qa_check("and its message names no file below the directory", !grepl(member, conditionMessage(err_matrix), fixed = TRUE))
})

test_that("OQ-FILE-069 | a quote at only one edge of a header name is kept, a matched pair around the whole name is removed, and Length 5\" checks clean in memory and streamed | REQ-FILE-045", {
  dir <- qa_tempdir()

  # `field` is what is written in the header line of the file; `name` is the
  # column name REQ-FILE-045 says it reads as. A doubled quote inside a quoted
  # CSV field stands for one quote, so "Length 5""" is the name Length 5" and
  # """Subject ID""" is the name "Subject ID" with its quotes in the text.
  cases <- list(
    list(field = "\"Length 5\"\"\"", name = "Length 5\""),
    list(field = "\"\"\"lead\"", name = "\"lead"),
    list(field = "\"trail\"\"\"", name = "trail\""),
    list(field = "\"\"\"Subject ID\"\"\"", name = "Subject ID"),
    list(field = "\"\"\"  padded  \"\"\"", name = "padded")
  )
  for (i in seq_along(cases)) {
    p <- fr_write_raw(c(paste0("ID,", cases[[i]]$field), "A1,5"), file.path(dir, sprintf("quote_%d.csv", i)))
    t <- read_file(DTAFileCSV(filename = basename(p)), p)
    qa_step(
      sprintf("the header field %s reads as the column name %s", cases[[i]]$field, cases[[i]]$name),
      c("ID", cases[[i]]$name), names(t)
    )
  }

  # The same name written without CSV quoting at all.
  bare <- fr_write_raw(c("ID,Length 5\"", "A1,5"), file.path(dir, "bare.csv"))
  qa_step(
    "a bare header field Length 5\" reads as the name Length 5\"",
    c("ID", "Length 5\""), names(read_file(DTAFileCSV(filename = "bare.csv"), bare))
  )

  specs <- DTAColumnSpecCollection(columns = stats::setNames(
    list(
      DTAColumnSpec(id = "ID", type = "SAS Char", length = 8, nullable = FALSE),
      DTAColumnSpec(id = "Length 5\"", type = "SAS Char", length = 8, nullable = FALSE)
    ),
    c("ID", "Length 5\"")
  ))
  path <- fr_write_raw(c("ID,\"Length 5\"\"\"", "A1,x1"), file.path(dir, "inches.csv"))
  for (mode in c("never", "always")) {
    qa_step(
      sprintf("stream = \"%s\": a file headed Length 5\" is valid against the column Length 5\"", mode),
      list(ok = TRUE, columnspec = 0L, import = 0L),
      fr_verdict_fields(fr_verdict(path, specs = specs, stream = mode))
    )
  }
})

# ---- refusals ----------------------------------------------------------------

test_that("OQ-FILE-077 | malformed quoting is refused on both routes | REQ-FILE-049", {
  dir <- qa_tempdir()
  broken <- c(
    "a quote that is never closed" = "ID,N,V\nA1,1,x\nA2,2,\"ab\nA3,3,z\n",
    "a stray quote closed by a later one" = "ID,N,V\nA1,1,x\nA2,2,\"ab\nA3,3,z\nA4,4,\"yy\"\nA5,5,w\n",
    "text after a closing quote" = "ID,N,V\nA1,1,\"5\" pipe\n",
    "a space after a closing quote" = "ID,N,V\nA1,1,\"a\" \n"
  )
  for (case in names(broken)) {
    path <- fr_bytes(dir, "q.csv", broken[[case]])
    for (stream in fr_routes) {
      qa_step(paste(case, stream), "dta_quote_malformed", fr_class(fr_load(path, c("ID", "N", "V"), stream)))
    }
  }

  fine <- fr_bytes(dir, "f.csv", "ID,V\nA1,\"say \"\"hi\"\"\"\nA2,5\" pipe\n")
  for (stream in fr_routes) {
    qa_step(
      paste("doubled quotes and a quote inside an unquoted value are read,", stream),
      c("say \"hi\"", "5\" pipe"),
      fr_values(fr_load(fine, c("ID", "V"), stream))
    )
  }
})

test_that("OQ-FILE-078 | a 0x00 byte and a cut or padded gzip file are refused | REQ-FILE-050", {
  dir <- qa_tempdir()
  rows <- paste0("ID,V\n", paste(sprintf("A%d,x%d\n", 1:2000, 1:2000), collapse = ""))
  whole <- file.path(dir, "whole.csv.gz")
  con <- gzfile(whole, "wb")
  writeBin(charToRaw(rows), con)
  close(con)
  gz <- readBin(whole, "raw", file.size(whole))

  cases <- list(
    "zero bytes at the end" = list(name = "z.csv", bytes = c(charToRaw(rows), raw(4096)), class = "dta_nul_byte"),
    "a zero byte inside a value" = list(name = "n.csv", bytes = c(charToRaw("ID,V\nA1,x"), raw(1), charToRaw("y\n")), class = "dta_nul_byte"),
    "a gzip file cut inside its data" = list(name = "c.csv.gz", bytes = gz[seq_len(length(gz) %/% 2L)], class = "dta_archive_truncated"),
    "a gzip file without its trailer" = list(name = "t.csv.gz", bytes = gz[seq_len(length(gz) - 4L)], class = "dta_archive_truncated"),
    "bytes after a gzip file" = list(name = "p.csv.gz", bytes = c(gz, raw(100)), class = "dta_archive_truncated")
  )
  for (case in names(cases)) {
    path <- fr_bytes(dir, cases[[case]]$name, cases[[case]]$bytes)
    for (encoding in c("UTF-8", "latin1")) {
      for (stream in fr_routes) {
        qa_step(
          paste(case, encoding, stream), cases[[case]]$class,
          fr_class(fr_load(path, c("ID", "V"), stream, encoding))
        )
      }
    }
  }

  # A line of 65 MiB without an end, in an archive of some kilobytes.
  long <- function(name, head) {
    path <- file.path(dir, name)
    con <- gzfile(path, "wb")
    writeBin(c(charToRaw(head), rep(charToRaw("a"), 65 * 1048576)), con)
    close(con)
    path
  }
  for (stream in fr_routes) {
    qa_step(
      paste("a first line without end,", stream), "dta_header_too_large",
      fr_class(fr_load(long("h.csv.gz", ""), c("ID", "V"), stream))
    )
    qa_step(
      paste("a later line without end,", stream), "dta_line_too_long",
      fr_class(fr_load(long("l.csv.gz", "ID,V\n"), c("ID", "V"), stream))
    )
  }
})

test_that("OQ-FILE-079 | another encoding reads the same in memory and streamed | REQ-FILE-051", {
  dir <- qa_tempdir()
  bom <- fr_bytes(dir, "b.csv", c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw("ID,V\nA1,x\n")))
  # U+30DD is 0x83 0x7C in Shift-JIS, and 0x7C is the delimiter.
  sjis <- fr_bytes(dir, "s.txt", iconv("ID|V\nA1|\u30dd\n", "UTF-8", "SHIFT-JIS", toRaw = TRUE)[[1L]])
  upper <- file.path(dir, "u.csv.GZ")
  con <- gzfile(upper, "wb")
  writeBin(charToRaw("ID,V\nA1,x\n"), con)
  close(con)

  for (stream in fr_routes) {
    qa_step(
      paste("a UTF-8 byte order mark in a latin1 file is refused,", stream),
      "dta_encoding_invalid", fr_class(fr_load(bom, c("ID", "V"), stream, "latin1"))
    )
    for (utf8 in c("UTF-8", "UTF8")) {
      qa_step(paste(utf8, "names UTF-8,", stream), "x", fr_values(fr_load(bom, c("ID", "V"), stream, utf8)))
    }
    qa_step(
      paste("a delimiter byte inside a character splits nothing,", stream),
      "\u30dd", fr_values(fr_load(sjis, c("ID", "V"), stream, "SHIFT-JIS", sep = "|"))
    )
    for (encoding in c("UTF-8", "latin1")) {
      qa_step(paste(".GZ is read,", encoding, stream), "x", fr_values(fr_load(upper, c("ID", "V"), stream, encoding)))
    }
  }
})
