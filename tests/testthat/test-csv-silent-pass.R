# A delimited file that must fail may not pass, streamed or in memory. Every
# file here is built byte by byte, and every expectation comes from how it was
# built.

csp_dataset <- function(ids, handler) {
  columns <- stats::setNames(lapply(ids, function(i) {
    DTAColumnSpec(id = i, type = "SAS Char", length = 200, nullable = TRUE)
  }), ids)
  DTADataSetTabular(id = "d", specs = DTAColumnSpecCollection(columns = columns), files = list(handler))
}

csp_file <- function(name, bytes, gzip = FALSE, env = parent.frame()) {
  path <- file.path(withr::local_tempdir(.local_envir = env), name)
  if (is.character(bytes)) bytes <- charToRaw(bytes)
  con <- if (gzip) gzfile(path, "wb") else file(path, "wb")
  writeBin(bytes, con)
  close(con)
  path
}

csp_load <- function(path, ids, stream, encoding = "UTF-8", sep = NULL) {
  handler <- if (is.null(sep)) {
    DTAFileCSV(filename = basename(path), encoding = encoding)
  } else {
    DTAFileDelim(filename = basename(path), encoding = encoding, sep = sep)
  }
  load_file(csp_dataset(ids, handler), file = path, stream = stream)
}

csp_checked <- function(...) check(csp_load(...), quiet = TRUE)

csp_values <- function(ds) as.data.frame(dplyr::collect(ds@tables[[1L]]))

csp_routes <- c("never", "always")

csp_rows <- paste0("ID,V\n", paste(sprintf("A%d,x%d", 1:2000, 1:2000), collapse = "\n"), "\n")

test_that("a cut .csv.gz in another encoding is refused on both routes", {
  whole <- csp_file("a.csv.gz", csp_rows, gzip = TRUE)
  bytes <- readBin(whole, "raw", file.size(whole))
  # The last cut drops the trailer only, the first ones end inside the data.
  for (keep in c(as.integer(length(bytes) * c(0.22, 0.34, 0.6)), length(bytes) - 4L)) {
    cut <- csp_file("c.csv.gz", bytes[seq_len(keep)])
    for (stream in csp_routes) {
      expect_error(csp_checked(cut, c("ID", "V"), stream, "latin1"), class = "dta_archive_truncated")
    }
  }
})

test_that("bytes after a gzip archive are refused on both routes", {
  whole <- csp_file("a.csv.gz", csp_rows, gzip = TRUE)
  bytes <- readBin(whole, "raw", file.size(whole))
  padded <- csp_file("p.csv.gz", c(bytes, raw(100)))
  for (stream in csp_routes) {
    expect_error(csp_checked(padded, c("ID", "V"), stream, "latin1"), class = "dta_archive_truncated")
  }
})

test_that("a NUL byte is refused with its class, wherever it sits", {
  tail <- csp_file("z.csv", c(charToRaw(csp_rows), raw(4096)))
  last <- csp_file("y.csv", c(charToRaw("ID,V\nA1,x\nA2,yes"), raw(8)))
  middle <- csp_file("n.csv", c(charToRaw("ID,V\nA1,x"), raw(1), charToRaw("y\n")))
  for (path in c(tail, last, middle)) {
    for (encoding in c("UTF-8", "latin1")) {
      for (stream in csp_routes) {
        expect_error(csp_checked(path, c("ID", "V"), stream, encoding), class = "dta_nul_byte")
      }
    }
  }
})

test_that("malformed quoting is refused instead of hiding rows or characters", {
  cases <- list(
    never_closed = "ID,N,V\nA1,1,x\nA2,2,\"ab\nA3,3,z\nA4,4,z\n",
    cut_in_last_field = "ID,N,V\nA1,1,x\nA2,2,\"ab",
    closed_by_a_later_quote = "ID,N,V\nA1,1,x\nA2,2,\"ab\nA3,BAD,z\nA4,4,\"yy\"\nA5,5,w\n",
    text_after_quote = "ID,N,V\nA1,1,\"5\" pipe\n",
    space_after_quote = "ID,N,V\nA1,1,\"a\" \n"
  )
  for (case in names(cases)) {
    path <- csp_file("q.csv", cases[[case]])
    for (stream in csp_routes) {
      expect_error(csp_checked(path, c("ID", "N", "V"), stream), class = "dta_quote_malformed", info = case)
    }
  }
})

test_that("doubled quotes and a quote inside an unquoted value are read as written", {
  path <- csp_file("q.csv", "ID,V\nA1,\"say \"\"hi\"\"\"\nA2,5\" pipe\nA3,\"\"\n")
  for (stream in csp_routes) {
    expect_identical(csp_values(csp_load(path, c("ID", "V"), stream))$V[1:2], c("say \"hi\"", "5\" pipe"))
  }
})

test_that("a quoted line break is one value at every block size", {
  split <- csp_file("s.csv", "ID,V\n1,xx\n2,\"aa\nb,b\"\n3,yy\n")
  crlf <- "ID,V\n1,xx\n2,\"aa\r\nbb\"\n3,yy\n"
  # The 0-based position of the quoted LF: a block of this size, or of a divisor
  # of it, is the one that used to lose it.
  lf_at <- regexpr("\r\n", crlf, fixed = TRUE)[[1L]]
  path <- csp_file("c.csv", crlf)
  for (stream in csp_routes) {
    for (block in c(13L, 14L, 15L, lf_at, 64L)) {
      withr::local_options(DTAtools.stream_block_size = block)
      expect_identical(csp_values(csp_load(split, c("ID", "V"), stream))$V, c("xx", "aa\nb,b", "yy"), info = block)
      expect_identical(csp_values(csp_load(path, c("ID", "V"), stream))$V, c("xx", "aa\r\nbb", "yy"), info = block)
    }
  }
})

test_that("a UTF-8 byte order mark contradicts another declared encoding", {
  path <- csp_file("b.csv", c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw("ID,V\nA1,x\n")))
  for (stream in csp_routes) {
    expect_error(csp_checked(path, c("ID", "V"), stream, "latin1"), class = "dta_encoding_invalid")
    for (utf8 in c("UTF-8", "UTF8")) {
      expect_true(csp_checked(path, c("ID", "V"), stream, utf8)@validation_index[[1L]]$ok)
    }
  }
})

test_that("a delimiter byte inside a Shift-JIS character splits nothing", {
  # U+30DD is 0x83 0x7C in Shift-JIS, and 0x7C is the delimiter.
  text <- "ID|V\nA1|\u30dd\n"
  path <- csp_file("s.txt", iconv(text, "UTF-8", "SHIFT-JIS", toRaw = TRUE)[[1L]])
  for (stream in csp_routes) {
    ds <- csp_load(path, c("ID", "V"), stream, "SHIFT-JIS", sep = "|")
    expect_identical(csp_values(ds)$V, "\u30dd")
  }
})

test_that("an upper-case .GZ file is read on both routes", {
  path <- csp_file("u.csv.GZ", "ID,V\nA1,x\n", gzip = TRUE)
  for (stream in csp_routes) {
    for (encoding in c("UTF-8", "latin1")) {
      expect_identical(csp_values(csp_load(path, c("ID", "V"), stream, encoding))$V, "x")
    }
  }
})

test_that("a header without a final newline has zero rows", {
  path <- csp_file("h.csv", "ID,V")
  for (stream in csp_routes) {
    entry <- csp_checked(path, c("ID", "V"), stream)@validation_index[[1L]]
    expect_true(entry$ok)
    expect_identical(as.numeric(entry$n_rows), 0)
  }
})

test_that("a refusal of a converted file names the delivered one", {
  path <- csp_file("ragged.csv", "ID,V\nA1,x,9\n")
  message <- tryCatch(csp_load(path, c("ID", "V"), "always", "latin1"), error = conditionMessage)
  expect_match(message, "ragged.csv", fixed = TRUE)
  expect_no_match(message, "dta_transcode", fixed = TRUE)
})

# A scan that ends early and reports nothing: what Arrow does now and then when
# it loses a parse error.
csp_short_reader <- function(env = parent.frame()) {
  real <- dta_batch_reader
  testthat::local_mocked_bindings(dta_batch_reader = function(x, ...) {
    reader <- real(x, ...)
    given <- 0L
    list(
      schema = reader$schema,
      read_next_batch = function() {
        given <<- given + 1L
        if (given > 1L) NULL else reader$read_next_batch()$Slice(0, 1)
      },
      read_table = function() reader$read_table()$Slice(0, 1)
    )
  }, .env = env)
}

test_that("a scan that ends early gives no verdict, and the next check reads again", {
  path <- csp_file("a.csv", "ID,V\nA1,x\nA2,y\nA3,z\n")
  ds <- csp_load(path, c("ID", "V"), "always")
  csp_short_reader()
  expect_error(check(ds, quiet = TRUE), class = "dta_read_incomplete")
  expect_error(check(ds, quiet = TRUE), class = "dta_read_incomplete")
})

test_that("a scan that ends early fails validate_file_stream() and inspection too", {
  path <- csp_file("a.csv", "ID,V\nA1,x\nA2,y\nA3,z\n")
  ds <- csp_load(path, c("ID", "V"), "always")
  csp_short_reader()
  expect_error(
    validate_file_stream(csp_dataset(c("ID", "V"), DTAFileCSV(filename = "a.csv"))@specs, path, verbose = FALSE),
    class = "dta_read_incomplete"
  )
  expect_error(dta_read_lazy_frame(ds@tables[[1L]]), class = "dta_read_incomplete")
})

test_that("check() refuses a CSV dataset that DTAtools did not open", {
  path <- csp_file("a.csv", "ID,V\nA1,x\nA2,y\n")
  specs <- csp_dataset(c("ID", "V"), DTAFileCSV(filename = "a.csv"))@specs
  foreign <- DTADataSetTabular(id = "d", specs = specs, tables = list(t = arrow::open_dataset(path, format = "csv")))
  expect_error(check(foreign, quiet = TRUE), class = "dta_dataset_not_counted")

  loaded <- csp_load(path, c("ID", "V"), "always")
  filtered <- DTADataSetTabular(id = "d", specs = specs, tables = list(t = dplyr::filter(loaded@tables[[1L]], ID == "A1")))
  expect_error(check(filtered, quiet = TRUE), class = "dta_dataset_not_counted")

  parquet <- withr::local_tempfile(fileext = ".parquet")
  arrow::write_parquet(data.frame(ID = "A1", V = "x"), parquet)
  cached <- DTADataSetTabular(id = "d", specs = specs, tables = list(t = arrow::open_dataset(parquet)))
  expect_true(check(cached, quiet = TRUE)@validation_index[[1L]]$ok)
})

test_that("validate_table() refuses a lazy table instead of passing it", {
  path <- csp_file("a.csv", "ID,V\nA1,x\n")
  specs <- csp_dataset(c("ID", "V"), DTAFileCSV(filename = "a.csv"))@specs
  expect_error(
    validate_table(specs, open_file(DTAFileCSV(filename = "a.csv"), path), verbose = FALSE),
    class = "dta_lazy_table_refused"
  )
})

test_that("a specification that still says newlines_in_values is told to delete it", {
  expect_error(
    dta_file_handlers_from_list(list(type = "csv", filename = "a.csv", newlines_in_values = TRUE)),
    "no longer needed",
    class = "dta_file_unknown_key"
  )
})

test_that("a short read leaves an existing Parquet cache as it was", {
  path <- csp_file("a.csv", "ID,V\nA1,x\nA2,y\nA3,z\n")
  specs <- csp_dataset(c("ID", "V"), DTAFileCSV(filename = "a.csv"))@specs
  cache <- file.path(withr::local_tempdir(), "cache")
  cache_as_parquet(specs, path, cache_path = cache)
  before <- tools::md5sum(list.files(cache, recursive = TRUE, full.names = TRUE))

  # As if the pre-scan had found one row more than the conversion reads.
  testthat::local_mocked_bindings(dta_expected_rows = function(x) 4)
  expect_error(cache_as_parquet(specs, path, cache_path = cache), class = "dta_read_incomplete")
  expect_identical(tools::md5sum(list.files(cache, recursive = TRUE, full.names = TRUE)), before)
  expect_identical(list.files(dirname(cache), all.files = TRUE, no.. = TRUE), "cache")
})

test_that("an aggregation that did not see every row gives no uniqueness verdict", {
  path <- csp_file("a.csv", "ID,V\nA1,x\nA2,y\nA1,z\n")
  specs <- DTAColumnSpecCollection(
    columns = list(
      ID = DTAColumnSpec(id = "ID", type = "SAS Char", length = 4, nullable = FALSE),
      V = DTAColumnSpec(id = "V", type = "SAS Char", length = 4, nullable = TRUE)
    ),
    rules = list(DTARuleColUnique(id = "id_unique", columns = "ID"))
  )
  dataset <- dta_open_normalized_dataset(path, specs = specs)
  expect_false(dta_stream_unique_precompute(specs, dataset, specs@rules)[[1L]]$valid)

  testthat::local_mocked_bindings(dta_expected_rows = function(x) 4)
  expect_null(dta_stream_unique_precompute(specs, dataset, specs@rules)[[1L]])
})

test_that("a short read of a lazy table is not exported", {
  path <- csp_file("a.csv", "ID,V\nA1,x\nA2,y\nA3,z\n")
  ds <- check(csp_load(path, c("ID", "V"), "always"), quiet = TRUE)
  out <- file.path(withr::local_tempdir(), "out.tsv")
  csp_short_reader()
  expect_error(write_table_to_file(ds, names(ds@tables)[[1L]], out, quiet = TRUE), class = "dta_read_incomplete")
  expect_false(file.exists(out))
})

test_that("a short read of a lazy table is not stored by the app's autosave", {
  path <- csp_file("a.csv", "ID,V\nA1,x\nA2,y\nA3,z\n")
  ds <- csp_load(path, c("ID", "V"), "always")
  dir <- withr::local_tempdir()
  store <- app_fn("dta_table_store")(dir)
  dta <- DTA(datasets = list(ds))
  csp_short_reader()
  expect_error(store$dump(dta), class = "dta_read_incomplete")
  expect_identical(list.files(dir), character(0))
})

test_that("the scan finds every block size that would start on a quoted CR LF", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  blocks <- 1:4096
  # A short file takes one lookup for all multiples, a long one a pass per block.
  for (rows in c(200, 12000)) {
    writeBin(charToRaw(paste0("A,B\r\n", strrep("\"x\r\ny\",z\r\n", rows))), path)
    # The quoted LF of each row, counted from 0: a 5-byte header, rows of 10.
    lf <- 5 + 10 * (seq_len(rows) - 1) + 3
    expected <- vapply(blocks, function(b) any(lf %% b == 0), logical(1))
    expect_identical(dta_scan_delim(path, blocks = blocks)$cut, expected)
  }
})

test_that("no rule passes a lazy table without reading it", {
  path <- csp_file("l.csv", "ID,V\nA1,x\nA1,y\n")
  held <- open_file(DTAFileCSV(filename = "l.csv"), path)
  unique_id <- DTARuleFactory("u", "col_unique", columns = "ID")
  specs <- DTAColumnSpecCollection(
    columns = list(ID = DTAColumnSpec(id = "ID", type = "SAS Char")),
    rules = list(unique_id)
  )
  other_rules <- list(
    rule_check_range = DTARuleFactory("r", "col_range", columns = "V", min = 1, max = 2),
    rule_check_col_condition = DTARuleFactory(
      "c", "col_condition",
      condition = list(ID = list(equals = "A1")), then = list(V = list(empty = FALSE))
    ),
    rule_check_group_condition = DTARuleGroupCondition(
      id = "g", group_by = "ID",
      conditions = list(a = list(V = list(equals = "x")), b = list(V = list(equals = "y"))),
      constraints = list(list(type = "mutually_exclusive", left = "a", right = "b"))
    )
  )
  for (lazy in list(held, dplyr::filter(held, ID == "A1"))) {
    for (name in names(other_rules)) {
      expect_error(match.fun(name)(other_rules[[name]], lazy), class = "dta_lazy_table_refused")
    }
    expect_error(apply_rules(list(unique_id), lazy, verbose = FALSE), class = "dta_lazy_table_refused")
    expect_error(rule_check_unique(unique_id, lazy), class = "dta_lazy_table_refused")
    expect_error(validate_rules(specs, lazy), class = "dta_lazy_table_refused")
  }
  # The rows of the file do break the rule.
  rows <- data.frame(ID = c("A1", "A1"), V = c("x", "y"))
  expect_false(apply_rules(list(unique_id), rows, verbose = FALSE)[[1]]$valid)
})

csp_required_id <- function(path) {
  specs <- DTAColumnSpecCollection(columns = list(
    ID = DTAColumnSpec(id = "ID", type = "SAS Char", length = 20, nullable = FALSE),
    V = DTAColumnSpec(id = "V", type = "SAS Char", length = 20, nullable = TRUE)
  ))
  ds <- DTADataSetTabular(id = "d", specs = specs, files = list(DTAFileCSV(filename = basename(path))))
  load_file(ds, file = path, stream = "always")
}

csp_ok <- function(ds) validation_status(check(ds, quiet = TRUE, persist = FALSE))$ok

test_that("a file delivered again with other columns is not read under the old names", {
  path <- csp_file("r.csv", "ID,V\nA1,x\nA2,y\n")
  ds <- csp_required_id(path)
  expect_true(csp_ok(ds))
  # The columns swapped, and every ID empty.
  writeBin(charToRaw("V,ID\nx,\ny,\n"), path)
  expect_false(csp_ok(ds))
})

test_that("a file rewritten while it is opened is counted again", {
  path <- csp_file("w.csv", "ID,V\nA1,x\nA2,y\n")
  plan <- dta_delim_reader_plan
  local_mocked_bindings(dta_delim_reader_plan = function(...) {
    result <- plan(...)
    writeBin(charToRaw("ID,V\nA1,\"x\" y\nA2,y\n"), path)
    result
  })
  ds <- check(csp_required_id(path), quiet = TRUE, persist = FALSE)
  expect_false(validation_status(ds)$ok)
  expect_match(messages(ds)$message, "cannot be opened again: .*is not well-formed delimited text")
})

test_that("a fresh load reads what the file holds, not what it held at this size and time", {
  path <- csp_file("s.csv", "ID,V\nA1,xxxxx\nA2,abc\n")
  when <- as.POSIXct("2026-01-02 03:04:05", tz = "UTC")
  Sys.setFileTime(path, when)
  handler <- DTAFileCSV(filename = "s.csv")
  expect_no_error(open_file(handler, path))
  writeBin(charToRaw("ID,V\nA1,\"x\"yz\nA2,abc\n"), path)
  Sys.setFileTime(path, when)
  expect_error(open_file(handler, path), class = "dta_quote_malformed")
})

test_that("a line too long to be read ends the scan instead of filling memory", {
  long <- strrep("a", 5000)
  header <- csp_file("h.csv", long)
  expect_error(dta_scan_delim(header, chunk = 100, max_line = 1000), class = "dta_header_too_large")
  row <- csp_file("i.csv", paste0("A\n", long))
  expect_error(dta_scan_delim(row, chunk = 100, max_line = 1000), class = "dta_line_too_long")
  expect_identical(dta_scan_delim(row, chunk = 100, max_line = 5000)$records, 2)
})

test_that("a bzip2 file is scanned as what it holds", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "b.csv.bz2")
  con <- bzfile(path, "wb")
  writeBin(charToRaw("ID,V\nA1,x\nA2,y\n"), con)
  close(con)
  if (!arrow::codec_is_available("bz2")) {
    # Arrow's macOS build has no bzip2: such a file is refused, not counted.
    expect_error(dta_scan_delim(path), "codec 'bz2'")
    skip("this Arrow build has no bzip2 codec")
  }
  expect_identical(dta_scan_delim(path)$records, 3)
  specs <- DTAColumnSpecCollection(columns = list(
    ID = DTAColumnSpec(id = "ID", type = "SAS Char", length = 20, nullable = FALSE),
    V = DTAColumnSpec(id = "V", type = "SAS Char", length = 20, nullable = TRUE)
  ))
  expect_true(validate_file_stream(specs, path, verbose = FALSE)$ok)
})

test_that("the largest block size there is stays usable", {
  withr::local_options(DTAtools.stream_block_size = .Machine$integer.max)
  expect_equal(dta_block_candidates(), .Machine$integer.max)
})

test_that("a matrix delivered again with other labels is not judged under the old ones", {
  specs <- DTAColumnSpecCollection(columns = list(ID = DTAColumnSpec(id = "ID", type = "SAS Char", nullable = FALSE)))
  matrix <- list(cells = list(type = "SAS Int", nullable = FALSE))
  ds <- DTADataSetMatrix(id = "m", specs = specs, matrix = matrix, files = list(DTAFileTSV(filename = "m.tsv")))
  path <- csp_file("m.tsv", "ID\tS1\nr1\t1\n")
  ds <- load_file(ds, file = path, stream = "always")
  expect_true(csp_ok(ds))
  # The same labels over other cells: read as it now is.
  writeBin(charToRaw("ID\tS1\nr1\t1\nr2\tx\n"), path)
  expect_false(csp_ok(ds))
  # Only quoted differently: the same header, and the cells are read as they are.
  writeBin(charToRaw("\"ID\"\t\"S1\"\nr1\t1\n"), path)
  expect_true(csp_ok(ds))
  writeBin(charToRaw("\"ID\"\t\"S1\"\nr1\tx\n"), path)
  expect_false(csp_ok(ds))
  reloaded <- function(now) {
    res <- check(now, quiet = TRUE, persist = FALSE)
    !validation_status(res)$ok &&
      any(grepl("changed (since load_file|after it was loaded)", as.data.frame(messages(res))$message))
  }
  # Another label, a sample more, and none at all.
  for (other in c("ID\tother\nr1\t1\n", "ID\tS1\tS2\nr1\t1\t1\n", "ID\nr1\n")) {
    writeBin(charToRaw(other), path)
    expect_true(reloaded(ds))
  }
  # The same in another encoding, where the table is read from a converted copy.
  latin <- DTADataSetMatrix(
    id = "l", specs = specs, matrix = matrix,
    files = list(DTAFileTSV(filename = "m.tsv", encoding = "latin1"))
  )
  writeBin(charToRaw("ID\tS1\nr1\t1\n"), path)
  latin <- load_file(latin, file = path, stream = "always")
  expect_true(csp_ok(latin))
  writeBin(charToRaw("ID\tother\nr1\t1\n"), path)
  expect_true(reloaded(latin))
})

test_that("a changed file is not exported under the old names", {
  path <- csp_file("e.csv", "ID,V\nA1,x\n")
  ds <- csp_required_id(path)
  writeBin(charToRaw("V,ID\nx,A1\n"), path)
  out <- file.path(dirname(path), "out.tsv")
  expect_error(
    write_table_to_file(ds, names(ds@tables)[[1L]], out, quiet = TRUE),
    class = "dta_delivery_changed"
  )
  expect_false(file.exists(out))
})

test_that("a changed file in another encoding is not exported from its converted copy", {
  # With the copy still there, and with it removed: it may not be made again
  # from the new delivery behind an export's back.
  for (copy_removed in c(FALSE, TRUE)) {
    path <- csp_file("l.csv", "ID,V\nA1,\xe4lt\n")
    ds <- csp_load(path, c("ID", "V"), "always", "latin1")
    if (copy_removed) unlink(ds@tables[[1L]]$files)
    writeBin(charToRaw("ID,V\nB1,x\nB2,y\n"), path)
    out <- file.path(dirname(path), "out.tsv")
    err <- expect_error(
      write_table_to_file(ds, names(ds@tables)[[1L]], out, quiet = TRUE),
      class = "dta_delivery_changed"
    )
    # Its own class, not one it only hangs below.
    expect_s3_class(err, "dta_delivery_changed")
    expect_false(file.exists(out))
  }
})

test_that("a removed file in another encoding is not exported from its converted copy", {
  path <- csp_file("l.csv", "ID,V\nA1,\xe4lt\n")
  ds <- csp_load(path, c("ID", "V"), "always", "latin1")
  unlink(path)
  out <- file.path(dirname(path), "out.tsv")
  expect_error(
    write_table_to_file(ds, names(ds@tables)[[1L]], out, quiet = TRUE),
    class = "dta_file_not_found"
  )
  expect_false(file.exists(out))
})

test_that("the UTF-8 code page number with a byte order mark is read as UTF-8", {
  path <- csp_file("b.csv", c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw("ID,V\nA1,\xc3\xa4\n")))
  for (stream in csp_routes) {
    ds <- csp_load(path, c("ID", "V"), stream, "CP65001")
    expect_true(csp_ok(ds))
    expect_identical(csp_values(ds)$V, "\u00e4")
  }
})

test_that("a YAML specification that still says newlines_in_values is told to delete the line", {
  yaml <- file.path(withr::local_tempdir(), "d.yaml")
  writeLines(c(
    "metadata:", "  title: T", "  version: '1'",
    "datasets:",
    "  - id: d", "    type: tabular",
    "    files:",
    "      - {type: csv, filename: a.csv, newlines_in_values: true}",
    "    columns:",
    "      - {id: ID, type: SAS Char}"
  ), yaml)
  e <- expect_error(read_dta_from_yaml(yaml), class = "dta_lint_error")
  expect_match(cli::ansi_strip(conditionMessage(e)), "newlines_in_values.*Delete\\s+this\\s+line")
})

test_that("a converted file delivered again at the same size and time is converted again", {
  path <- csp_file("t.csv", "ID,V\nA1,xxxxx\n")
  when <- as.POSIXct("2026-01-02 03:04:05", tz = "UTC")
  Sys.setFileTime(path, when)
  handler <- DTAFileCSV(filename = "t.csv", encoding = "latin1")
  value <- function() as.data.frame(dplyr::collect(open_file(handler, path)))$V
  expect_identical(value(), "xxxxx")
  writeBin(charToRaw("ID,V\nA1,yyyyy\n"), path)
  Sys.setFileTime(path, when)
  expect_identical(value(), "yyyyy")
  expect_identical(as.data.frame(read_file(handler, path))$V, "yyyyy")
})

csp_packed <- function(name, codec, text, env = parent.frame()) {
  path <- file.path(withr::local_tempdir(.local_envir = env), name)
  sink <- arrow::FileOutputStream$create(path)
  out <- arrow::CompressedOutputStream$create(sink, codec = arrow::Codec$create(codec))
  out$write(charToRaw(text))
  out$close()
  sink$close()
  path
}

test_that("an lz4 file is scanned as what it holds, on both routes", {
  skip_if_not(arrow::codec_is_available("lz4"))
  path <- csp_packed("a.csv.lz4", "lz4_frame", "ID,V\nA1,x\nA2,y\n")
  expect_identical(dta_scan_delim(path)$records, 3)
  for (stream in csp_routes) {
    expect_identical(csp_values(csp_load(path, c("ID", "V"), stream))$ID, c("A1", "A2"))
  }
})

test_that("a fault in the first line is also a header that cannot be read", {
  refusal <- function(bytes, stream) {
    tryCatch(csp_load(csp_file("h.csv", bytes), c("ID", "V"), stream), error = function(e) e)
  }
  png <- as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a, 0x00, 0x00, 0x00, 0x0d))
  header <- list(
    c(as.raw(0), charToRaw("ID,V\nA1,x\n")), png,
    charToRaw("ID,\"V\"y\nA1,x\n"), charToRaw("\nID,\"V\"y\nA1,x\n"), charToRaw("ID,\"V\nA1,x\n")
  )
  body <- list(c(charToRaw("ID,V\nA1,x"), as.raw(0), charToRaw("\n")), charToRaw("ID,V\nA1,\"x\"y\n"), charToRaw("ID,V\nA1,\"x\n"))
  for (stream in csp_routes) {
    for (bytes in header) expect_s3_class(refusal(bytes, stream), "dta_header_unreadable")
    for (bytes in body) expect_false(inherits(refusal(bytes, stream), "dta_header_unreadable"))
    for (bytes in body) expect_s3_class(refusal(bytes, stream), "error")
    # A converted file is refused by the converter, with the same classes.
    latin1 <- function(bytes) {
      tryCatch(csp_load(csp_file("h.csv", bytes), c("ID", "V"), stream, "latin1"), error = function(e) e)
    }
    expect_s3_class(latin1(header[[1L]]), "dta_header_unreadable")
    expect_s3_class(latin1(png), "dta_header_unreadable")
    # A NUL behind the last line end, after a header of three bytes.
    short <- c(charToRaw("ID\nA1"), as.raw(0))
    for (e in list(refusal(short, stream), latin1(short))) {
      expect_s3_class(e, "dta_nul_byte")
      expect_false(inherits(e, "dta_header_unreadable"))
    }
    expect_s3_class(latin1(body[[1L]]), "dta_nul_byte")
    expect_false(inherits(latin1(body[[1L]]), "dta_header_unreadable"))
  }
})
