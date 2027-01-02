# Reading a SAS transport (XPORT) file as input data: the `xpt` file type.
#
# Fixtures under inst/qualification/fx/container/ carry the evidence (built by
# .github/scripts/build_container_fixtures.R from the literal data it lists):
#
# * adverse.xpt, a one-dataset file: AE with USUBJID, AETERM, AESEQ and two
#   records (S-001/HEADACHE/1, S-002/NAUSEA/2).
# * sdtm.xpt, a library of three datasets: AE, DM and VS.
# * cport.xpt (a CPORT file) and not_transport.xpt (not SAS at all).
#
# Every expected value is written out from those data and from SAS semantics --
# the epoch is 1960-01-01, so SAS day 23968 is 3653 + 20315, i.e. 2025-08-15 --
# never taken from the reader.

# A gzip-compressed copy of a fixture, called `name`, in a fresh temp directory.
xpt_gzip <- function(fixture, name, env = parent.frame()) {
  path <- file.path(withr::local_tempdir(.local_envir = env), name)
  con <- gzfile(path, "wb")
  writeBin(readBin(cont_fx(fixture), "raw", file.size(cont_fx(fixture))), con)
  close(con)
  path
}

test_that("the xpt type builds a DTAFileXPT, which is a DTAFileSAS7BDAT", {
  h <- DTAFileFactory(type = "xpt", filename = "ae.xpt")
  expect_identical(class(h)[[1]], "DTAtools::DTAFileXPT")
  expect_true(inherits(h, "DTAtools::DTAFileSAS7BDAT"))
  expect_false(inherits(h, "DTAtools::DTAFileTabular"))

  from_list <- dta_file_handlers_from_list(list(type = "xpt", filename = "ae.xpt"))[[1]]
  expect_identical(class(from_list)[[1]], "DTAtools::DTAFileXPT")
})

test_that("a tabular dataset accepts an xpt entry", {
  ds <- DTADataSetTabular(
    id = "ae",
    specs = cont_specs("ae"),
    files = list(DTAFileXPT("ae.xpt"))
  )
  expect_true(inherits(ds, "DTAtools::DTADataSetTabular"))
  expect_true(inherits(ds@files[[1]], "DTAtools::DTAFileXPT"))
})

test_that("a single-member file is read with every observation and variable", {
  t <- as.data.frame(read_file(
    DTAFileXPT("adverse.xpt"),
    cont_fx("adverse.xpt"),
    specs = cont_specs("ae")
  ))
  expect_identical(names(t), c("USUBJID", "AETERM", "AESEQ"))
  expect_identical(t$USUBJID, c("S-001", "S-002"))
  expect_identical(t$AETERM, c("HEADACHE", "NAUSEA"))
  expect_equal(t$AESEQ, c(1, 2))
})

test_that("a library is refused, naming every member", {
  e <- expect_error(
    read_file(DTAFileXPT("sdtm.xpt"), cont_fx("sdtm.xpt")),
    class = "dta_xpt_multiple_members"
  )
  expect_identical(e$members, c("AE", "DM", "VS"))
})

test_that("a gzip-compressed single-member file is read", {
  gz <- xpt_gzip("adverse.xpt", "adverse.xpt.gz")
  expect_equal(nrow(read_file(DTAFileXPT("adverse.xpt"), gz)), 2)
})

test_that("a file that is not SAS transport is refused before haven sees it", {
  expect_error(
    read_file(DTAFileXPT("not_transport.xpt"), cont_fx("not_transport.xpt")),
    class = "dta_xpt_not_transport"
  )

  # The 240 bytes of the library header and nothing after: no member at all.
  expect_error(
    read_file(DTAFileXPT("empty.xpt"), cont_cut("sdtm.xpt", 240, "empty.xpt")),
    class = "dta_xpt_read_error"
  )
})

test_that("temporal columns are normalised as for sas7bdat", {
  members <- dta_xpt_members(cont_fx("sdtm.xpt"))
  dest <- file.path(withr::local_tempdir(), "lib")
  parts <- dta_xpt_split(cont_fx("sdtm.xpt"), members, dest)
  vs <- parts[members$name == "vs.xpt"]
  expect_length(vs, 1)

  # VSDT declared a SAS date under DATE9.: read as the text SAS would display.
  t <- as.data.frame(read_file(DTAFileXPT("vs.xpt"), vs, specs = cont_specs("vs")))
  expect_identical(t$VSDT, c("15AUG2025", "15AUG2025", "16AUG2025"))

  # Declared SAS Num instead: the SAS number, days since 1960-01-01.
  num_specs <- DTAColumnSpecCollection(
    columns = list(
      USUBJID = DTAColumnSpec(id = "USUBJID", type = "SAS Char", nullable = FALSE),
      VSTESTCD = DTAColumnSpec(id = "VSTESTCD", type = "SAS Char", nullable = FALSE),
      VSSTRESN = DTAColumnSpec(id = "VSSTRESN", type = "SAS Num", nullable = FALSE),
      VSDT = DTAColumnSpec(id = "VSDT", type = "SAS Num", nullable = FALSE)
    ),
    rules = list()
  )
  t_num <- as.data.frame(read_file(DTAFileXPT("vs.xpt"), vs, specs = num_specs))
  expect_identical(t_num$VSDT, c(23968, 23968, 23969))
})

test_that("a date declared in the R vocabulary is read as the R format's text, as for sas7bdat", {
  members <- dta_xpt_members(cont_fx("sdtm.xpt"))
  dest <- file.path(withr::local_tempdir(), "lib")
  parts <- dta_xpt_split(cont_fx("sdtm.xpt"), members, dest)
  vs <- parts[members$name == "vs.xpt"]
  expect_length(vs, 1)

  vs_specs <- function(...) {
    DTAColumnSpecCollection(
      columns = list(
        USUBJID = DTAColumnSpec(id = "USUBJID", type = "R character", nullable = FALSE),
        VSTESTCD = DTAColumnSpec(id = "VSTESTCD", type = "R character", nullable = FALSE),
        VSSTRESN = DTAColumnSpec(id = "VSSTRESN", type = "R numeric", nullable = FALSE),
        VSDT = DTAColumnSpec(id = "VSDT", nullable = FALSE, ...)
      ),
      rules = list()
    )
  }

  # SAS days 23968, 23968 and 23969 are 2025-08-15, 2025-08-15 and 2025-08-16.
  stored_default <- as.data.frame(read_file(
    DTAFileXPT("vs.xpt"), vs,
    specs = vs_specs(type = "R Date")
  ))
  expect_identical(stored_default$VSDT, c("2025-08-15", "2025-08-15", "2025-08-16"))

  custom <- as.data.frame(read_file(
    DTAFileXPT("vs.xpt"), vs,
    specs = vs_specs(type = "R Date", format = "R %d/%m/%Y")
  ))
  expect_identical(custom$VSDT, c("15/08/2025", "15/08/2025", "16/08/2025"))

  # R numeric keeps the SAS number, days since 1960-01-01.
  as_number <- as.data.frame(read_file(
    DTAFileXPT("vs.xpt"), vs,
    specs = vs_specs(type = "R numeric")
  ))
  expect_identical(as_number$VSDT, c(23968, 23968, 23969))
})

test_that("an xpt is held in memory and says so when its size would stream", {
  withr::local_options(DTAtools.stream_threshold = 1)
  ds <- DTADataSetTabular(
    id = "adverse",
    specs = cont_specs("ae"),
    files = list(DTAFileXPT("adverse.xpt"))
  )
  expect_message(
    ds <- load_file(ds, file = cont_fx("adverse.xpt")),
    class = "dta_sas7bdat_in_memory"
  )
  expect_true(inherits(tables(ds)[["adverse"]], "Table"))
})

test_that("open_file refuses an xpt", {
  expect_error(
    open_file(DTAFileXPT("adverse.xpt"), cont_fx("adverse.xpt")),
    regexp = "Streaming is not supported"
  )
})

test_that("the delimited entry points refuse an xpt", {
  path <- cont_fx("adverse.xpt")
  specs <- cont_specs("ae")
  cache <- file.path(withr::local_tempdir(), "cache")

  for (call in list(
    quote(validate_file_stream(specs, path, verbose = FALSE)),
    quote(cache_as_parquet(specs, path, cache_path = cache))
  )) {
    cnd <- tryCatch(eval(call), error = function(e) e)
    expect_s3_class(cnd, "dta_sas7bdat_not_delimited")
    # Package-authored wording only (cli wraps lines, so flatten white space):
    # it names the cause and the way out.
    msg <- gsub("\\s+", " ", conditionMessage(cnd))
    expect_match(msg, "transport file", fixed = TRUE)
    expect_match(msg, "DTAFileXPT", fixed = TRUE)
  }
  expect_false(dir.exists(cache))
})

test_that("a gzip transport file is judged by its inflated member size", {
  gz <- xpt_gzip("adverse.xpt", "adverse.xpt.gz")

  # The gzip copy is 248 bytes on disk; its member is 1,280 bytes inflated, and
  # the cap is judged against the second number.
  withr::with_options(
    list(DTAtools.container_max_member_bytes = 1000),
    {
      e <- expect_error(
        read_file(DTAFileXPT("adverse.xpt"), gz),
        class = "dta_container_too_large"
      )
      expect_equal(e$value, 1280)
      expect_identical(e$limit, "DTAtools.container_max_member_bytes")
    }
  )

  withr::with_options(
    list(DTAtools.container_max_member_bytes = 2000),
    expect_equal(nrow(read_file(DTAFileXPT("adverse.xpt"), gz)), 2)
  )
})

test_that("the transport reader shows file names literally", {
  cport <- file.path(withr::local_tempdir(), "{1+1}.xpt")
  expect_true(file.copy(cont_fx("cport.xpt"), cport))
  lib <- file.path(withr::local_tempdir(), "{1+1}l.xpt")
  expect_true(file.copy(cont_fx("sdtm.xpt"), lib))

  e1 <- expect_error(
    read_file(DTAFileXPT("x.xpt"), cport, namecheck = FALSE),
    class = "dta_xpt_not_transport"
  )
  expect_match(conditionMessage(e1), "{1+1}", fixed = TRUE)

  e2 <- expect_error(
    read_file(DTAFileXPT("x.xpt"), lib, namecheck = FALSE),
    class = "dta_xpt_multiple_members"
  )
  expect_match(conditionMessage(e2), "{1+1}", fixed = TRUE)
})

test_that("a haven failure is reported once, without parent or server path", {
  p <- file.path(withr::local_tempdir(), "adverse.xpt")
  expect_true(file.copy(cont_fx("adverse.xpt"), p))
  testthat::local_mocked_bindings(
    read_xpt = function(file, ...) stop(paste0("Failed to parse ", file, ": boom")),
    .package = "haven"
  )

  e <- expect_error(
    read_file(DTAFileXPT("adverse.xpt"), p),
    class = "dta_xpt_read_error"
  )
  msg <- conditionMessage(e)
  expect_true(is.null(e$parent))
  expect_identical(lengths(regmatches(msg, gregexpr("boom", msg, fixed = TRUE))), 1L)
  expect_false(grepl(dirname(p), msg, fixed = TRUE))
})

xpt_flat <- function(e) gsub("[[:space:]]+", " ", conditionMessage(e))

# ---- text encoding ---------------------------------------------------------------

# A V5 transport file holding `df` (text only), written by haven, in a temp file.
xpt_write <- function(df, version = 5, name = "AE", env = parent.frame()) {
  p <- file.path(withr::local_tempdir(.local_envir = env), "t.xpt")
  haven::write_xpt(df, p, version = version, name = name)
  p
}

test_that("text that is not valid UTF-8 is refused, naming the column and row but not the bytes", {
  # A transport file records no encoding; a Latin-1 SAS session writes the byte
  # 0xDC for the umlaut. ASCII placeholders are written, then patched.
  p <- xpt_write(data.frame(
    SUBJ = c("S1", "S2"), NAME = c("ABC", "MXLLER"),
    stringsAsFactors = FALSE
  ))
  b <- readBin(p, "raw", file.size(p))
  at <- grepRaw("MXLLER", b, fixed = TRUE)
  b[at + 1L] <- as.raw(0xDC)
  writeBin(b, p)

  e <- expect_error(read_file(DTAFileXPT("t.xpt"), p), class = "dta_xpt_read_error")
  expect_identical(e$path, p)
  m <- xpt_flat(e)
  expect_match(m, "NAME", fixed = TRUE)
  expect_match(m, "row 2", fixed = TRUE)
  expect_match(m, "UTF-8", fixed = TRUE)
  expect_false(grepl(dirname(p), m, fixed = TRUE))
})

test_that("a non-ASCII UTF-8 value still reads", {
  p <- xpt_write(data.frame(NAME = c("M\u00fcller", "Abc"), stringsAsFactors = FALSE))
  t <- as.data.frame(read_file(DTAFileXPT("t.xpt"), p))
  expect_identical(t$NAME, c("M\u00fcller", "Abc"))
})

# ---- trailing blank rows ---------------------------------------------------------

# ReadStat can take trailing all-blank observations of a transport file for the
# padding that fills the last 80-byte record and drop them (how often depends on
# the haven version). The reader gets the true count from the file and restores
# them as blank values.
blank_tail <- function(width) {
  data.frame(
    SUBJID = c("S1", "S2", "", ""), TERM = c("A", strrep("x", width), "", ""),
    stringsAsFactors = FALSE
  )
}
blank_specs <- function() {
  DTAColumnSpecCollection(columns = list(
    SUBJID = DTAColumnSpec(id = "SUBJID", type = "SAS Char", nullable = FALSE),
    TERM = DTAColumnSpec(id = "TERM", type = "SAS Char", nullable = FALSE)
  ))
}
n_errors <- function(ds, file) {
  v <- check(
    load_file(ds, file = file, handler_index = 1, stream = "never"),
    quiet = TRUE, persist = FALSE
  )
  validation_status(v)[["n_columnspec_errors"]]
}

test_that("trailing blank rows are restored when the row is 80 bytes or longer (V5) and in V8", {
  for (case in list(list(v = 5, w = 100), list(v = 8, w = 100), list(v = 8, w = 5))) {
    d <- blank_tail(case$w)
    p <- xpt_write(d, version = case$v)

    t <- as.data.frame(read_file(DTAFileXPT("t.xpt"), p))
    expect_identical(nrow(t), 4L, info = paste("version", case$v, "width", case$w))
    expect_identical(t$SUBJID, c("S1", "S2", NA, NA))
    expect_identical(t$TERM[3:4], c(NA_character_, NA_character_))

    # The blank rows violate nullable: false, exactly as the same data in a CSV.
    ds <- DTADataSetTabular(
      id = "ae", specs = blank_specs(), files = list(DTAFileXPT(filename = "t.xpt"))
    )
    csv <- file.path(withr::local_tempdir(), "t.csv")
    writeLines(c("SUBJID,TERM", paste0("S1,A"), paste0("S2,", d$TERM[2]), ",", ","), csv)
    dsc <- DTADataSetTabular(
      id = "ae", specs = blank_specs(), files = list(DTAFileCSV(filename = "t.csv"))
    )
    expect_gt(n_errors(ds, p), 0)
    expect_identical(n_errors(ds, p), n_errors(dsc, csv))
  }
})

test_that("a short V5 row cannot tell blank rows from padding (limitation)", {
  # 4 bytes per row: the padding that follows the data (under 80 bytes) could
  # hold twenty rows, so the file does not say how many were written and the
  # trailing blank rows stay lost. Pinned as the documented limitation.
  p <- xpt_write(blank_tail(2), version = 5)
  expect_true(is.na(dta_xpt_expected_rows(p, 240, file.size(p), 5L)))
  expect_identical(nrow(read_file(DTAFileXPT("t.xpt"), p)), 2L)
})

test_that("dta_xpt_expected_rows reads the count from the layout", {
  p <- xpt_write(data.frame(A = c("x", "y", "z"), stringsAsFactors = FALSE), version = 8)
  m <- dta_xpt_members(p)
  expect_identical(dta_xpt_expected_rows(p, m$start, m$end, 8L), 3)
  p5 <- xpt_write(data.frame(A = strrep("x", 90), stringsAsFactors = FALSE), version = 5)
  m5 <- dta_xpt_members(p5)
  expect_identical(dta_xpt_expected_rows(p5, m5$start, m5$end, 5L), 1)
})

test_that("zero-row and zero-variable members still read", {
  p <- xpt_write(data.frame(A = character(), stringsAsFactors = FALSE))
  expect_identical(nrow(read_file(DTAFileXPT("t.xpt"), p)), 0L)
  p8 <- xpt_write(data.frame(A = character(), stringsAsFactors = FALSE), version = 8)
  expect_identical(nrow(read_file(DTAFileXPT("t.xpt"), p8)), 0L)
})

# Regression (round-2 review): a V8 count was believed whatever the bytes
# said, so a forged header invented rows, or asked for billions (memory), and
# a writer's placeholder 0 refused a sound file.
test_that("a V8 row count the file's bytes cannot hold is not believed", {
  for (cnt in c("100", "30000000", "3000000000", "0")) {
    p <- xpt_write(data.frame(A = c("x", "y", "z"), stringsAsFactors = FALSE), version = 8)
    b <- readBin(p, "raw", file.size(p))
    at <- grepRaw("OBSV8   HEADER RECORD!!!!!!!", b, fixed = TRUE)
    # Bytes 49-63 of the OBSV8 record (`at` is its byte 21) hold the count.
    b[(at + 28L):(at + 42L)] <- charToRaw(formatC(cnt, width = 15))
    writeBin(b, p)
    if (cnt == "0") {
      expect_no_warning(t <- as.data.frame(read_file(DTAFileXPT("t.xpt"), p)))
    } else {
      w <- expect_warning(t <- as.data.frame(read_file(DTAFileXPT("t.xpt"), p)), class = "dta_xpt_rows_missing")
      expect_identical(w$stated, as.numeric(cnt), info = cnt)
      # Every digit, never 3e+09.
      expect_match(xpt_flat(w), paste("states", cnt, "as its number of rows, but 3 rows"), fixed = TRUE)
    }
    expect_identical(t$A, c("x", "y", "z"), info = cnt)
  }
})

# haven 2.6.0 believes the V8 count outright, so the reader keeps it from haven:
# a count below the rows stored must neither cut rows off nor have them replaced
# by blank ones.
xpt_set_count <- function(p, count) {
  b <- readBin(p, "raw", file.size(p))
  at <- grepRaw("OBSV8   HEADER RECORD!!!!!!!", b, fixed = TRUE)
  # Bytes 49-63 of the OBSV8 record are the field ReadStat reads.
  b[at + 28:42] <- charToRaw(formatC(count, width = 15))
  writeBin(b, p)
}

test_that("a V8 count below the rows stored loses and blanks no row", {
  long <- paste0(c("a", "b", "c"), strrep("x", 99))
  p <- xpt_write(data.frame(A = long, stringsAsFactors = FALSE), version = 8)
  xpt_set_count(p, "1")
  gz <- paste0(p, ".gz")
  con <- gzfile(gz, "wb")
  writeBin(readBin(p, "raw", file.size(p)), con)
  close(con)
  for (f in c(p, gz)) {
    expect_identical(as.data.frame(read_file(DTAFileXPT("t.xpt"), f))$A, long, info = f)
  }

  # Short rows: two of three rows fit the bytes, so the count is believed and
  # the file is refused for holding more.
  p <- xpt_write(data.frame(A = c("x", "y", "z"), stringsAsFactors = FALSE), version = 8)
  xpt_set_count(p, "2")
  e <- expect_error(read_file(DTAFileXPT("t.xpt"), p), class = "dta_xpt_read_error")
  expect_match(xpt_flat(e), "announces 2", fixed = TRUE)
})

# Holds on every haven version: haven 2.6.0 refuses a count field of blanks.
test_that("the copy haven reads differs from a V8 file only in the count, set to 0", {
  p <- xpt_write(data.frame(A = c("x", "y", "z"), stringsAsFactors = FALSE), version = 8)
  xpt_set_count(p, "")
  copy <- dta_sas_haven_file(p, ".xpt", forget_count = TRUE)
  withr::defer(unlink(copy))
  a <- readBin(p, "raw", file.size(p))
  b <- readBin(copy, "raw", file.size(copy))
  field <- grepRaw("OBSV8   HEADER RECORD!!!!!!!", a, fixed = TRUE) + 28:42
  expect_identical(rawToChar(b[field]), sprintf("%15d", 0L))
  expect_identical(b[-field], a[-field])
  expect_identical(as.data.frame(read_file(DTAFileXPT("t.xpt"), p))$A, c("x", "y", "z"))
})

test_that("reading leaves no temporary copy behind and names none in a failure", {
  copies <- function() list.files(tempdir(), "^dta-sas-")
  before <- copies()
  p <- xpt_write(data.frame(A = "x", stringsAsFactors = FALSE), version = 8)
  read_file(DTAFileXPT("t.xpt"), p)
  expect_identical(copies(), before)

  testthat::local_mocked_bindings(
    read_xpt = function(file, ...) stop(paste0("Failed to parse ", normalizePath(file), ": boom")),
    .package = "haven"
  )
  e <- expect_error(read_file(DTAFileXPT("t.xpt"), p), class = "dta_xpt_read_error")
  expect_match(xpt_flat(e), "Failed to parse t.xpt: boom", fixed = TRUE)
  expect_identical(copies(), before)
})

# Regression (round-3 review): "1e7 " in the NAMESTR header's variable count
# passed as.numeric() and asked readBin() for 1.4 GB.
test_that("a variable count that is not plain digits is not believed", {
  p <- xpt_write(data.frame(A = c("x", "y"), stringsAsFactors = FALSE), version = 8)
  m <- dta_xpt_members(p)
  b <- readBin(p, "raw", file.size(p))
  at <- m$start + 320 + 55 # bytes 55-58 of the NAMESTR header record, 1-based
  b[at:(at + 3L)] <- charToRaw("1e7 ")
  writeBin(b, p)
  testthat::local_mocked_bindings(
    dta_read_stream = function(con, n) {
      if (n > 1e6) stop("asked for ", n, " bytes")
      readBin(con, "raw", n)
    }
  )
  expect_true(is.na(dta_xpt_expected_rows(p, m$start, m$end, 8L)))
})

test_that("a header that disagrees with the rows haven read is refused", {
  p <- xpt_write(data.frame(A = c(1, 2)), version = 8)
  # Fewer rows than announced, in a numeric column: nothing to restore them as.
  testthat::local_mocked_bindings(
    read_xpt = function(...) tibble::tibble(A = 1),
    .package = "haven"
  )
  e <- expect_error(read_file(DTAFileXPT("t.xpt"), p), class = "dta_xpt_read_error")
  expect_match(xpt_flat(e), "holds 2 rows", fixed = TRUE)
  # More rows than announced.
  testthat::local_mocked_bindings(
    read_xpt = function(...) tibble::tibble(A = c(1, 2, 3)),
    .package = "haven"
  )
  e <- expect_error(read_file(DTAFileXPT("t.xpt"), p), class = "dta_xpt_read_error")
  expect_match(xpt_flat(e), "3", fixed = TRUE)
})

# ---- transport files built byte by byte ------------------------------------------
#
# From "Record Layout of a SAS Version 5 or 6 Data Set in SAS Transport (XPORT)
# Format" (SAS TS-140) and its version 8 counterpart; no writer is involved.
# Every record is 80 bytes. An IBM number is a byte 0x40 + the count of hex
# digits before the point, then the digits: 1 is 41 10 00.., 24000 = 0x5DC0 is
# 44 5D C0 00..

# A whole number given by its hex digits, as the 8 bytes of an IBM double.
xb_ibm <- function(hex) {
  digits <- substr(paste0(hex, strrep("0", 14)), 1, 14)
  if (!nzchar(hex)) {
    return(raw(8)) # zero is eight zero bytes
  }
  at <- seq(1, 13, by = 2)
  as.raw(c(0x40 + nchar(hex), strtoi(substring(digits, at, at + 1), 16L)))
}

xb_text <- function(x, width) charToRaw(formatC(x, width = -width))

# `vars`: a list of list(name, type (1 number, 2 text), length, format, width).
# `obs`: the raw observation bytes, padded here with blanks to 80. `count`: the
# V8 count field with what follows it, 32 characters.
xb_build <- function(path, vars, obs, version = 5, count = strrep("0", 30), pad = TRUE) {
  v8 <- version == 8
  u2 <- function(n) as.raw(c(n %/% 256, n %% 256))
  header <- function(v5, v8_name, tail) {
    xb_text(sprintf("HEADER RECORD*******%-8sHEADER RECORD!!!!!!!%s", if (v8) v8_name else v5, tail), 80)
  }
  stamp <- "01JAN26:00:00:00"
  zeros <- strrep("0", 30)
  namestr <- function(v) {
    out <- c(
      u2(v$type), u2(0), u2(v$length), u2(1),
      xb_text(v$name, 8), xb_text("", 40), xb_text(v$format, 8), u2(v$width), u2(0),
      raw(4), xb_text("", 8), raw(8),
      if (v8) c(xb_text(v$name, 32), raw(20)) else raw(52)
    )
    stopifnot(length(out) == 140)
    out
  }
  blanks <- function(n) rep(as.raw(0x20), -n %% 80)
  names <- unlist(lapply(vars, namestr))
  bytes <- c(
    header("LIBRARY", "LIBV8", zeros),
    xb_text(paste0("SAS     SAS     SASLIB  9.4     X64_10HO", strrep(" ", 24), stamp), 80),
    xb_text(stamp, 80),
    header("MEMBER", "MEMBV8", "000000000000000001600000000140"),
    header("DSCRPTR", "DSCPTV8", zeros),
    if (v8) {
      xb_text(paste0("SAS     ", formatC("X", width = -32), "SASDATA 9.4     X64_10HO", stamp), 80)
    } else {
      xb_text(paste0("SAS     X       SASDATA 9.4     X64_10HO", strrep(" ", 24), stamp), 80)
    },
    xb_text(stamp, 80),
    header("NAMESTR", "NAMSTV8", sprintf("000000%04d%s", length(vars), strrep("0", 20))),
    names, blanks(length(names)),
    header("OBS", "OBSV8", count),
    obs, if (pad) blanks(length(obs))
  )
  writeBin(bytes, path)
  path
}

xb_vars <- function(id_length = 4) {
  list(
    list(name = "ID", type = 2, length = id_length, format = "", width = 0),
    list(name = "N", type = 1, length = 8, format = "", width = 0)
  )
}
xb_number <- list(list(name = "N", type = 1, length = 8, format = "", width = 0))
# Twelve bytes per row: ID (4) and N (8).
xb_row <- function(id, hex, id_length = 4) c(xb_text(id, id_length), xb_ibm(hex))
xb_file <- function(..., env = parent.frame()) {
  xb_build(file.path(withr::local_tempdir(.local_envir = env), "t.xpt"), ...)
}
xb_read <- function(p) as.data.frame(read_file(DTAFileXPT("t.xpt"), p))
xb_refusal <- function(p) {
  xpt_flat(expect_error(read_file(DTAFileXPT("t.xpt"), p), class = "dta_xpt_read_error"))
}
# The V8 count field as the SAS layout has it: 15 characters, then 17 blanks.
xb_count <- function(n) paste0(formatC(n, width = 15), strrep(" ", 17))

test_that("a transport file built byte by byte reads as its values, numeric zeros included", {
  obs <- c(xb_row("S1", "1"), xb_row("", ""), xb_row("S3", "5DC0"))
  want <- data.frame(ID = c("S1", NA, "S3"), N = c(1, 0, 24000))
  expect_identical(xb_read(xb_file(xb_vars(), obs)), want)
  expect_identical(xb_read(xb_file(xb_vars(), obs, version = 8, count = xb_count("3"))), want)
  # A count of zeros means unknown.
  expect_identical(xb_read(xb_file(xb_vars(), obs, version = 8)), want)
  # 836 bytes, filled up to 880: whole records of blanks are no padding.
  e <- xb_refusal(xb_file(xb_vars(), c(obs, rep(as.raw(0x20), 800))))
  expect_match(e, "844 bytes of blanks follow the last row that holds data (row 3)", fixed = TRUE)
})

test_that("zero bytes where text or padding belongs are refused, not read as rows", {
  # 20 rows of 12 bytes are 240 bytes, three whole records.
  ids <- sprintf("S%03d", 1:20)
  obs <- unlist(lapply(ids, xb_row, hex = "1"))
  for (v in list(list(5, strrep("0", 30)), list(8, xb_count("20")))) {
    expect_identical(xb_read(xb_file(xb_vars(), obs, v[[1]], v[[2]]))$ID, ids)
    # Appended: byte 241 is the first of row 21.
    expect_match(xb_refusal(xb_file(xb_vars(), c(obs, raw(800)), v[[1]], v[[2]])), "zero byte in row 21", fixed = TRUE)
    # Overwritten from the first byte of row 11.
    hole <- replace(obs, 121:240, as.raw(0))
    expect_match(xb_refusal(xb_file(xb_vars(), hole, v[[1]], v[[2]])), "zero byte in row 11", fixed = TRUE)
    # One byte inside a value: haven would read "S002" as "S".
    one <- replace(obs, 14, as.raw(0))
    expect_match(xb_refusal(xb_file(xb_vars(), one, v[[1]], v[[2]])), "Variable number 1, a character variable, holds a zero byte in row 2", fixed = TRUE)
  }
})

test_that("a hole is found in any chunk of a file read in several", {
  local_mocked_bindings(`__DTAtools_container_chunk__` = 400)
  # 200 rows of 12 bytes; a chunk of 33 whole rows is 396 bytes.
  obs <- unlist(lapply(sprintf("S%03d", 1:200), xb_row, hex = "1"))
  expect_identical(nrow(xb_read(xb_file(xb_vars(), obs))), 200L)
  hole <- replace(obs, 12 * 149 + 2, as.raw(0))
  expect_match(xb_refusal(xb_file(xb_vars(), hole)), "in row 150", fixed = TRUE)
})

test_that("the message names the first damaged text variable and its row", {
  # Rows of 16 bytes, text and numbers in turn: A (3), N (8), B (5).
  vars <- list(
    list(name = "A", type = 2, length = 3, format = "", width = 0),
    list(name = "N", type = 1, length = 8, format = "", width = 0),
    list(name = "B", type = 2, length = 5, format = "", width = 0)
  )
  obs <- rep(c(xb_text("abc", 3), raw(8), xb_text("defgh", 5)), 10)
  read <- xb_read(xb_file(vars, obs))
  expect_identical(read, data.frame(A = rep("abc", 10), N = 0, B = "defgh"))
  # Row 4 starts at byte 49; its B is bytes 60 to 64. The hole in row 7 is later.
  hole <- replace(obs, c(62, 97), as.raw(0))
  expect_match(
    xb_refusal(xb_file(vars, hole)), "Variable number 3, a character variable, holds a zero byte in row 4",
    fixed = TRUE
  )
  # Text alone: the last byte of row 2.
  expect_match(
    xb_refusal(xb_file(vars[c(1, 3)], replace(rep(xb_text("abcdefgh", 8), 10), 16, as.raw(0)))),
    "Variable number 2, a character variable, holds a zero byte in row 2",
    fixed = TRUE
  )
})

test_that("zero bytes after the rows a V8 header announces are refused in a numeric file", {
  # Ten numbers are 80 bytes; the zero bytes would read as further rows of 0.
  obs <- rep(xb_ibm("1"), 10)
  expect_identical(xb_read(xb_file(xb_number, obs, 8, xb_count("10")))$N, rep(1, 10))
  expect_match(
    xb_refusal(xb_file(xb_number, c(obs, raw(160)), 8, xb_count("10"))),
    "announces 10 rows, and zero bytes follow the last one",
    fixed = TRUE
  )
  # Nine rows and one zero-filled place in the last record.
  expect_match(
    xb_refusal(xb_file(xb_number, c(obs[1:72], raw(8)), 8, xb_count("9"))),
    "announces 9 rows, but more data follow the last one",
    fixed = TRUE
  )
  # LIM-090: zeros between further rows, and zeros under a count of 0, which
  # writers also use for "not known", may be rows. They are read.
  expect_identical(
    xb_read(xb_file(xb_number, c(obs, raw(80), obs), 8, xb_count("10")))$N, rep(c(1, 0, 1), each = 10)
  )
  expect_identical(xb_read(xb_file(xb_number, raw(80), 8, xb_count("0")))$N, rep(0, 10))
  # LIM-090: a V5 file states no count, and eight zero bytes are the number 0.
  expect_identical(xb_read(xb_file(xb_number, c(obs, raw(80))))$N, rep(c(1, 0), each = 10))
})

test_that("a file cut inside a row is refused", {
  # Rows of 108 bytes; three records (240 bytes) hold two rows and 24 bytes of the third.
  obs <- unlist(lapply(c("A", "B", "C", "D"), xb_row, hex = "1", id_length = 100))
  expect_identical(nrow(xb_read(xb_file(xb_vars(100), obs))), 4L)
  cut <- "ends inside a row: 24 bytes that are not all blank follow row 2"
  expect_match(xb_refusal(xb_file(xb_vars(100), obs[1:240])), cut, fixed = TRUE)
  expect_match(xb_refusal(xb_file(xb_vars(100), obs[1:240], 8, xb_count("4"))), cut, fixed = TRUE)
  # One zero byte in the padding is no blank either.
  p <- xb_file(xb_vars(100), c(obs[1:216], rep(as.raw(0x20), 23), as.raw(0)))
  expect_match(xb_refusal(p), "24 bytes that are not all blank follow row 2", fixed = TRUE)
})

test_that("a V8 count is read from its own 15 characters", {
  # Two rows, the second blank: without the count the blank row is lost. The
  # count is followed by zeros in files of some SAS macros.
  text <- list(list(name = "ID", type = 2, length = 4, format = "", width = 0))
  obs <- c(xb_text("S1", 4), xb_text("", 4))
  for (count in c(paste0(formatC("2", width = -15), strrep("0", 15)), xb_count("2"))) {
    expect_identical(xb_read(xb_file(text, obs, 8, count))$ID, c("S1", NA), info = count)
  }
})

# The result of `expr` and the dta_xpt_rows_missing warnings it gave.
xb_rows_warnings <- function(expr) {
  seen <- list()
  value <- withCallingHandlers(expr, dta_xpt_rows_missing = function(w) {
    seen[[length(seen) + 1L]] <<- w
    invokeRestart("muffleWarning")
  })
  list(value = value, warnings = seen)
}
xb_gzip <- function(p) {
  gz <- paste0(p, ".gz")
  con <- gzfile(gz, "wb")
  writeBin(readBin(p, "raw", file.size(p)), con)
  close(con)
  gz
}

test_that("a V8 count above the rows held is read with one warning naming both (LIM-013)", {
  # %LOC2XPT counts observations marked for deletion and does not write them.
  # Ten numbers are 80 bytes: no eleventh row fits.
  p <- xb_file(xb_number, rep(xb_ibm("1"), 10), 8, xb_count("12"))
  for (f in c(p, xb_gzip(p))) {
    r <- xb_rows_warnings(xb_read(f))
    expect_identical(nrow(r$value), 10L)
    expect_length(r$warnings, 1)
    w <- r$warnings[[1]]
    expect_identical(c(w$stated, w$read), c(12, 10))
    expect_match(xpt_flat(w), paste0(basename(f), ".*states 12 as its number of rows, but 10 rows could be read"))
    expect_match(xpt_flat(w), "may have been cut short", fixed = TRUE)
    expect_match(xpt_flat(w), "LOC2XPT.{0,3}macro of SAS counts observations marked for deletion")
  }
  r <- xb_rows_warnings(xb_read(xb_file(xb_number, rep(xb_ibm("1"), 10), 8, xb_count("100000"))))
  expect_match(xpt_flat(r$warnings[[1]]), "states 100000 as", fixed = TRUE)
})

test_that("an overcount that fits the padding of a numeric file is read with the warning", {
  # Eight numbers are 64 bytes, two more rows are the 16 blanks of the record.
  p <- xb_file(xb_number, rep(xb_ibm("1"), 8), 8, xb_count("10"))
  r <- xb_rows_warnings(xb_read(p))
  expect_identical(r$value$N, rep(1, 8))
  expect_length(r$warnings, 1)
  expect_identical(c(r$warnings[[1]]$stated, r$warnings[[1]]$read), c(10, 8))
  # Text beside a number: 5 rows of 12 bytes are 60 bytes, 20 blanks follow.
  obs <- unlist(lapply(sprintf("S%d", 1:5), xb_row, hex = "1"))
  r <- xb_rows_warnings(xb_read(xb_file(xb_vars(), obs, 8, xb_count("6"))))
  expect_identical(r$value$ID, sprintf("S%d", 1:5))
  expect_identical(c(r$warnings[[1]]$stated, r$warnings[[1]]$read), c(6, 5))
  # A reader that returns the padding as rows as well: they are dropped.
  testthat::with_mocked_bindings(
    expect_identical(xb_rows_warnings(xb_read(p))$value$N, rep(1, 8)),
    read_xpt = function(...) tibble::tibble(N = rep(1, 10)),
    .package = "haven"
  )
  # A row that is not blank may not go missing.
  testthat::local_mocked_bindings(
    read_xpt = function(...) tibble::tibble(N = rep(1, 7)),
    .package = "haven"
  )
  expect_match(xb_refusal(p), "holds 8 rows, but 7 could be read", fixed = TRUE)
})

test_that("blanks of 80 bytes or more in place of stated rows are not padding", {
  # Rows of 100 bytes (a number and 92 characters): the last 3 of 10 are blank.
  vars <- list(xb_number[[1]], list(name = "T", type = 2, length = 92, format = "", width = 0))
  row <- c(xb_ibm("1"), xb_text("a", 92))
  obs <- c(rep(row, 7), rep(as.raw(0x20), 300))
  # 1000 bytes of rows, filled up to 1040: 340 blanks after row 7.
  said <- "340 bytes of blanks follow the last row that holds data (row 7)"
  e <- xb_refusal(xb_file(vars, obs, 8, xb_count("10")))
  expect_match(e, said, fixed = TRUE)
  expect_match(e, "header states 10 rows", fixed = TRUE)
  # A V5 file states no number, so the header is not named.
  e <- xb_refusal(xb_file(vars, obs))
  expect_match(e, said, fixed = TRUE)
  expect_no_match(e, "header states")
  # Ten numbers, the whole record blanked.
  said <- "No row holds data: 80 bytes of blanks follow the OBS header."
  expect_match(xb_refusal(xb_file(xb_number, rep(as.raw(0x20), 80), 8, xb_count("10"))), said, fixed = TRUE)
  # A count that does not fit changes nothing about that.
  expect_match(xb_refusal(xb_file(xb_number, rep(as.raw(0x20), 80), 8, xb_count("12"))), said, fixed = TRUE)
})

test_that("80 bytes of blanks are refused also where nothing gives the row count", {
  # Twenty rows of 8 bytes, the last ten blanked: 80 bytes after row 10.
  obs <- c(rep(xb_ibm("1"), 10), rep(as.raw(0x20), 80))
  said <- "80 bytes of blanks follow the last row that holds data (row 10)"
  expect_match(xb_refusal(xb_file(xb_number, obs)), said, fixed = TRUE)
  expect_match(xb_refusal(xb_file(xb_number, obs, 8, xb_count("0"))), said, fixed = TRUE)
  expect_match(xb_refusal(xb_file(xb_number, obs, 8, xb_count("????"))), said, fixed = TRUE)
  # A count of 0 over intact data is read as before.
  expect_identical(xb_read(xb_file(xb_number, rep(xb_ibm("1"), 10), 8, xb_count("0")))$N, rep(1, 10))
})

test_that("a count equal to the rows with data is read however many blanks follow", {
  obs <- c(rep(xb_ibm("1"), 10), rep(as.raw(0x20), 80))
  expect_no_warning(t <- xb_read(xb_file(xb_number, obs, 8, xb_count("10"))))
  expect_identical(t$N, rep(1, 10))
  # Rows of 100 bytes, 7 with data and 3 blank, under a count of 7.
  vars <- list(xb_number[[1]], list(name = "T", type = 2, length = 92, format = "", width = 0))
  obs100 <- c(rep(c(xb_ibm("1"), xb_text("a", 92)), 7), rep(as.raw(0x20), 300))
  expect_no_warning(t <- xb_read(xb_file(vars, obs100, 8, xb_count("7"))))
  expect_identical(t$N, rep(1, 7))
  # A count below the rows with data is no confirmation, and is not named.
  e <- xb_refusal(xb_file(xb_number, obs, 8, xb_count("3")))
  expect_match(e, "80 bytes of blanks follow the last row that holds data (row 10)", fixed = TRUE)
  expect_no_match(e, "header states")
  # 79 bytes of padding, the most there can be: one row of 81 bytes in 160.
  wide <- list(xb_number[[1]], list(name = "T", type = 2, length = 73, format = "", width = 0))
  expect_identical(xb_read(xb_file(wide, c(xb_ibm("1"), xb_text("a", 73))))$N, 1)
})

test_that("an overcount in a file of character variables stays the number of rows", {
  text <- list(list(name = "ID", type = 2, length = 8, format = "", width = 0))
  p <- xb_file(text, rep(xb_text("abc", 8), 8), 8, xb_count("10"))
  expect_no_warning(t <- xb_read(p))
  expect_identical(t$ID, c(rep("abc", 8), NA, NA))
})

test_that("no warning for a count equal to the rows, or for a V5 file", {
  obs <- rep(xb_ibm("1"), 10)
  expect_no_warning(xb_read(xb_file(xb_number, obs, 8, xb_count("10"))))
  expect_no_warning(xb_read(xb_file(xb_number, obs)))
})

test_that("a file cut at a row boundary warns, whatever the row length", {
  # Four rows of 80 bytes, the last two cut off.
  long <- list(list(name = "ID", type = 2, length = 80, format = "", width = 0))
  obs <- unlist(lapply(c("A", "B", "C", "D"), xb_text, width = 80))
  p <- xb_file(long, obs, 8, xb_count("4"))
  expect_no_warning(xb_read(p))
  writeBin(utils::head(readBin(p, "raw", file.size(p)), -160), p)
  r <- xb_rows_warnings(xb_read(p))
  expect_identical(r$value$ID, c("A", "B"))
  expect_identical(c(r$warnings[[1]]$stated, r$warnings[[1]]$read), c(4, 2))
  # Twenty rows of 8 bytes, the second record cut off.
  p <- xb_file(xb_number, rep(xb_ibm("1"), 20), 8, xb_count("20"))
  writeBin(utils::head(readBin(p, "raw", file.size(p)), -80), p)
  r <- xb_rows_warnings(xb_read(p))
  expect_identical(c(r$warnings[[1]]$stated, r$warnings[[1]]$read), c(20, 10))
})

test_that("a delivery warns once, for the member whose header states too many", {
  dir <- withr::local_tempdir()
  obs <- rep(xb_ibm("1"), 10)
  ae <- xb_build(file.path(dir, "ae.xpt"), xb_number, obs, 8, xb_count("12"))
  dm <- xb_build(file.path(dir, "dm.xpt"), xb_number, obs, 8, xb_count("10"))
  # Both members named "X" by the builder: DM's name is patched over.
  b <- readBin(dm, "raw", file.size(dm))
  at <- grepRaw(sprintf("SAS     %-8s", "X"), b, fixed = TRUE)
  b[at + 8:9] <- charToRaw("DM")
  writeBin(b, dm)
  lib <- file.path(dir, "sdtm.xpt")
  writeBin(c(readBin(ae, "raw", file.size(ae)), b[-(1:240)]), lib)
  expect_identical(dta_xpt_members(lib)$member, c("X", "DM"))
  entry <- function(id, name) {
    DTADataSetTabular(
      id = id, files = list(DTAFileXPT(name)),
      specs = DTAColumnSpecCollection(columns = list(N = DTAColumnSpec(id = "N", type = "SAS Num")))
    )
  }
  dta <- DTA(datasets = list(x = entry("x", "x.xpt"), dm = entry("dm", "dm.xpt")))
  r <- xb_rows_warnings(suppressMessages({
    loaded <- load_delivery(dta, lib)
    check(loaded, quiet = TRUE, persist = FALSE)
  }))
  expect_length(r$warnings, 1)
  expect_identical(basename(r$warnings[[1]]$path), "x.xpt")
  zipped <- cont_zip(list("x.xpt" = readBin(ae, "raw", file.size(ae))), "sdtm.zip")
  r <- xb_rows_warnings(suppressMessages(load_delivery(dta, zipped)))
  expect_length(r$warnings, 1)
  expect_identical(c(r$warnings[[1]]$stated, r$warnings[[1]]$read), c(12, 10))
})

test_that("the stored format decides what a transport number is", {
  # 2025-08-15T14:30:00 is 23968 * 86400 + 52200 = 2070887400 = 0x7B6F3BE8 seconds.
  read1 <- function(format, width, hex, spec = NULL) {
    p <- xb_file(list(list(name = "D", type = 1, length = 8, format = format, width = width)), xb_ibm(hex))
    specs <- if (!is.null(spec)) DTAColumnSpecCollection(columns = list(D = spec))
    as.data.frame(read_file(DTAFileXPT("t.xpt"), p, specs = specs))$D
  }
  expect_identical(read1("DATEAMPM", 22, "7B6F3BE8"), "2025-08-15T14:30:00")
  expect_identical(
    read1("DATEAMPM", 22, "7B6F3BE8", DTAColumnSpec(id = "D", type = "SAS DateTime", format = "SAS DATETIME20.")),
    "15AUG2025:14:30:00"
  )
  # 23968 = 0x5DA0 days.
  expect_identical(read1("MONYY", 7, "5DA0"), "2025-08-15")
  expect_identical(
    read1("MONYY", 7, "5DA0", DTAColumnSpec(id = "D", type = "SAS Date", format = "SAS DATE9.")),
    "15AUG2025"
  )
  expect_identical(read1("MONYY", 7, "5DA0", DTAColumnSpec(id = "D", type = "SAS Num")), 23968)
  expect_identical(read1("BEST", 12, "5DA0"), 23968)
  # SAS documents these for datetime values as well as for times.
  for (format in c("TIMEAMPM", "NLTIME", "NLTIMAP", "TOD")) {
    expect_identical(read1(format, 11, "7B6F3BE8"), "2025-08-15T14:30:00", info = format)
    expect_identical(read1(format, 11, "CBE8"), "14:30:00", info = format) # 52200
  }
  expect_identical(read1("DTWEEKV", 18, "7B6F3BE8"), "2025-08-15T14:30:00")
  expect_identical(read1("JNENGOTW", 52, "7B6F3BE8"), "2025-08-15T14:30:00")
  for (format in c("YYQZ", "YYWEEKU", "YYWEEKV", "YYWEEKW", "JNENGO", "JNENGOW")) {
    expect_identical(read1(format, 7, "5DA0"), "2025-08-15", info = format)
  }
  # haven 2.6.0 takes the first for a datetime, earlier versions the second for a date.
  expect_identical(read1("DTYPE", 5, "5DA0"), 23968)
  expect_identical(read1("DATEFLAG", 8, "5DA0"), 23968)
})
