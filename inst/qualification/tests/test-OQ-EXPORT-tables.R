# Data and specification export. REQ-EXPORT-020 .. REQ-EXPORT-029.
#
# write_table_to_file(), write_columns_to_yaml() and write_columns_to_json().
# Every case reads the written file back with an independent reader (base
# R's own read.table()/gzfile()/jsonlite, never the function under test) and
# compares against the fixture the test itself declares.

# ---- fixtures ---------------------------------------------------------------

et_table_specs <- function() {
  DTAColumnSpecCollection(columns = list(
    ID = DTAColumnSpec(id = "ID", type = "SAS Char", length = 4, nullable = FALSE),
    AGE = DTAColumnSpec(id = "AGE", type = "SAS Num", nullable = TRUE)
  ))
}

# Deliberately out of ID order and carrying one NA, so "sorted" and "as
# stored" and "with a missing value written out" are all distinguishable.
et_table_frame <- function() {
  data.frame(ID = c("B02", "A01", "C03"), AGE = c(30, NA, 25), stringsAsFactors = FALSE)
}

et_dataset <- function(frame = et_table_frame(), id = "et") {
  DTADataSetTabular(id = id, specs = et_table_specs(), tables = list(t1 = frame))
}

# A delimited round trip does not promise to preserve R's storage mode (an
# integer written without a decimal point reads back as integer even if it
# started out double), so comparisons are made as text, which is what a
# reader of the file actually sees.
et_as_text <- function(df) as.data.frame(lapply(df, as.character), stringsAsFactors = FALSE)

# A dataset whose extra (undeclared) column carries a value that fails when
# write.table() tries to convert it with as.character() -- undeclared columns
# are passed through untouched by the column-spec coercion, so the class
# survives into the stored Arrow table and back out again. A fresh class name
# per call keeps repeated calls in the same test from colliding, and the S3
# method is registered on .GlobalEnv because write.table() (defined in the
# utils namespace) still finds a method registered there for a class it does
# not know -- the same mechanism that lets a user's own print.<class> reach a
# base generic called deep inside another package -- and removed again as
# soon as the calling test exits, however it exits.
et_poison_dataset <- function(env = parent.frame()) {
  cls <- paste0("qa_export_poison_", as.integer(stats::runif(1, 1, 1e9)))
  method_name <- paste0("as.character.", cls)
  assign(method_name, function(x, ...) stop("qa_export_poison: simulated write failure"), envir = globalenv())
  withr::defer(rm(list = method_name, envir = globalenv()), envir = env)

  frame <- data.frame(ID = 1:5, EXTRA = structure(1:5, class = cls))
  DTADataSetTabular(
    id = "et_poison",
    specs = DTAColumnSpecCollection(columns = list(
      ID = DTAColumnSpec(id = "ID", type = "SAS Num", nullable = FALSE)
    )),
    tables = list(t1 = frame)
  )
}

# A column collection exercising every facet write_columns_to_yaml()/
# write_columns_to_json() are asked to preserve: a length, an enumerated
# codelist carrying a leading-zero value, and a pattern on a second column
# (pattern and values are mutually exclusive on one column).
et_yaml_specs <- function() {
  DTAColumnSpecCollection(columns = list(
    CODE = DTAColumnSpec(
      id = "CODE", label = "Code", type = "SAS Char", length = 5, nullable = FALSE,
      values = c("007", "008", "Y", "N", "01"), description = "A code with leading-zero values"
    ),
    NOTE = DTAColumnSpec(id = "NOTE", type = "SAS Char", nullable = TRUE, pattern = "^[A-Z]{3}$")
  ))
}

# ---- write_table_to_file(): separator, NA string --------------------------

test_that("OQ-EXPORT-027 | write_table_to_file writes the declared separator and NA representation | REQ-EXPORT-020", {
  dir <- qa_tempdir()
  out <- file.path(dir, "plain.csv")
  write_table_to_file(
    et_dataset(),
    table = "t1", filename = out,
    sep = ";", na = "MISSING", overwrite = TRUE, quiet = TRUE, arrange_by = NULL
  )

  back <- read.table(out, sep = ";", header = TRUE, na.strings = "MISSING", stringsAsFactors = FALSE)
  qa_step(
    "the file reads back to the same values with the declared separator and NA string",
    et_as_text(et_table_frame()), et_as_text(back)
  )
  qa_step(
    "the missing value is written using the declared string, not the default \"NA\"",
    TRUE, any(grepl("MISSING", readLines(out), fixed = TRUE))
  )
})

# ---- write_table_to_file(): arrange_by -------------------------------------

test_that("OQ-EXPORT-028 | arrange_by \"all\" sorts by every column and NULL preserves original order | REQ-EXPORT-021", {
  ds <- et_dataset()
  dir <- qa_tempdir()

  sorted <- file.path(dir, "sorted.csv")
  write_table_to_file(ds, table = "t1", filename = sorted, sep = ",", overwrite = TRUE, quiet = TRUE) # arrange_by = "all" is the default
  qa_step(
    "arrange_by = \"all\" (the default) sorts rows ascending by ID",
    c("A01", "B02", "C03"),
    read.table(sorted, sep = ",", header = TRUE, stringsAsFactors = FALSE)$ID
  )

  unsorted <- file.path(dir, "unsorted.csv")
  write_table_to_file(ds, table = "t1", filename = unsorted, sep = ",", overwrite = TRUE, quiet = TRUE, arrange_by = NULL)
  qa_step(
    "arrange_by = NULL keeps the table's own row order",
    c("B02", "A01", "C03"),
    read.table(unsorted, sep = ",", header = TRUE, stringsAsFactors = FALSE)$ID
  )
})

test_that("OQ-EXPORT-029 | arrange_by with named columns sorts by those columns only | REQ-EXPORT-021", {
  specs <- DTAColumnSpecCollection(columns = list(
    GROUP = DTAColumnSpec(id = "GROUP", type = "SAS Char", length = 1, nullable = FALSE),
    ID = DTAColumnSpec(id = "ID", type = "SAS Char", length = 1, nullable = FALSE)
  ))
  # GROUP and ID disagree about row order: sorting by ID alone ties two rows
  # on GROUP = "B", which a stable sort resolves by original position, while
  # sorting by every column sorts GROUP first. The two results below can only
  # coincide if arrange_by is actually restricting the sort to ID.
  frame <- data.frame(GROUP = c("B", "A", "B"), ID = c("2", "2", "1"), stringsAsFactors = FALSE)
  ds <- DTADataSetTabular(id = "et_arrange", specs = specs, tables = list(t1 = frame))
  dir <- qa_tempdir()

  by_id <- file.path(dir, "by_id.csv")
  write_table_to_file(ds, table = "t1", filename = by_id, sep = ",", overwrite = TRUE, quiet = TRUE, arrange_by = "ID")
  qa_step(
    "sorting by ID alone ignores GROUP",
    c("B", "B", "A"), read.table(by_id, sep = ",", header = TRUE, stringsAsFactors = FALSE)$GROUP
  )

  by_all <- file.path(dir, "by_all.csv")
  write_table_to_file(ds, table = "t1", filename = by_all, sep = ",", overwrite = TRUE, quiet = TRUE, arrange_by = "all")
  qa_step(
    "sorting by every column sorts GROUP first",
    c("A", "B", "B"), read.table(by_all, sep = ",", header = TRUE, stringsAsFactors = FALSE)$GROUP
  )
})

# ---- write_table_to_file(): compression ------------------------------------

test_that("OQ-EXPORT-030 | compression = \"gzip\" writes a file that decompresses to the same table | REQ-EXPORT-022", {
  dir <- qa_tempdir()
  out <- file.path(dir, "compressed.csv.gz")
  write_table_to_file(
    et_dataset(),
    table = "t1", filename = out,
    sep = ",", na = "NA", overwrite = TRUE, quiet = TRUE, compression = "gzip", arrange_by = NULL
  )

  # gzfile() reads an uncompressed file just as readily, so the compression
  # itself is asserted on the two identification bytes of RFC 1952.
  qa_step("the file is a gzip stream", as.raw(c(0x1f, 0x8b)), readBin(out, "raw", 2L))
  back <- read.table(gzfile(out), sep = ",", header = TRUE, na.strings = "NA", stringsAsFactors = FALSE)
  qa_step(
    "the gzipped file decompresses to the same values as the table it was written from",
    et_as_text(et_table_frame()), et_as_text(back)
  )
})

# ---- write_table_to_file(): overwrite guard --------------------------------

test_that("OQ-EXPORT-031 | write_table_to_file refuses to overwrite an existing file and leaves it untouched | REQ-EXPORT-023", {
  dir <- qa_tempdir()
  for (compression in c("none", "gzip")) {
    out <- file.path(dir, paste0("existing-", compression))
    writeLines("ORIGINAL,CONTENT", out)
    original <- readBin(out, "raw", 1e4)
    write <- function(...) {
      write_table_to_file(
        et_dataset(),
        table = "t1", filename = out, sep = ",", na = "NA",
        quiet = TRUE, arrange_by = NULL, compression = compression, ...
      )
    }

    cond <- tryCatch(write(), error = function(e) e)
    qa_check(paste(compression, "- a condition was raised"), inherits(cond, "condition"))
    qa_step(paste(compression, "- the original file is unchanged"), original, readBin(out, "raw", 1e4))

    # gzfile() opens an uncompressed file as well, so one reader serves both.
    write(overwrite = TRUE)
    qa_step(
      paste(compression, "- overwrite = TRUE replaces it with the table"),
      et_as_text(et_table_frame()),
      et_as_text(read.table(gzfile(out), sep = ",", header = TRUE, na.strings = "NA", stringsAsFactors = FALSE))
    )
    qa_step(
      paste(compression, "- in the compression asked for"),
      compression == "gzip",
      identical(readBin(out, "raw", 2L), as.raw(c(0x1f, 0x8b)))
    )
  }
})

# ---- write_table_to_file(): md5 sidecar -------------------------------------

test_that("OQ-EXPORT-032 | the md5 sidecar names the checksum, column count and row count of the file written | REQ-EXPORT-024", {
  dir <- qa_tempdir()
  out <- file.path(dir, "data.csv")
  written <- write_table_to_file(
    et_dataset(),
    table = "t1", filename = out, sep = ",", overwrite = TRUE, quiet = TRUE, arrange_by = NULL
  )

  sidecar <- paste0(out, ".md5")
  qa_check("the sidecar file was written", file.exists(sidecar))

  # Checked against an independent computation of the file's own checksum,
  # never a hardcoded hash -- the same cross-check PQ-PERF-008 uses.
  disk_checksum <- unname(tools::md5sum(out))
  qa_step(
    "the recorded checksum is the checksum of the file actually on disk",
    disk_checksum, written$md5sum
  )
  qa_step(
    "the recorded dimensions are the table's",
    c(rows = 3L, columns = 2L),
    c(rows = as.integer(written$n_rows), columns = as.integer(written$n_cols))
  )
  qa_step(
    "the sidecar file names the same three facts in the documented format",
    c(paste0("md5sum: ", disk_checksum), "Number of Columns: 2", "Number of Rows: 3"),
    readLines(sidecar)
  )
})

test_that("OQ-EXPORT-033 | get_md5sum = FALSE returns no checksum and writes no sidecar | REQ-EXPORT-024", {
  dir <- qa_tempdir()
  out <- file.path(dir, "data.csv")
  written <- write_table_to_file(
    et_dataset(),
    table = "t1", filename = out,
    overwrite = TRUE, quiet = TRUE, arrange_by = NULL, get_md5sum = FALSE
  )

  qa_step("the checksum is reported as NA_character_", NA_character_, written$md5sum)
  qa_check("no sidecar file was written", !file.exists(paste0(out, ".md5")))
})

# ---- write_table_to_file(): atomicity (pinned finding) ---------------------

test_that("OQ-EXPORT-034 | a write that fails leaves the destination exactly as it was, on both branches | REQ-EXPORT-025", {
  dir <- qa_tempdir()

  # The case that matters is not a failed write to a fresh path. It is a failed
  # RE-export over a delivery that was already there and already good, because
  # that is when a truncated file replaces something a receiver was relying on.
  plain <- file.path(dir, "plain.csv")
  gzipped <- file.path(dir, "kept.csv.gz")
  for (export in list(list(plain, "none"), list(gzipped, "gzip"))) {
    write_table_to_file(
      et_dataset(),
      table = "t1", filename = export[[1]], compression = export[[2]],
      sep = ",", quiet = TRUE, arrange_by = NULL
    )
  }
  contents <- function() {
    files <- list.files(dir, all.files = TRUE, no.. = TRUE)
    stats::setNames(lapply(file.path(dir, files), readBin, what = "raw", n = 1e4), files)
  }
  before <- contents()
  qa_step(
    "a good export of each kind and its checksum are in place",
    c("kept.csv.gz", "kept.csv.gz.md5", "plain.csv", "plain.csv.md5"), names(before)
  )

  # A header-only file is worse than no file: it still reads as a table, with
  # no rows, and a table with no rows breaks no constraint and so validates
  # perfectly clean. The poisoned column fails after write.table() has written
  # the header.
  fail <- function(filename, compression) {
    tryCatch(
      write_table_to_file(
        et_poison_dataset(),
        table = "t1", filename = filename, sep = ",",
        overwrite = TRUE, quiet = TRUE, arrange_by = NULL, compression = compression
      ),
      error = function(e) conditionMessage(e)
    )
  }
  for (attempt in list(
    list("over the existing plain export", plain, "none"),
    list("over the existing gzip export", gzipped, "gzip"),
    list("to a new plain path", file.path(dir, "fresh.csv"), "none"),
    list("to a new gzip path", file.path(dir, "gzipped.csv.gz"), "gzip")
  )) {
    outcome <- fail(attempt[[2]], attempt[[3]])
    qa_check(
      paste(attempt[[1]], "- the write fails on the poisoned value"),
      is.character(outcome) && grepl("simulated write failure", outcome, fixed = TRUE)
    )
    # Every file in the folder, by name and by bytes: nothing replaced, nothing
    # added, neither the destination nor a staging file nor a checksum.
    qa_step(paste(attempt[[1]], "- the folder is exactly as it was"), before, contents())
  }

  # A compression that fails after removing what it was to overwrite, as
  # gzip() does: the export before it must still be there.
  testthat::with_mocked_bindings(
    condition <- tryCatch(
      write_table_to_file(
        et_dataset(),
        table = "t1", filename = gzipped, compression = "gzip", sep = ",", overwrite = TRUE,
        quiet = TRUE, arrange_by = NULL
      ),
      error = function(e) conditionMessage(e)
    ),
    gzip = function(filename, destname, overwrite = FALSE, ...) {
      if (overwrite) unlink(destname)
      stop("simulated compression failure")
    },
    .package = "R.utils"
  )
  qa_check(
    "a failing compression fails the write",
    is.character(condition) && grepl("simulated compression failure", condition, fixed = TRUE)
  )
  qa_step("and every file in the folder is as it was", before, contents())
})

# ---- write_table_to_file(): verdict round trip -----------------------------

test_that("OQ-EXPORT-035 | the written file re-read reaches the same validation verdict as the table it came from | REQ-EXPORT-026", {
  specs <- DTAColumnSpecCollection(
    columns = list(
      ID = DTAColumnSpec(id = "ID", type = "SAS Char", length = 4, nullable = FALSE),
      AGE = DTAColumnSpec(id = "AGE", type = "SAS Num", nullable = TRUE)
    ),
    rules = list(DTARuleColRange(id = "age_range", columns = "AGE", min = 18, max = 70))
  )
  dir <- qa_tempdir()
  loaded <- function(name, stream = "never") {
    ds <- DTADataSetTabular(id = "et", specs = specs, files = list(DTAFileCSV(filename = name)))
    load_file(ds, file = file.path(dir, name), handler_index = 1, stream = stream)
  }
  delivery <- function(name, rows, stream = "never") {
    writeLines(c("ID,AGE", rows), file.path(dir, name))
    loaded(name, stream)
  }
  verdict <- function(ds) {
    status <- validation_status(check(ds, persist = FALSE, quiet = TRUE))
    list(
      ok = status$ok, columnspec = as.integer(status$n_columnspec_errors),
      rule = as.integer(status$n_rule_errors), import = as.integer(status$n_import_errors)
    )
  }

  # By hand: "ABCDE" is longer than 4, the third row lacks the required ID,
  # and 90 is above the range.
  source <- delivery("source.csv", c("A1,30", "ABCDE,40", ",50", "A4,90"))
  expected <- list(ok = FALSE, columnspec = 2L, rule = 1L, import = 0L)
  qa_step("the source table fails with the violations planted in it", expected, verdict(source))

  out <- file.path(dir, "roundtrip.csv")
  write_table_to_file(source, table = names(tables(source))[[1]], filename = out, sep = ",", quiet = TRUE, arrange_by = NULL)
  qa_step("the file written from it fails in the same way", expected, verdict(loaded("roundtrip.csv")))

  # "x" is no number: the typed table holds nothing in that cell.
  unreadable <- delivery("unreadable.csv", c("A1,x", "A2,40"))
  qa_step(
    "a table with an unreadable value fails on the import axis",
    list(ok = FALSE, columnspec = 0L, rule = 0L, import = 1L), verdict(unreadable)
  )
  export <- function(ds, ...) {
    write_table_to_file(
      ds,
      table = names(tables(ds))[[1]], filename = out,
      sep = ",", overwrite = TRUE, quiet = TRUE, ...
    )
  }
  refused <- function(ds, ...) {
    inherits(tryCatch(export(ds, ...), error = function(e) e), "dta_import_values_lost")
  }
  kept <- readBin(out, "raw", 1e4)
  before <- list.files(dir, all.files = TRUE, no.. = TRUE)
  for (compression in c("none", "gzip")) {
    for (arrange_by in list(NULL, "all", "AGE")) {
      qa_check(
        sprintf(
          "writing it is refused (compression %s, arranged by %s)",
          compression, if (is.null(arrange_by)) "nothing" else arrange_by
        ),
        refused(unreadable, compression = compression, arrange_by = arrange_by)
      )
    }
  }
  # The record of the value is on the table, not only on the data set that
  # read it.
  handed <- delivery("clean.csv", "A1,30")
  handed@tables[[1]] <- unreadable@tables[[1]]
  qa_check("and refused for a data set the table was handed to", refused(handed))
  qa_step("the file it was to replace is unchanged", kept, readBin(out, "raw", 1e4))
  qa_step(
    "and no file is added beside it",
    sort(c(before, "clean.csv"), method = "radix"),
    sort(list.files(dir, all.files = TRUE, no.. = TRUE), method = "radix")
  )

  # Edited in R. The record stays on the table; it stops the export only while
  # its column is there and has a missing value.
  edited <- function(frame) DTADataSetTabular(id = "et", specs = specs, tables = list(t1 = frame))
  frame <- as.data.frame(tables(unreadable)[[1]])
  repaired <- frame
  repaired$AGE[repaired$ID == "A1"] <- 30
  export(edited(repaired), arrange_by = NULL)
  qa_step("repaired, the value is written", c("ID,AGE", "A1,30", "A2,40"), readLines(out))
  export(edited(frame[frame$ID != "A1", ]), arrange_by = NULL)
  qa_step("with its row removed, the other row is written", c("ID,AGE", "A2,40"), readLines(out))
  without <- unreadable
  without@tables[[1]] <- dplyr::compute(dplyr::select(unreadable@tables[[1]], "ID"))
  export(without, arrange_by = NULL)
  qa_step("with its column removed, the rest is written", c("ID", "A1", "A2"), readLines(out))
  # The same edits keeping what was unreadable: still refused, so the two
  # written files above are not written for want of a record.
  qa_check("with the other row removed, it is refused", refused(edited(frame[frame$ID != "A2", ])))
  both <- unreadable
  both@tables[[1]] <- dplyr::compute(dplyr::select(unreadable@tables[[1]], "ID", "AGE"))
  qa_check("with both columns selected, it is refused", refused(both))
  blank <- as.data.frame(tables(delivery("blank.csv", c("A1,x", "A2,")))[[1]])
  blank$AGE[blank$ID == "A1"] <- 30
  qa_check(
    "repaired, but with another blank in the column, it is refused",
    refused(edited(blank))
  )
  # Blank text is missing too, put into the typed table without typing it again.
  spaces <- unreadable
  cells <- frame
  cells$AGE <- c(" ", "40")
  spaces@tables[[1]] <- arrow::as_arrow_table(cells)
  qa_check("with blank text in place of the value, it is refused", refused(spaces))
  # Renamed, the value is missing under a name the table did not have.
  renamed <- unreadable
  renamed@tables[[1]] <- dplyr::compute(dplyr::rename(unreadable@tables[[1]], YEARS = "AGE"))
  qa_check("with the column renamed, it is refused", refused(renamed))
  years <- as.data.frame(tables(unreadable)[[1]])
  names(years)[names(years) == "AGE"] <- "YEARS"
  years$YEARS[years$ID == "A1"] <- 30
  export(edited(years), arrange_by = NULL)
  qa_step("renamed and repaired, it is written", c("ID,YEARS", "A1,30", "A2,40"), readLines(out))
  # LIM-045: rbind() keeps the record of its first table only.
  bound <- rbind(data.frame(ID = "A0", AGE = 20), frame)
  export(edited(bound), arrange_by = NULL)
  qa_step("bound under a clean table, the empty cell is written", c("ID,AGE", "A0,20", "A1,", "A2,40"), readLines(out))

  # LIM-045: group_by() on a data frame loses it, also once ungrouped.
  grouped <- dplyr::group_by(frame, ID)
  for (rebuilt in list(grouped, dplyr::ungroup(grouped))) {
    export(edited(rebuilt), arrange_by = NULL)
    qa_step("grouped in R, the empty cell is written", c("ID,AGE", "A1,", "A2,40"), readLines(out))
  }

  # The count: "x" and "y" are unread. Put back as text with "x" repaired, one
  # value could not be read where no cell is blank; beside blank cells, those
  # cannot be told from the values lost before, and the count is a bound.
  one <- DTAColumnSpecCollection(columns = list(A = DTAColumnSpec(id = "A", type = "SAS Num", nullable = TRUE)))
  counted <- function(frame) DTADataSetTabular(id = "co", specs = one, tables = list(t1 = frame))
  message_of <- function(ds) {
    gsub("[[:space:]]+", " ", cli::ansi_strip(conditionMessage(tryCatch(export(ds), error = function(e) e))))
  }
  typed <- function(values) as.data.frame(tables(counted(data.frame(A = values)))[[1]])
  text <- typed(c("x", "y", "3"))
  text$A <- c("1", "y", "3")
  qa_check("the unread value is counted alone", grepl("x 1 value could not be read", message_of(counted(text)), fixed = TRUE))
  for (blank in c(NA, "", " ")) {
    text <- typed(c("x", "y", "", ""))
    text$A <- c("bad", blank, blank, blank)
    qa_check(
      sprintf("with blank cells written %s, the count says it is a bound", encodeString(blank, quote = "\"")),
      grepl("At most 3 values could not be read", message_of(counted(text)), fixed = TRUE)
    )
  }

  # Typed again after an edit, a table keeps what the first typing found: "y"
  # is still missing after column A was given a new bad value and then repaired.
  two <- DTAColumnSpecCollection(columns = list(
    A = DTAColumnSpec(id = "A", type = "SAS Num", nullable = TRUE),
    B = DTAColumnSpec(id = "B", type = "SAS Num", nullable = TRUE)
  ))
  typed <- function(frame) DTADataSetTabular(id = "tw", specs = two, tables = list(t1 = frame))
  first <- as.data.frame(tables(typed(data.frame(A = c("x", "2"), B = c("1", "y"))))[[1]])
  first$A[1] <- "40 kg"
  again <- as.data.frame(tables(typed(first))[[1]])
  again$A[1] <- 40
  qa_check("typed twice, the value the first typing left unread is still refused", refused(typed(again)))
  again$B[2] <- 7
  export(typed(again), arrange_by = NULL)
  qa_step("and written once it is filled in", c("A,B", "40,1", "2,7"), readLines(out))

  # Loaded in a stream, the delivery keeps its text and is written with it.
  streamed <- delivery("streamed.csv", c("A1,x"), stream = "always")
  write_table_to_file(
    streamed,
    table = names(tables(streamed))[[1]], filename = out,
    sep = ",", quiet = TRUE, arrange_by = NULL, overwrite = TRUE
  )
  qa_step("streamed, the unreadable value is written as delivered", c("ID,AGE", "A1,x"), readLines(out))
})

# ---- write_table_to_file(): line breaks, factors, append, a gone file -------

test_that("OQ-EXPORT-089 | write_table_to_file writes a line break inside a value as it is and doubles a quote, so the values read back as written | REQ-EXPORT-020", {
  specs <- DTAColumnSpecCollection(columns = list(
    ID = DTAColumnSpec(id = "ID", type = "SAS Char", nullable = FALSE),
    NOTE = DTAColumnSpec(id = "NOTE", type = "SAS Char", nullable = TRUE)
  ))
  values <- c("two\nlines", "dos\r\nlines", "one\rreturn", "say \"hi\", twice", "\"quoted\"")
  ds <- DTADataSetTabular(id = "et", specs = specs, tables = list(t1 = data.frame(ID = as.character(1:5), NOTE = values)))
  dir <- qa_tempdir()
  eol <- if (.Platform$OS.type == "windows") "\r\n" else "\n"
  expected <- paste0(c(
    "\"ID\",\"NOTE\"", "\"1\",\"two\nlines\"", "\"2\",\"dos\r\nlines\"", "\"3\",\"one\rreturn\"",
    "\"4\",\"say \"\"hi\"\", twice\"", "\"5\",\"\"\"quoted\"\"\""
  ), eol, collapse = "")
  for (compression in c("none", "gzip")) {
    out <- file.path(dir, if (compression == "gzip") "breaks.csv.gz" else "breaks.csv")
    write_table_to_file(
      ds,
      table = "t1", filename = out, sep = ",", quote = TRUE, compression = compression,
      arrange_by = NULL, quiet = TRUE
    )
    con <- if (compression == "gzip") gzfile(out, "rb") else file(out, "rb")
    bytes <- rawToChar(readBin(con, "raw", 1e4))
    close(con)
    qa_step(paste("the bytes of the file, compression", compression), expected, bytes)
  }
  loaded <- load_file(
    DTADataSetTabular(id = "et", specs = specs, files = list(DTAFileCSV(filename = "breaks.csv"))),
    file = file.path(dir, "breaks.csv"), handler_index = 1, stream = "never"
  )
  qa_step("loaded back, the values are the ones written", values, as.data.frame(tables(loaded)[[1]])$NOTE)
})

test_that("OQ-EXPORT-090 | arrange_by sorts a factor column by its text, by all columns and by that one, ascending and descending | REQ-EXPORT-021", {
  # The levels run "low", "high": the order of the levels and of the text differ.
  frame <- data.frame(
    GRADE = factor(c("low", "high", "high"), levels = c("low", "high")),
    ID = c("c", "a", "b")
  )
  specs <- DTAColumnSpecCollection(columns = list(ID = DTAColumnSpec(id = "ID", type = "SAS Char", nullable = FALSE)))
  ds <- DTADataSetTabular(id = "fa", specs = specs, tables = list(t1 = frame))
  out <- file.path(qa_tempdir(), "factor.csv")
  written <- function(...) {
    write_table_to_file(ds, table = "t1", filename = out, sep = ",", overwrite = TRUE, quiet = TRUE, ...)
    readLines(out)
  }
  qa_step("by all columns", c("GRADE,ID", "high,a", "high,b", "low,c"), written())
  qa_step("by all columns, descending", c("GRADE,ID", "low,c", "high,b", "high,a"), written(arrange_desc = TRUE))
  # Rows of one grade keep their order.
  qa_step("by the factor", c("GRADE,ID", "high,a", "high,b", "low,c"), written(arrange_by = "GRADE"))
  qa_step(
    "by the factor, descending",
    c("GRADE,ID", "low,c", "high,a", "high,b"), written(arrange_by = "GRADE", arrange_desc = TRUE)
  )
  # Text by its bytes: a capital letter sorts before a small one.
  mixed <- DTADataSetTabular(id = "by", specs = specs, tables = list(t1 = data.frame(ID = c("b", "a", "B"))))
  write_table_to_file(mixed, table = "t1", filename = out, sep = ",", overwrite = TRUE, quiet = TRUE)
  qa_step("text is sorted by its bytes", c("ID", "B", "a", "b"), readLines(out))
})

test_that("OQ-EXPORT-091 | write_table_to_file refuses append = TRUE and leaves the file it names as it was | REQ-EXPORT-023", {
  dir <- qa_tempdir()
  out <- file.path(dir, "append.tsv")
  writeBin(charToRaw("EARLIER\n"), out)
  for (compression in c("none", "gzip")) {
    for (overwrite in c(TRUE, FALSE)) {
      condition <- tryCatch(
        write_table_to_file(
          et_dataset(),
          table = "t1", filename = out, compression = compression, overwrite = overwrite,
          append = TRUE, quiet = TRUE
        ),
        error = function(e) e
      )
      qa_check(
        sprintf("refused (compression %s, overwrite %s)", compression, overwrite),
        inherits(condition, "dta_append_unsupported")
      )
    }
  }
  qa_step("the file is unchanged", charToRaw("EARLIER\n"), readBin(out, "raw", 100))
  qa_step("and nothing is added beside it", "append.tsv", list.files(dir, all.files = TRUE, no.. = TRUE))
  write_table_to_file(et_dataset(), table = "t1", filename = out, append = FALSE, overwrite = TRUE, quiet = TRUE)
  qa_step("append = FALSE writes the table", c("ID\tAGE", "A01\t", "B02\t30", "C03\t25"), readLines(out))
})

test_that("OQ-EXPORT-092 | write_table_to_file of a lazily held table whose file is gone names the file in a typed error and writes nothing | REQ-EXPORT-053", {
  dir <- qa_tempdir()
  specs <- DTAColumnSpecCollection(columns = list(A = DTAColumnSpec(id = "A", type = "SAS Char", nullable = FALSE)))
  held <- function(dataset) DTADataSetTabular(id = "gone", specs = specs, tables = list(t1 = dataset))
  folders <- file.path(dir, c("local", "subtree"))
  for (folder in folders) {
    dir.create(folder)
    writeLines(c("A", "x"), file.path(folder, "data.csv"))
  }
  subtree <- arrow::SubTreeFileSystem$create(folders[[2]], arrow::LocalFileSystem$create())
  sets <- list(
    "on the local file system" = held(arrow::open_dataset(file.path(folders[[1]], "data.csv"), format = "csv")),
    "on a subtree of it" = held(arrow::open_dataset(subtree$path(""), format = "csv"))
  )
  # Arrow holds a file it has read for a while, which Windows will not delete.
  invisible(gc())
  unlink(file.path(folders, "data.csv"))
  qa_step("the files are gone", c(FALSE, FALSE), file.exists(file.path(folders, "data.csv")))
  out <- file.path(dir, "out.tsv")
  writeLines("OLD", out)
  for (where in names(sets)) {
    condition <- tryCatch(
      write_table_to_file(sets[[where]], table = "t1", filename = out, overwrite = TRUE, quiet = TRUE),
      error = function(e) e
    )
    qa_check(paste(where, "- a dta_file_not_found error"), inherits(condition, "dta_file_not_found"))
    qa_check(paste(where, "- that names the file"), grepl("data.csv", conditionMessage(condition), fixed = TRUE))
  }
  qa_step("the file it was to replace is unchanged", "OLD", readLines(out))
  qa_step("and nothing is added", c("local", "out.tsv", "subtree"), sort(list.files(dir), method = "radix"))
})

test_that("OQ-EXPORT-093 | write_table_to_file refuses a column that holds a list or a struct in a cell, and writes no file | REQ-EXPORT-054", {
  specs <- DTAColumnSpecCollection(columns = list(ID = DTAColumnSpec(id = "ID", type = "SAS Char", nullable = FALSE)))
  frame <- data.frame(ID = c("a", "b"))
  frame$PARTS <- list(1:2, 3L)
  ds <- DTADataSetTabular(id = "li", specs = specs, tables = list(t1 = arrow::as_arrow_table(frame)))
  dir <- qa_tempdir()
  out <- file.path(dir, "list.tsv")
  # A struct column too: the text inside it would be written without quotes.
  frame <- data.frame(ID = "a")
  frame$S <- data.frame(TXT = "x\ty")
  struct <- DTADataSetTabular(id = "st", specs = specs, tables = list(t1 = arrow::as_arrow_table(frame)))
  condition <- tryCatch(
    write_table_to_file(struct, table = "t1", filename = out, quote = TRUE, quiet = TRUE),
    error = function(e) e
  )
  qa_check("a struct column is refused", inherits(condition, "dta_list_column_unwritable"))
  for (arrange_by in list("all", "ID", NULL)) {
    condition <- tryCatch(
      write_table_to_file(ds, table = "t1", filename = out, arrange_by = arrange_by, quiet = TRUE),
      error = function(e) e
    )
    label <- if (is.null(arrange_by)) "no column" else arrange_by
    qa_check(paste("refused, arranged by", label), inherits(condition, "dta_list_column_unwritable"))
  }
  qa_step("no file is written", character(0), list.files(dir, all.files = TRUE, no.. = TRUE))
})

test_that("OQ-EXPORT-094 | write_table_to_file writes an hms value as a time of day | REQ-EXPORT-055", {
  # 100000 seconds are 27 hours, 46 minutes and 40 seconds. The value is made
  # without the hms package, which the package under test has to load itself.
  # Earlier tests of a run may have loaded it through haven, so the import that
  # loads it is checked as well.
  qa_check("DTAtools imports hms", "hms" %in% names(getNamespaceImports("DTAtools")))
  frame <- data.frame(T = structure(100000, class = c("hms", "difftime"), units = "secs"))
  specs <- DTAColumnSpecCollection(columns = list(T = DTAColumnSpec(id = "T", type = "SAS Time", nullable = FALSE)))
  ds <- DTADataSetTabular(id = "tm", specs = specs, tables = list(t1 = frame))
  out <- file.path(qa_tempdir(), "time.tsv")
  write_table_to_file(ds, table = "t1", filename = out, quiet = TRUE)
  qa_step("the time is written as hours, minutes and seconds", c("T", "27:46:40"), readLines(out))
})

# ---- write_columns_to_yaml() ------------------------------------------------

test_that("OQ-EXPORT-036 | write_columns_to_yaml round trips ids, types, lengths, nullability, values and patterns | REQ-EXPORT-027", {
  dir <- qa_tempdir()
  out <- file.path(dir, "specs.yaml")
  write_columns_to_yaml(et_yaml_specs(), out)
  back <- import_specs_from_yaml(out)

  qa_step("the same column identifiers come back, in order", c("CODE", "NOTE"), names(back@columns))
  qa_step(
    "CODE keeps its type, length, nullability and permitted values",
    list(type = "Char", length = 5, nullable = FALSE, values = c("007", "008", "Y", "N", "01")),
    list(
      type = back@columns$CODE@structure@type,
      length = as.numeric(back@columns$CODE@structure@length),
      nullable = back@columns$CODE@nullable,
      values = as.character(back@columns$CODE@values)
    )
  )
  qa_step(
    "NOTE keeps its type, nullability and pattern",
    list(type = "Char", nullable = TRUE, pattern = "^[A-Z]{3}$"),
    list(
      type = back@columns$NOTE@structure@type,
      nullable = back@columns$NOTE@nullable,
      pattern = back@columns$NOTE@pattern
    )
  )
})

test_that("OQ-EXPORT-037 | the yaml round trip preserves a leading-zero value such as \"007\" as text | REQ-EXPORT-027", {
  dir <- qa_tempdir()
  out <- file.path(dir, "specs.yaml")
  write_columns_to_yaml(et_yaml_specs(), out)
  values <- import_specs_from_yaml(out)@columns$CODE@values

  qa_step("the value is stored as text, not converted to a number", "character", class(values))
  qa_check("\"007\" survives the round trip with its leading zero intact", "007" %in% values)
})

# ---- write_columns_to_json() ------------------------------------------------

test_that("OQ-EXPORT-038 | write_columns_to_json writes the declared id, type, length, nullable and values | REQ-EXPORT-028", {
  dir <- qa_tempdir()
  out <- file.path(dir, "specs.json")
  write_columns_to_json(et_yaml_specs(), out)

  json <- jsonlite::fromJSON(out, simplifyVector = FALSE)
  code <- json$columns$CODE
  qa_step(
    "the CODE entry names its id, type, length, nullable and permitted values",
    list(id = "CODE", type = "SAS Char", length = 5, nullable = FALSE, values = c("007", "008", "Y", "N", "01")),
    list(
      id = code$id, type = code$type, length = as.numeric(code$length), nullable = isTRUE(code$nullable),
      values = vapply(code$values, identity, character(1))
    )
  )
})

test_that("OQ-EXPORT-039 | import_specs_from_json reads back the file write_columns_to_json wrote | REQ-EXPORT-029", {
  dir <- qa_tempdir()
  out <- file.path(dir, "specs.json")
  write_columns_to_json(et_yaml_specs(), out)

  back <- import_specs_from_json(out)

  # CODE leaves colclass, examples and pattern unset; NOTE leaves label,
  # description, colclass and values unset. Both must come back.
  qa_step("the same column identifiers come back, in order", c("CODE", "NOTE"), names(back@columns))
  qa_step(
    "CODE keeps its type, length, nullability and permitted values",
    list(type = "Char", length = 5, nullable = FALSE, values = c("007", "008", "Y", "N", "01")),
    list(
      type = back@columns$CODE@structure@type, length = as.numeric(back@columns$CODE@structure@length),
      nullable = back@columns$CODE@nullable, values = back@columns$CODE@values
    )
  )
  qa_step(
    "NOTE keeps its pattern and has no values",
    list(pattern = "^[A-Z]{3}$", values = NULL),
    list(pattern = back@columns$NOTE@pattern, values = back@columns$NOTE@values)
  )
  qa_step(
    "an unset optional property comes back as unset, not as an empty list",
    list(NULL, NULL, NULL),
    list(back@columns$CODE@colclass, back@columns$CODE@pattern, back@columns$NOTE@label)
  )
})

test_that("OQ-EXPORT-049 | a JSON round trip keeps a rule and an empty rules array | REQ-EXPORT-029 REQ-SPEC-015", {
  dir <- qa_tempdir()
  with_rule <- DTAColumnSpecCollection(
    columns = list(
      ID = DTAColumnSpec(id = "ID", type = "SAS Char", nullable = FALSE),
      VISIT = DTAColumnSpec(id = "VISIT", type = "SAS Char", nullable = FALSE)
    ),
    rules = list(DTARuleColUnique(id = "id_visit_unique", columns = c("ID", "VISIT")))
  )
  p1 <- file.path(dir, "with_rule.json")
  write_columns_to_json(with_rule, p1)
  back <- import_specs_from_json(p1)
  qa_step(
    "the rule survives with its id and its columns", list(1L, "id_visit_unique", c("ID", "VISIT")),
    list(length(back@rules), back@rules[[1]]@id, back@rules[[1]]@columns)
  )

  no_rules <- DTAColumnSpecCollection(columns = list(ID = DTAColumnSpec(id = "ID", type = "SAS Char")), rules = list())
  p2 <- file.path(dir, "no_rules.json")
  write_columns_to_json(no_rules, p2)
  qa_step("an empty rules array reads back as no rules", 0L, length(import_specs_from_json(p2)@rules))
})

# ---- the numbers of a specification are written as the author wrote them ----------------

test_that("OQ-EXPORT-082 | the writers and the JSON Schema keep up to 15 significant digits of a number | REQ-EXPORT-050", {
  # Each double is the quotient of two integers that are exactly representable,
  # which IEEE division rounds correctly: the nearest double to the decimal.
  nums <- list(
    list(text = "0.123456789012345", value = 123456789012345 / 1e15),
    list(text = "37.12345", value = 3712345 / 1e5),
    list(text = "0.123456", value = 123456 / 1e6),
    list(text = "1234567.89", value = 123456789 / 100)
  )
  specs <- DTAColumnSpecCollection(
    columns = list(V = DTAColumnSpec(id = "V", type = "SAS Num", nullable = TRUE, values = c(nums[[1]]$value, nums[[2]]$value))),
    rules = list(DTARuleColRange(id = "r", columns = "V", min = nums[[3]]$value, max = nums[[4]]$value))
  )
  tokens <- function(text) {
    text <- paste(text, collapse = "\n")
    regmatches(text, gregexpr("[0-9]+[.][0-9]+", text))[[1]]
  }
  # The text is read back with jsonlite, whose strtod misreads some texts next
  # to a power of two on Windows; the expected numbers are built by division, so
  # a misreading would show as a difference.
  exact <- function(token) as.double(jsonlite::parse_json(token))

  dir <- qa_tempdir()
  json <- file.path(dir, "numbers.json")
  yaml <- file.path(dir, "numbers.yaml")
  write_columns_to_json(specs, json)
  write_columns_to_yaml(specs, yaml)
  written <- list(
    "the JSON file" = tokens(readLines(json, warn = FALSE)),
    "the YAML file" = tokens(readLines(yaml, warn = FALSE)),
    "the JSON Schema" = tokens(as.character(as_json_schema(specs)))
  )

  for (what in names(written)) {
    # A rule is not part of the schema, which carries only the permitted values.
    for (n in if (what == "the JSON Schema") nums[1:2] else nums) {
      qa_check(sprintf("%s holds the text %s", what, n$text), n$text %in% written[[what]])
      qa_check(sprintf("%s: %s reads back bit for bit", what, n$text), identical(exact(n$text), n$value))
    }
  }

  back <- import_specs_from_json(json)
  qa_check(
    "a written JSON file imports with the same values and bounds",
    identical(back@columns$V@values, c(nums[[1]]$value, nums[[2]]$value)) &&
      identical(c(back@rules[[1]]@min, back@rules[[1]]@max), c(nums[[3]]$value, nums[[4]]$value))
  )
})

test_that("OQ-EXPORT-085 | write_table_to_file writes UTF-8 bytes also in a session whose locale is not UTF-8, writes the encoding it is asked for, writes a byte order mark once, and refuses what that cannot hold without touching the file it was to replace | REQ-EXPORT-020", {
  # Expected bytes are written by hand from the code points: e-acute is C3 A9,
  # Greek mu is CE BC, a-umlaut is C3 A4.
  frame <- data.frame(value = c("caf\u00e9", "\u03bc-test"), stringsAsFactors = FALSE)
  names(frame) <- "n\u00e4me"
  ds <- et_dataset(frame)
  out <- file.path(qa_tempdir(), "utf8.tsv")
  withr::with_locale(
    c(LC_CTYPE = "C"),
    write_table_to_file(ds, table = "t1", filename = out, sep = "\t", overwrite = TRUE, quiet = TRUE, arrange_by = NULL)
  )
  bytes <- readBin(out, "raw", 200L)
  bytes <- bytes[bytes != as.raw(0x0d)]
  qa_step(
    "the header and the two values are the UTF-8 bytes of what was written",
    c(
      charToRaw("n"), as.raw(c(0xc3, 0xa4)), charToRaw("me\ncaf"), as.raw(c(0xc3, 0xa9)), charToRaw("\n"),
      as.raw(c(0xce, 0xbc)), charToRaw("-test\n")
    ),
    bytes
  )

  # A named file encoding is honoured whatever the session's locale: latin1
  # holds the single byte E4 for a-umlaut, where UTF-8 holds C3 A4. Both are
  # written in this session and in the C locale, and none of them is the text
  # written as "<U+00E4>".
  umlaut <- et_dataset(data.frame(x = "\u00e4", stringsAsFactors = FALSE))
  bytes_in <- function(encoding, locale = NULL) {
    out <- file.path(qa_tempdir(), paste0(encoding, "-", length(locale), ".tsv"))
    write <- function() {
      write_table_to_file(
        umlaut,
        table = "t1", filename = out, sep = "\t", overwrite = TRUE, quiet = TRUE,
        arrange_by = NULL, fileEncoding = encoding
      )
    }
    if (is.null(locale)) write() else withr::with_locale(locale, write())
    bytes <- readBin(out, "raw", 20L)
    bytes[!bytes %in% as.raw(c(0x0a, 0x0d))]
  }
  for (locale in list(NULL, c(LC_CTYPE = "C"))) {
    where <- if (is.null(locale)) "in this session" else "in the C locale"
    qa_step(
      paste("latin1 is the single byte E4", where),
      c(charToRaw("x"), as.raw(0xe4)), bytes_in("latin1", locale)
    )
    qa_step(
      paste("UTF-8 is the two bytes C3 A4", where),
      c(charToRaw("x"), as.raw(c(0xc3, 0xa4))), bytes_in("UTF-8", locale)
    )
  }

  # Text the named encoding cannot hold (an emoji, in latin1) is refused, not
  # written as a placeholder, and the file is not left behind.
  refused <- file.path(qa_tempdir(), "refused.tsv")
  cond <- tryCatch(
    write_table_to_file(
      et_dataset(data.frame(x = "\U0001F600", stringsAsFactors = FALSE)),
      table = "t1", filename = refused, sep = "\t", overwrite = TRUE, quiet = TRUE,
      arrange_by = NULL, fileEncoding = "latin1"
    ),
    error = function(e) e
  )
  qa_check("text latin1 cannot hold aborts with class dta_encoding_unwritable", inherits(cond, "dta_encoding_unwritable"))
  qa_check("and no file is written", !file.exists(refused))

  # A wide encoding is an encoding like any other: UTF-16LE writes each
  # character as its code unit, low byte first (x is 0078, a-umlaut is 00E4),
  # and a line ends in CR LF on Windows, in LF elsewhere.
  wide <- file.path(qa_tempdir(), "wide.tsv")
  write_table_to_file(
    umlaut,
    table = "t1", filename = wide, sep = "\t", overwrite = TRUE, quiet = TRUE,
    arrange_by = NULL, fileEncoding = "UTF-16LE"
  )
  line_end <- if (.Platform$OS.type == "windows") c(0x0d, 0x0a) else 0x0a
  units <- c(0x78, line_end, 0xe4, line_end)
  qa_step(
    "UTF-16LE holds each character as two bytes, the low byte first",
    as.raw(as.vector(rbind(units %% 256, units %/% 256))), readBin(wide, "raw", 40L)
  )

  # A suffix that lets iconv() substitute or drop what the encoding cannot hold
  # would change the text without a word: it is refused.
  for (suffixed in c("latin1//TRANSLIT", "ASCII//IGNORE")) {
    suffixed_out <- file.path(qa_tempdir(), "suffixed.tsv")
    cond_suffix <- tryCatch(
      write_table_to_file(
        et_dataset(data.frame(x = "stra\u00dfe", stringsAsFactors = FALSE)),
        table = "t1", filename = suffixed_out, sep = "\t", overwrite = TRUE, quiet = TRUE,
        arrange_by = NULL, fileEncoding = suffixed
      ),
      error = function(e) e
    )
    qa_check(
      sprintf("the name '%s' aborts with class dta_encoding_unwritable", suffixed),
      inherits(cond_suffix, "dta_encoding_unwritable")
    )
    qa_check(sprintf("and no file is written for '%s'", suffixed), !file.exists(suffixed_out))
  }

  # A write that fails leaves the file it was to replace as it was, byte for
  # byte, and writes no other file: an emoji in latin1, a name with a suffix,
  # and a name the system does not know, each over an existing file.
  keep_dir <- file.path(qa_tempdir(), "keep")
  dir.create(keep_dir)
  keep <- file.path(keep_dir, "keep.tsv")
  writeBin(charToRaw("ORIGINAL"), keep)
  emoji <- et_dataset(data.frame(x = "\U0001F600", stringsAsFactors = FALSE))
  for (refused_name in c("latin1", "latin1//TRANSLIT", "no-such-encoding")) {
    cond_keep <- tryCatch(
      write_table_to_file(
        emoji,
        table = "t1", filename = keep, sep = "\t", overwrite = TRUE, quiet = TRUE,
        arrange_by = NULL, fileEncoding = refused_name
      ),
      error = function(e) e
    )
    qa_check(
      sprintf("writing as '%s' aborts with class dta_encoding_unwritable", refused_name),
      inherits(cond_keep, "dta_encoding_unwritable")
    )
    qa_step(
      sprintf("and the file it was to replace keeps its bytes after '%s'", refused_name),
      charToRaw("ORIGINAL"), readBin(keep, "raw", 100L)
    )
  }
  qa_step("and no other file was written beside it", "keep.tsv", list.files(keep_dir, all.files = TRUE, no.. = TRUE))

  # An encoding that writes a byte order mark ("UTF-16") writes it once, at the
  # very start, however long the file: past 4 MiB the text is converted in more
  # than one block. The platform decides whether, and in which byte order, it
  # writes a mark (glibc ff fe, others fe ff), so a mark is found by both
  # orders and the length is what the platform writes for one character plus
  # two bytes per UTF-16 code unit of the text. The text is ASCII, so no byte
  # of it is ff or fe.
  mark_bytes <- length(iconv("a", "UTF-8", "UTF-16", toRaw = TRUE)[[1L]]) - 2L
  eol_chars <- if (.Platform$OS.type == "windows") 2L else 1L
  n_rows <- 4400L
  # the header x and a line end, then n_rows lines of 1000 characters and a line end
  units <- (1L + eol_chars) + n_rows * (1000L + eol_chars)
  long_out <- file.path(qa_tempdir(), "long-utf16.tsv")
  write_table_to_file(
    et_dataset(data.frame(x = rep(strrep("a", 1000L), n_rows), stringsAsFactors = FALSE)),
    table = "t1", filename = long_out, sep = "\t", overwrite = TRUE, quiet = TRUE,
    arrange_by = NULL, fileEncoding = "UTF-16"
  )
  long_bytes <- readBin(long_out, "raw", file.size(long_out))
  qa_step(
    "a UTF-16 file longer than one block is the converted text and one mark long",
    mark_bytes + 2L * units, length(long_bytes)
  )
  qa_step(
    "it holds the mark once in the whole file, whichever byte order the platform writes",
    mark_bytes %/% 2L, sum(long_bytes == as.raw(0xff))
  )
  qa_step("and the other byte of the mark once", mark_bytes %/% 2L, sum(long_bytes == as.raw(0xfe)))
  qa_check(
    "and the mark is at the very start",
    mark_bytes == 0L ||
      identical(long_bytes[1:2], as.raw(c(0xff, 0xfe))) || identical(long_bytes[1:2], as.raw(c(0xfe, 0xff)))
  )
})
