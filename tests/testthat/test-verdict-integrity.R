# A recorded verdict is about the data and the specification it was reached
# over: check() must read what is delivered now, and what is reported must not
# outlive a change.

vi_specs <- function(..., rules = list()) {
  cols <- list(...)
  DTAColumnSpecCollection(
    columns = stats::setNames(cols, vapply(cols, function(s) s@id, character(1))),
    rules = rules
  )
}
vi_code <- function(values = c("a", "b")) vi_specs(DTAColumnSpec(id = "A", type = "SAS Char", values = values))
vi_dose <- function() {
  vi_specs(
    DTAColumnSpec(id = "DOSE", type = "SAS Num"),
    DTAColumnSpec(id = "WEIGHT", type = "SAS Num"),
    rules = list(DTARuleColRange(id = "dose_range", column = "DOSE", min = 0, max = 50))
  )
}
vi_streamed <- function(specs, lines, path) {
  writeLines(lines, path)
  ds <- DTADataSetTabular(id = "D", specs = specs, files = list(DTAFileCSV(filename = basename(path))))
  load_file(ds, file = path, handler_index = 1, stream = "always")
}
vi_query <- function(parquet) {
  table <- dplyr::filter(arrow::open_dataset(parquet), A == "a")
  DTADataSetTabular(id = "D", specs = vi_code(), tables = list(t = table))
}
vi_memory <- function(values, id = "D") {
  DTADataSetTabular(id = id, specs = vi_code(), tables = list(t = data.frame(A = values)))
}
vi_check <- function(x, ...) check(x, quiet = TRUE, persist = FALSE, ...)
# A union or a query over text is not judged; one whose file has another header
# by now fails its table and says which file.
vi_uncounted <- function(ds) expect_error(vi_check(ds), class = "dta_dataset_not_counted")
vi_dta <- function(...) DTA(metadata = DTAMetaData(title = "T"), datasets = list(...))
vi_reload <- function(x) {
  path <- withr::local_tempfile(fileext = ".rds")
  saveRDS(x, path)
  readRDS(path)
}

# ---- a streamed file replaced after load_file() ------------------------------

test_that("a streamed file replaced by one with swapped columns is checked under its own header", {
  path <- withr::local_tempfile(fileext = ".csv")
  ds <- vi_check(vi_streamed(vi_dose(), c("DOSE,WEIGHT", "10,80"), path))
  expect_true(validation_status(ds)$ok)

  # DOSE is now 80, above 50; read under the old header it would be 10.
  writeLines(c("WEIGHT,DOSE", "10,80"), path)
  ds <- vi_check(ds)
  expect_false(validation_status(ds)$ok)
  expect_identical(validation_status(ds)$n_rule_errors, 1L)
  expect_identical(messages(ds)$rule_id, "dose_range")

  # And the new state is on record: nothing changed, nothing is read again.
  expect_identical(attr(vi_check(ds), "last_validation_summary")$status, "skipped")
})

test_that("a streamed file replaced by one with a renamed column fails for the missing one", {
  path <- withr::local_tempfile(fileext = ".csv")
  ds <- vi_streamed(vi_dose(), c("DOSE,WEIGHT", "10,80"), path)
  writeLines(c("DOSE,MASS", "10,80"), path)
  msgs <- messages(vi_check(ds))
  expect_setequal(msgs$message, c(
    "must have required property 'WEIGHT'", "must NOT have additional property 'MASS'"
  ))
})

test_that("a replaced file that cannot be opened again fails its table and not the run", {
  path <- withr::local_tempfile(fileext = ".csv")
  ds <- vi_streamed(vi_dose(), c("DOSE,WEIGHT", "10,80"), path)
  writeLines(character(0), path)
  ds <- vi_check(ds)
  expect_false(validation_status(ds)$ok)
  expect_match(messages(ds)$message, "changed after it was loaded and cannot be opened again", fixed = TRUE)
})

test_that("a query over a streamed file is not judged, and fails its table once the header changed", {
  path <- withr::local_tempfile(fileext = ".csv")
  ds <- vi_streamed(vi_dose(), c("DOSE,WEIGHT", "10,80"), path)
  ds@tables[[1]] <- dplyr::select(ds@tables[[1]], DOSE, WEIGHT)
  vi_uncounted(ds)

  # Same header, other rows: still not judged.
  writeLines(c("DOSE,WEIGHT", "60,80"), path)
  vi_uncounted(ds)

  writeLines(c("WEIGHT,DOSE", "10,80"), path)
  ds <- vi_check(ds)
  expect_false(validation_status(ds)$ok)
  expect_match(messages(ds)$message, "changed after it was loaded; load it again", fixed = TRUE)
})

vi_union <- function(...) {
  DTADataSetTabular(id = "D", specs = vi_dose(), tables = list(u = arrow::open_dataset(list(...))))
}
vi_refused_union <- function(ds) {
  ds <- vi_check(ds)
  expect_false(validation_status(ds)$ok)
  expect_match(messages(ds)$message, "a[.]csv' changed after it was loaded; load it again")
}

test_that("a union of streamed files is not judged, and fails its table once a header changed", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "a.csv")
  a <- vi_streamed(vi_dose(), c("DOSE,WEIGHT", "10,80"), path)@tables[[1]]
  b <- vi_streamed(vi_dose(), c("DOSE,WEIGHT", "20,90"), file.path(dir, "b.csv"))@tables[[1]]
  ds <- vi_union(a, b)
  vi_uncounted(ds)
  query <- ds
  query@tables$u <- dplyr::select(ds@tables$u, DOSE, WEIGHT)
  vi_uncounted(query)

  # Same header, other rows: still not judged.
  writeLines(c("DOSE,WEIGHT", "60,80"), path)
  vi_uncounted(ds)

  # The DOSE of a.csv is 80 now; under the old names it would be 10.
  writeLines(c("WEIGHT,DOSE", "10,80"), path)
  vi_refused_union(ds)
  vi_refused_union(query)

  # Loading the file again says nothing of a union built before.
  vi_streamed(vi_dose(), c("WEIGHT,DOSE", "10,80"), path)
  vi_refused_union(ds)
  vi_refused_union(query)
})

test_that("a union built after check() opened a file again is refused when the old header returns", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "a.csv")
  b <- vi_streamed(vi_dose(), c("DOSE,WEIGHT", "20,90"), file.path(dir, "b.csv"))@tables[[1]]
  a <- vi_streamed(vi_dose(), c("DOSE,WEIGHT", "10,40"), path)
  writeLines(c("WEIGHT,DOSE", "80,10"), path)
  a <- vi_check(a)
  expect_true(validation_status(a)$ok)
  ds <- vi_union(a@tables[[1]], b)
  # DOSE is 80; under the names of the second header it would be 10.
  writeLines(c("DOSE,WEIGHT", "80,10"), path)
  vi_refused_union(ds)
})

test_that("a union keeps the settings its files were loaded with", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "a.csv")
  writeLines(c("DOSE,WEIGHT", "10,-9"), path)
  load <- function(...) {
    ds <- DTADataSetTabular(id = "D", specs = vi_dose(), files = list(DTAFileCSV(filename = "a.csv", ...)))
    load_file(ds, file = path, handler_index = 1, stream = "always")@tables[[1]]
  }
  b <- vi_streamed(vi_dose(), c("DOSE,WEIGHT", "20,90"), file.path(dir, "b.csv"))@tables[[1]]
  ds <- vi_union(load(missing_values = "-9"), b)
  vi_uncounted(ds)
  # Another load of the file with other settings, and a new time: the header is
  # the same under either, so the union is not taken for changed.
  load()
  Sys.setFileTime(path, Sys.time() + 60)
  vi_uncounted(ds)
})

test_that("a union is refused although the same file was also loaded without a header line", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "a.csv")
  # Arrow names the columns of a file without a header line f0 and f1, so here
  # both ways to open the file give the same names. Only one follows line 1.
  specs <- vi_specs(
    DTAColumnSpec(id = "f0", type = "SAS Num"), DTAColumnSpec(id = "f1", type = "SAS Num"),
    rules = list(DTARuleColRange(id = "range", column = "f0", min = 0, max = 50))
  )
  a <- vi_streamed(specs, c("f0,f1", "10,80"), path)@tables[[1]]
  b <- vi_streamed(specs, c("f0,f1", "20,90"), file.path(dir, "b.csv"))@tables[[1]]
  ds <- DTADataSetTabular(id = "D", specs = specs, tables = list(u = arrow::open_dataset(list(a, b))))
  plain <- DTADataSetTabular(id = "D", specs = specs, files = list(DTAFileCSV(filename = "a.csv", has_header = FALSE)))
  plain <- load_file(plain, file = path, handler_index = 1, stream = "always")@tables[[1]]
  expect_identical(names(plain), c("f0", "f1"))
  vi_uncounted(ds)
  # f0 is 80 now; under the old names it would be 10.
  writeLines(c("f1,f0", "10,80"), path)
  vi_refused_union(ds)
})

test_that("a union with a converted copy is refused once the header of the other file changed", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "a.csv")
  specs <- vi_specs(
    DTAColumnSpec(id = "DOSE", type = "SAS Num"), DTAColumnSpec(id = "WEIGHT", type = "SAS Num"),
    DTAColumnSpec(id = "SITE", type = "SAS Char", nullable = TRUE),
    rules = list(DTARuleColRange(id = "dose_range", column = "DOSE", min = 0, max = 50))
  )
  a <- vi_streamed(specs, c("DOSE,WEIGHT,SITE", "10,80,x"), path)@tables[[1]]
  latin1 <- file.path(dir, "b.csv")
  writeBin(c(charToRaw("DOSE,WEIGHT,SITE\n20,90,K"), as.raw(0xF6), charToRaw("ln\n")), latin1)
  b <- DTADataSetTabular(id = "D", specs = specs, files = list(DTAFileCSV(filename = "b.csv", encoding = "latin1")))
  b <- load_file(b, file = latin1, handler_index = 1, stream = "always")@tables[[1]]
  ds <- DTADataSetTabular(id = "D", specs = specs, tables = list(u = arrow::open_dataset(list(a, b))))
  vi_uncounted(ds)
  vi_streamed(specs, c("WEIGHT,DOSE,SITE", "10,80,x"), path)
  vi_refused_union(ds)
})

test_that("a union whose converted copy is gone names the delivered file and what helps", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "b.csv")
  specs <- vi_specs(DTAColumnSpec(id = "SITE", type = "SAS Char"))
  load <- function(city) {
    writeBin(c(charToRaw(paste0("SITE\n", city)), as.raw(0xF6), charToRaw("ln\n")), path)
    ds <- DTADataSetTabular(id = "D", specs = specs, files = list(DTAFileCSV(filename = "b.csv", encoding = "latin1")))
    load_file(ds, file = path, handler_index = 1, stream = "always")@tables[[1]]
  }
  other <- vi_streamed(specs, c("SITE", "Bonn"), file.path(dir, "a.csv"))@tables[[1]]
  union <- function(x) DTADataSetTabular(id = "D", specs = specs, tables = list(u = arrow::open_dataset(list(x, other))))
  old <- union(load("K"))
  vi_uncounted(old)
  # Longer, so the file is another one whatever the clock says.
  new <- union(load("Neu-K"))

  said <- messages(vi_check(old))$message
  expect_match(said, "the converted copy of file '.*/b[.]csv' it was built over is gone")
  expect_match(said, "load the file again.", fixed = TRUE)
  expect_no_match(said, "dta_transcode", fixed = TRUE)
  vi_uncounted(new)

  unlink(path)
  expect_match(messages(vi_check(old))$message, "file '.*/b[.]csv' not found")
})

test_that("a union with a file this package did not open is refused once a header changed", {
  dir <- withr::local_tempdir()
  a <- vi_streamed(vi_dose(), c("DOSE,WEIGHT", "10,80"), file.path(dir, "a.csv"))@tables[[1]]
  writeLines(c("DOSE,WEIGHT", "20,90"), file.path(dir, "b.csv"))
  b <- arrow::open_dataset(file.path(dir, "b.csv"), format = "csv", schema = a$schema, skip = 1)
  ds <- vi_union(a, b)
  vi_uncounted(ds)
  writeLines(c("WEIGHT,DOSE", "10,80"), file.path(dir, "a.csv"))
  vi_refused_union(ds)
})

# ---- a check of some datasets ------------------------------------------------

test_that("a check of one dataset does not pass over the recorded failure of another", {
  dta <- suppressWarnings(vi_check(vi_dta(D = vi_memory("a"), E = vi_memory("BAD", "E"))))
  said <- testthat::capture_messages(dta <- check(dta, datasets = "D", persist = FALSE))
  said <- cli::ansi_strip(paste(said, collapse = ""))

  expect_false(attr(dta, "last_validation_ok"))
  expect_match(said, "Validation FAILED: 1 table with validation errors", fixed = TRUE)
  expect_match(said, "Not checked in this run, counted with the failures on record: E.", fixed = TRUE)
  expect_no_match(said, "All datasets are valid", fixed = TRUE)
  # The summary stays about what this call checked.
  expect_identical(attr(dta, "last_validation_summary")$dataset, "D")

  # A failure that no longer applies is not a pass either.
  dta@datasets$E@specs <- vi_code("q")
  said <- testthat::capture_messages(dta <- check(dta, datasets = "D", persist = FALSE))
  expect_false(attr(dta, "last_validation_ok"))
  expect_match(
    cli::ansi_strip(paste(said, collapse = "")),
    "Validation INCOMPLETE: 1 other dataset changed after the last check",
    fixed = TRUE
  )

  dta@datasets$E <- vi_memory("b", "E")
  dta <- vi_check(dta, datasets = "E")
  expect_true(attr(dta, "last_validation_ok"))
})

test_that("import errors on record for another dataset fail the run", {
  # "abc" is no number: one import error.
  num <- vi_specs(DTAColumnSpec(id = "A", type = "SAS Num", nullable = TRUE))
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("A", "abc"), path)
  e <- DTADataSetTabular(id = "E", specs = num, files = list(DTAFileCSV(filename = basename(path))))
  e <- load_file(e, file = path, handler_index = 1)
  expect_identical(validation_status(vi_check(e))$n_import_errors, 1L)
  dta <- suppressWarnings(vi_check(vi_dta(D = vi_memory("a"), E = e)))
  expect_false(attr(vi_check(dta, datasets = "D"), "last_validation_ok"))
})

test_that("a check of one dataset does not say all are valid while another has no verdict", {
  dta <- vi_dta(D = vi_memory("a"), E = vi_memory("BAD", "E"))
  said <- testthat::capture_messages(dta <- check(dta, datasets = "D", persist = FALSE))
  expect_match(
    cli::ansi_strip(paste(said, collapse = "")),
    "Validation PASSED: All checked datasets are valid; 1 other dataset has no current verdict",
    fixed = TRUE
  )
  expect_true(attr(dta, "last_validation_ok"))
})

# ---- a table or specification changed after the check ------------------------

test_that("a changed table or specification makes the recorded verdict outdated everywhere it is reported", {
  ds <- DTADataSetTabular(
    id = "D", specs = vi_code(), tables = list(t = data.frame(A = "a"), u = data.frame(A = "b"))
  )
  dta <- vi_check(vi_dta(D = ds))
  expect_identical(results(dta)$status, c("validated", "validated"))

  table_changed <- dta
  table_changed@datasets$D@tables$t <- arrow::arrow_table(A = "ZZZ")
  status <- validation_status(table_changed@datasets$D)
  expect_identical(status$status, c("outdated", "validated"))
  expect_identical(status$ok, c(NA, TRUE))
  expect_identical(status$n_columnspec_errors, c(NA, 0L))
  # Counted as not validated, so no roll-up calls the dataset passed.
  expect_identical(results(table_changed)$n_not_validated, c(1L, 1L))
  expect_identical(results(table_changed)$n_valid, c(1L, 1L))

  specs_changed <- dta
  specs_changed@datasets$D@specs <- vi_code("q")
  expect_identical(results(specs_changed)$status, c("outdated", "outdated"))

  # Put back, the verdict is about the object again.
  specs_changed@datasets$D@specs <- vi_code()
  expect_identical(results(specs_changed)$status, c("validated", "validated"))
})

test_that("a changed label or description leaves the verdict and the skip in place", {
  ds <- vi_check(vi_streamed(vi_dose(), c("DOSE,WEIGHT", "10,80"), withr::local_tempfile(fileext = ".csv")))
  ds@specs@columns$DOSE@label <- "Dose (mg)"
  ds@specs@columns$DOSE@description <- "As given"
  ds@specs@rules[[1]]@description <- "At most 50 mg"
  expect_identical(validation_status(ds)$status, "validated")
  expect_identical(attr(vi_check(ds), "last_validation_summary")$status, "skipped")
  expect_identical(validation_status(vi_reload(ds))$status, "validated")

  # Everything a check reads does count.
  rule <- ds
  rule@specs@rules[[1]]@max <- 60
  nullable <- ds
  nullable@specs@columns$DOSE@nullable <- FALSE
  type <- ds
  type@specs@columns$WEIGHT@structure <- DTAColumnSpec(id = "WEIGHT", type = "SAS Char")@structure
  for (changed in list(rule, nullable, type)) {
    expect_identical(validation_status(changed)$status, "outdated")
  }
})

test_that("a table checked against no columns has no verdict once columns are declared", {
  ds <- DTADataSetTabular(
    id = "D", specs = DTAColumnSpecCollection(columns = list()), tables = list(t = data.frame(A = "a"))
  )
  ds <- vi_check(ds)
  expect_identical(validation_status(ds)$status, "unspecified")
  ds@specs <- vi_code()
  expect_identical(validation_status(ds)$status, "not_validated")
})

test_that("a lazy table without files is outdated once another one takes its place", {
  query <- function(value) dplyr::filter(arrow::arrow_table(A = value), !is.na(A))
  in_memory <- function(value) arrow::InMemoryDataset$create(data.frame(A = value))
  for (make in list(query, in_memory)) {
    ds <- DTADataSetTabular(id = "D", specs = vi_code(), tables = list(t = make("a")))
    ds <- vi_check(ds)
    expect_identical(validation_status(ds)$status, "validated")
    expect_identical(validation_status(vi_reload(ds))$status, "validated")
    other <- ds
    other@tables$t <- make("ZZZ")
    expect_identical(validation_status(other)$status, "outdated")
    # Restored, neither can be read; they are still two tables.
    restored <- vi_reload(list(ds, other@tables$t))
    restored[[1]]@tables$t <- restored[[2]]
    expect_identical(validation_status(restored[[1]])$status, "outdated")
  }

  # Another filter over the same file is another table.
  path <- withr::local_tempfile(fileext = ".parquet")
  arrow::write_parquet(data.frame(A = c("a", "ZZZ")), path)
  file <- arrow::open_dataset(path)
  ds <- DTADataSetTabular(id = "D", specs = vi_code(), tables = list(t = file))
  ds@tables[[1]] <- dplyr::filter(file, A == "a")
  ds <- vi_check(ds)
  expect_true(validation_status(ds)$ok)
  ds@tables[[1]] <- dplyr::filter(file, A == "ZZZ")
  expect_identical(validation_status(ds)$status, "outdated")
})

test_that("a file dataset lists what was never checked and what is gone", {
  dir <- withr::local_tempdir()
  pdf <- function(name) {
    path <- file.path(dir, name)
    writeLines("%PDF-1.4", path)
    path
  }
  entry <- function(pattern, ...) DTAFileAny(pattern, pattern = TRUE, ...)
  ds <- DTADataSetFile(id = "F", files = list(entry("^x.*pdf$", min_number_of_files = 1)))
  ds <- vi_check(load_file(ds, file = pdf("x1.pdf"), handler_index = 1))
  expect_identical(validation_status(ds)$status, "validated")

  added <- load_file(ds, file = pdf("x2.pdf"), handler_index = 1)
  expect_identical(validation_status(added)[, c("table", "status")], data.frame(
    table = c("x1.pdf", "x2.pdf"), status = c("validated", "not_validated")
  ))
  expect_identical(results(added)$n_not_validated, c(1L, 1L))
  # The other accessors take the names it lists; there is nothing to say yet.
  expect_identical(nrow(messages(added, tables = "x2.pdf")), 0L)
  expect_error(validation_errors(added, "x2.pdf"), "Run check() first", fixed = TRUE)
  expect_identical(validation_status(clear_validation(added, tables = "x2.pdf")), validation_status(added))

  # The same entries over another file.
  replaced <- ds
  replaced@file_paths <- file.path(dir, "x2.pdf")
  expect_identical(validation_status(replaced)$table, c("x1.pdf", "x2.pdf"))

  required <- ds
  required@files <- c(ds@files, list(entry("^y.*pdf$", min_number_of_files = 1)))
  expect_identical(validation_status(required)$status, c("validated", "not_validated"))
  more <- ds
  more@files <- list(entry("^x.*pdf$", min_number_of_files = 2))
  expect_identical(validation_status(more)$status, c("validated", "not_validated"))
  for (changed in list(added, required, more)) {
    expect_false(anyNA(validation_status(vi_check(changed))$ok))
  }

  gone <- ds
  gone@file_paths <- character(0)
  gone@file_handlers <- integer(0)
  expect_identical(validation_status(gone)$status, c("outdated", "not_validated"))
})

test_that("the report marks a delivered file that was replaced after the check", {
  path <- withr::local_tempfile(fileext = ".pdf")
  other <- withr::local_tempfile(fileext = ".pdf")
  writeLines("%PDF-1.4", path)
  writeLines("%PDF-1.4", other)
  size <- as.character(file.size(other))
  dta <- vi_check(vi_dta(F = DTADataSetFile(id = "F", paths = c(path, other))))
  writeLines("%PDF-1.4 replaced", path)
  expect_identical(.report_inputs_df(dta)$`Size (bytes)`, c("changed since validation", size))
})

test_that("the report shows an outdated target as pending and says why", {
  dta <- vi_check(vi_dta(D = vi_memory("a")))
  render <- function(x) {
    out <- withr::local_tempfile(fileext = ".html")
    write_validation_report(x, out, quiet = TRUE)
    xml2::read_html(out)
  }
  note <- "//p[@class='report-outdated']"
  expect_length(xml2::xml_find_all(render(dta), note), 0)

  dta@datasets$D@tables$t <- arrow::arrow_table(A = "ZZZ")
  doc <- render(dta)
  row <- xml2::xml_find_first(doc, "//table[contains(@class,'report-summary-table')]//tr[@data-dataset='D']")
  expect_identical(xml2::xml_attr(row, "data-status"), "pending")
  expect_match(xml2::xml_text(row), "Outdated", fixed = TRUE)
  expect_match(xml2::xml_text(xml2::xml_find_first(doc, note)), "1 target changed after the check", fixed = TRUE)
  expect_identical(.report_inputs_df(dta)$`Size (bytes)`, "changed since validation")
})

test_that("a streamed table, a query and a file dataset are outdated once their file changes", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "s.csv")
  ds <- vi_check(vi_streamed(vi_code(), c("A", "a"), path))
  parquet <- file.path(dir, "q.parquet")
  arrow::write_parquet(data.frame(A = "a"), parquet)
  query <- vi_check(vi_query(parquet))
  pdf <- file.path(dir, "p.pdf")
  writeLines("%PDF-1.4", pdf)
  files <- vi_check(DTADataSetFile(id = "F", files = list(DTAFileAny("p.pdf")), paths = pdf))
  status <- function() {
    vapply(list(ds, query, files), function(x) validation_status(x)$status, character(1))
  }
  expect_identical(status(), rep("validated", 3))

  writeLines(c("A", "ZZZ"), path)
  arrow::write_parquet(data.frame(A = c("a", "ZZZ", "ZZZ")), parquet)
  writeLines("%PDF-1.4 replaced", pdf)
  expect_identical(status(), rep("outdated", 3))
})

# ---- an optional entry with nothing delivered --------------------------------

test_that("a dataset of optional entries with nothing delivered does not hold the run open", {
  file_ds <- function(...) DTADataSetFile(id = "F", files = list(DTAFileAny("^x.*pdf$", pattern = TRUE, ...)))
  table_ds <- function(...) {
    DTADataSetTabular(id = "F", specs = vi_code(), files = list(DTAFileCSV("^x.*csv$", pattern = TRUE, ...)))
  }
  for (make in list(file_ds, table_ds)) {
    said <- testthat::capture_messages(
      dta <- suppressWarnings(check(vi_dta(D = vi_memory("a"), F = make(min_number_of_files = 0)), persist = FALSE))
    )
    expect_true(attr(dta, "last_validation_ok"))
    expect_identical(attr(dta, "last_validation_summary")$n_undelivered, c(0L, 0L))
    expect_match(
      cli::ansi_strip(paste(said, collapse = "")),
      "Validation PASSED: All datasets are valid; 1 dataset with nothing delivered, which is optional",
      fixed = TRUE
    )
    # Without a minimum nothing says that the files are optional.
    dta <- suppressWarnings(vi_check(vi_dta(D = vi_memory("a"), F = make())))
    expect_false(attr(dta, "last_validation_ok"))
  }
})

# ---- an object restored with readRDS() ---------------------------------------

test_that("a restored streamed dataset keeps its status and check() says to load it again", {
  path <- withr::local_tempfile(fileext = ".csv")
  ds <- vi_check(vi_streamed(vi_code(), c("A", "a"), path))
  parquet <- withr::local_tempfile(fileext = ".parquet")
  arrow::write_parquet(data.frame(A = "a"), parquet)
  query <- vi_check(vi_query(parquet))

  files <- c(path, parquet)
  for (i in 1:2) {
    restored <- vi_reload(list(ds, query)[[i]])
    expect_identical(results(restored)$status, "validated")
    expect_error(vi_check(restored), class = "dta_table_detached")
    out <- withr::local_tempfile(fileext = ".html")
    write_validation_report(vi_dta(D = restored), out, quiet = TRUE)
    inputs <- .report_inputs_df(vi_dta(D = restored))
    expect_identical(inputs$`Size (bytes)`, as.character(file.size(files[[i]])))
  }

  # One wrong value: inspect() would read its row, from the file or in memory.
  wrong <- vi_check(vi_streamed(vi_code(), c("A", "ZZZ"), withr::local_tempfile(fileext = ".csv")))
  expect_error(inspect(vi_reload(wrong), id = 1), class = "dta_table_detached")
  expect_error(inspect(vi_reload(vi_check(vi_memory("ZZZ"))), id = 1), class = "dta_table_detached")

  restored <- vi_reload(ds)
  expect_error(
    write_table_to_file(restored, table = names(tables(restored)), filename = withr::local_tempfile(), quiet = TRUE),
    class = "dta_table_detached"
  )
  writeLines(c("A", "ZZZ"), path)
  expect_identical(results(restored)$status, "outdated")
})

# An installation that keeps the source references, as CI makes one, let every
# environment built with the package be saved with a dataset: asking a restored
# one for its status doubled the next file.
test_that("nothing the session remembers is saved with a dataset", {
  ns <- asNamespace("DTAtools")
  plain <- Filter(function(name) {
    env <- get(name, ns)
    is.environment(env) && !isNamespace(env) && identical(parent.env(env), emptyenv())
  }, ls(ns, all.names = TRUE))
  expect_setequal(plain, dta_session_records)

  ds <- vi_check(vi_streamed(vi_code(), c("A", "a"), withr::local_tempfile(fileext = ".csv")))
  validation_status(vi_reload(ds))
  saved <- character()
  serialize(ds, NULL, refhook = function(env) {
    saved <<- c(saved, Filter(function(name) identical(env, get(name, ns)), dta_session_records))
    NULL
  })
  expect_identical(saved, character())
})

test_that("a dataset does not grow by being saved and restored", {
  ds <- vi_check(vi_streamed(vi_code(), c("A", "a"), withr::local_tempfile(fileext = ".csv")))
  size <- function(x) length(serialize(x, NULL))
  validation_status(ds)
  before <- size(ds)
  for (i in 1:3) {
    expect_identical(validation_status(vi_reload(ds))$status, "validated")
  }
  # `ds` is the same object throughout, so what it takes to save it is too; a
  # tenth is left for what R itself loads on first use. It was eight times.
  expect_lt(size(ds), 1.1 * before)
})

test_that("a restored table in memory is skipped while unchanged and refused when it must be read", {
  ds <- vi_reload(vi_check(vi_memory("a")))
  again <- vi_check(ds)
  expect_identical(attr(again, "last_validation_summary")$status, "skipped")
  expect_error(vi_check(ds, force = TRUE), class = "dta_table_detached")
  ds@specs <- vi_code("q")
  expect_error(vi_check(ds), class = "dta_table_detached")
})

# ---- a larger max_errors -----------------------------------------------------

test_that("a larger max_errors reads an unchanged table again only where detail was cut", {
  detail <- function(x) nrow(validation_errors(x, 1)$columnspec_errors$full_error)
  call_status <- function(x) attr(x, "last_validation_summary")$status

  # Eight values, none of them permitted: eight errors.
  ds <- vi_check(vi_memory(rep("X", 8)), max_errors = 3)
  expect_identical(detail(ds), 3L)
  expect_identical(call_status(vi_check(ds, max_errors = 3)), "skipped")
  expect_identical(call_status(vi_check(ds, max_errors = 2)), "skipped")

  for (cap in list(Inf, NULL, 8)) {
    more <- vi_check(ds, max_errors = cap)
    expect_identical(call_status(more), "validated")
    expect_identical(detail(more), 8L)
    expect_identical(call_status(vi_check(more, max_errors = Inf)), "skipped")
  }

  # Three errors under a cap of three: nothing was cut.
  whole <- vi_check(vi_memory(rep("X", 3)), max_errors = 3)
  expect_identical(call_status(vi_check(whole, max_errors = Inf)), "skipped")
})

test_that("a larger max_errors also brings back import errors that were cut", {
  # Five values that are no numbers: five import errors, no column finding.
  num <- vi_specs(DTAColumnSpec(id = "A", type = "SAS Num", nullable = TRUE))
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("A", rep("abc", 5)), path)
  ds <- DTADataSetTabular(id = "D", specs = num, files = list(DTAFileCSV(filename = basename(path))))
  ds <- vi_check(load_file(ds, file = path, handler_index = 1, stream = "never"), max_errors = 2)
  expect_identical(validation_status(ds)$n_import_errors, 5L)
  expect_identical(validation_status(ds)$n_columnspec_errors, 0L)
  expect_identical(nrow(validation_errors(ds, 1)$import_errors), 2L)
  ds <- vi_check(ds, max_errors = 10)
  expect_identical(nrow(validation_errors(ds, 1)$import_errors), 5L)
})

# ---- whatever happens to a delivery, its old pass is gone ---------------------

# Two streamed tables, one of which is changed: that one must not pass, the
# other is judged as before. Read through a converted copy (latin1) or not.
test_that("a delivery changed after load_file() never keeps its pass, and takes no other table with it", {
  delivered <- c("DOSE,WEIGHT", "10,80", "20,90")
  rewrite <- function(...) {
    lines <- c(...)
    function(path) writeLines(lines, path)
  }
  cut_short <- function(path) writeBin(utils::head(readBin(path, "raw", file.size(path)), -6), path)
  # What happens to the file, and what its failed table says; NULL where the
  # file can still be read, so that what it holds now is judged.
  changes <- list(
    "shortened, DOSE now 60" = list(to = rewrite("DOSE,WEIGHT", "60,80"), says = NULL),
    "columns swapped" = list(to = rewrite("WEIGHT,DOSE", "10,80"), says = NULL),
    "a quote never closed" = list(to = rewrite("DOSE,WEIGHT", "10,\"80"), says = "cannot be opened again"),
    "deleted" = list(to = unlink, says = "not found"),
    "a gzip stream cut short" = list(to = cut_short, says = "cannot be opened again", gz = ".gz")
  )
  for (encoding in c("UTF-8", "latin1")) {
    for (change in names(changes)) {
      case <- paste(encoding, change)
      says <- changes[[change]]$says
      dir <- withr::local_tempdir()
      load <- function(name) {
        path <- file.path(dir, name)
        con <- if (endsWith(name, ".gz")) gzfile(path) else file(path)
        writeLines(delivered, con)
        close(con)
        handler <- DTAFileCSV(filename = name, encoding = encoding)
        ds <- DTADataSetTabular(id = "D", specs = vi_dose(), files = list(handler))
        load_file(ds, file = path, handler_index = 1, stream = "always")@tables[[1]]
      }
      a <- paste0("a.csv", changes[[change]]$gz)
      parts <- list(a = load(a), b = load("b.csv"))
      ds <- vi_check(DTADataSetTabular(id = "D", specs = vi_dose(), tables = parts))
      expect_true(all(validation_status(ds)$ok), label = case)
      restored <- vi_reload(ds)
      union <- vi_union(parts$a, parts$b)

      changes[[change]]$to(file.path(dir, a))
      expect_identical(validation_status(ds)$status, c("outdated", "validated"), label = case)
      ds <- vi_check(ds)
      expect_identical(validation_status(ds)$ok, c(FALSE, TRUE), label = case)
      said <- messages(ds)$message
      if (is.null(says)) {
        expect_identical(messages(ds)$rule_id, "dose_range", label = case)
      } else {
        expect_match(said, says, fixed = TRUE, label = case)
        expect_match(said, a, fixed = TRUE, label = case)
        expect_no_match(said, "dta_transcode", label = case)
      }

      # Restored, the tables cannot be read: refused, or failed; never passed.
      expect_identical(validation_status(restored)$status, c("outdated", "validated"), label = case)
      again <- tryCatch(
        validation_status(vi_check(restored))$ok[[1]],
        dta_table_detached = function(e) "detached"
      )
      expect_true(identical(again, "detached") || isFALSE(again), label = case)

      # A union over the same files fails its table and names the delivery,
      # except that a UTF-8 one under an unchanged header is only refused, as an
      # unchanged one is. Opening `a` again above replaced the converted copy of
      # a latin1 file wherever it could still be converted.
      if (encoding == "UTF-8" && change == "shortened, DOSE now 60") {
        vi_uncounted(union)
      } else {
        judged <- vi_check(union)
        expect_false(validation_status(judged)$ok, label = case)
        said <- messages(judged)$message
        expect_match(said, a, fixed = TRUE, label = case)
        expect_match(said,
          if (change == "deleted") {
            "not found"
          } else if (encoding == "latin1" && !endsWith(a, ".gz")) {
            "converted copy"
          } else {
            "changed after it was loaded"
          },
          fixed = TRUE, label = case
        )
      }
    }
  }
})

test_that("a streamed matrix delivered again fails its table or is judged on what it holds now", {
  spec <- dta_dataset_from_list(list(
    id = "m", type = "matrix",
    files = list(filename = "m.csv", type = "csv"),
    row_labels = list(list(id = "ID", type = "SAS Char", header = "")),
    matrix = list(cells = list(type = "SAS Int", nullable = FALSE))
  ))
  csv <- file.path(withr::local_tempdir(), "m.csv")
  again <- list(
    other_column = c(",S1,S3", "r1,1,2"),
    a_column_less = c(",S1", "r1,1"),
    emptied = character(0),
    empty_cell = c(",S1,S2", "r1,1,")
  )
  for (lines in again) {
    writeLines(c(",S1,S2", "r1,1,2"), csv)
    ds <- vi_check(load_file(spec, csv, stream = "always", name = "tbl"))
    expect_true(validation_status(ds)$ok)
    writeLines(lines, csv)
    ds <- vi_check(ds)
    expect_false(validation_status(ds)$ok)
  }
})

vi_matrix <- function(encoding = "UTF-8") {
  spec <- dta_dataset_from_list(list(
    id = "m", type = "matrix",
    files = list(filename = "m.csv", type = "csv"),
    row_labels = list(list(id = "ID", type = "SAS Char", header = "")),
    matrix = list(cells = list(type = "SAS Int", nullable = FALSE))
  ))
  spec@files <- list(DTAFileCSV(filename = "m.csv", encoding = encoding))
  spec
}

test_that("a matrix table held by a plain dataset, or queried, fails once its labels moved", {
  held <- function(table) {
    DTADataSetTabular(
      id = "p",
      specs = vi_specs(
        DTAColumnSpec(id = "ID", type = "SAS Char"),
        DTAColumnSpec(id = "S1", type = "SAS Int"),
        DTAColumnSpec(id = "S2", type = "SAS Int")
      ),
      tables = list(t = table)
    )
  }
  csv <- file.path(withr::local_tempdir(), "m.csv")
  for (take in list(identity, function(table) dplyr::filter(table, ID != "zz"))) {
    writeLines(c(",S1,S2", "r1,1,2"), csv)
    ds <- held(take(load_file(vi_matrix(), csv, stream = "always", name = "tbl")@tables[[1]]))
    writeLines(c(",S2,S1", "r1,1,2"), csv)
    ds <- vi_check(ds)
    expect_false(validation_status(ds)$ok)
    expect_match(messages(ds)$message, "m[.]csv' changed after it was loaded; load it again")
  }
})

test_that("a converted delivery that cannot be opened again is named, not its copy", {
  # A field too many, which arrow finds while opening the converted copy, and a
  # quote never closed, which is refused before it. Both fail after the
  # conversion, so the copy the table was opened on is gone by then.
  damaged <- list("r1,1,2,3", c("r1,1,2", "\"q,1,2"))
  for (rows in damaged) {
    csv <- file.path(withr::local_tempdir(), "m.csv")
    writeLines(c(",S1,S2", "r1,1,2"), csv)
    ds <- load_file(vi_matrix("latin1"), csv, stream = "always", name = "tbl")
    writeLines(c(",S1,S2", rows), csv)
    ds <- vi_check(ds)
    expect_false(validation_status(ds)$ok)
    expect_match(messages(ds)$message, "cannot be opened again")
    expect_match(messages(ds)$message, "m.csv", fixed = TRUE)
    expect_no_match(messages(ds)$message, "dta_transcode")
  }
})

test_that("a cell past 2^53 gets one verdict in memory, streamed and after a reopen", {
  # 2^60 and the next double up, as a CSV file holds them; 2^60 is permitted.
  cells <- c("1152921504606846976", "1152921504606847232")
  specs <- vi_specs(DTAColumnSpec(id = "V", type = "SAS Num", values = 2^60))
  errors <- function(ds) as.numeric(validation_status(ds)$n_columnspec_errors)
  for (encoding in c("UTF-8", "latin1")) {
    path <- file.path(withr::local_tempdir(), "d.csv")
    load <- function(cell, stream) {
      writeLines(c("V", cell), path)
      handler <- DTAFileCSV(filename = "d.csv", encoding = encoding)
      ds <- DTADataSetTabular(id = "d", specs = specs, files = list(handler))
      vi_check(load_file(ds, file = path, handler_index = 1, stream = stream))
    }
    for (i in seq_along(cells)) {
      case <- paste(encoding, cells[[i]])
      expect_identical(errors(load(cells[[i]], "never")), i - 1, label = case)
      expect_identical(errors(load(cells[[i]], "always")), i - 1, label = case)
      # Loaded with the other cell and delivered again with this one.
      ds <- load(cells[[3 - i]], "always")
      writeLines(c("V", cells[[i]]), path)
      expect_identical(errors(vi_check(ds)), i - 1, label = case)
    }
  }
})
