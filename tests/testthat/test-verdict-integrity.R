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
vi_memory <- function(values, id = "D") {
  DTADataSetTabular(id = id, specs = vi_code(), tables = list(t = data.frame(A = values)))
}
vi_check <- function(x, ...) check(x, quiet = TRUE, persist = FALSE, ...)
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

test_that("a query over a streamed file whose header changed is refused, not read under the old names", {
  path <- withr::local_tempfile(fileext = ".csv")
  ds <- vi_streamed(vi_dose(), c("DOSE,WEIGHT", "10,80"), path)
  ds@tables[[1]] <- dplyr::select(ds@tables[[1]], DOSE, WEIGHT)
  expect_true(validation_status(vi_check(ds))$ok)

  # Same header, other rows: the query reads them.
  writeLines(c("DOSE,WEIGHT", "60,80"), path)
  expect_identical(validation_status(vi_check(ds))$n_rule_errors, 1L)

  writeLines(c("WEIGHT,DOSE", "10,80"), path)
  ds <- vi_check(ds)
  expect_false(validation_status(ds)$ok)
  expect_match(messages(ds)$message, "load it again and build the query or union again", fixed = TRUE)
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

  dta@datasets$E <- vi_memory("b", "E")
  dta <- vi_check(dta, datasets = "E")
  expect_true(attr(dta, "last_validation_ok"))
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
  query <- ds
  query@tables[[1]] <- dplyr::filter(query@tables[[1]], A == "a")
  query <- vi_check(query)
  pdf <- file.path(dir, "p.pdf")
  writeLines("%PDF-1.4", pdf)
  files <- vi_check(DTADataSetFile(id = "F", files = list(DTAFileAny("p.pdf")), paths = pdf))
  status <- function() {
    vapply(list(ds, query, files), function(x) validation_status(x)$status, character(1))
  }
  expect_identical(status(), rep("validated", 3))

  writeLines(c("A", "ZZZ"), path)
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
  query <- ds
  query@tables[[1]] <- dplyr::filter(query@tables[[1]], A == "a")
  query <- vi_check(query)

  for (restored in list(vi_reload(ds), vi_reload(query))) {
    expect_identical(results(restored)$status, "validated")
    expect_error(vi_check(restored), class = "dta_table_detached")
    out <- withr::local_tempfile(fileext = ".html")
    write_validation_report(vi_dta(D = restored), out, quiet = TRUE)
    inputs <- .report_inputs_df(vi_dta(D = restored))
    expect_identical(inputs$`Size (bytes)`, as.character(file.size(path)))
  }

  restored <- vi_reload(ds)
  expect_error(
    write_table_to_file(restored, table = names(tables(restored)), filename = withr::local_tempfile(), quiet = TRUE),
    class = "dta_table_detached"
  )
  writeLines(c("A", "ZZZ"), path)
  expect_identical(results(restored)$status, "outdated")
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
