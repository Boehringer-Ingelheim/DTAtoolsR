# What a recorded verdict may still be used for. REQ-VAL-018, REQ-VAL-043 ..
# REQ-VAL-045.
#
# One column A that permits "a" and "b". The expected verdicts follow from
# that sentence and from what is changed after the check.

vv_specs <- function(values = c("a", "b")) {
  DTAColumnSpecCollection(columns = list(A = DTAColumnSpec(id = "A", type = "SAS Char", values = values)))
}
vv_table <- function(id, values) {
  DTADataSetTabular(id = id, specs = vv_specs(), tables = list(t = data.frame(A = values)))
}
vv_dta <- function(...) DTA(datasets = list(...), metadata = create_example_DTAMetaData())
# check() with the console captured: the object and the lines, without colour.
vv_said <- function(...) {
  lines <- character(0)
  out <- withCallingHandlers(
    suppressWarnings(check(..., persist = FALSE)),
    message = function(m) {
      lines <<- c(lines, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  list(dta = out, text = cli::ansi_strip(paste(lines, collapse = "")))
}

test_that("OQ-VAL-065 | a verdict is outdated, without a result or counts, once the table, the file or the specification changed, and the report says so | REQ-VAL-043 REQ-REPORT-002 REQ-REPORT-015", {
  dir <- qa_tempdir()
  dta <- check(vv_dta(d = vv_table("d", "a")), persist = FALSE, quiet = TRUE)
  qa_step("as checked, the status is validated", "validated", results(dta)$status)

  changed <- dta
  changed@datasets$d@tables$t <- arrow::arrow_table(A = "ZZZ")
  status <- validation_status(changed@datasets$d)
  qa_step("with another table the status is outdated", "outdated", status$status)
  qa_step("it has no verdict", NA, status$ok)
  qa_step("and no error count", NA_integer_, status$n_columnspec_errors)
  qa_step("results() counts it as not validated", 1L, as.integer(results(changed)$n_not_validated))
  qa_step("and as not valid", 0L, as.integer(results(changed)$n_valid))

  out <- file.path(dir, "report.html")
  write_validation_report(changed, out, quiet = TRUE)
  qa_step(
    "the report counts no pass and one pending target",
    c(pass = 0L, fail = 0L, pending = 1L), qa_html_report(out)$counts[c("pass", "fail", "pending")]
  )
  text <- xml2::xml_text(xml2::read_html(out))
  qa_check("it says that the verdict no longer applies", grepl("The recorded verdict no longer applies", text, fixed = TRUE))
  qa_check("and that the input changed", grepl("changed since validation", text, fixed = TRUE))

  respecified <- dta
  respecified@datasets$d@specs <- vv_specs("q")
  qa_step("with another specification the status is outdated", "outdated", results(respecified)$status)
  respecified@datasets$d@specs <- vv_specs()
  qa_step("with the first one again it is validated", "validated", results(respecified)$status)

  file <- file.path(dir, "protocol.pdf")
  writeLines("%PDF-1.4", file)
  files <- DTADataSetFile(id = "f", files = list(DTAFileAny("protocol.pdf")), paths = file)
  files <- check(files, persist = FALSE, quiet = TRUE)
  qa_step("a delivered file is validated", "validated", validation_status(files)$status)
  writeLines("%PDF-1.4 another", file)
  qa_step("and outdated once it was replaced", "outdated", validation_status(files)$status)
  files <- check(files, persist = FALSE, quiet = TRUE)
  files@files <- c(files@files, list(DTAFileAny("consent.pdf")))
  qa_step(
    "an entry required since is listed as not validated",
    c("validated", "not_validated"), validation_status(files)$status
  )

  # Two queries with nothing on disk behind them.
  query <- function(value) dplyr::filter(arrow::arrow_table(A = value), !is.na(A))
  lazy <- DTADataSetTabular(id = "q", specs = vv_specs(), tables = list(t = query("a")))
  lazy <- check(lazy, persist = FALSE, quiet = TRUE)
  qa_step("a checked query is validated", "validated", validation_status(lazy)$status)
  lazy@tables$t <- query("ZZZ")
  qa_step("and outdated once another one takes its place", "outdated", validation_status(lazy)$status)

  labelled <- dta
  labelled@datasets$d@specs@columns$A@label <- "Another label"
  qa_step("a changed label leaves the verdict in place", "validated", results(labelled)$status)
})

test_that("OQ-VAL-066 | a check of one dataset does not pass over another one's recorded failure, nor call all datasets valid while one has no verdict | REQ-VAL-044", {
  # d holds a permitted value, e one that is not.
  dta <- vv_dta(d = vv_table("d", "a"), e = vv_table("e", "ZZZ"))

  first <- vv_said(dta, datasets = "d")
  qa_check(
    "with e never checked, the console speaks of the checked datasets and counts the other",
    grepl("All checked datasets are valid; 1 other dataset has no current verdict", first$text, fixed = TRUE)
  )

  dta <- vv_said(dta)$dta
  again <- vv_said(dta, datasets = "d")
  qa_step("with e on record as failed, the run is not valid", FALSE, attr(again$dta, "last_validation_ok"))
  qa_check("the console does not say that it passed", !grepl("PASSED", again$text, fixed = TRUE))
  qa_check("and names e", grepl("counted with the failures on record: e.", again$text, fixed = TRUE))

  stale <- again$dta
  stale@datasets$e@specs <- vv_specs("q")
  stale <- vv_said(stale, datasets = "d")
  qa_step("with the verdict of e outdated, the run is not valid either", FALSE, attr(stale$dta, "last_validation_ok"))
  qa_check("but incomplete", grepl("Validation INCOMPLETE", stale$text, fixed = TRUE))

  again$dta@datasets$e <- vv_table("e", "b")
  fixed <- vv_said(again$dta, datasets = "e")
  qa_step("with e corrected and checked the run is valid", TRUE, attr(fixed$dta, "last_validation_ok"))
})

test_that("OQ-VAL-067 | a tabular dataset with nothing delivered leaves the run incomplete unless every file entry is optional, and a required file that is missing fails it | REQ-VAL-045 REQ-FILE-031", {
  run <- function(ds) vv_said(vv_dta(d = vv_table("d", "a"), f = ds))
  tabular <- function(...) {
    DTADataSetTabular(id = "f", specs = vv_specs(), files = list(DTAFileCSV(filename = "^x.*[.]csv$", pattern = TRUE, ...)))
  }
  files <- function(...) {
    DTADataSetFile(id = "f", files = list(DTAFileAny(filename = "^x.*[.]pdf$", pattern = TRUE, ...)))
  }
  for (kind in c("tabular", "file")) {
    make <- if (kind == "tabular") tabular else files
    optional <- run(make(min_number_of_files = 0))
    qa_step(paste0(kind, " dataset, optional entry, nothing delivered: the run is valid"), TRUE, attr(optional$dta, "last_validation_ok"))
    qa_step(
      "no dataset counts as undelivered", c(0L, 0L),
      as.integer(attr(optional$dta, "last_validation_summary")$n_undelivered)
    )
    qa_check(
      "the console says that nothing was delivered",
      grepl("1 dataset with nothing delivered, which is optional", optional$text, fixed = TRUE)
    )
  }

  # A tabular dataset has no target for a table that is not there.
  open <- run(tabular())
  qa_step("tabular dataset, no minimum: the run is not valid", FALSE, attr(open$dta, "last_validation_ok"))
  qa_check("it is incomplete", grepl("Validation INCOMPLETE", open$text, fixed = TRUE))
  # A file dataset has one for each required entry, and it fails.
  missing <- run(files())
  qa_step("file dataset, required entry: the run is not valid", FALSE, attr(missing$dta, "last_validation_ok"))
  qa_check("it failed", grepl("Validation FAILED", missing$text, fixed = TRUE))
})

test_that("OQ-VAL-068 | a larger max_errors validates an unchanged table again when the detail had been cut | REQ-VAL-018 REQ-VAL-015", {
  detail <- function(ds) nrow(validation_errors(ds, 1)$columnspec_errors$full_error)
  call_status <- function(ds) attr(ds, "last_validation_summary")$status
  run <- function(ds, cap) check(ds, persist = FALSE, quiet = TRUE, max_errors = cap)

  # Eight rows, each with a value that is not permitted: eight errors.
  cut <- run(vv_table("d", rep("ZZZ", 8)), 3)
  qa_step("a cap of 3 keeps 3 of 8 errors", 3L, detail(cut))
  qa_step("and counts all 8", 8L, as.integer(validation_status(cut)$n_columnspec_errors))
  qa_step("the same cap again: skipped", "skipped", call_status(run(cut, 3)))
  whole <- run(cut, Inf)
  qa_step("no cap: validated again", "validated", call_status(whole))
  qa_step("with all 8 errors", 8L, detail(whole))
  qa_step("and skipped the next time", "skipped", call_status(run(whole, Inf)))
})
