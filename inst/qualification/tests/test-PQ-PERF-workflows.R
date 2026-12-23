# End-to-end workflows on the deliveries shipped with the package.
# REQ-PERF-001 .. REQ-PERF-005.
#
# Everything else in this suite exercises one behaviour at a time. These cases
# take a specification and a delivery exactly as a user would, run the whole
# journey, and check the answer at the end of it. A package can pass every
# unit of its behaviour and still fail here, because the journey has joins the
# units do not.
#
# The expected findings are stated below rather than read back from a run. Each
# broken delivery is the clean one of the same size with some cells changed (and
# in one case a column left out), and the findings are what those changes mean
# under the specification. If the engine's reporting changes, they must be
# re-derived from the fixtures rather than updated to match.

pw_example <- function(...) {
  path <- system.file("extdata", ..., package = "DTAtools")
  if (!nzchar(path)) {
    testthat::skip(paste0("bundled example not installed: ", paste(..., collapse = "/")))
  }
  path
}

# Load the shipped clinical specification and bind one delivery to it, the way
# the vignette does.
pw_clinical <- function(path, stream = "never") {
  dta <- read_dta_from_yaml(pw_example("clinical_dta.yaml"))
  ds <- dta[["clinical_data"]]
  ds <- load_file(ds, file = path, handler_index = 1, stream = stream)
  check(ds, persist = FALSE, quiet = TRUE)
}

pw_fixture <- function(kind) {
  pw_example(sprintf("clinical_data%s.csv", if (nzchar(kind)) paste0("_error_", kind) else ""))
}

pw_axes <- function(ds) {
  status <- validation_status(ds)
  c(
    ok = isTRUE(status$ok),
    columnspec = as.integer(status$n_columnspec_errors),
    rule = as.integer(status$n_rule_errors),
    import = as.integer(status$n_import_errors)
  )
}

# Everything a run reports, in the order it reports it.
pw_messages <- function(ds) {
  msgs <- as.data.frame(messages(ds))
  msgs[setdiff(names(msgs), "id")]
}

pw_cell <- function(source, column, keyword, row) {
  data.frame(source = source, column = column, keyword = keyword, row = row)
}

# A value that is not a number in a numeric column is reported twice: the cell
# is not of its type, and it could not be imported.
pw_unreadable <- function(column, row) {
  rbind(
    pw_cell("columnspec", column, "type", row),
    pw_cell("import", column, "not_convertible", row)
  )
}

# The cells that differ from the clean delivery, per broken fixture.
pw_cells <- function(kind) {
  switch(kind,
    # HEIGHT is not in the file at all: every one of the 500 rows lacks it. An
    # absent column has no cell to point at, so the finding names no column.
    columnspec = rbind(
      pw_cell("columnspec", NA_character_, "required", 1:500),
      pw_cell("columnspec", "GENDER", "enum", 1L),
      pw_cell("columnspec", "VISIT", c("maxLength", "enum"), 2L),
      pw_cell("columnspec", "STUDYID", "const", 4L),
      pw_unreadable("BMI", 3L)
    ),
    rules = pw_cell(character(0), character(0), character(0), integer(0)),
    all = rbind(
      pw_cell("columnspec", "INCLUDE", c("maxLength", "enum"), 1L),
      pw_cell("columnspec", "VISIT", c("maxLength", "enum"), 2L),
      pw_cell("columnspec", "STUDYID", "const", 3L),
      # BMI is missing on row 11: not nullable, but nothing to convert.
      pw_cell("columnspec", "BMI", "type", 11L),
      pw_unreadable("BMI", 9L), pw_unreadable("HEIGHT", 12L),
      pw_unreadable("AGE", 13L), pw_unreadable("WEIGHT", 18L)
    ),
    import = rbind(
      pw_cell("columnspec", "BMI", "type", 2L),
      pw_unreadable("HEIGHT", 5L), pw_unreadable("AGE", 6L),
      pw_unreadable("BMI", 9L), pw_unreadable("WEIGHT", 18L)
    )
  )
}

# Which rules the changed cells break, with the number of rows breaking each,
# and the subject a grouped rule names.
pw_rules <- list(
  columnspec = list(rows = integer(0), subjects = character(0)),
  # Row 2: consent without a date. Row 5: a V03 visit dropped. Row 6: age 70.
  # Row 7: weight 4 at V03. Rows 7 and 8: one subject and visit twice.
  rules = list(
    rows = c(
      check_col_condition_example = 2L, rule_dependency_example = 1L,
      rule_equal_example = 1L, rule_range_example = 1L,
      rule_unequal_example = 1L, rule_unique_example = 1L
    ),
    subjects = "SUBJECT_ID=SUBJ0002"
  ),
  # Row 5: a V03 visit dropped. Row 6: consent without a date. Rows 7 and 8:
  # one subject and visit twice.
  all = list(
    rows = c(
      check_col_condition_example = 1L, rule_dependency_example = 1L,
      rule_equal_example = 1L, rule_unequal_example = 1L,
      rule_unique_example = 1L
    ),
    subjects = "SUBJECT_ID=SUBJ0006"
  ),
  import = list(rows = integer(0), subjects = character(0))
)

# The whole of what a broken fixture has to report.
pw_expect_fixture <- function(kind, ds) {
  msgs <- pw_messages(ds)
  qa_step(
    sprintf("%s: every finding on a cell is the planted one, and none is missing", kind),
    qa_sort_locations(pw_cells(kind)),
    qa_sort_locations(msgs[msgs$source != "rule", ])
  )
  rules <- msgs[msgs$source == "rule", ]
  grouped <- rules$rule_id == "group_condition_fail_example"
  expected <- pw_rules[[kind]]
  rows <- if (any(!grouped)) qa_rule_rows(rules[!grouped, ]) else integer(0)
  qa_step(sprintf("%s: the broken rules and the rows breaking them", kind), expected$rows, rows)
  qa_step(
    sprintf("%s: the grouped rule names the subject", kind),
    expected$subjects,
    as.character(unlist(regmatches(rules$message[grouped], gregexpr("SUBJECT_ID=SUBJ[0-9]+", rules$message[grouped]))))
  )
}

test_that("PQ-PERF-001 | the shipped clean delivery validates with nothing to report | REQ-PERF-001", {
  ds <- pw_clinical(pw_fixture(""))

  qa_step(
    "the example delivery is clean on all three axes",
    c(ok = TRUE, columnspec = 0L, rule = 0L, import = 0L),
    pw_axes(ds)
  )
  qa_step(
    "and reports no messages at all",
    0L, nrow(as.data.frame(messages(ds)))
  )
})

test_that("PQ-PERF-002 | the column-specification fixture reports its recorded errors | REQ-PERF-002", {
  ds <- pw_clinical(pw_fixture("columnspec"))

  # 505 is not a typo: the 500 rows of the absent column, and one finding for
  # each of GENDER, STUDYID and BMI and two for VISIT. See REQ-VAL-003.
  qa_step(
    "the recorded counts",
    c(ok = FALSE, columnspec = 505L, rule = 0L, import = 1L),
    pw_axes(ds)
  )
  pw_expect_fixture("columnspec", ds)
  msgs <- pw_messages(ds)
  absent <- msgs$message[msgs$keyword %in% "required"]
  qa_check("each of the 500 findings for the absent column names HEIGHT", length(absent) == 500 && all(grepl("'HEIGHT'", absent)))
})

test_that("PQ-PERF-003 | the rules fixture breaks rules and nothing else | REQ-PERF-002", {
  ds <- pw_clinical(pw_fixture("rules"))

  # Every value in this delivery satisfies its column specification. What it
  # breaks is the relationships between values, which is what makes it a
  # separate fixture: a package could get the column checks right and the rule
  # checks wrong, and only this file would notice. It breaks every rule but the
  # grouped one built to pass.
  qa_step(
    "the recorded counts",
    c(ok = FALSE, columnspec = 0L, rule = 7L, import = 0L),
    pw_axes(ds)
  )
  pw_expect_fixture("rules", ds)
})

test_that("PQ-PERF-004 | the combined fixture reports on all three axes at once | REQ-PERF-002", {
  ds <- pw_clinical(pw_fixture("all"))

  qa_step(
    "the recorded counts",
    c(ok = FALSE, columnspec = 10L, rule = 6L, import = 4L),
    pw_axes(ds)
  )
  pw_expect_fixture("all", ds)
})

test_that("PQ-PERF-005 | the import fixture reports unparseable values | REQ-PERF-002", {
  ds <- pw_clinical(pw_fixture("import"))

  qa_step(
    "the recorded counts",
    c(ok = FALSE, columnspec = 5L, rule = 0L, import = 4L),
    pw_axes(ds)
  )
  pw_expect_fixture("import", ds)
})

test_that("PQ-PERF-006 | the two engines agree on every shipped fixture | REQ-PERF-007", {
  # The same deliveries, loaded the other way. A divergence here would mean the
  # verdict depends on how the file was read rather than on what it contains,
  # which is the one thing a validation tool cannot afford.
  for (kind in c("", "columnspec", "rules", "all", "import")) {
    eager <- pw_clinical(pw_fixture(kind), stream = "never")
    streamed <- pw_clinical(pw_fixture(kind), stream = "always")
    name <- basename(pw_fixture(kind))
    qa_check(sprintf("%s is streamed when asked", name), inherits(tables(streamed)[[1]], "Dataset"))
    qa_step(sprintf("%s reaches the same verdict on both paths", name), pw_axes(eager), pw_axes(streamed))
    qa_step(sprintf("%s: and reports the same findings", name), pw_messages(eager), pw_messages(streamed))
  }
})

test_that("PQ-PERF-007 | a compressed delivery reaches the verdict of its plain twin | REQ-PERF-008", {
  qa_step(
    "the shipped gzipped delivery and the plain one agree",
    pw_axes(pw_clinical(pw_example("clinical_data2.csv"))),
    pw_axes(pw_clinical(pw_example("clinical_data2.csv.gz")))
  )

  # The shipped pair is clean, so it can show no difference in the findings. A
  # broken delivery compressed here can.
  plain <- pw_example("clinical_data2_error_columnspec.csv")
  gzipped <- file.path(qa_tempdir(), "clinical_data2_error_columnspec.csv.gz")
  con <- gzfile(gzipped, "wb")
  writeBin(readBin(plain, "raw", file.size(plain)), con)
  close(con)
  eager <- pw_clinical(plain)
  compressed <- pw_clinical(gzipped)
  # One changed cell each in STUDYID, GENDER and HEIGHT, and one each in VISIT
  # and INCLUDE that is both too long and not a permitted value.
  qa_step("the broken delivery has seven findings", 7L, nrow(pw_messages(eager)))
  qa_step(
    "and compressed it reports the same, finding by finding",
    pw_messages(eager)[c("source", "row", "column", "keyword", "message")],
    pw_messages(compressed)[c("source", "row", "column", "keyword", "message")]
  )
})

test_that("PQ-PERF-008 | a validated delivery carries through the whole reporting chain | REQ-PERF-003", {
  dir <- qa_tempdir()
  dta <- read_dta_from_yaml(pw_example("clinical_dta.yaml"))
  ds <- load_file(dta[["clinical_data"]], file = pw_fixture("all"), handler_index = 1, stream = "never")
  ds <- check(ds, persist = FALSE, quiet = TRUE)
  dta@datasets[["clinical_data"]] <- ds

  # The standalone report is what a reviewer actually reads, so what it says
  # has to be what the delivery holds rather than a second opinion.
  report <- file.path(dir, "report.html")
  write_validation_report(dta, file = report, quiet = TRUE)
  parsed <- qa_html_report(report)
  qa_step("the report is standalone, with nothing fetched from the network", character(0), parsed$external_refs)
  qa_step("its summary counts one table, failed", c(pass = 0L, fail = 1L, pending = 0L), parsed$counts)
  qa_step("and marks that table as failed", "fail", parsed$target_statuses)

  # Its message table: dataset, target, source, row, column and rule follow the
  # running number.
  listed <- parsed$messages
  cells <- listed[listed[[4]] != "rule", ]
  as_cells <- function(x) sort(paste(x$source, x$row, x$column), method = "radix")
  qa_step(
    "it lists each planted finding with its row and column",
    as_cells(pw_cells("all")),
    as_cells(data.frame(source = cells[[4]], row = cells[[5]], column = cells[[6]]))
  )
  qa_step(
    "and each broken rule by name",
    c(sort(names(pw_rules$all$rows), method = "radix"), "group_condition_fail_example"),
    {
      named <- listed[[7]][listed[[4]] == "rule"]
      c(sort(setdiff(named, "group_condition_fail_example"), method = "radix"), intersect(named, "group_condition_fail_example"))
    }
  )

  # The Word document is the deliverable that leaves the organisation.
  docx <- file.path(dir, "transfer.docx")
  write_dta(dta, file = docx, quiet = TRUE, overwrite = TRUE)
  qa_check("the document names the transfer", grepl("Clinical Data Specification", qa_docx_text(docx), fixed = TRUE))
  document <- qa_docx_tables(docx)
  headed <- function(first) {
    Filter(function(t) identical(t[[1]][[1]], first), document)
  }
  declared <- c(
    "STUDYID", "VISIT", "AGE", "GENDER", "INCLUDE", "HEIGHT", "WEIGHT", "BMI",
    "STATUS", "CONSENT", "CONSENT_DATE", "AE_TERM", "SAE_TERM", "SUBJECT_ID"
  )
  qa_step("it has one table of declared columns", 1L, length(headed("Variable Name")))
  qa_step("naming the fourteen in order", declared, headed("Variable Name")[[1]][[1]][-1])
  qa_step(
    "and one table of rules naming all eight",
    c(
      "rule_equal_example", "rule_unequal_example", "rule_range_example",
      "rule_dependency_example", "rule_unique_example", "check_col_condition_example",
      "group_condition_pass_example", "group_condition_fail_example"
    ),
    headed("Rule ID")[[1]][[1]][-1]
  )

  # The exported data file is what a downstream system consumes.
  out <- file.path(dir, "exported.tsv")
  written <- write_table_to_file(ds, table = names(tables(ds))[[1]], filename = out, overwrite = TRUE, quiet = TRUE)
  # What it has to hold: the delivery's own rows, with a cell that is not a
  # number in a numeric column left empty, as it was for the check.
  delivered <- utils::read.csv(pw_fixture("all"), colClasses = "character", na.strings = "NA")
  for (column in c("AGE", "HEIGHT", "WEIGHT", "BMI")) {
    delivered[[column]][!grepl("^[0-9]+([.][0-9]+)?$", delivered[[column]])] <- NA
  }
  delivered[is.na(delivered)] <- ""
  exported <- utils::read.delim(out, colClasses = "character", quote = "", na.strings = character(0))
  qa_step("the file has the fourteen columns", declared, names(exported))
  rows_of <- function(x) sort(do.call(paste, c(x, sep = "|")), method = "radix")
  qa_step("and the delivery's 500 rows", rows_of(delivered), rows_of(exported))
  # The return records the checksum together with the dimensions written, so
  # a consumer can tell both that the file is intact and that it is the whole
  # table rather than a truncated one.
  qa_step("the recorded checksum is the checksum of the file on disk", unname(tools::md5sum(out)), written$md5sum)
  qa_step(
    "and the recorded dimensions are the file's",
    c(rows = 500L, columns = 14L),
    c(rows = as.integer(written$n_rows), columns = as.integer(written$n_cols))
  )
})

test_that("PQ-PERF-009 | a specification naming several deliveries loads and validates | REQ-PERF-004", {
  dta <- read_dta_from_yaml(pw_example("clinical_dta_multiple_files.yaml"))
  qa_check("the specification loads", inherits(dta, "DTAtools::DTA"))

  ds <- dta[["clinical_data"]]
  handler <- files(ds)[[1]]

  # Several deliveries are declared by ONE handler whose filename is a regular
  # expression, together with the number of files it will accept, rather than
  # by one handler per file. A transfer arriving as an unknown number of parts
  # could not be specified any other way.
  qa_step(
    "the delivery is declared as a pattern accepting between one and two files",
    c(pattern = TRUE, min = 1L, max = 2L),
    c(
      pattern = isTRUE(handler@pattern),
      min = as.integer(min_number_of_files(handler)),
      max = as.integer(max_number_of_files(handler))
    )
  )

  # Two files matching the one pattern, one clean and one with seven planted
  # findings, so that neither verdict can stand in for the other.
  ds <- load_file(ds, file = pw_example("clinical_data.csv"), handler_index = 1, stream = "never")
  ds <- load_file(ds, file = pw_example("clinical_data2_error_columnspec.csv"), handler_index = 1, stream = "never")
  ds <- check(ds, persist = FALSE, quiet = TRUE)

  verdicts <- results(ds)
  qa_step("each delivery is a table of its own", c("clinical_data", "clinical_data2_error_columnspec"), verdicts$target)
  qa_step("the clean one passes and the broken one fails", c("validated", "failed"), verdicts$status)
  qa_step("with no finding and seven", c(0L, 7L), as.integer(verdicts$n_columnspec_errors))
  qa_step(
    "all seven filed under the broken delivery",
    rep("clinical_data2_error_columnspec", 7L), as.character(as.data.frame(messages(ds))$target)
  )
})

test_that("PQ-PERF-010 | a file-presence specification loads and validates | REQ-PERF-004", {
  dta <- read_dta_from_yaml(pw_example("clinical_dta_with_file_dataset.yaml"))
  qa_check("the specification loads", inherits(dta, "DTAtools::DTA"))
  dta@datasets[["clinical_data"]] <- load_file(
    dta[["clinical_data"]],
    file = pw_example("clinical_data.csv"), handler_index = 1, stream = "never"
  )

  # A file-presence dataset checks that a deliverable arrived at all, which is
  # what a transfer of images or archives needs and what a tabular check cannot
  # express.
  without <- check(dta, persist = FALSE, quiet = TRUE)
  verdicts <- results(without)
  qa_step("both datasets have a verdict", c("clinical_data", "raw_export"), verdicts$dataset)
  qa_step("without the archive the table passes and the file dataset fails", c("validated", "failed"), verdicts$status)
  msgs <- as.data.frame(messages(without))
  qa_step("the one finding is the file that was not delivered", "raw_export file_presence", paste(msgs$dataset, msgs$rule_id))
  qa_check("naming it", grepl("clinical_data2.csv.gz", msgs$message[[1]], fixed = TRUE))

  dta@datasets[["raw_export"]] <- load_file(dta[["raw_export"]], file = pw_example("clinical_data2.csv.gz"), handler_index = 1)
  complete <- check(dta, persist = FALSE, quiet = TRUE)
  qa_step("with it both pass", c("validated", "validated"), results(complete)$status)
  qa_step("and nothing is reported", 0L, nrow(as.data.frame(messages(complete))))
})

test_that("PQ-PERF-011 | the second-domain specification loads and validates | REQ-PERF-005", {
  checked <- function(data) {
    ds <- read_dataset_from_yaml(pw_example("gf_dataset.yaml"))
    ds <- load_file(ds, file = data, handler_index = 1, stream = "never")
    check(ds, persist = FALSE, quiet = TRUE)
  }
  shipped <- pw_example("gf_data_small_smirna.tsv")

  # A second domain with a different shape of specification, so the package is
  # not qualified only against the one example it was developed with.
  qa_step("the shipped delivery passes", c(ok = TRUE, columnspec = 0L, rule = 0L, import = 0L), pw_axes(checked(shipped)))

  # A pass says little unless the checks can fail: two cells are changed in a
  # copy, a domain that is not GF and a result that is not a number.
  lines <- readLines(shipped)
  change <- function(line, column, value) {
    cells <- strsplit(paste0(line, "\t"), "\t", fixed = TRUE)[[1]]
    cells[[match(column, strsplit(lines[[1]], "\t")[[1]])]] <- value
    paste(cells, collapse = "\t")
  }
  lines[[1 + 7]] <- change(lines[[1 + 7]], "DOMAIN", "XX")
  lines[[1 + 12]] <- change(lines[[1 + 12]], "GFORRES", "n/a")
  broken <- file.path(qa_tempdir(), basename(shipped))
  writeLines(lines, broken)
  msgs <- pw_messages(checked(broken))

  # GFORRES may be empty, so its unreadable value is a failed import and not
  # also a missing value.
  qa_step(
    "the two changed cells are found where they are",
    qa_sort_locations(rbind(
      pw_cell("columnspec", "DOMAIN", "const", 7L),
      pw_cell("import", "GFORRES", "not_convertible", 12L)
    )),
    qa_sort_locations(msgs[msgs$source != "rule", ])
  )
  qa_step(
    "and the one rule that requires the domain to be GF reports one row",
    c(check_equals = 1L), qa_rule_rows(msgs[msgs$source == "rule", ])
  )
})
