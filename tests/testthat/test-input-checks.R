# Input a specification, a rule, a metadata record or a caller can hand over that
# used to end in a base R error from somewhere else, or -- worse -- in no error at
# all. Every expectation here is derived from the documented meaning of the input,
# never from what the code returns. Errors are matched by condition class: base R
# renders its own messages in the system language.

one_dataset_dta <- function() {
  DTA(
    datasets = list(d = DTADataSetTabular(
      id = "d",
      specs = DTAColumnSpecCollection(columns = list(
        DTAColumnSpec(id = "A", type = "SAS Char")
      )),
      tables = list(t1 = data.frame(A = "x"))
    )),
    metadata = create_example_DTAMetaData()
  )
}

# ---- the DTA constructor and its dataset selectors --------------------------

test_that("DTA() refuses arguments it would drop when metadata is given", {
  md <- create_example_DTAMetaData()
  expect_error(
    DTA(metadata = md, contaners = list()),
    class = "dta_unused_arguments"
  )
  expect_error(
    DTA(metadata = md, title = "Study 1"),
    class = "dta_unused_arguments"
  )
  # Without metadata the dots still build it.
  dta <- DTA(title = "Study 1", version = "1", header = "h", error_handling = "e")
  expect_identical(dta@metadata@title, "Study 1")
})

test_that("a numeric dataset index must be a whole, non-missing number in range", {
  dta <- one_dataset_dta()
  # 1.5 and 1.9 used to truncate to dataset 1 without a word.
  expect_error(datasets(dta, 1.9), class = "dta_dataset_index")
  expect_error(dta[[1.5]], class = "dta_dataset_index")
  expect_error(dta[1.5], class = "dta_dataset_index")
  expect_error(dta[NA_integer_], class = "dta_dataset_index")
  expect_error(dta[NA_real_], class = "dta_dataset_index")
  expect_error(dta[2], class = "dta_dataset_index")
  expect_error(dta[0], class = "dta_dataset_index")
  expect_error(check(dta, datasets = 1.5, quiet = TRUE), class = "dta_dataset_index")
  expect_error(check(dta, datasets = NA_real_, quiet = TRUE), class = "dta_dataset_index")
  expect_error(check(dta, datasets = 2, quiet = TRUE), class = "dta_dataset_index")
  # What is documented still works.
  expect_identical(datasets(dta, 1)@id, "d")
  expect_identical(names(dta[1]), "d")
})

test_that("check() validates a dataset named twice once", {
  dta <- one_dataset_dta()
  once <- check(dta, datasets = 1, quiet = TRUE)
  by_index <- check(dta, datasets = c(1, 1), quiet = TRUE)
  by_name <- check(dta, datasets = c("d", "d"), quiet = TRUE)
  # One dataset with one table: one summary row, however often it is named.
  expect_identical(nrow(attr(once, "last_validation_summary")), 1L)
  expect_identical(nrow(attr(by_index, "last_validation_summary")), 1L)
  expect_identical(nrow(attr(by_name, "last_validation_summary")), 1L)
})

# ---- column specifications ---------------------------------------------------

# TRUE when a one-column table with these values passes the specification.
column_passes <- function(spec, values) {
  ds <- DTADataSetTabular(
    id = "d",
    specs = DTAColumnSpecCollection(columns = list(spec)),
    tables = list(t1 = data.frame(A = values))
  )
  validation_status(check(ds, quiet = TRUE, persist = FALSE))$ok
}

test_that("a number declared as a permitted value is compared in plain notation", {
  # The declared values are the numbers 0.0001 and 100000, so those texts are
  # permitted; "1e-04" and "1e+05" are R's own way of writing them, not the
  # author's.
  text_column <- DTAColumnSpec(id = "A", type = "SAS Char", values = list(0.0001, 100000))
  expect_true(column_passes(text_column, c("0.0001", "100000")))
  expect_false(column_passes(text_column, "1e+05"))

  # A column with no declared type, nullable or not, and with one value or two.
  expect_true(column_passes(DTAColumnSpec(id = "A", values = list(100000)), "100000"))
  expect_true(column_passes(DTAColumnSpec(id = "A", values = list(100000, 2)), "100000"))
  expect_true(column_passes(
    DTAColumnSpec(id = "A", nullable = TRUE, values = list(100000)), "100000"
  ))
  # A numeric column holding the number itself still passes.
  expect_true(column_passes(DTAColumnSpec(id = "A", values = list(100000)), 100000))

  # A list that mixes numbers and text.
  mixed <- DTAColumnSpec(id = "A", type = "SAS Char", values = list(100000, "n/a"))
  expect_true(column_passes(mixed, c("100000", "n/a")))
})

test_that("an empty vector of permitted values declares no values", {
  for (spec in list(
    DTAColumnSpec(id = "A", values = character(0)),
    DTAColumnSpec(id = "A", values = character(0), nullable = TRUE),
    DTAColumnSpec(id = "A", type = "SAS Char", values = character(0), pattern = "^x$")
  )) {
    expect_null(spec@values)
    expect_true(column_passes(spec, "x"))
  }
})

test_that("'length' must be a single whole number of at least 1", {
  # NA, NaN and Inf used to be accepted and then never enforced.
  for (bad in list(-5, 0, 2.5, NA_real_, NaN, Inf, c(5, 10))) {
    expect_error(
      DTAColumnSpec(id = "A", type = "SAS Char", length = bad),
      class = "dta_spec_invalid_length"
    )
    expect_error(
      DTAColumnSpecStructureR(type = "character", length = bad),
      class = "dta_spec_invalid_length"
    )
  }
  expect_identical(DTAColumnSpec(id = "A", type = "SAS Char", length = 1)@structure@length, 1)
  expect_false(column_passes(DTAColumnSpec(id = "A", type = "SAS Char", length = 2), "abc"))
})

test_that("a column structure keeps one backend it can be checked with", {
  sas <- DTAColumnSpecStructureSAS(type = "Num")
  expect_error(sas@backend <- "R", "'backend' must be \"SAS\"")
  expect_error(sas@type <- c("Char", "Num"), "'type' must be one of")
  expect_error(sas@type <- NA_character_, "'type' must be one of")
  for (bad in list(NA_character_, "Banana", c("SAS", "R"), "")) {
    expect_error(DTAColumnSpecStructure(backend = bad), "'backend' must be one of")
  }
  expect_identical(DTAColumnSpecStructure(backend = "SAS")@backend, "SAS")
})

test_that("label, description, pattern and colclass are one piece of text", {
  for (field in c("label", "description", "pattern", "colclass")) {
    for (bad in list(NA_character_, c("measurement", "study_info"), character(0))) {
      args <- stats::setNames(list("A", bad), c("id", field))
      expect_error(do.call(DTAColumnSpec, args), class = "dta_spec_invalid_text")
    }
  }
  expect_identical(DTAColumnSpec(id = "A", label = "Arm")@label, "Arm")
})

test_that("a type or format written as a list is refused, not read as its first member", {
  for (bad in list(c("SAS Char", "SAS Num"), character(0), NA_character_, list())) {
    expect_error(
      DTAColumnSpec(id = "A", type = bad),
      class = "dta_spec_invalid_type_text"
    )
    expect_error(
      DTAColumnSpec(id = "A", type = "SAS Char", format = bad),
      class = "dta_spec_invalid_type_text"
    )
  }
})

test_that("a column that holds numbers is not counted as length-checked", {
  # `length` applies to text values (DTA_YAML_GUIDE.md), so nothing was checked.
  specs <- DTAColumnSpecCollection(columns = list(
    DTAColumnSpec(id = "A", type = "SAS Num", length = 2)
  ))
  out <- paste(
    testthat::capture_messages(
      validate_table_detailed(specs, data.frame(A = c(123456, 7)), verbose = TRUE)
    ),
    collapse = " "
  )
  expect_match(out, "Format check passed", fixed = TRUE)
  expect_false(grepl("Length check passed", out, fixed = TRUE))
})

test_that("option and argument values that decide nothing are refused", {
  big <- tempfile(fileext = ".csv")
  writeLines(c("a", strrep("1", 2000)), big)
  on.exit(unlink(big))
  for (bad in list("1e9", NA, c(1, 2), -1)) {
    local({
      old <- options(DTAtools.stream_threshold = bad)
      on.exit(options(old))
      expect_error(
        dta_resolve_stream_mode("auto", big),
        class = "dta_stream_threshold_invalid"
      )
    })
  }

  for (bad in list(NULL, c("file", "file"), NA_character_)) {
    expect_error(DTADataSetFactory(type = bad), "must be one of the supported")
  }
})

test_that("NA is not a logical setting", {
  expect_error(DTAFile("a.csv", pattern = NA), "'pattern' property must be a single")
  expect_error(DTAFileCSV(filename = "a.csv", has_header = NA), "'has_header' must be a single")
  ds <- DTADataSet(id = "a", type = "tabular")
  expect_error(ds@type <- c("file", "file"), "Property 'type'")
})

test_that("an 'extensions' list with a member that is not text is refused", {
  expect_error(
    DTAFileAny(filename = "report", extensions = list("pdf", FALSE)),
    "must be given as text"
  )
  expect_identical(
    DTAFileAny(filename = "report", extensions = list("pdf", "zip"))@extensions,
    c("pdf", "zip")
  )
})

test_that("the dataset type message carries no stray bracket", {
  err <- expect_error(DTADataSet(id = "a", type = "tabel"), "Property 'type'")
  expect_false(grepl("tabel)", conditionMessage(err), fixed = TRUE))
})

# ---- specification patterns (bounded matching) --------------------------------

# A backtracking pattern and a value it cannot settle within the limit.
hostile_pattern <- "^([A-Z]+ ?)+$"
hostile_value <- paste0(strrep("A", 40), "!")

pattern_specs <- function(rules = list()) {
  DTAColumnSpecCollection(columns = list(
    DTAColumnSpec(id = "V", type = "SAS Char", pattern = hostile_pattern),
    DTAColumnSpec(id = "FLAG", type = "SAS Char")
  ), rules = rules)
}

# IF V matches THEN FLAG is "ok". The second alternative is satisfied by the
# hostile value, so the row is in scope and its FLAG breaks the rule -- if the
# matcher could say so.
pattern_rule <- DTARuleColCondition(
  id = "r",
  condition = list(V = list(pattern = paste0(hostile_pattern, "|!$"))),
  then = list(FLAG = list(equals = "ok"))
)

test_that("a column value the matcher could not decide is reported, never passed", {
  testthat::local_mocked_bindings(dta_regex_max_trips = 2L)
  # The third value satisfies the pattern, but it comes after the second value
  # that reached the match limit: not checked is not passed.
  values <- c(hostile_value, paste0(hostile_value, "?"), "ABC")
  details <- validate_table_detailed(
    pattern_specs(), data.frame(V = values, FLAG = "ok"),
    verbose = FALSE
  )
  expect_false(details$ok)
  errors <- details$columnspec_errors$full_error
  expect_identical(errors$row, 1:3)
  expect_identical(unique(errors$column), "V")
  expect_true(all(grepl("was not checked", errors$message, fixed = TRUE)))
})

test_that("a rule whose pattern cannot be decided is not evaluated, never passed", {
  specs <- DTAColumnSpecCollection(columns = list(
    DTAColumnSpec(id = "V", type = "SAS Char"),
    DTAColumnSpec(id = "FLAG", type = "SAS Char")
  ), rules = list(pattern_rule))
  details <- suppressWarnings(validate_table_detailed(
    specs, data.frame(V = hostile_value, FLAG = "bad"),
    verbose = FALSE
  ))
  # The row used to drop out of the IF, and the rule passed.
  expect_false(details$ok)
  expect_false(details$rules_valid)
  expect_match(details$rule_errors[[1]]$message, "could not be evaluated", fixed = TRUE)
})

test_that("a streamed scan does not pass a value the matcher could not decide", {
  csv <- tempfile(fileext = ".csv")
  writeLines(c("V,FLAG", paste0(hostile_value, ",bad")), csv)
  on.exit(unlink(csv))
  ds <- DTADataSetTabular(
    id = "d",
    specs = pattern_specs(rules = list(pattern_rule)),
    files = list(DTAFileCSV(filename = basename(csv)))
  )
  ds <- suppressWarnings(load_file(ds, csv, stream = "always"))
  ds <- suppressWarnings(check(ds, quiet = TRUE, persist = FALSE))
  status <- validation_status(ds)
  expect_false(status$ok)
  expect_identical(status$n_columnspec_errors, 1L)
  expect_identical(status$n_rule_errors, 1L)
})

test_that("column and rule patterns are read in one dialect", {
  # PCRE, where a word character is an ASCII letter, a digit or "_".
  word <- "^\\w+$"
  expect_false(column_passes(DTAColumnSpec(id = "A", type = "SAS Char", pattern = word), "\u00e4bc"))
  rule <- DTARuleColCondition(
    id = "r", condition = list(A = list(pattern = word)), then = list(B = list(equals = "ok"))
  )
  expect_true(rule_check_col_condition(rule, data.frame(A = "\u00e4bc", B = "bad"))$valid)
  expect_false(rule_check_col_condition(rule, data.frame(A = "abc", B = "bad"))$valid)
  # A pattern that dialect cannot compile is refused where it is written.
  expect_error(
    DTAColumnSpec(id = "A", pattern = "a**"),
    class = "dta_spec_invalid_pattern"
  )
  expect_error(
    DTARuleColCondition(
      id = "r", condition = list(A = list(pattern = "a**")), then = list(B = list(equals = "ok"))
    ),
    class = "dta_spec_invalid_pattern"
  )
})

# ---- metadata ------------------------------------------------------------------

history_on <- function(date) list(list(version = "1.0", date = date, changes = "first"))

test_that("a version history date that cannot be read as written is an import issue", {
  md <- DTAMetaData(title = "t", version_history = c(
    history_on("2026-12-31 (pending approval)"), history_on("17.12.2024"),
    history_on(20241217L), history_on("2026-01-31"), history_on(as.Date("2026-02-01"))
  ))
  errors <- metadata_import_errors(md)
  expect_identical(errors$column, paste0("version_history[[", 1:3, "]]$date"))
  expect_identical(errors$reason, c("trailing_residue", "not_convertible", "not_convertible"))
  expect_identical(errors$raw, c("2026-12-31 (pending approval)", "17.12.2024", "20241217"))
  # The values are written back as read, so the next reader is told the same.
  again <- do.call(DTAMetaData, as.list(md))
  expect_identical(metadata_import_errors(again)$raw, errors$raw)
  expect_identical(names(as.list(md)$transmission), NULL)
  md@version_history <- history_on(as.Date("2026-01-01"))
  expect_identical(nrow(metadata_import_errors(md)), 0L)
})

test_that("a date that does not exist is reported, not kept as a phrase", {
  md <- DTAMetaData(title = "t", transmission = list(
    date_first_transfer = "2026-02-30", date_last_transfer = "after approval"
  ))
  errors <- metadata_import_errors(md)
  expect_identical(errors$column, "transmission$date_first_transfer")
  expect_identical(errors$raw, "2026-02-30")
  expect_identical(as.list(md)$transmission$date_first_transfer, "2026-02-30")
  md@transmission$date_first_transfer <- as.Date("2026-03-02")
  expect_identical(nrow(metadata_import_errors(md)), 0L)
})

test_that("a metadata text field takes one string and date takes one date", {
  for (field in c("title", "version", "header", "error_handling")) {
    for (value in list(c("a", "b"), NA_character_, character(0))) {
      expect_error(
        do.call(DTAMetaData, stats::setNames(list(value), field)),
        paste0("'", field, "' must be a single"),
        fixed = TRUE
      )
    }
  }
  expect_error(
    DTAMetaData(date = as.Date(c("2026-01-01", "2026-02-02"))),
    "'date' must be a single date",
    fixed = TRUE
  )
})

test_that("a history record with an unknown date is read back", {
  md <- DTAMetaData(title = "t", version_history = history_on(as.Date(NA)))
  again <- do.call(DTAMetaData, as.list(md))
  expect_identical(names(again@version_history[[1]]), c("version", "date", "changes"))
  expect_identical(nrow(metadata_import_errors(again)), 0L)
})

test_that("lint reports an unquoted version in the history", {
  path <- tempfile(fileext = ".yaml")
  on.exit(unlink(path))
  writeLines(c(
    "metadata:",
    "  title: t",
    "  version_history:",
    "    - {version: 2.0, date: '2026-01-01', changes: [x]}"
  ), path)
  out <- lint_dta(path)
  expect_identical(out$severity[out$code == "version_unquoted"], "warning")
  expect_identical(out$id[out$code == "version_unquoted"], "version_history[[1]]$version")
})

# ---- small contracts -----------------------------------------------------------

test_that("print() returns what it printed, invisibly", {
  objects <- list(
    DTAColumnSpecCollection(columns = list(DTAColumnSpec(id = "A"))),
    DTARule(id = "r", type = "col_unique"),
    DTARuleColRange(id = "r", columns = "A", min = 1, max = 2),
    DTARuleColUnique(id = "r", columns = "A"),
    DTARuleGroupCondition(
      id = "r", group_by = "A",
      conditions = list(c1 = list(A = list(equals = "x"))),
      constraints = list(list(type = "requires", `if` = "c1", then = "c1"))
    )
  )
  for (object in objects) {
    result <- NULL
    utils::capture.output(suppressMessages(result <- withVisible(print(object))))
    expect_false(result$visible)
    expect_identical(result$value, object)
  }
})

test_that("a bare rule needs no description and says check() is not for rules", {
  rule <- DTARule(id = "r", type = "col_unique")
  expect_null(rule@description)
  expect_error(check(rule), class = "dta_rule_check_not_implemented")
})

# ---- rules ---------------------------------------------------------------------

group_rule <- function(conditions = list(c1 = list(A = list(equals = "x"))), ...) {
  DTARuleGroupCondition(
    id = "g", group_by = "G", conditions = conditions,
    constraints = list(list(type = "requires", `if` = "c1", then = "c1", ...))
  )
}

# IF A <clause> THEN B is "y".
if_a <- function(clause) {
  DTARuleColCondition(id = "r", condition = list(A = clause), then = list(B = list(equals = "y")))
}

test_that("a group condition without a test is refused", {
  # It would hold on every row.
  expect_error(group_rule(conditions = list(c1 = list())), class = "dta_group_condition_empty")
  rule <- group_rule()
  expect_error(rule@conditions <- list(c1 = list()), class = "dta_group_condition_empty")
})

test_that("a condition assigned after construction is checked like a constructed one", {
  rule <- if_a(list(equals = "x"))
  # Recycled against the rows, two values would give a verdict that depends on row order.
  two <- list(A = list(equals = c("x", "y")))
  expect_error(rule@condition <- two, class = "dta_condition_arity_error")
  expect_error(rule@then <- two, class = "dta_condition_arity_error")
  group <- group_rule()
  expect_error(group@conditions <- list(c1 = two), class = "dta_condition_arity_error")
})

test_that("a constraint takes a text id and one message", {
  expect_error(group_rule(id = 7), class = "dta_group_constraint_missing_id")
  for (message in list(c("a", "b"), 5, NA_character_)) {
    expect_error(group_rule(message = message), class = "dta_group_constraint_invalid_message")
  }
})

test_that("a number compared with text is compared as its plain decimal text", {
  # R writes the double 100000 as "1e+05", which no cell holds.
  df <- data.frame(A = "100000", B = "n")
  expect_false(rule_check_col_condition(if_a(list(equals = 100000)), df)$valid)
  expect_false(rule_check_col_condition(if_a(list(`in` = c(100000, 200000))), df)$valid)
  expect_false(rule_check_col_condition(if_a(list(`in` = list(100000, "x"))), df)$valid)
  # not_in excludes the row, so the THEN is not asked
  expect_true(rule_check_col_condition(if_a(list(not_in = 100000)), df)$valid)
  expect_false(rule_check_col_condition(if_a(list(equals = 100000)), data.frame(A = factor("100000"), B = "n"))$valid)
})

test_that("a text bound that cannot be compared leaves the rule unevaluated", {
  number <- data.frame(A = 5, B = "n")
  day <- data.frame(A = as.Date("2025-03-01"), B = "n")
  for (bound in c("eighteen", "2025-01-01")) {
    expect_error(
      rule_check_col_condition(if_a(list(greater = bound)), number),
      class = "dta_rule_not_applicable"
    )
  }
  # "01/02/2025" used to be read as a day in the year 1.
  for (bound in c("soon", "01.01.2025", "01/02/2025", "2026-02-30", "5")) {
    expect_error(
      rule_check_col_condition(if_a(list(greater = bound)), day),
      class = "dta_rule_not_applicable"
    )
  }
  expect_false(rule_check_col_condition(if_a(list(greater = "4")), number)$valid)
  expect_false(rule_check_col_condition(if_a(list(greater = "2025-02-28")), day)$valid)
  expect_false(rule_check_col_condition(if_a(list(range = list("2025-01-01", "2025-12-31"))), day)$valid)
})

test_that("a date bound is read in the time zone of the column", {
  withr::local_timezone("Europe/Berlin")
  # 23:30 UTC on 31 December is before 1 January in the column's zone, wherever the session runs.
  df <- data.frame(A = as.POSIXct("2024-12-31 23:30:00", tz = "UTC"), B = "n")
  expect_false(rule_check_col_condition(if_a(list(less = "2025-01-01")), df)$valid)
  expect_false(rule_check_col_condition(if_a(list(greater = "2024-12-31 23:00")), df)$valid)
  expect_true(rule_check_col_condition(if_a(list(greater = "2024-12-31T23:45")), df)$valid)
})

test_that("a date-time bound with an offset from UTC is that instant in every time zone", {
  selected <- function(clause, x) evaluate_conditions(list(A = clause), data.frame(A = x))
  # 10:00 in Berlin is 09:00 UTC: the cells are an hour before it, at it, an hour after it.
  cells <- as.numeric(as.POSIXct("2025-01-01 09:00:00", tz = "UTC")) + c(-3600, 0, 3600)
  for (session in c("UTC", "Europe/Berlin", "America/New_York")) {
    withr::local_timezone(session)
    for (zone in c("UTC", "Europe/Berlin", "America/New_York", "Asia/Kolkata")) {
      x <- .POSIXct(cells, tz = zone)
      for (bound in c(
        "2025-01-01 10:00:00+01:00", "2025-01-01T09:00:00Z", "2025-01-01 04:00-05:00",
        "2025-01-01 14:30:00+05:30", "2025-01-01 05:30:00.0-03:30", "2025-01-02 00:00:00+15:00"
      )) {
        expect_identical(selected(list(greater_equal = bound), x), c(FALSE, TRUE, TRUE), info = paste(session, zone, bound))
        expect_identical(selected(list(less = bound), x), c(TRUE, FALSE, FALSE), info = paste(session, zone, bound))
      }
    }
  }
  x <- .POSIXct(cells, tz = "America/New_York")
  # 10:00 without an offset is the clock time of the column, 15:00 UTC.
  expect_identical(selected(list(range = list("2025-01-01 10:00+01:00", "2025-01-01 04:30")), x), c(FALSE, TRUE, FALSE))
  expect_identical(
    selected(list(range = list(.POSIXct(cells[[2]], tz = "UTC"), "2025-01-01 11:00+01:00")), x),
    c(FALSE, TRUE, TRUE)
  )
  # German clocks jump from two to three: 02:30 names no time there, 02:30+01:00 does.
  spring <- .POSIXct(as.numeric(as.POSIXct("2025-03-30 01:30:00", tz = "UTC")) + c(-1, 0), tz = "Europe/Berlin")
  expect_error(selected(list(min = "2025-03-30 02:30"), spring), class = "dta_rule_not_applicable")
  expect_identical(selected(list(min = "2025-03-30 02:30+01:00"), spring), c(FALSE, TRUE))
  for (bad in c(
    "2025-01-01+01:00", "2025-01-01 10:00+0100", "2025-01-01 10:00+25:00", "2025-02-30 10:00Z", "2025-01-01 10:00z"
  )) {
    expect_error(selected(list(greater = bad), x), class = "dta_rule_not_applicable", info = bad)
  }
  # A Date column has days: a midnight is its date, another time is none.
  days <- as.Date(c("2024-12-31", "2025-01-01"))
  expect_identical(selected(list(min = "2025-01-01 00:00:00+01:00"), days), c(FALSE, TRUE))
  expect_error(selected(list(min = "2025-01-01 10:00:00+01:00"), days), class = "dta_rule_not_applicable")
  # The equality operators compare text columns with the text as written, so
  # they take no offset.
  for (op in c("equals", "not_equals", "in", "not_in")) {
    clause <- stats::setNames(list("2025-01-01 10:00:00+01:00"), op)
    expect_error(selected(clause, x), class = "dta_rule_not_applicable", info = op)
  }
})

test_that("a date bound built in R is not evaluated on a column that holds text or numbers", {
  # Each cell is a number greater than the days or seconds of any of the
  # bounds, and a day a year before them.
  cells <- c("20240101", "20240101100000")
  day <- as.Date("2025-01-01")
  time <- as.POSIXct("2025-01-01 10:00:00", tz = "UTC")
  clauses <- list(
    list(greater = day), list(less = time), list(greater_equal = time), list(less_equal = day), list(min = day),
    list(max = time), list(range = c(day, day + 1)), list(range = list(time, time + 1)), list(range = list(day, time))
  )
  for (i in seq_along(clauses)) {
    for (held in list(cells, factor(cells), as.numeric(cells), 20240101L)) {
      expect_error(
        evaluate_conditions(list(A = clauses[[i]]), data.frame(A = held)),
        class = "dta_rule_not_applicable", info = paste(i, class(held))
      )
    }
  }
  # A column of missing values holds neither: nothing is decided, nothing refused.
  expect_identical(evaluate_conditions(list(A = list(greater = day)), data.frame(A = c(NA, NA))), c(NA, NA))
  # Nothing to compare in a table without rows.
  expect_identical(evaluate_conditions(list(A = list(greater = day)), data.frame(A = character(0))), logical(0))

  # The whole check, in memory, as an Arrow table and streamed.
  specs <- suppressWarnings(DTAColumnSpecCollection(
    columns = list(DTAColumnSpec(id = "A", type = "SAS DateTime"), DTAColumnSpec(id = "B", type = "SAS Char")),
    rules = list(DTARuleColCondition(
      id = "r", condition = list(B = list(equals = "y")), then = list(A = list(greater_equal = time))
    ))
  ))
  frame <- data.frame(A = "20240101100000", B = "y")
  path <- withr::local_tempfile(fileext = ".parquet")
  arrow::write_parquet(frame, path)
  for (table in list(frame, arrow::arrow_table(frame), arrow::open_dataset(path))) {
    expect_false(suppressWarnings(dta_validate_any_table(specs, table, verbose = FALSE))$rules_valid, info = class(table)[[1]])
  }
})

test_that("asking for the failing rows of an unknown rule is refused, not answered with none", {
  expect_error(
    dta_rule_failure_row_indices(list(id = "x"), data.frame(A = 1)),
    class = "dta_rule_not_applicable"
  )
})

# ---- lint ----------------------------------------------------------------------

lint_yaml <- function(lines) {
  path <- tempfile(fileext = ".yaml")
  on.exit(unlink(path))
  writeLines(lines, path)
  lint_dta(path)
}

test_that("lint reports a file entry that cannot be built", {
  for (files in c(
    "files: {type: csv}",
    "files: [{type: csv, filename: a.csv, has_header: maybe}]",
    "files: a.csv",
    "files: [a.csv]"
  )) {
    out <- lint_yaml(c("id: d", "type: tabular", files, "columns:", "  - {id: A, type: SAS Char}"))
    expect_true(any(out$severity == "error" & out$object == "file"), label = files)
  }
  # An entry the builder takes adds nothing.
  out <- lint_yaml(c(
    "id: d", "type: tabular", "files: [{type: csv, filename: a.csv}]",
    "columns:", "  - {id: A, type: SAS Char}"
  ))
  expect_false(any(out$severity == "error"))
})

test_that("lint reports a type or a row-label id that is not one value", {
  out <- lint_yaml(c("id: d", "type: [tabular, file]", "files: [{type: csv, filename: a.csv}]"))
  expect_true("dataset_invalid" %in% out$code)
  out <- lint_yaml(c(
    "id: d", "type: matrix", "files: [{type: csv, filename: a.csv}]",
    "row_labels:", "  - {id: [], type: SAS Char}",
    "matrix:", "  cells: {type: SAS Int}"
  ))
  expect_true(any(out$severity == "error"))
})

# ---- accessors -----------------------------------------------------------------

test_that("source = \"memory\" never reads the artifact, and one table is asked for", {
  ds <- DTADataSetTabular(
    id = "d",
    specs = DTAColumnSpecCollection(columns = list(DTAColumnSpec(id = "A", type = "SAS Char"))),
    tables = list(t = data.frame(A = "x"), u = data.frame(A = "y"))
  )
  ds <- check(ds, quiet = TRUE, persist = TRUE)
  expect_error(validation_errors(ds, table = c(1, 1)), class = "dta_one_table_required")
  expect_error(validation_errors(ds, table = NULL), class = "dta_one_table_required")
  ds@validation_store <- list()
  expect_error(
    validation_errors(ds, table = "t", source = "memory"),
    class = "dta_validation_not_in_memory"
  )
  expect_true(validation_errors(ds, table = "t", source = "artifact")$ok)
})

test_that("the messages of a file dataset come from the source asked for", {
  path <- tempfile(fileext = ".txt")
  file.create(path)
  on.exit(unlink(path))
  ds <- check(DTADataSetFile(id = "empty", paths = path), quiet = TRUE, persist = TRUE)
  ds@validation_store <- list()
  expect_identical(nrow(messages(ds, source = "artifact", as_tibble = FALSE)), 1L)
  expect_identical(nrow(messages(ds, as_tibble = FALSE)), 1L)
  expect_identical(nrow(inspect(ds, source = "artifact", as_tibble = FALSE)), 1L)
  expect_error(messages(ds, source = "memory"), class = "dta_validation_not_in_memory")
})

matrix_ds <- function() {
  dta_dataset_from_list(list(
    id = "m", type = "matrix",
    files = list(filename = "m.csv", type = "csv"),
    row_labels = list(list(id = "ID", type = "SAS Char", header = "")),
    matrix = list(cells = list(type = "SAS Int", nullable = FALSE))
  ))
}

test_that("a matrix file is looked at before its header is read", {
  expect_error(
    load_file(matrix_ds(), file.path(tempfile(), "m.csv")),
    class = "dta_file_not_found"
  )
  # cli wraps the message at the console width.
  expect_error(
    load_file(matrix_ds(), file.path(tempfile(), "other.csv")),
    "does\\s+not\\s+match\\s+the\\s+filename"
  )
})

test_that("a matrix header that cannot be read again says why", {
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  csv <- file.path(dir, "m.csv")
  writeLines(c(",S1,S2", "r1,1,2"), csv)
  ds <- load_file(matrix_ds(), csv, stream = "always", name = "tbl")
  ds@files[[1]]@encoding <- "nope-1"
  failure <- dta_table_structure(ds, "tbl", ds@tables[["tbl"]])$failure
  expect_match(failure, "nope-1", fixed = TRUE)
  expect_false(grepl("file changed", failure, fixed = TRUE))
})

test_that("a number in a list of mixed bounds keeps all its digits", {
  # 0.3 lies below 0.30000000000000004, so only the second cell is in the range.
  x <- c("0.3", "0.30000000000000004")
  expect_identical(
    dta_condition_mask("K", "range", list(0.30000000000000004, "5"), x),
    c(FALSE, TRUE)
  )
})

test_that("a trailing line break other than a newline does not satisfy an anchored pattern", {
  # "$" matches at the end of a value and before a final newline, nowhere else.
  specs <- DTAColumnSpecCollection(columns = list(
    DTAColumnSpec(id = "V", type = "SAS Char", pattern = "^[A-Z]+$")
  ))
  ds <- DTADataSetTabular(
    id = "q", specs = specs,
    tables = list(t = data.frame(V = c("ABC\r", "ABC\u2028", "ABC"), stringsAsFactors = FALSE))
  )
  errors <- validation_errors(check(ds, persist = FALSE, quiet = TRUE), table = "t")
  expect_equal(errors$columnspec_errors$full_error$row, c(1, 2))
  rule <- DTARuleColCondition(
    id = "r", condition = list(A = list(equals = "x")), then = list(B = list(pattern = "^[A-Z]+$"))
  )
  expect_false(rule_check_col_condition(rule, data.frame(A = "x", B = "ABC\r"))$valid)
})

test_that("lint takes an empty history version without stopping", {
  out <- lint_yaml(c(
    "metadata:",
    "  title: t",
    "  version_history:",
    "    - {version: [], date: \"2026-01-01\", changes: x}",
    "datasets: []"
  ))
  expect_false("version_unquoted" %in% out$code)
})

test_that("a date-time bound keeps its fractional seconds", {
  stamp <- as.POSIXct("2025-01-01 10:00:00.25", tz = "UTC", format = "%Y-%m-%d %H:%M:%OS")
  x <- c(stamp - 0.1, stamp + 0.1)
  expect_identical(
    dta_condition_mask("T", "greater", "2025-01-01T10:00:00.25", x),
    c(FALSE, TRUE)
  )
})

test_that("the description of a date-time bound asks for a column with a time", {
  rule <- DTARuleColCondition(
    id = "r", condition = list(A = list(equals = "x")),
    then = list(B = list(greater = "2025-01-31 12:00"))
  )
  text <- paste(unlist(.rule_describe(rule)), collapse = " ")
  expect_true(grepl("unless B holds dates with a time (a column read from a text file such as CSV holds its dates as text).", text, fixed = TRUE))
})

test_that("a document shows a date bound built in R as the text a file holds", {
  statement <- function(clause) {
    rule <- DTARuleColCondition(id = "r", condition = list(B = list(equals = "x")), then = list(A = clause))
    paste(unlist(.rule_describe(rule)), collapse = " ")
  }
  noon <- as.POSIXct("2025-01-31 12:00:00", tz = "Europe/Berlin")
  q <- function(x) paste0("\u201c", x, "\u201d")
  text <- statement(list(greater = noon))
  expect_match(text, paste0("A must be greater than ", q("2025-01-31 12:00:00+01:00"), "."), fixed = TRUE)
  expect_match(text, "unless A holds dates with a time (a column", fixed = TRUE)
  expect_identical(text, statement(list(greater = "2025-01-31 12:00:00+01:00")))
  # In a list too, which once showed the seconds.
  expect_identical(statement(list(greater = list(noon))), statement(list(greater = noon)))
  expect_identical(statement(list(range = list(c(noon, noon + 1800)))), statement(list(range = c(noon, noon + 1800))))
  text <- statement(list(range = list(noon, noon + 1800)))
  expect_match(text, paste("from", q("2025-01-31 12:00:00+01:00"), "to", q("2025-01-31 12:30:00+01:00")), fixed = TRUE)
  expect_match(text, "unless A holds dates with a time (a column", fixed = TRUE)
  # A midnight is a date, which a column of dates can take.
  midnight <- as.POSIXct("2025-01-31", tz = "Europe/Berlin")
  for (bound in list(midnight, as.Date("2025-01-31"))) {
    expect_match(statement(list(min = bound)), "unless A holds dates (a column", fixed = TRUE)
  }
})

test_that("a column counted for no length check reports no length error", {
  # A declared number column that holds text fails its type; the length check
  # counts only columns that hold text, so it must not report one here.
  specs <- DTAColumnSpecCollection(columns = list(
    DTAColumnSpec(id = "N", type = "SAS Num", length = 2)
  ))
  # A raw data frame: a dataset would read the text as a missing number first.
  details <- suppressWarnings(validate_table_detailed(
    specs, data.frame(N = "abcdef", stringsAsFactors = FALSE),
    verbose = FALSE
  ))
  expect_identical(details$columnspec_errors$full_error$keyword, "type")
})

# Date bounds. Every rule here is asked twice: on the whole table, and on the
# same table scanned one row at a time.
rule_both_ways <- function(rule, df) {
  eager <- tryCatch(
    rule_check_col_condition(rule, df),
    dta_rule_not_applicable = function(cnd) {
      list(valid = FALSE, message = paste("could not be evaluated:", conditionMessage(cnd)))
    }
  )
  state <- dta_rule_stream_init(rule)
  for (i in seq_len(nrow(df))) {
    state <- dta_rule_stream_update(state, rule, df[i, , drop = FALSE])
  }
  list(eager = eager, streamed = dta_rule_stream_finalise(state, rule))
}
when_a <- function(test) {
  DTARuleColCondition(id = "r", condition = list(A = test), then = list(B = list(equals = "n")))
}

test_that("equals, not_equals, in and not_in refuse a date bound that is no ISO date", {
  df <- data.frame(A = as.Date(c("2025-02-01", "2025-02-02")), B = "y")
  tests <- list(
    list(equals = "01/02/2025"),
    list(not_equals = "01/02/2025"),
    list(`in` = list("2025-02-01", "01/02/2025")),
    list(not_in = list("2025-02-01", "01/02/2025"))
  )
  for (test in tests) {
    for (got in rule_both_ways(when_a(test), df)) {
      expect_false(got$valid, info = names(test))
      expect_match(got$message, "could not be evaluated", info = names(test))
    }
  }
})

test_that("equals, not_equals, in and not_in read a date-time bound in the column's time zone", {
  withr::local_timezone("Europe/Berlin")
  utc <- as.POSIXct(c("2025-01-31 12:00:00", "2025-01-31 13:00:00"), tz = "UTC")
  mask <- function(op, value) dta_condition_mask("A", op, value, utc)
  expect_identical(mask("equals", "2025-01-31 12:00"), c(TRUE, FALSE))
  expect_identical(mask("not_equals", "2025-01-31 12:00"), c(FALSE, TRUE))
  expect_identical(mask("in", list("2025-01-31 12:00", "2025-01-31 14:00")), c(TRUE, FALSE))
  expect_identical(mask("not_in", list("2025-01-31 12:00", "2025-01-31 14:00")), c(FALSE, TRUE))
  # A list is read member by member: 1738328400 is 13:00 UTC on that day.
  expect_identical(mask("in", list(1738328400, "2025-01-31 12:00")), c(TRUE, TRUE))

  for (got in rule_both_ways(when_a(list(equals = "2025-01-31 12:00")), data.frame(A = utc, B = "y"))) {
    expect_false(got$valid)
    expect_match(got$message, "1 row")
  }
})

test_that("a missing member of a date list matches a missing date, as on other columns", {
  day <- as.Date(c("2025-02-01", NA, "2025-02-03"))
  expect_identical(dta_condition_mask("A", "in", list("2025-02-01", NULL), day), c(TRUE, TRUE, FALSE))
  expect_identical(dta_condition_mask("A", "in", list("2025-02-01", NA), day), c(TRUE, FALSE, FALSE))
  expect_identical(dta_condition_mask("A", "equals", as.Date("2025-02-03"), day), c(FALSE, NA, TRUE))
})

date_text_status <- function(lines, stream) {
  csv <- tempfile(fileext = ".csv")
  writeLines(lines, csv)
  on.exit(unlink(csv))
  rule <- DTARuleColCondition(
    id = "r", condition = list(B = list(equals = "y")), then = list(A = list(greater = "2025-01-31"))
  )
  specs <- DTAColumnSpecCollection(columns = list(
    DTAColumnSpec(id = "A", type = "SAS Date"), DTAColumnSpec(id = "B", type = "SAS Char")
  ), rules = list(rule))
  ds <- DTADataSetTabular(id = "d", specs = specs, files = list(DTAFileCSV(filename = basename(csv))))
  ds <- suppressWarnings(load_file(ds, csv, stream = stream))
  validation_status(suppressWarnings(check(ds, quiet = TRUE, persist = FALSE)))
}

test_that("a date bound on a column read as text names that as the cause", {
  df <- data.frame(A = c("2025-02-01", "2025-02-02"), B = "y")
  rule <- DTARuleColCondition(
    id = "r", condition = list(B = list(equals = "y")), then = list(A = list(greater = "2025-01-31"))
  )
  for (got in rule_both_ways(rule, df)) {
    expect_false(got$valid)
    expect_match(got$message, "is\\s+a\\s+date,\\s+but\\s+the\\s+column\\s+holds\\s+text,\\s+not\\s+dates")
    expect_no_match(got$message, "is\\s+not\\s+a\\s+number")
  }
  for (stream in c("never", "always")) {
    status <- date_text_status(c("A,B", "2025-02-01,y"), stream)
    expect_identical(status$n_rule_errors, 1L, info = stream)
  }
})

test_that("a date bound on a file without rows stops nothing", {
  for (stream in c("never", "always")) {
    status <- date_text_status("A,B", stream)
    expect_identical(status$n_rule_errors, 0L, info = stream)
  }
  # A bound that is no date either is wrong whatever the column holds.
  expect_error(
    dta_condition_mask("A", "greater", "soon", character(0)),
    class = "dta_rule_not_applicable"
  )
})

test_that("a local time that the clocks skip is named as such", {
  berlin <- as.POSIXct(c("2025-03-30 01:59:00", "2025-03-30 03:01:00"), tz = "Europe/Berlin")
  utc <- as.POSIXct(c("2025-03-30 01:59:00", "2025-03-30 03:01:00"), tz = "UTC")
  expect_identical(dta_condition_mask("A", "less", "2025-03-30 02:30", utc), c(TRUE, FALSE))
  expect_error(
    dta_condition_mask("A", "less", "2025-03-30 02:30", berlin),
    regexp = "does\\s+not\\s+exist\\s+in\\s+the\\s+time\\s+zone",
    class = "dta_rule_not_applicable"
  )
  expect_error(
    dta_condition_mask("A", "less", "2025-02-30 02:30", berlin),
    regexp = "is\\s+not\\s+an\\s+ISO\\s+date",
    class = "dta_rule_not_applicable"
  )
  for (got in rule_both_ways(when_a(list(less = "2025-03-30 02:30")), data.frame(A = berlin, B = "y"))) {
    expect_false(got$valid)
    expect_match(got$message, "does\\s+not\\s+exist\\s+in\\s+the\\s+time\\s+zone")
  }
})

test_that("a rule reads the same in exported documents whatever the machine's time zone", {
  rule <- when_a(list(less = "2025-03-30 02:30"))
  described <- function(zone) withr::with_timezone(zone, unlist(.rule_describe(rule)))
  expect_identical(described("Europe/Berlin"), described("UTC"))
  expect_no_match(paste(described("Europe/Berlin"), collapse = " "), "This rule cannot be evaluated", fixed = TRUE)
})

test_that("the rule text and the reading guide do not promise dates for data read as text", {
  text <- paste(unlist(.rule_describe(DTARuleColCondition(
    id = "r", condition = list(B = list(equals = "y")), then = list(A = list(greater = "2025-01-31"))
  ))), collapse = " ")
  expect_match(text, "a column read from a text file such as CSV holds its dates as text", fixed = TRUE)
  guide <- paste(.rule_reading_guide(), collapse = " ")
  expect_match(guide, "a date without them means midnight at its start", fixed = TRUE)
  expect_match(guide, "read from a text file such as CSV holds its dates as text, even when it is declared as a date", fixed = TRUE)
  expect_no_match(guide, "[0-9]{1,2}:[0-9]{2}")
})

test_that("a reviewer whose name is not text is listed as text", {
  md <- DTAMetaData(title = "t", version = "1", receiver = list(contacts = list(
    list(name = 123, reviewer = TRUE),
    list(name = TRUE, reviewer = TRUE),
    list(name = "Ann", reviewer = TRUE),
    list(name = "Bob", reviewer = FALSE)
  )))
  expect_identical(get_receiver_reviewers(md), c("123", "TRUE", "Ann"))
})

test_that("a file entry that cannot be built gets its error beside a mere warning", {
  # No check of an entry reports a warning today; one that did must not stand
  # in for the error. An entry with a type and no file name cannot be built.
  testthat::local_mocked_bindings(
    dta_lint_duplicate_rows = function(given, dataset, object, id) {
      dta_lint_row(dataset, object, id, "warning", "some_warning", "only a warning")
    }
  )
  found <- dta_lint_files_list(list(list(type = "csv")), "d")
  expect_identical(found$code, c("some_warning", "file_entry_invalid"))
  expect_identical(found$severity, c("warning", "error"))
})

test_that("a member of a date list may itself hold several dates", {
  day <- as.Date(c("2025-02-01", "2025-02-02", "2025-02-03"))
  held <- list(as.Date(c("2025-02-01", "2025-02-03")))
  expect_identical(dta_condition_mask("A", "in", held, day), c(TRUE, FALSE, TRUE))
  nested <- list(list("2025-02-01", "2025-02-02"), "2025-02-03")
  expect_identical(dta_condition_mask("A", "not_in", nested, day), c(FALSE, FALSE, FALSE))
})

test_that("a date bound on text is refused whichever batch holds the first value", {
  # A scan stopped after its first batch must give the whole table's answer.
  df <- data.frame(A = c(NA_character_, "2025-02-01"), B = "y")
  rule <- DTARuleColCondition(
    id = "r", condition = list(B = list(equals = "y")), then = list(A = list(greater = "2025-01-31"))
  )
  state <- dta_rule_stream_update(dta_rule_stream_init(rule), rule, df[1, , drop = FALSE])
  expect_match(
    dta_rule_stream_finalise(state, rule)$message,
    "is\\s+a\\s+date,\\s+but\\s+the\\s+column\\s+holds"
  )
})

test_that("a bare date is the start of its day, also where the clocks jump at midnight", {
  # Chilean clocks jump from midnight to one o'clock on 7 September 2025.
  chile <- as.POSIXct(c("2025-09-06 12:00:00", "2025-09-07 12:00:00"), tz = "America/Santiago")
  expect_identical(dta_condition_mask("A", "greater_equal", "2025-09-07", chile), c(FALSE, TRUE))
  expect_error(
    dta_condition_mask("A", "greater_equal", "2025-09-07 00:30", chile),
    regexp = "does\\s+not\\s+exist\\s+in\\s+the\\s+time\\s+zone",
    class = "dta_rule_not_applicable"
  )
})

test_that("a reviewer whose name is missing stays missing", {
  md <- DTAMetaData(title = "t", version = "1", receiver = list(contacts = list(
    list(name = NA_character_, reviewer = TRUE), list(name = "Ann", reviewer = TRUE)
  )))
  expect_identical(get_receiver_reviewers(md), c(NA_character_, "Ann"))
})

test_that("a date bound that is not ISO is named without the bounds that are", {
  cases <- list(
    list(as.Date("2025-01-31"), list("2024-06-15", "31.01.2025"), "31.01.2025"),
    list(as.POSIXct("2025-01-31", tz = "UTC"), list("2024-06-15 08:00", "2025-13-45"), "2025-13-45")
  )
  for (case in cases) {
    err <- expect_error(dta_numeric_operands(case[[1]], case[[2]]), class = "dta_rule_not_applicable")
    expect_match(conditionMessage(err), case[[3]], fixed = TRUE)
    expect_false(grepl("2024-06-15", conditionMessage(err), fixed = TRUE))
  }
})
