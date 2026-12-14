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
