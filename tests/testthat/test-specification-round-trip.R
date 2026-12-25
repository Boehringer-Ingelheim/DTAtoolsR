# A constraint that leaves a specification and comes back -- through YAML, JSON,
# a Word table, an inline dataset of a template, or the column form of the app --
# must be the constraint that left, or be refused with its reason. Each test
# states the constraint by hand and looks at what came back, never at a
# document's own text for the expectation.
#
# Doubles that must survive bit for bit are built by dividing integers that are
# exactly representable, so no text parser takes part in the expectation.

rt_num <- function(rules = NULL, ...) {
  DTAColumnSpecCollection(
    columns = list(A = DTAColumnSpec(id = "A", type = "SAS Num", ...)), rules = rules
  )
}

rt_range <- function(min, max) {
  rt_num(list(DTARuleColRange(id = "r", columns = "A", min = min, max = max)))
}

rt_document <- function(specs) {
  DTA(
    datasets = DTADataSetTabular(id = "d", specs = specs, files = DTAFileCSV(filename = "a.csv")),
    metadata = DTAMetaData(title = "t", version = "1")
  )
}

rt_json <- function(specs) {
  f <- withr::local_tempfile(fileext = ".json")
  write_columns_to_json(specs, f)
  import_specs_from_json(f)
}

rt_yaml_editor <- function(specs) {
  written <- app_fn("dta_to_yaml_text")(rt_document(specs))
  read <- app_fn("dta_read_yaml_text")(written$value)
  expect_true(read$ok, info = read$error)
  datasets(read$value, "d")@specs
}

# IF A is "x" or missing THEN B is not empty.
rt_missing_member <- function(members = list("x", NULL)) {
  specs_from_list(
    list(
      list(id = "A", type = "SAS Char", nullable = TRUE),
      list(id = "B", type = "SAS Char", nullable = TRUE)
    ),
    list(list(
      id = "r", type = "col_condition",
      condition = list(A = list(`in` = members)), then = list(B = list(empty = FALSE))
    ))
  )
}

rt_passes <- function(specs, data) {
  dataset <- DTADataSetTabular(id = "d", specs = specs, tables = list(t = data))
  capture.output(dataset <- check(dataset, quiet = TRUE, persist = FALSE))
  validation_status(dataset)$ok
}

# ---- the YAML editor of the app ---------------------------------------------

test_that("the YAML editor keeps every digit of a bound and of a permitted value", {
  bound <- 12345678 / 1e8
  expect_identical(rt_yaml_editor(rt_range(bound, 1))@rules[[1]]@min, bound)
  expect_identical(rt_yaml_editor(rt_range(0, 2147483648))@rules[[1]]@max, 2147483648)
  expect_identical(rt_yaml_editor(rt_range(0, 123456789123 / 1000))@rules[[1]]@max, 123456789123 / 1000)
  expect_identical(
    as.numeric(unlist(rt_yaml_editor(rt_num(values = c(bound, 1)))@columns$A@values)), c(bound, 1)
  )

  dataset <- app_fn("dta_dataset_to_yaml_text")(rt_document(rt_range(bound, 1)), "d")
  expect_match(dataset$value, "min: 0.12345678\n", fixed = TRUE)
})

test_that("the YAML editor and a JSON file keep the missing member of an `in` list", {
  missing_a <- data.frame(A = NA_character_, B = NA_character_)
  original <- rt_missing_member()
  expect_false(rt_passes(original, missing_a))
  expect_false(rt_passes(rt_yaml_editor(original), missing_a))
  expect_false(rt_passes(rt_json(original), missing_a))

  only_missing <- rt_missing_member(list(NULL))
  expect_false(rt_passes(rt_yaml_editor(only_missing), missing_a))
  expect_false(rt_passes(rt_json(only_missing), missing_a))
  expect_true(rt_passes(rt_json(only_missing), data.frame(A = "x", B = NA_character_)))
})

# ---- JSON ---------------------------------------------------------------------

test_that("a missing member given as NA is written to JSON as null", {
  specs <- rt_num(list(DTARuleColCondition(
    id = "r", condition = list(A = list(`in` = c(5, NA))), then = list(A = list(empty = FALSE))
  )))
  f <- withr::local_tempfile(fileext = ".json")
  write_columns_to_json(specs, f)
  rule <- jsonlite::fromJSON(f, simplifyVector = FALSE)$rules[[1]]
  expect_identical(rule$condition$A[["in"]], list(5L, NULL))
  expect_no_error(import_specs_from_json(f))
})

test_that("the open side of a range rule comes back from JSON open", {
  upper <- rt_json(rt_range(0, Inf))@rules[[1]]
  expect_identical(c(upper@min, upper@max), c(0, Inf))
  lower <- rt_json(rt_range(-Inf, 1))@rules[[1]]
  expect_identical(c(lower@min, lower@max), c(-Inf, 1))
})

test_that("a specification file with an unknown or repeated top-level key is refused", {
  rule <- '{"id":"r","type":"col_range","columns":"A","min":0,"max":1}'
  json <- withr::local_tempfile(fileext = ".json")
  writeLines(sprintf('{"columns":[{"id":"A","type":"SAS Num"}],"rule":[%s]}', rule), json)
  err <- expect_error(import_specs_from_json(json), class = "dta_dataset_unknown_key")
  expect_identical(err$keys, "rule")

  writeLines(sprintf('{"columns":[{"id":"A","type":"SAS Num"}],"rules":[],"rules":[%s]}', rule), json)
  expect_error(import_specs_from_json(json), class = "dta_duplicate_key")

  yaml <- withr::local_tempfile(fileext = ".yaml")
  columns <- c("columns:", "- id: A", "  type: SAS Num")
  rules <- c("- id: r", "  type: col_range", "  columns: A", "  min: 0", "  max: 1")
  writeLines(c(columns, "rule:", rules), yaml)
  err <- expect_error(import_specs_from_yaml(yaml), class = "dta_dataset_unknown_key")
  expect_identical(err$keys, "rule")

  # A standalone dataset file is read for its columns and rules.
  writeLines(c("id: d", "type: tabular", "files: {filename: a.csv, type: csv}", columns, "rules:", rules), yaml)
  expect_length(import_specs_from_yaml(yaml)@rules, 1L)
})

# ---- Word -----------------------------------------------------------------------

rt_word_pattern <- function(pattern) {
  f <- withr::local_tempfile(fileext = ".docx")
  specs <- DTAColumnSpecCollection(columns = list(
    A = DTAColumnSpec(id = "A", type = "SAS Char", pattern = pattern)
  ))
  export_specs_table(specs, f, quiet = TRUE)
  columns_specs_from_word(f)@columns$A@pattern
}

test_that("a pattern comes back from a Word table with its quotes, spaces and semicolons", {
  for (pattern in c("\"A\"", "'A'", "^a$|^b ", " ^A$", "A\"$", "^a;b$", "\"a\";\"b\"", "^\\d+$")) {
    expect_identical(rt_word_pattern(pattern), pattern)
  }
})

test_that("a pattern or text that a Word cell cannot carry is refused", {
  expect_error(rt_word_pattern("^a\nb$"), regexp = "line break", class = "dta_word_export_error")

  marked <- DTAColumnSpecCollection(columns = list(A = DTAColumnSpec(
    id = "A", type = "SAS Char", pattern = "^x$", description = "See #@pattern: below"
  )))
  f <- withr::local_tempfile(fileext = ".docx")
  expect_error(export_specs_table(marked, f, quiet = TRUE), class = "dta_word_export_error")
  # A description alone would add a constraint the column does not have.
  described <- DTAColumnSpecCollection(columns = list(A = DTAColumnSpec(
    id = "A", type = "SAS Char", description = "See #@values: A;B"
  )))
  expect_error(export_specs_table(described, f, quiet = TRUE), class = "dta_word_export_error")
  expect_false(file.exists(f))
})

# ---- an inline dataset of a creation template ---------------------------------

test_that("a document built from a template keeps every digit of an inline dataset", {
  bound <- 12345678 / 1e8
  dataset <- app_fn("dta_template_inline_dataset")(list(
    id = "d", type = "tabular", files = list(filename = "a.csv", type = "csv"),
    columns = list(list(id = "A", type = "SAS Num")),
    rules = list(list(id = "r", type = "col_range", columns = "A", min = bound, max = 2147483648))
  ))
  expect_identical(dataset@specs@rules[[1]]@min, bound)
  expect_identical(dataset@specs@rules[[1]]@max, 2147483648)
})

# ---- the column form of the app -------------------------------------------------

# Open column A in the form and save it; `edit` changes what the form holds.
rt_form <- function(column, edit = identity) {
  document <- rt_document(DTAColumnSpecCollection(columns = list(A = column)))
  form <- edit(app_fn("dta_column_fields")(document, "d", "A"))
  app_fn("dta_set_column")(
    document, "d",
    id = form$id, label = form$label, backend = form$backend, type = form$type,
    format = form$format, length = form$length, nullable = form$nullable,
    values = strsplit(form$values, "\n", fixed = TRUE)[[1]],
    # A one-line text box drops line breaks.
    pattern = gsub("\n", "", form$pattern), description = form$description, old_id = "A"
  )
}

rt_form_column <- function(...) {
  saved <- rt_form(...)
  expect_true(saved$ok, info = saved$error)
  datasets(saved$value, "d")@specs@columns$A
}

test_that("saving the column form unchanged changes no permitted value and no pattern", {
  char <- function(...) DTAColumnSpec(id = "A", type = "SAS Char", nullable = TRUE, ...)
  num <- function(...) DTAColumnSpec(id = "A", type = "SAS Num", nullable = TRUE, ...)

  expect_identical(rt_form_column(char(values = c(" a", "b ")))@values, c(" a", "b "))
  expect_identical(rt_form_column(char(values = c("a\nb", "c")))@values, c("a\nb", "c"))
  expect_identical(rt_form_column(char(values = c("", "b")))@values, c("", "b"))
  expect_identical(rt_form_column(char(pattern = "^a\nb$"))@pattern, "^a\nb$")
  expect_identical(rt_form_column(num(values = c(100000, 1)))@values, c(100000, 1))
  # 0.1 + 0.2, the double after the one nearest to 0.3.
  above <- 5404319552844596 / 2^54
  expect_identical(rt_form_column(num(values = c(above, 1)))@values, c(above, 1))
  expect_identical(rt_form_column(DTAColumnSpec(id = "A", values = 100000))@values, 100000)
})

test_that("adding a permitted value in the column form keeps the others as they were", {
  add <- function(line) {
    function(form) {
      form$values <- paste(form$values, line, sep = "\n")
      form
    }
  }
  char <- DTAColumnSpec(id = "A", type = "SAS Char", values = c(" a", "b"))
  expect_identical(rt_form_column(char, add("  c "))@values, c(" a", "b", "c"))

  above <- 5404319552844596 / 2^54
  num <- DTAColumnSpec(id = "A", type = "SAS Num", values = c(above, 100000))
  expect_identical(rt_form_column(num, add("2"))@values, c(above, 100000, 2))

  broken <- DTAColumnSpec(id = "A", type = "SAS Char", values = c("a\nb", "c"))
  refused <- rt_form(broken, add("d"))
  expect_false(refused$ok)
  expect_match(refused$error, "line break", fixed = TRUE)
  cleared <- rt_form_column(broken, function(form) {
    form$values <- ""
    form
  })
  expect_null(cleared@values)
})
