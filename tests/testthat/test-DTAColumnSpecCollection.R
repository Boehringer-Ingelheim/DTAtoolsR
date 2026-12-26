test_that("Import specs from YAML file", {
  specs <- import_specs_from_yaml(system.file("extdata", "gf_dataset.yaml", package = "DTAtools"))
  expect_s3_class(specs, "DTAtools::DTAColumnSpecCollection")
  expect_named(specs, c(
    "STUDYID", "DOMAIN", "SUBJIDN", "GFGRPID", "GFREFID", "GFTESTCD", "GFTEST", "GFTSTDTL",
    "GFCAT", "GFORRES", "GFORRESU", "GFORREF", "GFRESCAT", "GFGENREF", "GFSYM", "GFGENLOC", "GFGENSR", "GFSEQID", "GFPVRID", "GFSTAT", "GFREASND",
    "GFNAM", "GFSPEC", "MATRIX", "GFMETHOD", "GFANMETH", "VISIT", "GFDTC", "GFTPT", "GFTPTREF", "GFTPTNUM", "GFSIGDTL", "SWVER"
  ))
  expect_equal(specs@columns$VISIT@values, c("VISIT 02", "VISIT 05"))
  expect_equal(class(specs@columns[[1]]), c("DTAtools::DTAColumnSpec", "S7_object"))
  expect_equal(class(specs@rules[[1]]), c("DTAtools::DTARuleColCondition", "DTAtools::DTARule", "S7_object"))
  expect_equal(class(specs@rules[[3]]), c("DTAtools::DTARuleColUnique", "DTAtools::DTARule", "S7_object"))
  expect_equal(class(specs@rules[[1]]), c("DTAtools::DTARuleColCondition", "DTAtools::DTARule", "S7_object"))
  expect_equal(class(specs@rules[[1]]), c("DTAtools::DTARuleColCondition", "DTAtools::DTARule", "S7_object"))
})

test_that("Specs to list conversion", {
  specs <- import_specs_from_yaml(system.file("extdata", "gf_dataset.yaml", package = "DTAtools"))

  specs_list <- as.list(specs)
  expect_type(specs_list, "list")

  specs_converted <- specs_from_list(specs_list$columns, specs_list$rules)
  expect_s3_class(specs_converted, "DTAtools::DTAColumnSpecCollection")

  expect_equal(specs_converted, specs)
})


test_that("DTAColumnSpecCollection stores and retrieves specs", {
  col1 <- create_example_DTAColumnSpec(1)
  col2 <- create_example_DTAColumnSpec(2)

  specs <- DTAColumnSpecCollection(
    columns = list(STUDYID = col1, VISIT = col2)
  )

  expect_s3_class(specs, "DTAtools::DTAColumnSpecCollection")
  expect_named(specs, c("STUDYID", "VISIT"))

  expect_equal(specs@columns[[1]], col1)
  expect_equal(specs@columns[[2]], col2)
})

test_that("a duplicated column id is rejected rather than silently shadowed", {
  spec <- function(id, pattern) {
    DTAColumnSpec(id = id, type = "SAS Char", length = 8, pattern = pattern)
  }

  # `colspec()` looks a column up with `[[`, which returns the FIRST match, so
  # the second definition used to be invisible to every consumer that goes by
  # id -- while the column spec axis, which iterates the list, evaluated the
  # same table column against both.
  expect_error(
    DTAColumnSpecCollection(
      columns = list(spec("SUBJID", "^A"), spec("SUBJID", "^B")),
      rules = list()
    ),
    "unique"
  )
})

test_that("permitted values a YAML parser turned into numbers are flagged", {
  # `values: [1.10, 2.00]` unquoted arrives as 1.1 and 2, and a text column
  # compares them as text -- so the data the author meant to allow, "1.10",
  # would fail with no hint as to why. The spelling is gone by the time the
  # parser hands the list over, so the only honest move is to say so.
  columns <- list(list(
    id = "VERSION",
    type = "SAS Char",
    length = 8,
    values = c(1.10, 2.00)
  ))

  expect_warning(specs_from_list(columns), "read as numbers")

  # A number beside text in one list: the constructor turns it into text, so
  # only the values as written still show it.
  columns_mixed <- columns
  columns_mixed[[1]]$values <- list(7L, "A")
  expect_warning(specs_from_list(columns_mixed), "read as numbers")

  # Quoted values are exactly what the author wanted, and say nothing.
  columns_quoted <- columns
  columns_quoted[[1]]$values <- c("1.10", "2.00")
  expect_no_warning(specs_from_list(columns_quoted))

  # A column with no declared type is not a text column, so its numeric
  # values are not flagged either.
  columns_untyped <- list(list(id = "VISIT", values = c(1, 2)))
  expect_no_warning(specs_from_list(columns_untyped))
})

test_that("specs_from_list(NULL) means no columns declared, not an error", {
  # An absent `columns:` key is not a specification error -- it is what the
  # serializer itself writes for a dataset with no columns (see
  # dta_dataset_to_list() in the Shiny app). Rejecting NULL here made the
  # package unable to read YAML it had itself just produced.
  specs <- specs_from_list(NULL)

  expect_s3_class(specs, "DTAtools::DTAColumnSpecCollection")
  expect_length(specs@columns, 0)
})

test_that("dta_dataset_from_list() builds a tabular dataset with no columns", {
  # Reachable by deleting a dataset's last column in the app's column editor,
  # and by every newly added dataset, which starts with none.
  ds <- dta_dataset_from_list(list(id = "d", type = "tabular"))

  expect_s3_class(ds, "DTAtools::DTADataSetTabular")
  expect_length(ds@specs@columns, 0)
})

test_that("a tabular dataset with no columns survives a full DTA YAML round trip", {
  # Regression guard: serialize the list shape a columnless dataset actually
  # produces (no `columns:` key at all, matching dta_dataset_to_list() in
  # inst/shiny/dta_app/R/utils_dta.R) and confirm the package can read its own
  # output back.
  dta_list <- list(
    metadata = list(title = "Round trip", version = "1.0"),
    datasets = list(
      list(id = "empty_ds", type = "tabular")
    )
  )
  yaml_text <- yaml::as.yaml(dta_list)

  expect_false(grepl("columns", yaml_text, fixed = TRUE))

  dta <- dta_from_list(yaml::yaml.load(yaml_text))

  expect_s3_class(dta, "DTAtools::DTA")
  ds <- datasets(dta, "empty_ds")
  expect_s3_class(ds, "DTAtools::DTADataSetTabular")
  expect_length(ds@specs@columns, 0)
})

test_that("print() survives a column id containing braces", {
  # column_preview() joins ids with str_flatten_comma() (plain concatenation,
  # not glue interpolation) and print() interpolates the joined result as one
  # value (`{col_preview}`), so a brace in a column id is already safe -- this
  # pins that against a future regression.
  col <- DTAColumnSpec(id = "A{B}", type = "SAS Char")
  specs <- DTAColumnSpecCollection(columns = list(col))

  out <- capture.output(print(specs), type = "message")
  expect_true(any(grepl("A{B}", out, fixed = TRUE)))
})

# ---- review fixes ----------------------------------------------------------

test_that("assigning an unnamed @columns list is rejected by the validator", {
  coll <- create_example_DTAColumnSpecCollection(1)
  expect_error(
    {
      coll@columns <- unname(coll@columns)
    },
    regexp = "must be named"
  )
})

test_that("create_example_DTAColumnSpecCollection selects by value, not by position", {
  expect_error(
    create_example_DTAColumnSpecCollection(4),
    regexp = "No example available"
  )
  expect_s3_class(create_example_DTAColumnSpecCollection(2), "S7_object")
})

test_that("the example constructors reject a non-scalar index by class", {
  expect_error(create_example_DTAColumnSpecCollection(c(1, 2)), class = "dta_example_index_invalid")
  expect_error(create_example_DTAColumnSpec(c(1, 2)), class = "dta_example_index_invalid")
  expect_s7_class(create_example_DTAColumnSpecCollection(1), DTAColumnSpecCollection)
})

test_that("a specification file that does not exist is refused naming the path, for YAML and JSON", {
  path <- file.path(tempfile("no-such-dir-"), "specs-to-import.yaml")
  for (read in list(import_specs_from_yaml, import_specs_from_json)) {
    err <- expect_error(read(path), class = "dta_file_not_found")
    expect_true(grepl("specs-to-import.yaml", conditionMessage(err), fixed = TRUE))
  }
})

test_that("the specification readers read what their parser reads without a plain path", {
  yaml <- tempfile(fileext = ".yaml")
  writeLines(c("columns:", "  A:", "    id: A", "    type: SAS Char"), yaml)
  json <- '{"columns":{"A":{"id":"A","type":"SAS Char"}}}'
  url <- paste0("file://", if (.Platform$OS.type == "windows") "/", normalizePath(yaml, winslash = "/"))

  inputs <- list(
    function() import_specs_from_yaml(url),
    function() import_specs_from_yaml(file(yaml)),
    function() import_specs_from_json(json),
    function() import_specs_from_json(c("{", sub("^\\{", "", json)))
  )
  for (read in inputs) {
    specs <- suppressMessages(read())
    expect_identical(names(specs@columns), "A")
  }
})

test_that("JSON text is read whatever stands before its first brace", {
  json <- '{"columns":{"A":{"id":"A","type":"SAS Char"}}}'
  read <- function(text) names(suppressMessages(import_specs_from_json(text))@columns)

  expect_identical(read(c("", json)), "A")
  expect_identical(read(paste("/* export */", json)), "A")
  expect_identical(read(paste(json, "// from x.json")), "A")
  # jsonlite reads past a byte-order mark and says so.
  expect_warning(marked <- read(paste0("\ufeff", json)), "byte-order-mark")
  expect_identical(marked, "A")
})

test_that("a missing JSON file whose name holds braces is still not found", {
  names <- c(
    "[draft].json", "{study}.JSON", "{a}", "[a]", "{a}.txt", "{study}/spec",
    "[v1] spec.json.bak", "\"C:/quoted/spec.json\""
  )
  for (name in names) {
    expect_error(import_specs_from_json(name), class = "dta_file_not_found")
  }
})

test_that("a specification reader refuses no path or two with a package error", {
  for (read in list(import_specs_from_yaml, import_specs_from_json)) {
    for (bad in list(character(0), c("a", "b"), NULL, 1)) {
      expect_error(read(bad), class = "dta_file_argument_invalid")
    }
  }
})

test_that("a key that merely begins with columns or rules is not read as that section", {
  yaml <- withr::local_tempfile(fileext = ".yaml")
  json <- withr::local_tempfile(fileext = ".json")
  writeLines(c("columns_draft:", "  - {id: A, type: SAS Char}"), yaml)
  expect_error(import_specs_from_yaml(yaml), "must contain a 'columns' section")
  writeLines('{"columns_draft": [{"id": "A", "type": "SAS Char"}]}', json)
  expect_error(import_specs_from_json(json), "must contain a 'columns' section")

  writeLines(c(
    "columns:", "  - {id: A, type: SAS Num}",
    "rules_draft:", "  - {id: r, type: col_range, columns: A, min: 1}"
  ), yaml)
  # Not read as `rules`, and not ignored either: the rules under it would be lost.
  expect_error(import_specs_from_yaml(yaml), "rules_draft", class = "dta_dataset_unknown_key")
  writeLines(
    '{"columns": [{"id": "A", "type": "SAS Num"}], "rules_draft": [{"id": "r", "type": "col_range", "columns": "A", "min": 1}]}',
    json
  )
  expect_error(import_specs_from_json(json), "rules_draft", class = "dta_dataset_unknown_key")
})

test_that("the JSON Schema of a collection describes a row as an object that holds its columns and no other", {
  schema <- function(...) {
    jsonlite::fromJSON(as_json_schema(DTAColumnSpecCollection(columns = list(...))), simplifyVector = FALSE)
  }
  two <- schema(DTAColumnSpec(id = "A", type = "SAS Num"), DTAColumnSpec(id = "B", type = "SAS Char"))
  expect_identical(two$type, "array")
  expect_identical(two$items$type, "object")
  expect_identical(names(two$items$properties), c("A", "B"))
  expect_identical(two$items$required, list("A", "B"))
  expect_identical(two$items$additionalProperties, FALSE)

  # No column declared: check() then checks nothing, so nothing is forbidden.
  none <- schema()
  expect_identical(none$items$type, "object")
  expect_false("additionalProperties" %in% names(none$items))
})

test_that("the JSON Schema of a matrix's row labels admits its data columns when asked to", {
  dta <- suppressMessages(read_dta_from_yaml(system.file("extdata", "matrix_dta.yaml", package = "DTAtools")))
  header <- strsplit(
    readLines(system.file("extdata", "matrix_gene_counts.tsv", package = "DTAtools"), n = 1), "\t"
  )[[1]]
  specs <- dta[["gene_counts"]]@specs
  # The premise: the file has columns that the collection does not declare.
  expect_gt(length(header), length(names(specs)))

  items <- function(...) jsonlite::fromJSON(as_json_schema(specs, ...), simplifyVector = FALSE)$items
  expect_identical(items(additional_columns = TRUE)$additionalProperties, TRUE)
  expect_identical(items(additional_columns = TRUE)$required, as.list(names(specs)))
  # Without it the schema refuses the data columns, and says so.
  expect_warning(refusing <- items(), class = "dta_schema_data_columns_refused")
  expect_identical(refusing$additionalProperties, FALSE)
  expect_no_warning(items(additional_columns = TRUE))
  # A tabular collection declares all of its columns: nothing to say.
  expect_no_warning(as_json_schema(create_example_DTAColumnSpecCollection()))
  for (bad in list(NA, "yes", c(TRUE, FALSE), NULL)) {
    expect_error(as_json_schema(specs, additional_columns = bad), "must be .*TRUE.* or .*FALSE")
  }
})
