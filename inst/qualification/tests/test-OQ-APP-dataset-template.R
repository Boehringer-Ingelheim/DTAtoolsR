# Options of a dataset template that nothing answers (REQ-APP-071).
#
# Building a dataset from a dataset template is application code (white-box).
# The expected values are the ones written into the fixture below.

test_that("OQ-APP-090 | an unanswered dataset-template option without a default leaves its target alone | REQ-APP-071 | tags: white-box", {
  qapp_skip_unless_app_installed()
  path <- file.path(qa_tempdir(), "records.dta-dataset-template.yaml")
  writeLines(c(
    "kind: dta_dataset_template", "id: records", 'version: "1.0"',
    "options:",
    "  - {id: vendor, type: text, target: dataset.columns.GFNAM.values}",
    "dataset:",
    "  id: records",
    "  type: tabular",
    "  files: {filename: records.tsv, type: tsv}",
    "  columns:",
    "    - {id: GFNAM, type: SAS Char, values: [ExternalSupplierName]}"
  ), path)
  def <- qapp_fn("read_dataset_template")(path)$value
  build <- qapp_fn("build_dataset_from_template")

  unanswered <- build(def)
  qa_step("the permitted values are the ones the template wrote", "ExternalSupplierName", unlist(unanswered$value$dataset$columns[[1]]$values))

  answered <- build(def, selections = list(vendor = "Acme"))
  qa_step("a selected value is still written", "Acme", unlist(answered$value$dataset$columns[[1]]$values))
})

test_that("OQ-APP-107 | an unanswered option of a dataset template writes every value of its default and applies the effects of each | REQ-TMPL-088 | tags: white-box", {
  qapp_skip_unless_app_installed()
  path <- file.path(qa_tempdir(), "codes.dta-dataset-template.yaml")
  writeLines(c(
    "kind: dta_dataset_template", "id: codes", "version: \"1.0\"",
    "options:", "  - {id: codes, type: text, target: dataset.columns.X.values, default: [A, B]}",
    "dataset:", "  id: ds1", "  type: tabular", "  files: {filename: x.csv, type: csv}",
    "  columns:", "    - {id: X, type: SAS Char}"
  ), path)
  def <- qapp_fn("read_dataset_template")(path)$value
  built <- qapp_fn("build_dataset_from_template")(def)
  qa_check("the dataset is built", isTRUE(built$ok))
  qa_step("and its column permits both values", c("A", "B"), as.character(unlist(built$value$dataset$columns[[1]]$values)))

  writeLines(c(
    "kind: dta_dataset_template", "id: branches", "version: \"1.0\"",
    "options:", "  - id: o", "    type: select", "    choices: [a, b]", "    default: [a, b]",
    "    effects:", "      a: [{path: dataset.label, value: LA}]", "      b: [{path: dataset.description, value: DB}]",
    "dataset:", "  id: ds1", "  type: tabular", "  files: {filename: x.csv, type: csv}",
    "  columns:", "    - {id: X, type: SAS Char}"
  ), path)
  dataset <- qapp_fn("build_dataset_from_template")(qapp_fn("read_dataset_template")(path)$value)$value$dataset
  qa_step("the effect of the first value is applied", "LA", dataset$label)
  qa_step("and that of the second", "DB", dataset$description)
})
