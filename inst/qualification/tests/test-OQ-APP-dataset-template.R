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
