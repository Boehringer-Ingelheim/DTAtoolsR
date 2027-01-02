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

test_that("OQ-APP-114 | a creation template's choices and numeric text defaults reach the document in the declared type | REQ-TMPL-089 | tags: white-box", {
  app <- qapp_skip_unless_app_installed()
  root <- qa_tempdir()
  dir.create(file.path(root, "templates"))
  path <- file.path(root, "templates", "typed.dta-template.yaml")
  writeLines(c(
    "kind: dta_creation_template", "id: typed", "version: \"1.0\"", "label: Typed",
    "base:", "  metadata:", "    title: Typed",
    "datasets:",
    "  - id: d", "    name: d", "    type: tabular",
    "    files: {filename: '^d[0-9]\\.csv$', pattern: true, type: csv}",
    "    columns:", "      - {id: A, type: SAS Char, nullable: false}",
    "options:",
    "  - {id: count, type: select, choices: [1, 8], target: datasets.d.files.min_number_of_files}",
    "  - {id: blind, type: select, choices: [yes, no], target: metadata.transmission.blinded_transfer}",
    "  - {id: ver, type: text, default: 2, target: metadata.title}",
    "  - {id: kind, type: text, default: 100000, target: metadata.transmission.type}",
    "  - {id: extent, type: select, default: 0.0001, choices: [0.001, 0.0001], effects: {0.001: {path: metadata.header, value: ONE}, 0.0001: {path: metadata.header, value: TWO}, __selection__: {path: metadata.transmission.extent, value: __selection__}}}",
    "  - {id: check, type: select, choices: [yes, no], target: metadata.transmission.checksum}"
  ), path)

  found <- validate_template(root)
  qa_step("the template has no error", 0L, sum(found$severity == "error"))

  def <- yaml::read_yaml(path)
  shiny::testServer(app, {
    session$setInputs(tmpl_opt_count = "8", tmpl_opt_blind = "FALSE", tmpl_opt_ver = "2", tmpl_opt_kind = "100000", tmpl_opt_extent = "1e-04", tmpl_opt_check = "TRUE")
    chosen <- collect_template_selections(def)
    qa_step("a whole number is handed over as one", 8L, chosen$count)
    qa_step("a yes/no choice as a boolean", FALSE, chosen$blind)

    created <- qapp_fn("create_dta_from_template")(def, path, selections = chosen)
    qa_check("the document is created", isTRUE(created$ok))
    qa_step("the dataset asks for that many files", 8, as.numeric(created$value@datasets[["d"]]@files[[1]]@min_number_of_files))
    qa_step("the transfer is not blinded", FALSE, created$value@metadata@transmission$blinded_transfer)
    qa_step("the title is the number's text", "2", created$value@metadata@title)
    qa_step("and what a text option puts into the metadata is text", "100000", created$value@metadata@transmission$type)
    qa_step("a yes/no choice for a text field is its text", "TRUE", created$value@metadata@transmission$checksum)
    qa_step("the effect of a decimal choice is applied", "TWO", created$value@metadata@header)
  })
})

test_that("OQ-APP-115 | a large unquoted number and a default with several values reach the document as written | REQ-TMPL-089 REQ-TMPL-090 | tags: white-box", {
  qapp_skip_unless_app_installed()
  root <- qa_tempdir()
  dir.create(file.path(root, "templates"))
  path <- file.path(root, "templates", "numbers.dta-template.yaml")
  build <- function(phone, option) {
    writeLines(c(
      "kind: dta_creation_template", "id: numbers", "version: \"1.0\"",
      "base:", "  metadata:", "    title: T", sprintf("    supplier: {contacts: [{name: J, phone: %s}]}", phone),
      "datasets: [{id: d, type: tabular, files: {filename: d.csv, type: csv}, columns: [{id: A, type: SAS Char}]}]",
      "options:", sprintf("  - {id: o, type: text, default: [Ann, Bob], target: %s}", option)
    ), path)
    read <- qapp_fn("read_dta_creation_template")(path)
    qapp_fn("create_dta_from_template")(read$value, path)
  }
  several <- "metadata.authorized_for_corrections"
  for (number in c("2147483648", "4915112345678", "-4915112345678", "9007199254740993", "12345678901234567890")) {
    created <- build(number, several)
    qa_step(paste("the document holds", number), number, created$value@metadata@supplier$contacts[[1]]$phone)
  }
  qa_step("both values of the default are written", c("Ann", "Bob"), created$value@metadata@authorized_for_corrections)
  qa_check("a field that takes one value refuses them", isFALSE(build("\"1\"", "metadata.title")$ok))

  party <- file.path(root, "p.dta-party.yaml")
  writeLines(c(
    "kind: dta_party_profile", "id: p", "version: \"1.0\"", "role: supplier", "contacts: [{name: J, phone: 4915112345678}]"
  ), party)
  profile <- qapp_fn("read_party_profile")(party)$value
  dta <- qapp_fn("apply_party_profile")(DTA(datasets = list()), "metadata.supplier", profile)
  qa_step("and so does the number of a party profile", "4915112345678", dta@metadata@supplier$contacts[[1]]$phone)
})
