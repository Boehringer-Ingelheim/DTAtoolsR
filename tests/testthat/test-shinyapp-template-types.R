# A value chosen or preset in a creation template reaches the document in the
# type the template declares.

skip_if_not_installed("shiny")
skip_if_not_installed("bslib")
skip_if_not_installed("DT")
skip_if_not_installed("shinyjs")

typed_library <- function(options, base = character(0), env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(root, "templates"))
  path <- file.path(root, "templates", "typed.dta-template.yaml")
  writeLines(c(
    "kind: dta_creation_template", "id: typed", "version: \"1.0\"", "label: Typed",
    "base:", "  metadata:", "    title: Typed", base,
    "datasets:",
    "  - id: d", "    name: d", "    type: tabular",
    "    files: {filename: '^d[0-9]\\.csv$', pattern: true, type: csv}",
    "    columns:", "      - {id: A, type: SAS Char, nullable: false}",
    "options:", options
  ), path)
  list(root = root, path = path, def = yaml::read_yaml(path))
}

typed_choice_options <- c(
  "  - {id: count, type: select, choices: [1, 8], target: datasets.d.files.min_number_of_files}",
  "  - {id: regex, type: select, choices: [yes, no], target: datasets.d.files.pattern}",
  "  - {id: blind, type: select, choices: [yes, no], target: metadata.transmission.blinded_transfer}",
  "  - {id: ver, type: select, choices: [2, 3], target: metadata.version}",
  "  - {id: preset, type: text, default: 100000, target: metadata.transmission.type}"
)

test_that("the dialog returns a choice in the type the template declares", {
  lib <- typed_library(typed_choice_options)

  shiny::testServer(app_server_dir(), {
    # What the browser hands back: the text of the chosen rows.
    session$setInputs(
      tmpl_opt_count = "8", tmpl_opt_regex = "TRUE", tmpl_opt_blind = "TRUE",
      tmpl_opt_ver = "3", tmpl_opt_preset = "100000"
    )
    chosen <- collect_template_selections(lib$def)
    expect_identical(chosen$count, 8L)
    expect_identical(chosen$regex, TRUE)
    expect_identical(chosen$blind, TRUE)
    expect_identical(chosen$ver, 3L)
    expect_identical(chosen$preset, 100000L)

    created <- app_fn("create_dta_from_template")(lib$def, lib$path, selections = chosen)
    expect_null(created$error)
    dta <- created$value
    expect_equal(dta@datasets[["d"]]@files[[1]]@min_number_of_files, 8)
    expect_true(dta@datasets[["d"]]@files[[1]]@pattern)
    expect_true(dta@metadata@transmission$blinded_transfer)
    expect_identical(dta@metadata@version, "3")
    expect_identical(dta@metadata@transmission$type, "100000")

    # A blank row and a typed text that is no choice stay what they are.
    session$setInputs(tmpl_opt_blind = "__blank__", tmpl_opt_preset = "by hand")
    chosen <- collect_template_selections(lib$def)
    expect_identical(chosen$blind, "")
    expect_identical(chosen$preset, "by hand")
  })
})

test_that("validate_template() builds each listed answer in its declared type", {
  lib <- typed_library(typed_choice_options[1:2])
  found <- DTAtools::validate_template(lib$root)
  expect_identical(found$code[found$severity == "error"], character(0))
})

test_that("a number as the default of a text field is taken as its text", {
  lib <- typed_library("  - {id: t, type: text, default: 1, target: metadata.title}")
  found <- DTAtools::validate_template(lib$root)
  expect_identical(found$code[found$severity == "error"], character(0))

  created <- app_fn("create_dta_from_template")(lib$def, lib$path)
  expect_null(created$error)
  expect_identical(created$value@metadata@title, "1")
})

test_that("a number or yes/no becomes text in every metadata field and file key that holds text", {
  keys <- DTAtools:::.dta_metadata_keys
  contact <- setdiff(keys$contact, c("signature", "reviewer", "backup"))
  # Every scalar field the class has but the date, so that a new one is here too.
  paths <- c(
    setdiff(app_fn("dta_template_metadata_fields")(), c("date", app_fn("dta_template_list_fields")())),
    paste0("transmission.", setdiff(keys$transmission, c("test_upload", "blinded_transfer"))),
    paste0("supplier.affiliation.", keys$affiliation),
    paste0("receiver.contacts.1.", contact),
    "study.id", "study.protocol_id"
  )
  apply <- app_fn("apply_template_metadata_path")
  written <- function(path, value) {
    md <- DTAtools::metadata(apply(DTAtools::DTA(datasets = list()), paste0("metadata.", path), value))
    parts <- strsplit(path, ".", fixed = TRUE)[[1]]
    out <- S7::prop(md, parts[[1]])
    for (k in parts[-1]) out <- out[[if (grepl("^[0-9]+$", k)) as.integer(k) else k]]
    out
  }
  for (path in paths) {
    expect_identical(written(path, 4989123L), "4989123", info = path)
    expect_identical(written(path, TRUE), "TRUE", info = path)
  }

  # A map written whole, and the keys that are no text.
  expect_identical(written("sections.ret", list(title = 5L, text = FALSE)), list(title = "5", text = "FALSE"))
  contacts <- written("supplier.contacts", list(list(phone = 4989123L, signature = TRUE)))
  expect_identical(contacts, list(list(phone = "4989123", signature = TRUE)))
  expect_identical(written("transmission.blinded_transfer", FALSE), FALSE)

  as_text <- app_fn("dta_template_as_text")
  non_text <- c("pattern", "min_number_of_files", "max_number_of_files", "has_header")
  for (key in setdiff(DTAtools:::dta_file_entry_keys(), non_text)) {
    expect_identical(as_text(123L, key), "123", info = key)
  }
  for (key in non_text) expect_identical(as_text(1L, key), 1L, info = key)
})

test_that("a number or yes/no choice for a nested text field or a file name creates the document", {
  lib <- typed_library(c(
    "  - {id: extent, type: select, choices: [1, 2], target: metadata.transmission.extent}",
    "  - {id: checksum, type: select, choices: [yes, no], target: metadata.transmission.checksum}",
    "  - {id: file, type: select, choices: [123, 456], target: datasets.d.files.filename}"
  ))
  shiny::testServer(app_server_dir(), {
    session$setInputs(tmpl_opt_extent = "2", tmpl_opt_checksum = "TRUE", tmpl_opt_file = "456")
    chosen <- collect_template_selections(lib$def)
    created <- app_fn("create_dta_from_template")(lib$def, lib$path, selections = chosen)
    expect_null(created$error)
    expect_identical(created$value@metadata@transmission$extent, "2")
    expect_identical(created$value@metadata@transmission$checksum, "TRUE")
    expect_identical(created$value@datasets[["d"]]@files[[1]]@filename, "456")
  })
})

test_that("an effects key is matched however YAML names the number", {
  effects <- app_fn("collect_option_effects")
  for (key in c("0.001", "0.0001", "0.00001", "100000", "100000.0", "1.0e+5", "1.0e+15")) {
    opt <- yaml::yaml.load(sprintf("effects: {%s: [{path: metadata.header, value: x}]}", key))
    expect_length(effects(opt, yaml::yaml.load(key)), 1L)
  }
})

test_that("validate_template() refuses a number that reaches the version or the study identity", {
  errors <- function(options = character(0), base = character(0)) {
    found <- DTAtools::validate_template(typed_library(options, base)$root)
    found$code[found$severity == "error"]
  }
  option <- function(rest) sprintf("  - {id: o, %s}", rest)
  expect_identical(errors(base = "    version: 1.10"), "version_unquoted")
  expect_identical(errors(base = "    study: {id: 0123}"), "study_unquoted")
  expect_identical(errors(option("type: text, default: 1.0, target: metadata.version")), "version_unquoted")
  expect_identical(errors(option("type: text, default: 0123, target: metadata.study.id")), "study_unquoted")
  expect_identical(errors(option("type: select, default: 7, target: metadata.study.protocol_id")), "study_unquoted")
  expect_identical(errors(option("type: select, choices: [a], effects: {a: {path: metadata.version, value: 2}}")), "version_unquoted")
  quoted <- option("type: select, default: '1.10', choices: ['1.10', '2'], target: metadata.version")
  expect_identical(errors(quoted), character(0))
  history <- "    version_history: [{version: 1.10, date: '2025-01-01', changes: first}]"
  expect_identical(errors(base = history), "version_unquoted")
})

test_that("validate_template() refuses a yes/no or a decimal in any other text field", {
  errors <- function(options = character(0), base = character(0)) {
    found <- DTAtools::validate_template(typed_library(options, base)$root)
    found$code[found$severity == "error"]
  }
  option <- function(rest) sprintf("  - {id: o, %s}", rest)
  expect_identical(errors(option("type: text, default: No, target: metadata.header")), "text_unquoted")
  expect_identical(errors(base = "    sections: {s: {title: No, text: a}}"), "text_unquoted")
  expect_identical(errors(base = "    header: 1.10"), "text_unquoted")
  expect_identical(
    errors(option("type: select, choices: [a], effects: {a: {path: metadata.header, value: 2.0}}")),
    "text_unquoted"
  )
  expect_identical(errors(option("type: text, default: No, target: datasets.d.files.filename")), "text_unquoted")

  # A whole number, a boolean option, a listed choice and a key that is no text.
  expect_identical(errors(option("type: text, default: 7, target: metadata.header")), character(0))
  expect_identical(errors(option("type: boolean, default: yes, target: metadata.transmission.checksum")), character(0))
  listed <- option("type: select, default: no, choices: [yes, no], target: metadata.transmission.checksum")
  expect_identical(errors(listed), character(0))
  expect_identical(errors(option("type: text, default: No, target: metadata.transmission.blinded_transfer")), character(0))
})

test_that("a default with several values for a field that holds one is refused", {
  lib <- typed_library("  - {id: h, type: text, default: [1, 2], target: metadata.header}")
  created <- app_fn("create_dta_from_template")(lib$def, lib$path)
  expect_false(created$ok)
  expect_match(created$error, "several values", fixed = TRUE)
  expect_true("instantiate_failed" %in% DTAtools::validate_template(lib$root)$code)
})

test_that("a number a text option puts into the metadata is written as its text", {
  lib <- typed_library(c(
    "  - {id: preset, type: text, default: 100000, target: metadata.transmission.type}",
    "  - {id: flag, type: select, choices: [true, false], target: metadata.title}"
  ))

  # Unanswered: the default.
  created <- app_fn("create_dta_from_template")(lib$def, lib$path)
  expect_null(created$error)
  expect_identical(created$value@metadata@transmission$type, "100000")

  shiny::testServer(app_server_dir(), {
    session$setInputs(tmpl_opt_preset = "100000", tmpl_opt_flag = "TRUE")
    chosen <- collect_template_selections(lib$def)
    created <- app_fn("create_dta_from_template")(lib$def, lib$path, selections = chosen)
    expect_null(created$error)
    expect_identical(created$value@metadata@transmission$type, "100000")
    expect_identical(created$value@metadata@title, "TRUE")
  })
})

test_that("a number is shown and matched in plain digits", {
  shown <- app_fn("render_template_option_input")(list(id = "n", type = "text", default = 100000))
  expect_match(as.character(shown), 'value="100000"', fixed = TRUE)

  opt <- list(effects = list("100000" = list(list(path = "metadata.header", value = "big"))))
  expect_length(app_fn("collect_option_effects")(opt, 100000), 1L)
})
