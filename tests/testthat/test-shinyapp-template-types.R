# A value chosen or preset in a creation template reaches the document in the
# type the template declares.

skip_if_not_installed("shiny")
skip_if_not_installed("bslib")
skip_if_not_installed("DT")
skip_if_not_installed("shinyjs")

typed_library <- function(options, env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(root, "templates"))
  path <- file.path(root, "templates", "typed.dta-template.yaml")
  writeLines(c(
    "kind: dta_creation_template", "id: typed", "version: \"1.0\"", "label: Typed",
    "base:", "  metadata:", "    title: Typed",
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
  lib <- typed_library(c(
    "  - {id: t, type: text, default: 1, target: metadata.title}",
    "  - {id: s, type: text, default: 1199, target: metadata.study.id}"
  ))
  found <- DTAtools::validate_template(lib$root)
  expect_identical(found$code[found$severity == "error"], character(0))

  created <- app_fn("create_dta_from_template")(lib$def, lib$path)
  expect_null(created$error)
  expect_identical(created$value@metadata@title, "1")
  expect_identical(created$value@metadata@study$id, "1199")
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
