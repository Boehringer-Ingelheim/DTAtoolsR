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
  list(root = root, path = path, def = app_fn("dta_template_read_yaml")(path))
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
  non_text <- c("pattern", "number_of_files", "min_number_of_files", "max_number_of_files", "has_header")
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

# The finding codes of severity error, and the whole frame.
template_errors <- function(root) {
  found <- DTAtools::validate_template(root)
  found[found$severity == "error", ]
}

test_that("a whole number outside R's integer range keeps its digits and is reported", {
  # written, what the document holds, what validate_template() says
  cases <- list(
    c("2147483647", "2147483647", NA),
    c("2147483648", "2147483648", "text_unquoted"),
    c("-2147483648", "-2147483648", "text_unquoted"),
    c("4915112345678", "4915112345678", "text_unquoted"),
    c("-4915112345678", "-4915112345678", "text_unquoted"),
    c("1000000000000000", "1000000000000000", "text_unquoted"),
    c("9007199254740991", "9007199254740991", "text_unquoted"),
    # No double holds these: the text stays as it was written.
    c("9007199254740993", "9007199254740993", NA),
    c("12345678901234567890", "12345678901234567890", NA),
    c("1,000", "1,000", NA),
    c("0x1FFFFFFFFF", "0x1FFFFFFFFF", NA),
    c("'4915112345678'", "4915112345678", NA)
  )
  for (case in cases) {
    lib <- typed_library(
      "  - {id: t, type: text, target: metadata.title}",
      c("    supplier:", "      contacts:", "        - name: J", paste0("          phone: ", case[[1]]))
    )
    expect_no_warning(def <- app_fn("read_dta_creation_template")(lib$path)$value)
    created <- app_fn("create_dta_from_template")(def, lib$path)
    expect_null(created$error, info = case[[1]])
    expect_identical(created$value@metadata@supplier$contacts[[1]]$phone, case[[2]], info = case[[1]])
    errors <- template_errors(lib$root)
    expect_identical(errors$code, as.character(stats::na.omit(case[[3]])), info = case[[1]])
    if (nrow(errors) > 0) expect_match(errors$message, "metadata.supplier.contacts.1.phone", fixed = TRUE)
  }
})

test_that("the template reader changes no other value", {
  path <- withr::local_tempfile(fileext = ".yaml")
  writeLines(c(
    "ints: [1, -2, +5, 2147483647]", "oct: 0123", "hex: 0x1F", "zero: 08", "floats: [1.10, 2.0, 1.0e+5, .inf]",
    "mixed: [1, a, yes]", "day: 2026-01-02", "quoted: ['1', \"010\"]", "none: ~", "5: five", "100000.0: big"
  ), path)
  expect_identical(app_fn("dta_template_read_yaml")(path), yaml::read_yaml(path))
})

test_that("a length or a count that is no R integer is a finding", {
  column <- function(length) {
    lib <- typed_library("  - {id: t, type: text, target: metadata.title}")
    lines <- readLines(lib$path)
    col <- sprintf("      - {id: A, type: SAS Char, length: %s}", length)
    writeLines(sub("^      - \\{id: A,.*$", col, lines), lib$path)
    writeLines(c(
      "kind: dta_dataset_template", "id: ds", "version: \"1.0\"", "dataset:", "  id: d", "  type: tabular",
      "  files: {filename: d.csv, type: csv}", "  columns:", sub("^ +", "    ", col)
    ), file.path(lib$root, "templates", "ds.dta-dataset-template.yaml"))
    template_errors(lib$root)
  }
  expect_identical(nrow(column("32767")), 0L)
  for (length in c("2147483648", "4915112345678", "9007199254740993")) {
    errors <- column(length)
    expect_true(all(c("dataset_field_invalid", "instantiate_failed") %in% errors$code))
    own <- errors$message[errors$code != "column_spec_invalid"]
    expect_match(own, paste("columns.A.length is", length), fixed = TRUE, all = TRUE)
  }

  count <- function(key, value) {
    template_errors(typed_library(
      sprintf("  - {id: o, type: text, default: %s, target: datasets.d.files.%s}", value, key)
    )$root)
  }
  for (key in c("number_of_files", "min_number_of_files", "max_number_of_files")) {
    expect_identical(nrow(count(key, "3")), 0L, info = key)
    for (number in c("4915112345678", "9007199254740993")) {
      errors <- count(key, number)
      expect_identical(errors$code, "instantiate_failed", info = key)
      expect_match(errors$message, paste0("files.", key, " is ", number), fixed = TRUE)
    }
  }
  # A matrix has counts too; `length` counts nothing in a rule.
  problems <- app_fn("dta_template_count_problems")
  expect_match(problems(list(matrix = list(rows = list(count = list(min = 1L, max = 3e9))))), "matrix.rows.count", fixed = TRUE)
  expect_length(problems(list(rules = list(list(length = 3e9)), columns = list(list(id = "A", length = 8L)))), 0L)
})

test_that("a party profile's unquoted values are judged", {
  lib <- typed_library("  - {id: t, type: text, target: metadata.title}")
  dir.create(file.path(lib$root, "parties"))
  path <- file.path(lib$root, "parties", "p.dta-party.yaml")
  profile <- function(...) {
    writeLines(c("kind: dta_party_profile", "id: p", "version: \"1.0\"", "role: supplier", ...), path)
    template_errors(lib$root)
  }
  errors <- profile(
    "affiliation: {name: No, address: a}", "contacts:", "  - a name only",
    "  - {name: J, phone: 4915112345678, signature: yes}", "  - {name: K, phone: 1.10, department: 12}"
  )
  expect_identical(unique(errors$code), "text_unquoted")
  expect_identical(basename(unique(errors$file)), "p.dta-party.yaml")
  expect_setequal(sub(" .*", "", errors$message), c("affiliation.name", "contacts.2.phone", "contacts.3.phone"))

  errors <- profile("affiliation: {name: 'No'}", "contacts: [{name: J, phone: '4915112345678', backup: no}]")
  expect_identical(nrow(errors), 0L)

  profile("contacts: [{name: J, phone: 4915112345678}]")
  read <- app_fn("read_party_profile")(path)
  dta <- app_fn("apply_party_profile")(DTAtools::DTA(datasets = list()), "metadata.supplier", read$value)
  expect_identical(dta@metadata@supplier$contacts[[1]]$phone, "4915112345678")
})

test_that("a listed decimal for the version or the study identity must be quoted", {
  codes <- function(rest) template_errors(typed_library(sprintf("  - {id: o, type: select, %s}", rest))$root)$code
  expect_identical(codes("choices: [1.10, 2.0], target: metadata.version"), "version_unquoted")
  expect_identical(codes("choices: ['1.9', {value: 1.10, label: next}], target: metadata.version"), "version_unquoted")
  expect_identical(codes("choices: [1.10], target: metadata.study.id"), "study_unquoted")
  expect_identical(codes("choices: [1, 2], target: metadata.version"), character(0))
  expect_identical(codes("choices: ['1.10', '2.0'], target: metadata.version"), character(0))
  expect_identical(codes("choices: [0.001, 1], target: metadata.transmission.extent"), character(0))
})

test_that("an option whose id or target is not one text is reported, and the template is refused", {
  env <- environment()
  creation <- function(rest) {
    lib <- typed_library(sprintf("  - {%s}", rest), env = env)
    list(errors = template_errors(lib$root), read = app_fn("read_dta_creation_template")(lib$path), lib = lib)
  }
  dataset <- function(rest) {
    root <- withr::local_tempdir()
    dir.create(file.path(root, "templates"))
    path <- file.path(root, "templates", "ds.dta-dataset-template.yaml")
    writeLines(c(
      "kind: dta_dataset_template", "id: ds", "version: \"1.0\"", "dataset:", "  id: d", "  type: tabular",
      "  files: {filename: d.csv, type: csv}", "  columns: [{id: A, type: SAS Char}]", "options:", sprintf("  - {%s}", rest)
    ), path)
    list(errors = template_errors(root), read = app_fn("read_dataset_template")(path))
  }
  for (bad in c("[a, b]", "{a: 1}", "5", "1.10", "n")) {
    for (judged in list(creation(sprintf("id: %s, target: metadata.title", bad)), dataset(sprintf("id: %s, target: dataset.label", bad)))) {
      expect_identical(judged$errors$code, "option_invalid", info = bad)
      expect_match(judged$errors$message, "position 1", fixed = TRUE)
      expect_false(judged$read$ok)
    }
  }
  for (bad in c("[metadata.title, metadata.header]", "[]", "{a: 1}", "5", "yes", "''", "~")) {
    for (judged in list(creation(sprintf("id: o, target: %s", bad)), dataset(sprintf("id: o, target: %s", bad)))) {
      expect_identical(judged$errors$code, "option_invalid", info = bad)
      expect_match(judged$errors$message, "'o'", fixed = TRUE)
      expect_false(judged$read$ok)
    }
  }
  for (empty in c("[]", "''", "~")) {
    expect_identical(creation(sprintf("id: %s, target: metadata.title", empty))$errors$code, "entry_id_missing", info = empty)
  }

  # Inherited from a parent that is refused: findings, not an error.
  child <- function(lib, ...) {
    writeLines(
      c("kind: dta_creation_template", "id: c", "version: \"1.0\"", "extends: typed", ...),
      file.path(lib$root, "templates", "c.dta-template.yaml")
    )
    template_errors(lib$root)
  }
  errors <- child(creation("id: o, target: [metadata.title, metadata.header]")$lib)
  expect_identical(errors$code[basename(errors$file) == "typed.dta-template.yaml"], "option_invalid")
  expect_identical(errors$code[basename(errors$file) == "c.dta-template.yaml"], "instantiate_failed")
  # A child may take an inherited target away.
  sound <- child(
    creation("id: o, default: x, target: metadata.title")$lib,
    "options:", "  - {id: o, target: ~, effects_all: [{path: metadata.header, value: H}]}"
  )
  expect_identical(nrow(sound), 0L)
})

test_that("options that are no list, or hold an entry that is no mapping, are reported", {
  for (rest in list("  - hello", "  id: o")) {
    expect_identical(template_errors(typed_library(rest)$root)$code, "option_invalid")
  }
})

test_that("a default with several values is written whole where the field takes several", {
  build <- function(rest, base = character(0)) {
    lib <- typed_library(sprintf("  - {id: o, type: text, %s}", rest), base)
    def <- app_fn("read_dta_creation_template")(lib$path)$value
    list(lib = lib, def = def, created = app_fn("create_dta_from_template")(def, lib$path), codes = template_errors(lib$root)$code)
  }
  names_two <- build("default: [Ann, Bob], target: metadata.authorized_for_corrections")
  expect_identical(names_two$created$value@metadata@authorized_for_corrections, c("Ann", "Bob"))
  expect_identical(names_two$codes, character(0))
  phones <- build("default: ['1', '2'], target: metadata.supplier.contacts.1.phone")
  expect_identical(phones$created$value@metadata@supplier$contacts[[1]]$phone, c("1", "2"))
  files <- build("default: [a.csv, b.csv], target: datasets.d.files.filename")
  expect_identical(files$created$value@datasets[["d"]]@files[[1]]@filename, c("a.csv", "b.csv"))
  # Without a default of its own the option shows, and keeps, what the base has.
  inherited <- build(
    "target: metadata.authorized_for_corrections", "    authorized_for_corrections: [Ann, Bob]"
  )
  expect_identical(inherited$created$value@metadata@authorized_for_corrections, c("Ann", "Bob"))

  for (rest in c(
    "default: [a, b], target: metadata.title", "default: ['2026-01-01', '2026-01-02'], target: metadata.date",
    "default: [yes, no], target: metadata.transmission.test_upload", "default: [yes, no], target: metadata.supplier.contacts.1.signature",
    "default: [1, 2], target: datasets.d.files.min_number_of_files"
  )) {
    refused <- build(rest)
    expect_match(refused$created$error, "several values", fixed = TRUE, info = rest)
    expect_identical(refused$codes, "instantiate_failed", info = rest)
  }

  # The dialog shows both, and hands both over while they stand there.
  shown <- app_fn("render_template_option_input")(names_two$def$options[[1]])
  expect_match(as.character(shown), 'value="Ann, Bob"', fixed = TRUE)
  shiny::testServer(app_server_dir(), {
    session$setInputs(tmpl_opt_o = "Ann, Bob")
    expect_identical(collect_template_selections(names_two$def)$o, c("Ann", "Bob"))
    session$setInputs(tmpl_opt_o = "Carl")
    expect_identical(collect_template_selections(names_two$def)$o, "Carl")
  })
})
