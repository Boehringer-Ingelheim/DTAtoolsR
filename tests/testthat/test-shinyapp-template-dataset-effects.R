# Creation-template options that write a dataset's `files:`
# (`datasets.<id>.files…` effects): creation, seals, rebase and
# validate_template().

# A library shaped like a real one: an abstract base asks `data_format` and
# writes it to the packaging text; the concrete child adds, per choice, what
# the dataset's file entry becomes.
write_effects_library <- function(root, sas_type = "sas7bdat", extra_effects = character(0), container_effect = "s*_pgx.zip") {
  dir <- file.path(root, "templates")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  writeLines(c(
    "kind: dta_dataset_template",
    "id: gf_records",
    "version: \"1.0\"",
    "dataset:",
    "  id: gf_records",
    "  type: tabular",
    "  files:",
    "    filename: '^pgx\\.(txt|tsv)$'",
    "    pattern: true",
    "    type: tsv",
    "    pattern_description: Tab-delimited file",
    "  columns:",
    "    - {id: SUBJID, type: SAS Char}"
  ), file.path(dir, "gf_records.dta-dataset-template.yaml"))
  writeLines(c(
    "kind: dta_creation_template",
    "id: gf_base",
    "version: \"1.0\"",
    "abstract: true",
    "base:",
    "  metadata:",
    "    title: GF",
    "    version: \"1.0\"",
    "    study: {id: \"1001-0001\"}",
    "    transmission: {packaging: Tab-delimited text}",
    "options:",
    "  - id: data_format",
    "    type: textarea",
    "    target: metadata.transmission.packaging",
    "    choices: [Tab-delimited text, SAS dataset, SAS transport, Zipped text]"
  ), file.path(dir, "gf_base.dta-template.yaml"))
  writeLines(c(
    "kind: dta_creation_template",
    "id: gf",
    "version: \"1.0\"",
    "extends: gf_base@1.0",
    "variants:",
    "  id: trial_platform",
    "  choices:",
    "    - {value: brave, datasets: [{template: gf_records@1.0}]}",
    "    - {value: veeva, datasets: [{template: gf_records@1.0}]}",
    "options:",
    "  modify:",
    "    - id: data_format",
    "      effects:",
    "        SAS dataset:",
    "          - set:",
    paste0("              datasets.gf_records.files.type: ", sas_type),
    "              datasets.gf_records.files.filename: '^s${study.id_underscore}_pgx\\.sas7bdat$'",
    "              datasets.gf_records.files.pattern_description: SAS dataset file",
    "        SAS transport:",
    "          - set:",
    "              datasets.gf_records.files.type: xpt",
    "              datasets.gf_records.files.filename: '^pgx\\.xpt$'",
    "        Zipped text:",
    paste0("          - {path: datasets.gf_records.files.container, value: '", container_effect, "'}"),
    extra_effects
  ), file.path(dir, "gf.dta-template.yaml"))
  invisible(root)
}

effects_index <- function(root, .local_envir = parent.frame()) {
  local_clean_template_env(.local_envir = .local_envir)
  app_fn("dta_template_index_invalidate")()
  withr::local_envvar(DTATOOLS_TEMPLATE_SOURCES = paste0("dir:", root), .local_envir = .local_envir)
  app_fn("build_template_index")()
}

create_gf <- function(index, selections = list(), ...) {
  loaded <- app_fn("load_template_definition")("gf@1.0", index = index)
  stopifnot(isTRUE(loaded$ok))
  app_fn("create_dta_from_template")(
    loaded$value$def, loaded$value$path,
    selections = c(list(trial_platform = "brave"), selections), index = index, ...
  )
}

gf_entry <- function(built) built$value@datasets[["gf_records"]]@files[[1]]

# A one-dataset definition built without an index, from YAML text.
inline_def <- function(options, files = "{filename: ae.tsv, type: tsv}") {
  yaml::yaml.load(paste(c(
    "kind: dta_creation_template",
    "id: inline",
    "version: \"1.0\"",
    "base: {metadata: {title: Inline}}",
    "datasets:",
    "  - id: ae",
    "    type: tabular",
    paste0("    files: ", files),
    "    columns:",
    "      - {id: A, type: SAS Char}",
    "options:",
    options
  ), collapse = "\n"))
}

create_inline <- function(def, selections = list()) {
  local_clean_template_env()
  app_fn("dta_template_index_invalidate")()
  app_fn("create_dta_from_template")(def, tempfile(), selections = selections)
}

test_that("each listed format builds its handler and writes the packaging text", {
  root <- withr::local_tempdir()
  index <- effects_index(write_effects_library(root))

  sas <- create_gf(index, list(data_format = "SAS dataset"))
  expect_true(sas$ok, info = sas$error)
  expect_s3_class(gf_entry(sas), "DTAtools::DTAFileSAS7BDAT")
  # The study token in an effect is resolved and, in a pattern, escaped.
  expect_identical(gf_entry(sas)@filename, "^s1001_0001_pgx\\.sas7bdat$")
  expect_true(gf_entry(sas)@pattern)
  expect_identical(gf_entry(sas)@pattern_description, "SAS dataset file")
  expect_identical(metadata(sas$value)@transmission$packaging, "SAS dataset")

  xpt <- create_gf(index, list(data_format = "SAS transport"))
  expect_true(xpt$ok, info = xpt$error)
  expect_s3_class(gf_entry(xpt), "DTAtools::DTAFileXPT")
  expect_identical(gf_entry(xpt)@filename, "^pgx\\.xpt$")
  expect_identical(metadata(xpt$value)@transmission$packaging, "SAS transport")

  zip <- create_gf(index, list(data_format = "Zipped text"))
  expect_true(zip$ok, info = zip$error)
  expect_s3_class(gf_entry(zip), "DTAtools::DTAFileTSV")
  # A file name declares an implied container, as it does in a dataset
  # template: the entry carries it and no `containers:` entry is written.
  expect_identical(gf_entry(zip)@container, "s*_pgx.zip")
  expect_length(zip$value@containers, 0)
  expect_identical(metadata(zip$value)@transmission$packaging, "Zipped text")
})

test_that("all study and today tokens resolve in a container option effect", {
  today <- format(Sys.Date(), "%Y-%m-%d")
  root <- withr::local_tempdir()
  container_effect <- paste0(
    "${study.id}_${study.id_underscore}_${study.protocol_id}_",
    "${study.protocol_id_underscore}_${today}_<<yyyyMMddHHmm>>.zip"
  )
  index <- effects_index(write_effects_library(root, container_effect = container_effect))
  loaded <- app_fn("load_template_definition")("gf@1.0", index = index)
  def <- loaded$value$def
  def$base$metadata$study <- list(id = "1001-0190", protocol_id = "BI-1001-0190")
  built <- app_fn("create_dta_from_template")(
    def, loaded$value$path,
    selections = list(trial_platform = "brave", data_format = "Zipped text"),
    index = index
  )
  expect_true(built$ok, info = built$error)
  expect_identical(
    gf_entry(built)@container,
    paste0("1001-0190_1001_0190_BI-1001-0190_BI_1001_0190_", today, "_<<yyyyMMddHHmm>>.zip")
  )
})

test_that("the default, custom text and blank leave the handler alone", {
  root <- withr::local_tempdir()
  index <- effects_index(write_effects_library(root))
  for (answer in list(NULL, "Encrypted CSV, see annex", "")) {
    built <- create_gf(index, if (is.null(answer)) list() else list(data_format = answer))
    expect_true(built$ok, info = built$error)
    expect_s3_class(gf_entry(built), "DTAtools::DTAFileTSV")
    expect_identical(gf_entry(built)@filename, "^pgx\\.(txt|tsv)$")
    expect_null(gf_entry(built)@container)
    expect_identical(
      metadata(built$value)@transmission$packaging,
      if (is.null(answer)) "Tab-delimited text" else answer
    )
  }
})

test_that("a default inherited from base.metadata selects its effects", {
  root <- withr::local_tempdir()
  index <- effects_index(write_effects_library(root))
  loaded <- app_fn("load_template_definition")("gf@1.0", index = index)
  def <- loaded$value$def
  def$base$metadata$transmission$packaging <- "SAS transport"
  built <- app_fn("create_dta_from_template")(
    def, loaded$value$path,
    selections = list(trial_platform = "veeva"), index = index
  )
  expect_true(built$ok, info = built$error)
  expect_s3_class(gf_entry(built), "DTAtools::DTAFileXPT")
})

test_that("`value: ~` removes a field, and `files` can be replaced wholesale", {
  def <- inline_def(c(
    "  - id: fmt",
    "    type: select",
    "    choices: [loose, split]",
    "    effects:",
    "      loose:",
    "        - {path: datasets.ae.files.container, value: ~}",
    "      split:",
    "        - set:",
    "            datasets.ae.files:",
    "              - {filename: a.csv, type: csv}",
    "              - {filename: b.tsv, type: tsv}"
  ), files = "{filename: ae.tsv, type: tsv, container: ae.zip}")

  loose <- create_inline(def, list(fmt = "loose"))
  expect_true(loose$ok, info = loose$error)
  expect_null(loose$value@datasets[["ae"]]@files[[1]]@container)

  split <- create_inline(def, list(fmt = "split"))
  expect_true(split$ok, info = split$error)
  files <- split$value@datasets[["ae"]]@files
  expect_length(files, 2)
  expect_s3_class(files[[1]], "DTAtools::DTAFileCSV")
  expect_identical(files[[2]]@filename, "b.tsv")
})

test_that("a dataset `target:` is left alone until it is answered", {
  def <- inline_def("  - {id: fn, type: text, target: datasets.ae.files.filename}")
  for (answer in list(list(), list(fn = ""))) {
    built <- create_inline(def, answer)
    expect_true(built$ok, info = built$error)
    expect_identical(built$value@datasets[["ae"]]@files[[1]]@filename, "ae.tsv")
  }
  built <- create_inline(def, list(fn = "other.tsv"))
  expect_true(built$ok, info = built$error)
  expect_identical(built$value@datasets[["ae"]]@files[[1]]@filename, "other.tsv")
})

test_that("an effect that lands nowhere aborts instead of being dropped", {
  one <- function(path, files = "{filename: ae.tsv, type: tsv}") {
    def <- inline_def(
      sprintf("  - {id: o, type: text, default: x, effects_all: [{path: %s, value: csv}]}", path),
      files = files
    )
    create_inline(def)
  }
  for (path in c("datasets.nope.files.type", "datasets.ae.columns.A.type")) {
    res <- one(path)
    expect_false(res$ok)
    expect_match(flat_message(res$error), "no dataset files")
    expect_match(res$error, path, fixed = TRUE)
  }
  res <- one("datasets.ae.files.type", "[{filename: a.tsv, type: tsv}, {filename: b.tsv, type: tsv}]")
  expect_false(res$ok)
  expect_match(res$error, "ambiguous")

  # A `path:` entry is already built objects, so nothing can be written to it,
  # not even under the id the dataset in that file carries.
  def <- inline_def(
    "  - {id: o, type: text, default: x, effects_all: [{path: datasets.gf_data_specs_pattern.files.type, value: csv}]}"
  )
  def$datasets <- list("gf_dataset.yaml")
  res <- create_inline(def)
  expect_false(res$ok)
  expect_match(flat_message(res$error), "no dataset files")

  # A `target:` is held to it whether or not anybody answers.
  res <- create_inline(inline_def("  - {id: o, type: text, target: datasets.nope.files.filename}"))
  expect_false(res$ok)
  expect_match(res$error, "datasets.nope.files.filename", fixed = TRUE)
})

test_that("an operation written as one map, without a list, is applied", {
  forms <- list(
    "    effects: {csv: {path: datasets.ae.files.type, value: csv}}",
    "    effects: {csv: {set: {datasets.ae.files.type: csv}}}",
    "    effects: {set: {datasets.ae.files.type: csv}}",
    "    effects: {path: datasets.ae.files.type, value: csv}",
    "    effects_all: {path: datasets.ae.files.type, value: csv}",
    "    effects_all: {set: {datasets.ae.files.type: csv}}"
  )
  for (form in forms) {
    built <- create_inline(inline_def(c("  - id: o", "    type: text", "    default: csv", form)))
    expect_true(built$ok, info = paste(form, built$error))
    expect_s3_class(built$value@datasets[["ae"]]@files[[1]], "DTAtools::DTAFileCSV")
  }

  # Written that way it is held to the same rule: it lands or creation stops.
  res <- create_inline(inline_def(c(
    "  - id: o", "    type: text", "    default: csv",
    "    effects: {csv: {path: datasets.nope.files.type, value: csv}}"
  )))
  expect_false(res$ok)
  expect_match(res$error, "datasets.nope.files.type", fixed = TRUE)

  # "set" as an option value keys a list of operations like any other value.
  unset <- create_inline(inline_def(c(
    "  - id: o", "    type: select", "    choices: [set, unset]", "    default: unset",
    "    effects:",
    "      set:",
    "        - {path: datasets.ae.files.type, value: csv}"
  )))
  expect_true(unset$ok, info = unset$error)
  expect_s3_class(unset$value@datasets[["ae"]]@files[[1]], "DTAtools::DTAFileTSV")

  # Also when that value's own operation is written as one map.
  mapped <- inline_def(c(
    "  - id: o", "    type: text",
    "    effects:",
    "      set: {path: datasets.ae.files.type, value: csv}",
    "      unset: [{path: metadata.header, value: H}]"
  ))
  built <- create_inline(mapped, list(o = "set"))
  expect_true(built$ok, info = built$error)
  expect_s3_class(built$value@datasets[["ae"]]@files[[1]], "DTAtools::DTAFileCSV")
  built <- create_inline(mapped, list(o = "unset"))
  expect_true(built$ok, info = built$error)
  expect_s3_class(built$value@datasets[["ae"]]@files[[1]], "DTAtools::DTAFileTSV")
  expect_identical(metadata(built$value)@header, "H")

  # A `set:` that is a list rather than a mapping writes nothing.
  built <- create_inline(inline_def("  - {id: o, type: text, effects_all: [{set: [{metadata.title: T}]}]}"))
  expect_true(built$ok, info = built$error)
  expect_identical(metadata(built$value)@title, "Inline")
})

test_that("a metadata operation written as one map is applied too", {
  def <- inline_def(c(
    "  - id: o",
    "    type: text",
    "    target: metadata.title",
    "    effects: {csv: {path: metadata.version, value: \"2.0\"}}",
    "  - {id: p, type: text, effects_all: {path: metadata.header, value: H}}"
  ))
  built <- create_inline(def, list(o = "csv"))
  expect_true(built$ok, info = built$error)
  expect_identical(metadata(built$value)@version, "2.0")
  # It writes metadata, so it takes the target's place.
  expect_identical(metadata(built$value)@title, "Inline")
  expect_identical(metadata(built$value)@header, "H")
})

test_that("an answer of blanks writes no dataset path", {
  for (form in list(
    "  - {id: fn, type: textarea, target: datasets.ae.files.filename}",
    "  - {id: fn, type: textarea, effects: {__selection__: [{path: datasets.ae.files.filename, value: __selection__}]}}"
  )) {
    built <- create_inline(inline_def(form), list(fn = "  \n "))
    expect_true(built$ok, info = built$error)
    expect_identical(built$value@datasets[["ae"]]@files[[1]]@filename, "ae.tsv")
  }
})

test_that("an `effects:` branch naming no path still replaces `target:`", {
  def <- inline_def(c(
    "  - id: o",
    "    type: text",
    "    target: metadata.title",
    "    effects: {skip: []}"
  ))
  built <- create_inline(def, list(o = "skip"))
  expect_true(built$ok, info = built$error)
  expect_identical(metadata(built$value)@title, "Inline")
})

test_that("effects that write metadata still replace `target:`", {
  def <- inline_def(c(
    "  - id: o",
    "    type: text",
    "    target: metadata.title",
    "    effects:",
    "      csv:",
    "        - {path: metadata.version, value: \"2.0\"}",
    "        - {path: datasets.ae.files.type, value: csv}"
  ))
  built <- create_inline(def, list(o = "csv"))
  expect_true(built$ok, info = built$error)
  expect_identical(metadata(built$value)@title, "Inline")
  expect_identical(metadata(built$value)@version, "2.0")
  expect_s3_class(built$value@datasets[["ae"]]@files[[1]], "DTAtools::DTAFileCSV")
})

test_that("a dataset template's own options keep `effects:` replacing `target:`", {
  def <- list(
    id = "d", version = "1.0",
    dataset = list(
      id = "ae", type = "tabular", name = "Original",
      files = list(filename = "ae.tsv", type = "tsv"),
      columns = list(list(id = "A", type = "SAS Char"))
    ),
    options = list(list(
      id = "o", type = "text", target = "dataset.name",
      effects = list(v = list(list(path = "dataset.description", value = "From the effect")))
    ))
  )
  built <- app_fn("build_dataset_from_template")(def, selections = list(o = "v"))
  expect_true(built$ok, info = built$error)
  expect_identical(built$value$dataset$name, "Original")
  expect_identical(built$value$dataset$description, "From the effect")
})

test_that("an option effect cannot rewrite a sealed dataset file entry", {
  parent <- inline_def("  - {id: fmt, type: text, target: metadata.transmission.packaging}")
  parent$sealed <- "datasets.ae.files"
  resolve <- function(parent, child) {
    app_fn("resolve_template_inheritance")(child, function(ref) {
      list(def = parent, id = parent$id, version = parent$version)
    })
  }
  child <- function(option) {
    list(id = "child", version = "1.0", extends = "inline", options = list(option))
  }
  writes <- list(datasets.ae.files.type = "csv")
  for (option in list(
    list(id = "new", type = "text", effects = list(csv = list(list(set = writes)))),
    list(id = "new", type = "text", effects_all = list(list(set = writes))),
    list(id = "new", type = "text", target = "datasets.ae.files.filename"),
    # An option value called "set" does not hide what it writes.
    list(id = "new", type = "text", effects = list(set = list(path = "datasets.ae.files.type", value = "csv"), unset = list()))
  )) {
    expect_error(resolve(parent, child(option)), class = "dta_template_sealed_violation")
  }

  # A seal elsewhere in the dataset leaves its files open.
  parent$sealed <- "datasets.ae.columns"
  expect_no_error(resolve(parent, child(list(id = "new", type = "text", effects_all = list(list(set = writes))))))

  # The inherited `target:` is still written once dataset effects are added to
  # it, so a seal on that field still covers the changed option.
  parent$sealed <- "base.metadata.transmission.packaging"
  expect_error(
    resolve(parent, child(list(id = "fmt", effects = list(csv = list(list(set = writes)))))),
    class = "dta_template_sealed_violation"
  )
})

test_that("a rebase reads the chosen format back and reports no dataset change", {
  root <- withr::local_tempdir()
  write_effects_library(root)
  next_version <- readLines(file.path(root, "templates", "gf.dta-template.yaml"))
  next_version[next_version == "version: \"1.0\""] <- "version: \"1.1\""
  writeLines(next_version, file.path(root, "templates", "gf@1.1.dta-template.yaml"))
  index <- effects_index(root)
  loaded <- app_fn("load_template_definition")("gf@1.0", index = index)
  built <- create_gf(
    index, list(data_format = "SAS transport"),
    provenance = app_fn("template_provenance")(loaded$value$def, loaded$value)
  )
  expect_true(built$ok, info = built$error)

  plan <- app_fn("rebase_plan")(built$value, "1.1", index = index)
  expect_true(plan$ok, info = plan$error)
  expect_s3_class(plan$target@datasets[["gf_records"]]@files[[1]], "DTAtools::DTAFileXPT")
  expect_identical(NROW(plan$dataset_changes), 0L)
})

test_that("validate_template() accepts a library whose options write dataset files", {
  root <- withr::local_tempdir()
  write_effects_library(root)
  local_clean_template_env()
  # The concrete template has `variants:` beside `options: {modify: …}`, which
  # once warned about an option without an id.
  expect_no_warning(rows <- validate_template(root))
  expect_identical(nrow(rows), 0L, info = paste(rows$code, rows$message, collapse = "\n"))
})

test_that("validate_template() builds every choice, in every variant", {
  root <- withr::local_tempdir()
  # Only the non-default choice "SAS dataset" is broken.
  write_effects_library(root, sas_type = "parquet")
  local_clean_template_env()
  rows <- validate_template(root)
  failed <- rows[rows$code == "instantiate_failed", ]
  expect_identical(nrow(failed), 2L, info = paste(rows$code, rows$message, collapse = "\n"))
  for (variant in c("brave", "veeva")) {
    expect_true(any(startsWith(failed$message, paste0("[", variant, "] [data_format=SAS dataset] "))))
  }
})

test_that("validate_template() reports a dataset path it cannot write and an ignored target", {
  root <- withr::local_tempdir()
  write_effects_library(root, extra_effects = c(
    "        Other:",
    "          - {path: datasets.gf_records.columns.SUBJID.type, value: SAS Num}",
    "    - id: label",
    "      type: text",
    "      target: metadata.title",
    "      effects:",
    "        a:",
    "          - {path: metadata.title, value: A}",
    "        b:",
    "          - {path: metadata.version, value: \"2.0\"}"
  ))
  # The two entries above sit under `modify:`; `label` is new, so move it.
  path <- file.path(root, "templates", "gf.dta-template.yaml")
  lines <- readLines(path)
  at <- which(lines == "    - id: label")
  lines <- append(lines, "  add:", after = at - 1L)
  writeLines(lines, path)
  local_clean_template_env()
  rows <- validate_template(root)
  invalid <- rows[rows$code == "target_invalid", ]
  expect_identical(nrow(invalid), 1L, info = paste(rows$code, rows$message, collapse = "\n"))
  expect_match(invalid$message, "datasets.gf_records.columns.SUBJID.type", fixed = TRUE)
  ignored <- rows[rows$code == "target_ignored", ]
  expect_identical(nrow(ignored), 1L, info = paste(rows$code, rows$message, collapse = "\n"))
  expect_identical(ignored$severity, "warning")
  expect_match(ignored$message, "option 'label'", fixed = TRUE)
})

test_that("validate_template() finds a mistyped dataset id in a target with nothing to try", {
  root <- withr::local_tempdir()
  write_effects_library(root, extra_effects = c("  add:", "    - {id: fn, type: text, target: datasets.nope.files.filename}"))
  local_clean_template_env()
  rows <- validate_template(root)
  failed <- rows[rows$code == "instantiate_failed", ]
  # Once per variant.
  expect_identical(nrow(failed), 2L, info = paste(rows$code, rows$message, collapse = "\n"))
  expect_true(all(grepl("datasets.nope.files.filename", failed$message, fixed = TRUE)))
})

test_that("an unresolvable parent adds no warning of R's own", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, "templates"))
  writeLines(c(
    "kind: dta_creation_template",
    "id: orphan",
    "version: \"1.0\"",
    "extends: elsewhere@1.0",
    "variants:",
    "  id: platform",
    "  choices:",
    "    - {value: one, datasets: [{id: ae}], options: {add: [{id: x, type: text}]}}",
    "options:",
    "  modify:",
    "    - {id: existing, type: text}"
  ), file.path(root, "templates", "orphan.dta-template.yaml"))
  local_clean_template_env()
  expect_no_warning(rows <- validate_template(root))
  expect_true("extends_unresolved" %in% rows$code, info = paste(rows$code, rows$message, collapse = "\n"))
})

test_that("validate_template() checks the paths of variant options written with verbs", {
  root <- withr::local_tempdir()
  write_effects_library(root)
  path <- file.path(root, "templates", "gf.dta-template.yaml")
  lines <- readLines(path)
  at <- grep("value: veeva", lines, fixed = TRUE)
  lines[at] <- paste0(
    "    - {value: veeva, datasets: [{template: gf_records@1.0}], options: {add: [",
    "{id: bad, type: text, target: metadata.nosuchfield}]}}"
  )
  writeLines(lines, path)
  local_clean_template_env()
  rows <- validate_template(root)
  invalid <- rows[rows$code == "target_invalid", ]
  expect_identical(nrow(invalid), 1L, info = paste(rows$code, rows$message, collapse = "\n"))
  expect_match(invalid$message, "metadata.nosuchfield", fixed = TRUE)
})

test_that("a column called `files` is not a dataset's files", {
  root <- withr::local_tempdir()
  write_effects_library(root, extra_effects = c(
    "        Other:",
    "          - {path: datasets.gf_records.columns.files.values, value: x}"
  ))
  local_clean_template_env()
  rows <- validate_template(root)
  invalid <- rows[rows$code == "target_invalid", ]
  expect_identical(nrow(invalid), 1L, info = paste(rows$code, rows$message, collapse = "\n"))
  expect_match(invalid$message, "datasets.gf_records.columns.files.values", fixed = TRUE)
})

test_that("target_ignored sees inherited targets, variant choices and exempt options", {
  root <- withr::local_tempdir()
  write_effects_library(root)
  # `data_format` inherits its `target:`; the child's metadata effect hides it.
  path <- file.path(root, "templates", "gf.dta-template.yaml")
  lines <- readLines(path)
  at <- which(lines == "        Zipped text:")
  lines <- append(lines, "          - {path: metadata.version, value: \"2.0\"}", after = at + 1L)
  # An option only one variant has.
  at <- grep("value: veeva", lines, fixed = TRUE)
  lines[at] <- paste0(
    "    - {value: veeva, datasets: [{template: gf_records@1.0}], options: {add: [",
    "{id: only_veeva, type: text, target: metadata.title, ",
    "effects: {a: [{path: metadata.version, value: \"3.0\"}]}}]}}"
  )
  # Neither of these loses its target.
  lines <- c(
    lines,
    "  add:",
    "    - {id: always, type: text, default: a, target: metadata.title,",
    "       effects: {a: [{path: metadata.version, value: \"4.0\"}]},",
    "       effects_all: [{path: metadata.title, value: __selection__}]}",
    "    - {id: every, type: text, target: metadata.title,",
    "       effects: {a: {path: metadata.title, value: A}, b: [{set: {metadata.title: B}}]}}"
  )
  writeLines(lines, path)
  local_clean_template_env()
  rows <- validate_template(root)
  ignored <- rows[rows$code == "target_ignored", ]
  info <- paste(rows$code, rows$message, collapse = "\n")
  expect_true(any(grepl("option 'data_format'", ignored$message, fixed = TRUE)), info = info)
  expect_true(any(grepl("option 'only_veeva'", ignored$message, fixed = TRUE)), info = info)
  expect_false(any(grepl("option 'always'|option 'every'", ignored$message)), info = info)
})
