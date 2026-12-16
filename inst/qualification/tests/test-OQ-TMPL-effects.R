# Creation-template options that write the file entry of a dataset
# (REQ-TMPL-077) and what validate_template() makes of them (REQ-TMPL-078).
#
# Creation is application code, reached through the template engine the package
# loads for validate_template() (white-box). Every expected value is read off
# the fixture lines written in this file or off the requirement text, never off
# the engine's own output.

# A library in a fresh temporary directory. The dataset template declares one
# tab-delimited file inside records.zip; the base template asks for the data
# format and writes the answer to the packaging text; the concrete template
# says what some of the answers do to the dataset's file. `xpt_type` is the
# file type the "SAS transport" answer writes, `extra` more lines under the
# concrete template's `options:` mapping.
tfx_library <- function(xpt_type = "xpt", extra = character(0), env = parent.frame()) {
  root <- file.path(qa_tempdir(env), "library")
  dir.create(file.path(root, "templates"), recursive = TRUE)
  write <- function(name, ...) writeLines(c(...), file.path(root, "templates", name))
  write(
    "records.dta-dataset-template.yaml",
    "kind: dta_dataset_template", "id: records", 'version: "1.0"',
    "dataset:",
    "  id: records",
    "  type: tabular",
    "  files: {filename: records.tsv, type: tsv, container: records.zip}",
    "  columns:",
    "    - {id: SUBJID, type: SAS Char}"
  )
  write(
    "transfer_base.dta-template.yaml",
    "kind: dta_creation_template", "id: transfer_base", 'version: "1.0"',
    "abstract: true",
    "base:",
    "  metadata:",
    "    title: Transfer",
    '    version: "1.0"',
    "    study: {id: ST-9}",
    "    transmission: {packaging: Delimited text}",
    "options:",
    "  - id: data_format",
    "    type: textarea",
    "    target: metadata.transmission.packaging",
    "    choices: [Delimited text, SAS transport, Zipped text, Loose text]"
  )
  write(
    "transfer.dta-template.yaml",
    "kind: dta_creation_template", "id: transfer", 'version: "1.0"',
    "extends: transfer_base@1.0",
    "variants:",
    "  id: platform",
    "  choices:",
    "    - {value: one, datasets: [{template: records@1.0}]}",
    "    - {value: two, datasets: [{template: records@1.0}]}",
    "options:",
    "  modify:",
    "    - id: data_format",
    "      effects:",
    "        SAS transport:",
    "          - set:",
    paste0("              datasets.records.files.type: ", xpt_type),
    "              datasets.records.files.filename: '^s${study.id_underscore}\\.xpt$'",
    "              datasets.records.files.pattern: true",
    "        Zipped text:",
    "          - {path: datasets.records.files.container, value: 'records_*.zip'}",
    "        Loose text:",
    "          - {path: datasets.records.files.container, value: ~}",
    extra
  )
  root
}

# The template engine and an index over `root` alone (no bundled templates).
tfx_engine <- function(root, env = parent.frame()) {
  withr::local_envvar(
    c(DTATOOLS_TEMPLATE_SOURCES = paste0("qualification=dir:", root), DTATOOLS_TEMPLATE_INCLUDE_BUILTIN = "false"),
    .local_envir = env
  )
  engine <- getFromNamespace(".dta_template_engine", "DTAtools")()
  list(engine = engine, index = engine$build_template_index())
}

test_that("OQ-TMPL-175 | an option's answer writes the dataset's file entry beside its packaging text, and other answers write the text only | REQ-TMPL-077 | tags: white-box", {
  root <- tfx_library(extra = c(
    "  add:",
    "    - {id: file_name, type: text, target: datasets.records.files.filename}",
    "    - id: single",
    "      type: text",
    "      effects:",
    "        move: {path: datasets.records.files.filename, value: moved.tsv}"
  ))
  ctx <- tfx_engine(root)
  loaded <- ctx$engine$load_template_definition("transfer@1.0", ctx$index)
  create <- function(...) {
    built <- ctx$engine$create_dta_from_template(
      loaded$value$def, loaded$value$path,
      selections = list(platform = "one", ...), index = ctx$index
    )
    qa_check("the document builds", isTRUE(built$ok))
    file <- built$value@datasets[["records"]]@files[[1]]
    list(
      handler = class(file)[[1]], filename = file@filename, container = file@container,
      packaging = built$value@metadata@transmission$packaging
    )
  }
  as_declared <- function(packaging, filename = "records.tsv", container = "records.zip") {
    list(handler = "DTAtools::DTAFileTSV", filename = filename, container = container, packaging = packaging)
  }

  # ST-9 with its hyphen written as an underscore, inside a pattern.
  qa_step(
    "a listed answer writes type and file name, with the study token resolved",
    list(handler = "DTAtools::DTAFileXPT", filename = "^sST_9\\.xpt$", container = "records.zip", packaging = "SAS transport"),
    create(data_format = "SAS transport")
  )
  qa_step(
    "an answer writes the container",
    as_declared("Zipped text", container = "records_*.zip"),
    create(data_format = "Zipped text")
  )
  qa_step(
    "an explicit null removes the container",
    list(handler = "DTAtools::DTAFileTSV", filename = "records.tsv", container = NULL, packaging = "Loose text"),
    create(data_format = "Loose text")
  )
  qa_step("an unanswered option leaves the declared file", as_declared("Delimited text"), create())
  qa_step(
    "an answer matching no key writes the text only",
    as_declared("Courier, encrypted"),
    create(data_format = "Courier, encrypted")
  )
  qa_step("a blank dataset target changes nothing", as_declared("Delimited text"), create(file_name = ""))
  qa_step(
    "an answered dataset target writes the field",
    as_declared("Delimited text", filename = "named.tsv"),
    create(file_name = "named.tsv")
  )
  qa_step(
    "an operation written as one mapping, without a list, is applied",
    as_declared("Delimited text", filename = "moved.tsv"),
    create(single = "move")
  )
})

test_that("OQ-TMPL-176 | an effect that lands on no file entry stops creation, and a child's option cannot write a sealed dataset's files | REQ-TMPL-077 | tags: white-box", {
  dataset <- list(
    id = "records", type = "tabular",
    files = list(filename = "records.tsv", type = "tsv"),
    columns = list(list(id = "SUBJID", type = "SAS Char"))
  )
  empty <- qa_tempdir()
  ctx <- tfx_engine(empty)
  built <- ctx$engine$create_dta_from_template(
    list(
      id = "lost", version = "1.0", base = list(metadata = list(title = "Lost")),
      datasets = list(dataset),
      options = list(list(
        id = "fmt", type = "text", default = "x",
        effects_all = list(list(path = "datasets.nowhere.files.type", value = "csv"))
      ))
    ),
    file.path(qa_tempdir(), "lost.yaml"),
    index = ctx$index
  )
  qa_check("creation fails", isFALSE(built$ok))
  qa_check("and names the path", grepl("datasets.nowhere.files.type", built$error, fixed = TRUE))

  unanswered <- ctx$engine$create_dta_from_template(
    list(
      id = "lost", version = "1.0", base = list(metadata = list(title = "Lost")),
      datasets = list(dataset),
      options = list(list(id = "fn", type = "text", target = "datasets.nowhere.files.filename"))
    ),
    file.path(qa_tempdir(), "lost.yaml"),
    index = ctx$index
  )
  qa_check("an unanswered target to nowhere fails too", isFALSE(unanswered$ok))
  qa_check("and is named", grepl("datasets.nowhere.files.filename", unanswered$error, fixed = TRUE))

  sealed_library <- function(target, env = parent.frame()) {
    root <- file.path(qa_tempdir(env), "library")
    dir.create(file.path(root, "templates"), recursive = TRUE)
    yaml::write_yaml(
      list(
        kind = "dta_creation_template", id = "seal_p", version = "1.0", abstract = TRUE,
        base = list(metadata = list(title = "Sealed")),
        datasets = list(dataset), sealed = list("datasets.records.files")
      ),
      file.path(root, "templates", "parent.dta-template.yaml")
    )
    yaml::write_yaml(
      list(
        kind = "dta_creation_template", id = "seal_c", version = "1.0", extends = "seal_p@1.0",
        options = list(list(id = "fmt", type = "text", target = target))
      ),
      file.path(root, "templates", "child.dta-template.yaml")
    )
    root
  }
  violated <- validate_template(sealed_library("datasets.records.files.filename"))
  qa_step(
    "writing the sealed files is a sealed violation",
    "warning", violated$severity[violated$code == "sealed_violation"]
  )
  qa_check("and the child cannot be built", "instantiate_failed" %in% violated$code)
  control <- validate_template(sealed_library("metadata.header"))
  qa_step("an option writing elsewhere raises no sealed violation", 0L, sum(control$code == "sealed_violation"))
})

test_that("OQ-TMPL-177 | validate_template() builds every answer that writes a dataset's files, and reports an unwritable dataset path and an ignored target | REQ-TMPL-078", {
  qa_step("a library whose answers all build raises no row", 0L, nrow(validate_template(tfx_library())))

  # Only the answer "SAS transport" writes a file type that does not exist.
  rows <- validate_template(tfx_library(xpt_type = "parquet"))
  failed <- rows$message[rows$code == "instantiate_failed"]
  qa_step("it fails once in each of the two variants", 2L, length(failed))
  qa_check(
    "each message naming the variant, then the option and its answer",
    all(c(
      any(startsWith(failed, "[one] [data_format=SAS transport] ")),
      any(startsWith(failed, "[two] [data_format=SAS transport] "))
    ))
  )

  rows <- validate_template(tfx_library(extra = c(
    "        Delimited text:",
    "          - {path: datasets.records.columns.SUBJID.type, value: SAS Num}",
    "  add:",
    "    - id: label",
    "      type: text",
    "      target: metadata.header",
    "      effects:",
    "        a:",
    "          - {path: metadata.header, value: A}",
    "        b:",
    '          - {path: metadata.version, value: "2.0"}'
  )))
  invalid <- rows[rows$code == "target_invalid", ]
  qa_step("a path outside files: is target_invalid, once", 1L, nrow(invalid))
  qa_check("naming the path", grepl("datasets.records.columns.SUBJID.type", invalid$message, fixed = TRUE))
  ignored <- rows[rows$code == "target_ignored", ]
  qa_step("the target one branch leaves out is warned about, once", "warning", ignored$severity)
  qa_check("naming the option", grepl("label", ignored$message, fixed = TRUE))
})

test_that("OQ-TMPL-180 | all study and today tokens resolve as glob text in dataset templates, option effects and dataset patches | REQ-TMPL-058 | tags: white-box", {
  root <- tfx_library()
  dataset_path <- file.path(root, "templates", "records.dta-dataset-template.yaml")
  base_path <- file.path(root, "templates", "transfer_base.dta-template.yaml")
  template_path <- file.path(root, "templates", "transfer.dta-template.yaml")
  dataset_value <- "dataset_${study.id}_${study.id_underscore}_${study.protocol_id}_${study.protocol_id_underscore}_${today}_<<yyyyMMddHHmm>>.zip"
  effect_value <- "effect_${study.id}_${study.id_underscore}_${study.protocol_id}_${study.protocol_id_underscore}_${today}_<<yyyyMMddHHmm>>.zip"
  patch_value <- "patch_${study.id}_${study.id_underscore}_${study.protocol_id}_${study.protocol_id_underscore}_${today}_<<yyyyMMddHHmm>>.zip"

  replace_line <- function(path, from, to) {
    lines <- readLines(path, warn = FALSE)
    hit <- which(lines == from)
    qa_step(paste("the fixture line exists once in", basename(path)), 1L, length(hit))
    lines[[hit]] <- to
    writeLines(lines, path)
  }
  replace_line(
    dataset_path,
    "  files: {filename: records.tsv, type: tsv, container: records.zip}",
    paste0("  files: {filename: records.tsv, type: tsv, container: '", dataset_value, "'}")
  )
  replace_line(
    base_path,
    "    study: {id: ST-9}",
    "    study: {id: 'S*?-9', protocol_id: P-7}"
  )
  replace_line(
    template_path,
    "          - {path: datasets.records.files.container, value: 'records_*.zip'}",
    paste0("          - {path: datasets.records.files.container, value: '", effect_value, "'}")
  )
  definition <- readLines(template_path, warn = FALSE)
  variant <- "    - {value: two, datasets: [{template: records@1.0}]}"
  at <- match(variant, definition)
  qa_step("the second fixture variant is present once", 1L, sum(definition == variant))
  definition <- append(
    definition[-at],
    c(
      "    - value: two",
      "      datasets:",
      "        - template: records@1.0",
      "          patch:",
      "            set:",
      paste0("              files.container: '", patch_value, "'")
    ),
    after = at - 1L
  )
  writeLines(definition, template_path)

  ctx <- tfx_engine(root)
  loaded <- ctx$engine$load_template_definition("transfer@1.0", ctx$index)
  qa_check("the creation template loads", isTRUE(loaded$ok), loaded$error)
  build <- function(platform, data_format) {
    result <- ctx$engine$create_dta_from_template(
      loaded$value$def, loaded$value$path,
      selections = list(platform = platform, data_format = data_format),
      index = ctx$index
    )
    qa_check(paste(platform, data_format, "builds"), isTRUE(result$ok), result$error)
    result$value@datasets[["records"]]@files[[1]]@container
  }
  created <- c(
    dataset = build("one", "Delimited text"),
    effect = build("one", "Zipped text"),
    patch = build("two", "Delimited text")
  )
  today <- format(Sys.Date(), "%Y-%m-%d")
  expected <- c(
    dataset = paste0("dataset_S*?-9_S*?_9_P-7_P_7_", today, "_<<yyyyMMddHHmm>>.zip"),
    effect = paste0("effect_S*?-9_S*?_9_P-7_P_7_", today, "_<<yyyyMMddHHmm>>.zip"),
    patch = paste0("patch_S*?-9_S*?_9_P-7_P_7_", today, "_<<yyyyMMddHHmm>>.zip")
  )
  qa_step(
    "each route resolves all five tokens and retains the authored date mask",
    expected,
    created
  )
  rx <- getFromNamespace("dta_container_regex", "DTAtools")(created[["dataset"]])
  archive <- paste0("dataset_SabcX-9_SyZ_9_P-7_P_7_", today, "_202511281200.zip")
  qa_step("stars and question marks from the study id remain wildcard operators", TRUE, grepl(rx, archive, perl = TRUE))
})
