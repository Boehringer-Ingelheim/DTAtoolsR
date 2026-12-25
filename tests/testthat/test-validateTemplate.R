# Coverage for R/validateTemplate.R -- the exported, package-namespace
# validate_template(), which re-uses (never re-implements) the Shiny app's own
# template engine (inst/shiny/dta_app/R/*.R) via a private, memoised
# environment (.dta_template_engine(), the same technique
# tests/testthat/helper-shinyapp.R's app_env() uses to reach that code from a
# test). See that file's header comment for why the app's helper files are not
# directly callable from package code.

# ---- Fixture helpers --------------------------------------------------------

# The path `filename` has inside the library ROOT `dir`: its kind folder
# (templates/ for creation and dataset templates, parties/, vocabulary/),
# created on demand. Every fixture below writes through this, so a test body
# names a root and a file and the library layout is decided in one place.
# A name matching no kind suffix lands directly in the root.
lib_file <- function(dir, filename) {
  sub <- if (grepl("[.]dta-(dataset-)?template[.]ya?ml$", filename)) {
    "templates"
  } else if (grepl("[.]dta-party[.]ya?ml$", filename)) {
    "parties"
  } else if (grepl("[.]dta-vocabulary[.]ya?ml$", filename)) {
    "vocabulary"
  } else {
    ""
  }
  target <- if (nzchar(sub)) file.path(dir, sub) else dir
  dir.create(target, recursive = TRUE, showWarnings = FALSE)
  file.path(target, filename)
}

# The lines of a minimal, fully valid creation template (see below).
clean_template_lines <- function(id = "clean_tpl", version_line = "version: \"1.0\"") {
  c(
    "kind: dta_creation_template",
    sprintf("id: %s", id),
    version_line,
    "base:",
    "  metadata:",
    "    title: Clean Template",
    "datasets:",
    "  - id: ds1",
    "    type: tabular",
    "    files: {filename: x.csv, type: csv}",
    "    columns:",
    "      - {id: COL1, type: SAS Char}"
  )
}

# A minimal, fully valid, buildable creation template: zero issues expected
# from ANY check. Parameterised by filename/id/version so the same shape can
# be reused (with a different id, or a deliberately colliding one) across
# several tests without duplicating the whole YAML body each time. Lands in
# the kind folder of the library root `dir`.
write_clean_template <- function(dir, filename = "clean.dta-template.yaml",
                                 id = "clean_tpl", version_line = "version: \"1.0\"") {
  writeLines(clean_template_lines(id, version_line), lib_file(dir, filename))
}

# Write `lines` to `filename` in the arbitrary directory `at` (created on
# demand) -- for the tests that put a file where it does NOT belong.
write_lines_at <- function(at, filename, lines) {
  dir.create(at, recursive = TRUE, showWarnings = FALSE)
  writeLines(lines, file.path(at, filename))
}

# A clean creation template in an arbitrary directory, or below the
# templates/ folder of library root `dir` (templates/<below>/<filename>).
write_clean_at <- function(at, filename, id) {
  write_lines_at(at, filename, clean_template_lines(id))
}
write_clean_below <- function(dir, below, filename, id) {
  write_clean_at(file.path(dir, "templates", below), filename, id)
}

# A minimal party profile (kind dta_party_profile), valid on its own.
party_lines <- function(id = "p_one") {
  c(
    "kind: dta_party_profile",
    sprintf("id: %s", id),
    "version: \"1.0\"",
    "role: supplier",
    "label: A Party",
    "affiliation:",
    "  name: Example Inc."
  )
}
write_party_file <- function(dir, id = "p_one", filename = paste0(id, ".dta-party.yaml")) {
  writeLines(party_lines(id), lib_file(dir, filename))
}

# Every row of `result` for `code`, asserted non-empty and (when `severity` is
# given) uniformly of that severity -- the one assertion shape almost every
# test below needs.
expect_code_row <- function(result, code, severity = NULL) {
  rows <- result[result$code == code, , drop = FALSE]
  testthat::expect_gt(nrow(rows), 0)
  if (!is.null(severity)) {
    testthat::expect_true(all(rows$severity == severity))
  }
  rows
}

expect_no_code_row <- function(result, code) {
  rows <- result[result$code == code, , drop = FALSE]
  testthat::expect_equal(nrow(rows), 0)
}

# ---- Argument validation ----------------------------------------------------

test_that("validate_template() aborts for a path that does not exist", {
  expect_error(
    validate_template(file.path(withr::local_tempdir(), "nope")),
    regexp = "does not exist", class = "rlang_error"
  )
})

test_that("validate_template() aborts for a non-scalar/empty path", {
  expect_error(validate_template(character(0)), regexp = "single non-empty", class = "rlang_error")
  expect_error(validate_template(NA_character_), regexp = "single non-empty", class = "rlang_error")
  expect_error(validate_template(c("a", "b")), regexp = "single non-empty", class = "rlang_error")
})

test_that("validate_template() aborts for a non-scalar-logical strict", {
  dir <- withr::local_tempdir()
  expect_error(validate_template(dir, strict = "yes"), regexp = "single `TRUE`/`FALSE`", class = "rlang_error")
  expect_error(validate_template(dir, strict = NA), regexp = "single `TRUE`/`FALSE`", class = "rlang_error")
})

test_that("validate_template() aborts for an unknown kind in `kinds`", {
  dir <- withr::local_tempdir()
  expect_error(validate_template(dir, kinds = "not_a_kind"), regexp = "Unknown template kind", class = "rlang_error")
})

# ---- Clean directory --------------------------------------------------------

test_that("a directory containing only a fully valid template returns zero rows", {
  dir <- withr::local_tempdir()
  write_clean_template(dir)

  result <- validate_template(dir)

  expect_s3_class(result, "data.frame")
  expect_equal(
    names(result),
    c("file", "kind", "id", "version", "severity", "code", "message")
  )
  expect_equal(nrow(result), 0)
})

test_that("strict = TRUE stays silent on a clean directory", {
  dir <- withr::local_tempdir()
  write_clean_template(dir)

  expect_no_error(validate_template(dir, strict = TRUE))
})

# ---- kind_unknown ------------------------------------------------------------

test_that("kind_unknown fires for a kind that is not one of the four known values", {
  dir <- withr::local_tempdir()
  writeLines(
    c("kind: not_a_real_kind", "id: foo", "version: \"1.0\""),
    lib_file(dir, "bad_kind.dta-template.yaml")
  )

  # The name carries a template suffix, so the app means to load the file; with
  # an unreadable header the app does not offer it, and only names it among the
  # skipped files (decision E2).
  result <- validate_template(dir)
  expect_code_row(result, "kind_unknown", "error")
  expect_error(validate_template(dir, strict = TRUE), regexp = "kind_unknown", class = "rlang_error")
})

test_that("a file without a template suffix keeps the header findings at warning", {
  dir <- withr::local_tempdir()
  scratch <- file.path(dir, "scratch.yaml")

  # kind unknown
  writeLines(c("kind: not_a_real_kind", "id: foo", "version: \"1.0\""), scratch)
  expect_code_row(validate_template(scratch), "kind_unknown", "warning")
  # An explicitly named file is checked whatever it is called; as a warning the
  # finding does not stop a strict run.
  expect_no_error(validate_template(scratch, strict = TRUE))
  # id and version absent
  writeLines(c("kind: dta_creation_template", "base: {metadata: {}}", "datasets: []"), scratch)
  result <- validate_template(scratch)
  expect_code_row(result, "id_missing", "warning")
  expect_code_row(result, "version_missing", "warning")
})

# ---- id_missing / version_missing -------------------------------------------

test_that("id_missing fires when 'id' is absent", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template", "version: \"1.0\"",
      "base: {metadata: {}}", "datasets: []"
    ),
    lib_file(dir, "no_id.dta-template.yaml")
  )

  result <- validate_template(dir)
  expect_code_row(result, "id_missing", "error")
  expect_error(validate_template(dir, strict = TRUE), regexp = "id_missing", class = "rlang_error")
})

test_that("version_missing fires when 'version' is absent", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template", "id: foo",
      "base: {metadata: {}}", "datasets: []"
    ),
    lib_file(dir, "no_version.dta-template.yaml")
  )

  result <- validate_template(dir)
  expect_code_row(result, "version_missing", "error")
  expect_error(validate_template(dir, strict = TRUE), regexp = "version_missing", class = "rlang_error")
})

# ---- version_unquoted / version_unparseable ---------------------------------

test_that("version_unquoted fires on an unquoted numeric version but not on a quoted one", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template", "id: unquoted_tpl", "version: 1.0",
      "base: {metadata: {}}", "datasets: []"
    ),
    lib_file(dir, "unquoted.dta-template.yaml")
  )
  writeLines(
    c(
      "kind: dta_creation_template", "id: quoted_tpl", "version: \"1.0\"",
      "base: {metadata: {}}", "datasets: []"
    ),
    lib_file(dir, "quoted.dta-template.yaml")
  )

  result <- validate_template(dir)

  unquoted_rows <- expect_code_row(result, "version_unquoted", "error")
  expect_equal(unquoted_rows$file, lib_file(dir, "unquoted.dta-template.yaml"))
  expect_false("quoted.dta-template.yaml" %in% basename(unquoted_rows$file))
})

test_that("version_unparseable fires for a version that does not parse as numeric_version()", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template", "id: foo", "version: \"not-a-version!!\"",
      "base: {metadata: {}}", "datasets: []"
    ),
    lib_file(dir, "bad_version.dta-template.yaml")
  )

  result <- validate_template(dir)
  expect_code_row(result, "version_unparseable", "warning")
})

# ---- duplicate_id_version ----------------------------------------------------

test_that("duplicate_id_version fires when two files share kind + id + version", {
  dir <- withr::local_tempdir()
  write_clean_template(dir, filename = "a.dta-template.yaml", id = "dup_tpl")
  write_clean_template(dir, filename = "b.dta-template.yaml", id = "dup_tpl")

  result <- validate_template(dir)
  expect_code_row(result, "duplicate_id_version", "warning")
})

# ---- target_invalid / target_machine_owned ----------------------------------

test_that("target_invalid fires for an option target that is not a real metadata field", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: bad_target",
      "version: \"1.0\"",
      "abstract: true",
      "base: {metadata: {}}",
      "datasets: []",
      "options:",
      "  - id: opt1",
      "    type: text",
      "    target: metadata.not_a_real_field"
    ),
    lib_file(dir, "bad_target.dta-template.yaml")
  )

  result <- validate_template(dir)
  expect_code_row(result, "target_invalid", "warning")
})

test_that("target_machine_owned fires for a target naming a machine-owned metadata field", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: forged_provenance",
      "version: \"1.0\"",
      "abstract: true",
      "base: {metadata: {}}",
      "datasets: []",
      "options:",
      "  - id: opt1",
      "    type: text",
      "    target: metadata.template"
    ),
    lib_file(dir, "forged.dta-template.yaml")
  )

  result <- validate_template(dir)
  expect_code_row(result, "target_machine_owned", "error")
})

test_that("target_machine_owned fires for the dtatools_version stamp, as an option target and as an effect", {
  for (body in list(
    c("    type: text", "    target: metadata.dtatools_version"),
    c(
      "    type: boolean", "    default: false", "    effects:", "      \"yes\":",
      "        - path: metadata.dtatools_version", "          value: \"0.0.1\""
    )
  )) {
    dir <- withr::local_tempdir()
    writeLines(
      c(
        "kind: dta_creation_template", "id: forged_stamp", "version: \"1.0\"",
        "abstract: true", "base: {metadata: {}}", "datasets: []",
        "options:", "  - id: opt1", body
      ),
      lib_file(dir, "forged_stamp.dta-template.yaml")
    )
    expect_code_row(validate_template(dir), "target_machine_owned", "error")
  }
})

test_that("target_machine_owned also fires when the forged target is hidden in a non-default effects branch", {
  # This is the entire reason target_machine_owned is its own static check
  # rather than relying on the instantiate dry-run alone: a dry run using
  # DEFAULT selections never chooses the "yes" branch of a boolean option
  # whose default is FALSE, so a forged target hidden there would otherwise
  # ship undetected.
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: forged_hidden",
      "version: \"1.0\"",
      "abstract: true",
      "base: {metadata: {}}",
      "datasets: []",
      "options:",
      "  - id: sneaky",
      "    type: boolean",
      "    default: false",
      "    effects:",
      "      \"yes\":",
      "        - path: metadata.import_issues",
      "          value: []"
    ),
    lib_file(dir, "forged_hidden.dta-template.yaml")
  )

  result <- validate_template(dir)
  expect_code_row(result, "target_machine_owned", "error")
})

# ---- extends_unresolved / extends_cycle -------------------------------------

test_that("extends_unresolved fires when 'extends:' names a template not in this directory", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: child_tpl",
      "version: \"1.0\"",
      "abstract: true",
      "extends: nonexistent_parent",
      "base: {metadata: {}}",
      # Abstract templates skip the instantiate dry-run, so this entry need
      # not be buildable; resolution must still diagnose the missing parent.
      "datasets:",
      "  - id: placeholder"
    ),
    lib_file(dir, "child.dta-template.yaml")
  )

  result <- validate_template(dir)
  expect_code_row(result, "extends_unresolved", "warning")
})

test_that("extends_cycle fires for a two-node extends cycle", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template", "id: cyc_a", "version: \"1.0\"",
      "abstract: true", "extends: cyc_b", "base: {metadata: {}}",
      "datasets:", "  - id: placeholder"
    ),
    lib_file(dir, "a.dta-template.yaml")
  )
  writeLines(
    c(
      "kind: dta_creation_template", "id: cyc_b", "version: \"1.0\"",
      "abstract: true", "extends: cyc_a", "base: {metadata: {}}",
      "datasets:", "  - id: placeholder"
    ),
    lib_file(dir, "b.dta-template.yaml")
  )

  result <- validate_template(dir)
  expect_code_row(result, "extends_cycle", "warning")
})

# ---- dataset_template_unresolved / patch_incoherent -------------------------

test_that("dataset_template_unresolved fires for a datasets[].template ref not in this directory", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: uses_missing_ds_tpl",
      "version: \"1.0\"",
      "abstract: true",
      "base: {metadata: {}}",
      "datasets:",
      "  - template: no_such_dataset_tpl@1.0"
    ),
    lib_file(dir, "uses_missing.dta-template.yaml")
  )

  result <- validate_template(dir)
  expect_code_row(result, "dataset_template_unresolved", "warning")
})

test_that("patch_incoherent fires when remove_columns names an absent column id", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_dataset_template",
      "id: ds_tpl",
      "version: \"1.0\"",
      "dataset:",
      "  id: ds1",
      "  type: tabular",
      "  files: {filename: x.csv, type: csv}",
      "  columns:",
      "    - {id: COL1, type: SAS Char}"
    ),
    lib_file(dir, "ds_tpl.dta-dataset-template.yaml")
  )
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: uses_patch",
      "version: \"1.0\"",
      "abstract: true",
      "base: {metadata: {}}",
      "datasets:",
      "  - template: ds_tpl@1.0",
      "    patch:",
      "      remove_columns: [NOPE_NOT_A_COLUMN]"
    ),
    lib_file(dir, "uses_patch.dta-template.yaml")
  )

  result <- validate_template(dir)
  expect_code_row(result, "patch_incoherent", "warning")
})

test_that("a coherent template:/patch: dataset entry does not fire patch_incoherent or instantiate_failed", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_dataset_template",
      "id: ds_tpl_ok",
      "version: \"1.0\"",
      "dataset:",
      "  id: ds1",
      "  type: tabular",
      "  files: {filename: x.csv, type: csv}",
      "  columns:",
      "    - {id: COL1, type: SAS Char}",
      "    - {id: COL2, type: SAS Char}"
    ),
    lib_file(dir, "ds_tpl_ok.dta-dataset-template.yaml")
  )
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: uses_patch_ok",
      "version: \"1.0\"",
      "base: {metadata: {}}",
      "datasets:",
      "  - template: ds_tpl_ok@1.0",
      "    patch:",
      "      remove_columns: [COL2]"
    ),
    lib_file(dir, "uses_patch_ok.dta-template.yaml")
  )

  result <- validate_template(dir)
  expect_no_code_row(result, "patch_incoherent")
  expect_no_code_row(result, "instantiate_failed")
})

# ---- dataset_missing: def$dataset / def$datasets partial-matching guard ----

test_that("dataset_missing fires, as an error, when a dta_dataset_template carries 'datasets:' instead of 'dataset:'", {
  # PINNED BUG: .dta_template_check_dataset_tpl() used to read def$dataset,
  # and R's `$` on a list falls back to partial matching. 'dataset' is a
  # strict prefix of 'datasets' -- a DIFFERENT, equally legitimate top-level
  # key (a dta_creation_template's own datasets: array) -- so a
  # dta_dataset_template file that was slipped a 'datasets:' array instead
  # (the obvious mistake when converting one kind of template into the other)
  # had def$dataset silently return that array, and every check downstream
  # walked it as if it were the real dataset body: zero issues reported for a
  # file with no usable dataset at all. Fixed by reading def[["dataset"]],
  # which matches exactly, and reporting the absence explicitly.
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_dataset_template",
      "id: slipped",
      "version: \"1.0\"",
      "datasets:",
      "  - id: one",
      "    type: tabular",
      "    files:",
      "      filename: one.tsv",
      "    columns:",
      "      - id: C1",
      "        type: SAS Char"
    ),
    lib_file(dir, "slipped.dta-dataset-template.yaml")
  )

  result <- validate_template(dir)
  rows <- expect_code_row(result, "dataset_missing", "error")
  # The specific hint distinguishing "absent entirely" from "the sibling
  # plural key was used instead" -- the exact, actionable diagnosis for the
  # mistake this test pins.
  expect_match(rows$message, "datasets:", fixed = TRUE)
})

# ---- dataset identity: id / name / description --------------------------

write_dataset_tpl <- function(dir, identity_lines) {
  writeLines(
    c(
      "kind: dta_dataset_template",
      "id: ident",
      "version: \"1.0\"",
      "dataset:",
      paste0("  ", identity_lines),
      "  type: tabular",
      "  files: {filename: one.tsv}",
      "  columns:",
      "    - {id: C1, type: SAS Char}"
    ),
    lib_file(dir, "ident.dta-dataset-template.yaml")
  )
}

test_that("a dataset template with no id is a dataset_id_missing error, matching the engine's reader", {
  dir <- withr::local_tempdir()
  write_dataset_tpl(dir, "description: Only a long text")
  expect_code_row(validate_template(dir), "dataset_id_missing", "error")
  # The engine refuses the same file, so the error is not stricter than the app.
  read <- app_env()$read_dataset_template(lib_file(dir, "ident.dta-dataset-template.yaml"))
  expect_false(isTRUE(read$ok))
})

test_that("a dataset template with an id passes the identity check", {
  dir <- withr::local_tempdir()
  write_dataset_tpl(dir, c("id: ds1", "name: Dataset one", "description: Long text."))
  result <- validate_template(dir)
  expect_no_code_row(result, "dataset_id_missing")
  expect_no_code_row(result, "dataset_field_invalid")
})

test_that("a dataset template in the pre-id shape is dataset_id_missing", {
  # No backwards compatibility: `name:` is the label, never the identifier.
  dir <- withr::local_tempdir()
  write_dataset_tpl(dir, c("name: ds1", "description: Dataset one"))
  expect_code_row(validate_template(dir), "dataset_id_missing", "error")
})

test_that("a non-scalar or missing id, name or description is dataset_field_invalid, naming the key as written", {
  cases <- list(
    list(lines = c("id: [a, b]"), key = "'id'"),
    list(lines = c("id: ds1", "name: [a, b]"), key = "'name'"),
    list(lines = c("id: ds1", "description: {x: 1}"), key = "'description'"),
    list(lines = c("name: [a, b]"), key = "'name'"),
    list(lines = c("id: .na"), key = "'id'")
  )
  for (case in cases) {
    dir <- withr::local_tempdir()
    write_dataset_tpl(dir, case$lines)
    rows <- expect_code_row(validate_template(dir), "dataset_field_invalid", "error")
    expect_match(rows$message, case$key, fixed = TRUE)
  }
})

test_that("an empty or null dataset id is dataset_id_missing", {
  for (line in c("id: \"\"", "id: ~")) {
    dir <- withr::local_tempdir()
    write_dataset_tpl(dir, line)
    expect_code_row(validate_template(dir), "dataset_id_missing", "error")
  }
})

test_that("an inline dataset with a list for its name is dataset_field_invalid", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: inline_tpl",
      "version: \"1.0\"",
      "abstract: true",
      "base:",
      "  metadata:",
      "    title: Inline",
      "datasets:",
      "  - id: ds1",
      "    name: [a, b]",
      "    type: tabular",
      "    files: {filename: x.csv, type: csv}",
      "    columns:",
      "      - {id: COL1, type: SAS Char}"
    ),
    lib_file(dir, "inline.dta-template.yaml")
  )
  rows <- expect_code_row(validate_template(dir), "dataset_field_invalid", "error")
  expect_match(rows$message, "Inline dataset", fixed = TRUE)
})

test_that("an inline dataset with no id is a dataset_id_missing error, even in an abstract template", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: abs_tpl",
      "version: \"1.0\"",
      "abstract: true",
      "base:",
      "  metadata:",
      "    title: Abstract",
      "datasets:",
      "  - type: tabular",
      "    description: No identifier at all",
      "    files: {filename: x.csv, type: csv}",
      "    columns:",
      "      - {id: COL1, type: SAS Char}"
    ),
    lib_file(dir, "abs.dta-template.yaml")
  )
  rows <- expect_code_row(validate_template(dir), "dataset_id_missing", "error")
  expect_match(rows$message, "Inline dataset", fixed = TRUE)
})

test_that("a verb-form datasets: section checks its add:/modify: entries, not its verb keys", {
  # The verb form is a MAPPING (add/modify/remove/order); walking it as a list
  # of entries once reported dataset_id_missing for every verb key.
  write_verb_child <- function(dir, added_id_line) {
    writeLines(
      c(
        "kind: dta_creation_template",
        "id: parent_tpl",
        "version: \"1.0\"",
        "base:",
        "  metadata:",
        "    title: Parent",
        "datasets:",
        "  - id: ds0",
        "    type: tabular",
        "    files: {filename: a.csv, type: csv}",
        "    columns:",
        "      - {id: COL1, type: SAS Char}",
        "  - id: ds1",
        "    type: tabular",
        "    files: {filename: b.csv, type: csv}",
        "    columns:",
        "      - {id: COL1, type: SAS Char}"
      ),
      lib_file(dir, "parent.dta-template.yaml")
    )
    writeLines(
      c(
        "kind: dta_creation_template",
        "id: child_tpl",
        "version: \"1.0\"",
        "extends: parent_tpl@1.0",
        "datasets:",
        "  remove: [ds0]",
        "  add:",
        added_id_line,
        "      type: tabular",
        "      files: {filename: c.csv, type: csv}",
        "      columns:",
        "        - {id: COL1, type: SAS Char}",
        "  modify:",
        "    - {id: ds1, description: Modified}",
        "  order: [ds2, ds1]"
      ),
      lib_file(dir, "child.dta-template.yaml")
    )
  }

  dir <- withr::local_tempdir()
  write_verb_child(dir, "    - id: ds2")
  result <- validate_template(dir)
  expect_no_code_row(result, "dataset_id_missing")
  expect_no_code_row(result, "dataset_field_invalid")

  # The add: entries really are checked: one without an id is still reported,
  # exactly once (not once per verb key).
  dir2 <- withr::local_tempdir()
  write_verb_child(dir2, "    - description: No identifier")
  rows <- expect_code_row(validate_template(dir2), "dataset_id_missing", "error")
  expect_equal(nrow(rows), 1L)
})

test_that("a well-formed dta_dataset_template with a proper 'dataset:' body validates clean", {
  # The positive control for the guard above: dataset_missing must not fire
  # (or anything else) for a template that correctly uses the singular key,
  # so the new check cannot be satisfied by rejecting every dataset template.
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_dataset_template",
      "id: has_dataset_body",
      "version: \"1.0\"",
      "dataset:",
      "  id: ds1",
      "  type: tabular",
      "  files: {filename: x.csv, type: csv}",
      "  columns:",
      "    - {id: COL1, type: SAS Char}"
    ),
    lib_file(dir, "has_dataset_body.dta-dataset-template.yaml")
  )

  result <- validate_template(dir)
  expect_equal(nrow(result), 0, info = paste(utils::capture.output(print(result)), collapse = "\n"))
})

# ---- column_spec_invalid -----------------------------------------------------

write_column_tpl <- function(dir, col_line) {
  writeLines(
    c(
      "kind: dta_dataset_template",
      "id: colspec",
      "version: \"1.0\"",
      "dataset:",
      "  id: ds1",
      "  type: tabular",
      "  files: {filename: x.csv, type: csv}",
      "  columns:",
      "    - {id: GOOD, type: SAS Char, length: 5, examples: [abc]}",
      paste0("    - ", col_line)
    ),
    lib_file(dir, "colspec.dta-dataset-template.yaml")
  )
}

test_that("column_spec_invalid fires, as an error naming the column, when DTAColumnSpec rejects a column", {
  # An example that breaks the column's own pattern: rejected by the validator
  # today, independent of any newer value-vs-type checks.
  dir <- withr::local_tempdir()
  write_column_tpl(dir, "{id: BADPAT, type: SAS Char, pattern: \"^[0-9]+$\", examples: [abc]}")
  rows <- expect_code_row(validate_template(dir), "column_spec_invalid", "error")
  expect_equal(nrow(rows), 1)
  expect_match(rows$message, "BADPAT", fixed = TRUE)
  expect_false(any(grepl("GOOD", rows$message, fixed = TRUE)))
})

test_that("column_spec_invalid fires for a dataset template column whose example is longer than its length", {
  dir <- withr::local_tempdir()
  write_column_tpl(dir, "{id: TOOLONG, type: SAS Char, length: 3, examples: [abcdef]}")
  rows <- expect_code_row(validate_template(dir), "column_spec_invalid", "error")
  expect_match(rows$message, "TOOLONG", fixed = TRUE)
})

test_that("a dataset template whose columns all fit validates with no column_spec_invalid row", {
  dir <- withr::local_tempdir()
  write_column_tpl(dir, "{id: FITS, type: SAS Char, length: 5, examples: [abc]}")
  expect_no_code_row(validate_template(dir), "column_spec_invalid")
})

test_that("a column with a values_from binding is built without the binding key tripping column_spec_invalid", {
  dir <- withr::local_tempdir()
  write_column_tpl(dir, "{id: BOUND, type: SAS Char, values_from: {vocabulary: nowhere}}")
  expect_no_code_row(validate_template(dir), "column_spec_invalid")
})

test_that("strict = TRUE aborts on a column_spec_invalid error", {
  dir <- withr::local_tempdir()
  write_column_tpl(dir, "{id: BADPAT, type: SAS Char, pattern: \"^[0-9]+$\", examples: [abc]}")
  err <- tryCatch(validate_template(dir, strict = TRUE), error = function(e) e)
  expect_s3_class(err, "rlang_error")
  expect_match(conditionMessage(err), "found 1 error", fixed = TRUE)
  expect_match(conditionMessage(err), "[column_spec_invalid]", fixed = TRUE)
})

# ---- linter codes (lint_dta) ------------------------------------------------

write_rule_dataset_tpl <- function(dir, rule_lines) {
  writeLines(
    c(
      "kind: dta_dataset_template",
      "id: ruled",
      "version: \"1.0\"",
      "dataset:",
      "  id: ds1",
      "  type: tabular",
      "  files: {filename: x.csv, type: csv}",
      "  columns:",
      "    - {id: COL1, type: SAS Char}",
      "    - {id: BOUND, type: SAS Char, values_from: {vocabulary: nowhere}}",
      "  rules:",
      rule_lines
    ),
    lib_file(dir, "ruled.dta-dataset-template.yaml")
  )
}

test_that("a dataset template rule on an undeclared column is a rule_column_undeclared error", {
  dir <- withr::local_tempdir()
  write_rule_dataset_tpl(dir, "    - {id: r1, type: col_unique, columns: [MISSING]}")
  result <- validate_template(dir)
  rows <- expect_code_row(result, "rule_column_undeclared", "error")
  expect_equal(nrow(rows), 1)
  err <- tryCatch(validate_template(dir, strict = TRUE), error = function(e) e)
  expect_s3_class(err, "rlang_error")
  expect_match(conditionMessage(err), "found 1 error", fixed = TRUE)
  expect_match(conditionMessage(err), "[rule_column_undeclared]", fixed = TRUE)
})

test_that("a dataset template with rules on declared columns, including a values_from column, is clean", {
  dir <- withr::local_tempdir()
  write_rule_dataset_tpl(dir, c(
    "    - {id: r1, type: col_unique, columns: [COL1]}",
    "    - {id: r2, type: col_unique, columns: [BOUND]}"
  ))
  # The deliberately unresolvable binding warns on its own; what matters is that
  # it is neither a column_spec_invalid nor a rule finding.
  result <- validate_template(dir)
  expect_equal(result$code, "values_from_unresolved")
})

test_that("a creation template whose dataset repeats a rule id fails to instantiate", {
  # The DTAColumnSpecCollection class invariant now rejects the duplicate id at
  # construction, so the build itself fails: instantiate_failed is the expected
  # code, and lint_dta() is never reached for it (no rule_id_duplicate row).
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: dup_rules",
      "version: \"1.0\"",
      "base:",
      "  metadata:",
      "    title: Dup",
      "datasets:",
      "  - id: ds1",
      "    type: tabular",
      "    files: {filename: x.csv, type: csv}",
      "    columns:",
      "      - {id: COL1, type: SAS Char}",
      "    rules:",
      "      - {id: r1, type: col_unique, columns: [COL1]}",
      "      - {id: r1, type: col_unique, columns: [COL1]}"
    ),
    lib_file(dir, "dup_rules.dta-template.yaml")
  )
  result <- validate_template(dir)
  expect_code_row(result, "instantiate_failed", "error")
  expect_no_code_row(result, "rule_id_duplicate")
})

test_that("a clean creation template, with and without rules, raises none of the linter codes", {
  dir <- withr::local_tempdir()
  write_clean_template(dir)
  result <- validate_template(dir)
  linter_codes <- c(
    "rule_invalid", "rule_id_duplicate", "rule_column_undeclared",
    "rule_range_non_numeric", "rule_condition_operator_invalid",
    "rule_condition_numeric_on_text", "rule_condition_value_unfit",
    "rule_condition_value_outside_values", "group_constraint_unknown_condition",
    "rules_without_columns", "rule_not_checkable", "format_narrower_than_length"
  )
  expect_false(any(result$code %in% linter_codes))
  expect_equal(nrow(result), 0)
})

test_that("an inline creation-template column the spec rejects still surfaces as instantiate_failed", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: inline_bad",
      "version: \"1.0\"",
      "base:",
      "  metadata:",
      "    title: Inline bad",
      "datasets:",
      "  - id: ds1",
      "    type: tabular",
      "    files: {filename: x.csv, type: csv}",
      "    columns:",
      "      - {id: BADPAT, type: SAS Char, pattern: \"^[0-9]+$\", examples: [abc]}"
    ),
    lib_file(dir, "inline_bad.dta-template.yaml")
  )
  expect_code_row(validate_template(dir), "instantiate_failed", "error")
})

test_that("a dta_creation_template's own 'datasets:' key is correct and must not trip dataset_missing", {
  # The guard against over-firing: 'datasets:' (plural) is the CORRECT,
  # documented key for a dta_creation_template -- dataset_missing is scoped to
  # dta_dataset_template's .dta_template_check_dataset_tpl() only, and must
  # never fire for the kind where 'datasets:' genuinely belongs.
  dir <- withr::local_tempdir()
  write_clean_template(dir)

  result <- validate_template(dir)
  expect_no_code_row(result, "dataset_missing")
  expect_equal(nrow(result), 0, info = paste(utils::capture.output(print(result)), collapse = "\n"))
})

# ---- party_slot_invalid ------------------------------------------------------

test_that("party_slot_invalid fires for a slot target that is not metadata.supplier/receiver", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: bad_slot_target",
      "version: \"1.0\"",
      "abstract: true",
      "base: {metadata: {}}",
      "datasets: []",
      "party_slots:",
      "  - id: supplier_choice",
      "    target: metadata.not_a_party_target"
    ),
    lib_file(dir, "bad_slot.dta-template.yaml")
  )

  result <- validate_template(dir)
  expect_code_row(result, "party_slot_invalid", "warning")
})

test_that("party_slot_invalid fires for a named profile id that does not exist", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: bad_slot_profile",
      "version: \"1.0\"",
      "abstract: true",
      "base: {metadata: {}}",
      "datasets: []",
      "party_slots:",
      "  - id: supplier_choice",
      "    target: metadata.supplier",
      "    profiles: [not_a_real_profile]"
    ),
    lib_file(dir, "bad_slot_profile.dta-template.yaml")
  )

  result <- validate_template(dir)
  expect_code_row(result, "party_slot_invalid", "warning")
})

# ---- instantiate_failed ------------------------------------------------------

test_that("instantiate_failed fires when a non-abstract template cannot actually be built", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: broken_build",
      "version: \"1.0\"",
      "base: {metadata: {}}",
      "datasets:",
      "  - no_such_dataset_file.yaml"
    ),
    lib_file(dir, "broken_build.dta-template.yaml")
  )

  result <- validate_template(dir)
  expect_code_row(result, "instantiate_failed", "error")
})

test_that("instantiate_failed does not fire for an abstract template that cannot itself be built", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: broken_abstract_base",
      "version: \"1.0\"",
      "abstract: true",
      "base: {metadata: {}}",
      "datasets:",
      "  - no_such_dataset_file.yaml"
    ),
    lib_file(dir, "broken_abstract.dta-template.yaml")
  )

  result <- validate_template(dir)
  expect_no_code_row(result, "instantiate_failed")
})

# ---- parse_failed -------------------------------------------------------------

test_that("a malformed file yields one parse_failed error row, and other files are still validated", {
  dir <- withr::local_tempdir()
  # A leading tab is invalid YAML indentation and reliably fails to parse.
  writeLines(
    c("kind: dta_creation_template", "\tid: bad"),
    lib_file(dir, "malformed.dta-template.yaml")
  )
  write_clean_template(dir, filename = "clean.dta-template.yaml", id = "still_checked")

  result <- validate_template(dir)

  malformed_rows <- result[result$file == lib_file(dir, "malformed.dta-template.yaml"), , drop = FALSE]
  expect_equal(nrow(malformed_rows), 1)
  expect_equal(malformed_rows$code, "parse_failed")
  expect_equal(malformed_rows$severity, "error")

  # The clean sibling file is unaffected: no rows of its own at all.
  clean_rows <- result[result$file == lib_file(dir, "clean.dta-template.yaml"), , drop = FALSE]
  expect_equal(nrow(clean_rows), 0)
})

# ---- strict = TRUE ------------------------------------------------------------

test_that("strict = TRUE aborts, summarising the error count, when any row is severity 'error'", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template", "id: unquoted_tpl", "version: 1.0",
      "base: {metadata: {}}", "datasets: []"
    ),
    lib_file(dir, "unquoted.dta-template.yaml")
  )

  result <- validate_template(dir)
  errs <- result[result$severity == "error", , drop = FALSE]
  expect_gte(nrow(errs), 1)

  err <- tryCatch(validate_template(dir, strict = TRUE), error = function(e) e)
  expect_s3_class(err, "rlang_error")
  msg <- conditionMessage(err)
  expect_match(msg, "Template validation found", fixed = TRUE)
  expect_match(msg, sprintf("found %d error", nrow(errs)), fixed = TRUE)
  expect_match(msg, "[version_unquoted]", fixed = TRUE)
  expect_true("version_unquoted" %in% errs$code)
})

test_that("strict = TRUE does not abort on warning-only findings and returns the rows", {
  dir <- withr::local_tempdir()
  # a contact the reader drops is a warning: the profile itself still loads
  writeLines(
    c(party_lines("lossy"), "contacts:", "  - Jane Doe"),
    lib_file(dir, "lossy.dta-party.yaml")
  )
  expected <- validate_template(dir)
  expect_gte(nrow(expected), 1)
  expect_true(all(expected$severity == "warning"))

  expect_no_error(res <- validate_template(dir, strict = TRUE))
  expect_true("party_contact_dropped" %in% res$code)
  expect_false(any(res$severity == "error"))
  expect_true(all(res$severity == "warning"))
})

test_that("strict = TRUE lists at most five errors and counts the rest", {
  dir <- withr::local_tempdir()
  for (i in 1:7) {
    nm <- paste0("m", i)
    writeLines(party_lines(nm), lib_file(dir, paste0(nm, ".dta-template.yaml")))
  }
  result <- validate_template(dir)
  expect_equal(sum(result$severity == "error"), 7)

  err <- tryCatch(validate_template(dir, strict = TRUE), error = function(e) e)
  expect_s3_class(err, "rlang_error")
  msg <- conditionMessage(err)
  expect_match(msg, "found 7 error", fixed = TRUE)
  expect_match(msg, "... and 2 more", fixed = TRUE)
  lines <- strsplit(msg, "\n", fixed = TRUE)[[1]]
  expect_equal(sum(grepl("[kind_suffix_mismatch]", lines, fixed = TRUE)), 5)
})

test_that("strict = TRUE never evaluates the offending file's path as a cli format string", {
  # .dta_template_strict_check() sprintf()s preview$file (author-controlled --
  # here, the template's own file name) straight into a cli_abort() bullet.
  # Before the fix, a `{`/`}` in that path was glue-evaluated in the
  # validating session instead of printed literally.
  dir <- withr::local_tempdir()
  payload_file <- "u{stop('evaluated')}.dta-template.yaml"
  writeLines(
    c(
      "kind: dta_creation_template", "id: unquoted_tpl", "version: 1.0",
      "base: {metadata: {}}", "datasets: []"
    ),
    lib_file(dir, payload_file)
  )

  err <- tryCatch(validate_template(dir, strict = TRUE), error = function(e) e)
  expect_s3_class(err, "rlang_error")
  expect_true(grepl(payload_file, conditionMessage(err), fixed = TRUE))
})

# ---- kinds filter -------------------------------------------------------------

test_that("kinds restricts which files get their own report row but not cross-file resolution", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_dataset_template", "id: ds_tpl_k", "version: \"1.0\"",
      "dataset:",
      "  id: ds1", "  type: tabular", "  files: {filename: x.csv, type: csv}",
      "  columns:", "    - {id: COL1, type: SAS Char}"
    ),
    lib_file(dir, "ds_tpl_k.dta-dataset-template.yaml")
  )
  writeLines(
    c(
      "kind: dta_creation_template", "id: uses_ds_tpl_k", "version: \"1.0\"",
      "base: {metadata: {}}",
      "datasets:", "  - template: ds_tpl_k@1.0"
    ),
    lib_file(dir, "uses_ds_tpl_k.dta-template.yaml")
  )

  result <- validate_template(dir, kinds = "dta_creation_template")

  # The dataset template file itself is never reported on (excluded by
  # `kinds`), but its OWN presence still resolves the creation template's
  # datasets[].template ref cleanly -- no false dataset_template_unresolved.
  expect_false(any(grepl("ds_tpl_k[.]dta-dataset-template", result$file)))
  expect_no_code_row(result, "dataset_template_unresolved")
  expect_no_code_row(result, "instantiate_failed")
})

# ---- Controlled vocabularies ------------------------------------------------

# A valid `dta_vocabulary` file. Parameterised the same way
# write_clean_template() is, for the same reason.
write_vocab_file <- function(dir, id = "visit", filename = NULL,
                             body = c("terms:", "  - code: SCR", "  - code: EOT")) {
  if (is.null(filename)) {
    filename <- paste0(id, ".dta-vocabulary.yaml")
  }
  writeLines(
    c(
      "kind: dta_vocabulary",
      sprintf("id: %s", id),
      "version: \"1.0\"",
      "label: Visits",
      body
    ),
    lib_file(dir, filename)
  )
}

test_that("a valid vocabulary file yields zero rows", {
  dir <- withr::local_tempdir()
  write_vocab_file(dir)

  result <- validate_template(dir)
  expect_equal(nrow(result), 0, info = paste(utils::capture.output(print(result)), collapse = "\n"))
})

test_that("vocabulary_invalid fires, as an error, for a vocabulary that will not read", {
  dir <- withr::local_tempdir()
  # A declared type its codes cannot satisfy. Severity is "error", not
  # "warning": a vocabulary that will not read contributes no terms at all, so
  # any column bound to it would end up silently unvalidated.
  writeLines(
    c(
      "kind: dta_vocabulary", "id: broken", "version: \"1.0\"",
      "type: categorical",
      "terms:", "  - code: SCR"
    ),
    lib_file(dir, "broken.dta-vocabulary.yaml")
  )

  result <- validate_template(dir)
  expect_code_row(result, "vocabulary_invalid", "error")
})

test_that("vocabulary_invalid fires for a columns: entry with a bad field", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_vocabulary", "id: pairs", "version: \"1.0\"",
      "columns:", "  - id: GFTEST", "    field: decode",
      "terms:", "  - code: TRNSCPTN"
    ),
    lib_file(dir, "pairs.dta-vocabulary.yaml")
  )

  result <- validate_template(dir)
  expect_code_row(result, "vocabulary_invalid", "error")
})

test_that("vocabulary_unresolved fires when extends: names a vocabulary not in this directory", {
  dir <- withr::local_tempdir()
  write_vocab_file(
    dir,
    id = "child",
    body = c("extends: nosuch@1.0", "add_terms: [X]")
  )

  result <- validate_template(dir)
  expect_code_row(result, "vocabulary_unresolved", "warning")
})

test_that("a resolvable extends: chain does not fire either vocabulary code", {
  dir <- withr::local_tempdir()
  write_vocab_file(dir, id = "visit")
  write_vocab_file(
    dir,
    id = "visit_onc",
    body = c("extends: visit@1.0", "add_terms: [C2D1]", "remove_terms: [EOT]")
  )

  result <- validate_template(dir)
  expect_no_code_row(result, "vocabulary_unresolved")
  expect_no_code_row(result, "vocabulary_invalid")
  expect_no_code_row(result, "vocabulary_extends_failed")
})

test_that("vocabulary_extends_failed fires, as an error, for a two-node cycle", {
  dir <- withr::local_tempdir()
  write_vocab_file(dir, id = "ping", body = c("extends: pong@1.0", "add_terms: [P]"))
  write_vocab_file(dir, id = "pong", body = c("extends: ping@1.0", "add_terms: [Q]"))

  result <- validate_template(dir)
  expect_code_row(result, "vocabulary_extends_failed", "error")
})

test_that("kinds = 'dta_vocabulary' reports only vocabulary files", {
  dir <- withr::local_tempdir()
  write_vocab_file(dir, id = "broken", body = c("type: categorical", "terms:", "  - code: X"))
  # A creation template with its own, unrelated problem: it must not be
  # reported when `kinds` excludes it.
  writeLines(
    c("kind: dta_creation_template", "id: nover", "datasets: []"),
    lib_file(dir, "nover.dta-template.yaml")
  )

  result <- validate_template(dir, kinds = "dta_vocabulary")
  expect_true(all(result$kind == "dta_vocabulary"))
  expect_code_row(result, "vocabulary_invalid", "error")
})

# ---- Column bindings (values_from:) -----------------------------------------

# A dataset template whose single column carries whatever binding the test is
# exercising.
write_bound_dataset_tpl <- function(dir, col_lines, filename = "bound.dta-dataset-template.yaml") {
  writeLines(
    c(
      "kind: dta_dataset_template",
      "id: bound_ds",
      "version: \"1.0\"",
      "dataset:",
      "  id: ds1",
      "  type: tabular",
      "  files: {filename: x.csv, type: csv}",
      "  columns:",
      col_lines
    ),
    lib_file(dir, filename)
  )
}

test_that("a resolvable binding yields no binding rows", {
  dir <- withr::local_tempdir()
  write_vocab_file(dir)
  write_bound_dataset_tpl(dir, c(
    "    - id: VISIT",
    "      type: SAS Char",
    "      values_from: visit@1.0"
  ))

  result <- validate_template(dir)
  expect_no_code_row(result, "values_from_unresolved")
  expect_no_code_row(result, "values_from_invalid")
  expect_no_code_row(result, "values_from_terms_invalid")
})

test_that("an include naming a code the vocabulary INHERITED is accepted", {
  dir <- withr::local_tempdir()
  write_vocab_file(dir, id = "visit")
  write_vocab_file(
    dir,
    id = "visit_onc",
    body = c("extends: visit@1.0", "add_terms: [C2D1]")
  )
  write_bound_dataset_tpl(dir, c(
    "    - id: VISIT",
    "      type: SAS Char",
    "      values_from:",
    "        vocabulary: visit_onc@1.0",
    "        include: [SCR, C2D1]"
  ))

  # "SCR" comes from the PARENT. A checker that read the child's own `terms:`
  # without resolving `extends:` first would report it as an unknown code and
  # fail a perfectly valid template.
  result <- validate_template(dir)
  expect_no_code_row(result, "values_from_terms_invalid")
  expect_no_code_row(result, "values_from_unresolved")
})

test_that("values_from_unresolved fires for a vocabulary not in this directory", {
  dir <- withr::local_tempdir()
  write_bound_dataset_tpl(dir, c(
    "    - id: VISIT",
    "      type: SAS Char",
    "      values_from: nosuch@1.0"
  ))

  result <- validate_template(dir)
  expect_code_row(result, "values_from_unresolved", "warning")
})

test_that("values_from_terms_invalid fires, as an error, for an include naming an unknown code", {
  dir <- withr::local_tempdir()
  write_vocab_file(dir)
  write_bound_dataset_tpl(dir, c(
    "    - id: VISIT",
    "      type: SAS Char",
    "      values_from:",
    "        vocabulary: visit@1.0",
    "        include: [SCR, SCRN]"
  ))

  # "SCRN" is the exact shape a typo for "SCR" takes. Silently dropping it
  # would leave a column whose permitted values quietly omit a visit, and that
  # only surfaces much later, against real data.
  result <- validate_template(dir)
  rows <- expect_code_row(result, "values_from_terms_invalid", "error")
  expect_match(paste(rows$message, collapse = " "), "SCRN", fixed = TRUE)
})

test_that("values_from_pattern fires, as an error, when a bound column also sets a pattern", {
  dir <- withr::local_tempdir()
  write_vocab_file(dir)
  write_bound_dataset_tpl(dir, c(
    "    - id: VISIT",
    "      type: SAS Char",
    "      pattern: \"^S\"",
    "      values_from: visit@1.0"
  ))

  result <- validate_template(dir)
  expect_code_row(result, "values_from_pattern", "error")
})

test_that("values_and_values_from warns when one literal column authors both", {
  dir <- withr::local_tempdir()
  write_vocab_file(dir)
  write_bound_dataset_tpl(dir, c(
    "    - id: VISIT",
    "      type: SAS Char",
    "      values: [OLD]",
    "      values_from: visit@1.0"
  ))

  # A warning, not an error: the build stays deterministic (the binding wins).
  # This is only detectable per-file, where the raw YAML shows both in ONE
  # authored column -- by build time a base `values:` and a patch's
  # `values_from:` are indistinguishable, and that combination is legitimate.
  result <- validate_template(dir)
  expect_code_row(result, "values_and_values_from", "warning")
})

# ---- values_and_values_from: partial-matching regression guard -------------

test_that("a column authoring only values_from: produces no values_and_values_from row", {
  # PINNED BUG: the check used to read col$values, and R's `$` on a list
  # falls back to partial matching -- so on a column that authored ONLY
  # `values_from:`, col$values returned that same value instead of NULL, and
  # this fired for every column using a binding correctly (6 times on this
  # package's own shipped templates). Fixed by reading col[["values"]], which
  # matches exactly. Written alongside the positive case above so a
  # regression that deleted the check entirely -- not just broke its
  # accessor -- would also be caught.
  dir <- withr::local_tempdir()
  write_vocab_file(dir)
  write_bound_dataset_tpl(dir, c(
    "    - id: VISIT",
    "      type: SAS Char",
    "      values_from: visit@1.0"
  ))

  result <- validate_template(dir)
  expect_no_code_row(result, "values_and_values_from")
})

test_that("values_from_invalid fires for a malformed binding", {
  dir <- withr::local_tempdir()
  write_vocab_file(dir)
  write_bound_dataset_tpl(dir, c(
    "    - id: VISIT",
    "      type: SAS Char",
    "      values_from:",
    "        vocabulary: visit@1.0",
    "        field: decode"
  ))

  result <- validate_template(dir)
  expect_code_row(result, "values_from_invalid", "error")
})

# ---- no_templates -------------------------------------------------------------

test_that("no_templates fires for an empty directory, naming the suffixes and the non-recursive scan", {
  dir <- withr::local_tempdir()

  result <- validate_template(dir)

  # Exactly one row: an empty directory has nothing else to report on.
  expect_equal(nrow(result), 1)
  rows <- expect_code_row(result, "no_templates", "error")
  expect_match(rows$message, "dta-template.yaml", fixed = TRUE)
  expect_match(rows$message, "dta-dataset-template.yaml", fixed = TRUE)
  expect_match(rows$message, "dta-party.yaml", fixed = TRUE)
  expect_match(rows$message, "dta-vocabulary.yaml", fixed = TRUE)
  expect_match(rows$message, "non-recursive", fixed = TRUE)
  expect_match(rows$message, "in templates/", fixed = TRUE)
  expect_match(rows$message, "in parties/", fixed = TRUE)
  expect_match(rows$message, "in vocabulary/", fixed = TRUE)
  expect_match(rows$message, "repository ROOT", fixed = TRUE)
})

test_that("strict = TRUE aborts on an empty directory instead of passing silently", {
  # The regression guard for the CI false-negative no_templates exists to
  # catch: before this check existed, a directory that scanned to zero rows
  # sailed through strict = TRUE, so a CI job pointed at a typo'd or stale
  # path went green having validated nothing.
  dir <- withr::local_tempdir()
  expect_error(validate_template(dir, strict = TRUE), regexp = "Template validation found", class = "rlang_error")
})

test_that("no_templates does not fire when path names a single file", {
  # A single explicitly named file is never "empty" by definition.
  dir <- withr::local_tempdir()
  write_clean_template(dir)

  result <- validate_template(lib_file(dir, "clean.dta-template.yaml"))
  expect_no_code_row(result, "no_templates")
})

test_that("no_templates does not fire when kinds filters out every file present", {
  # no_templates is about what is IN the directory, not what was SELECTED for
  # reporting -- a directory holding only vocabularies, validated with
  # kinds = "dta_creation_template", has nothing to REPORT, not nothing IN IT.
  dir <- withr::local_tempdir()
  write_vocab_file(dir)

  result <- validate_template(dir, kinds = "dta_creation_template")
  expect_no_code_row(result, "no_templates")
})

# ---- template_in_subdirectory --------------------------------------------------

test_that("template_in_subdirectory fires, as a warning, for a template kept one level down", {
  dir <- withr::local_tempdir()
  write_clean_template(dir, filename = "top.dta-template.yaml", id = "top_tpl")
  write_clean_below(dir, "by-study", filename = "nested.dta-template.yaml", id = "nested_tpl")

  result <- validate_template(dir)
  rows <- expect_code_row(result, "template_in_subdirectory", "warning")
  expect_match(rows$file, "nested.dta-template.yaml", fixed = TRUE)
  expect_match(rows$message, "'templates/'", fixed = TRUE)
})

test_that("strict = TRUE stays silent when the only OTHER issue is a nested template", {
  # A directory holding ONLY a nested template also trips no_templates (its
  # kind-folder scan is empty), so this needs a valid template directly in
  # templates/ too -- otherwise it would not be testing
  # template_in_subdirectory "alone". template_in_subdirectory itself must not
  # turn CI red on its own: keeping an archived or work-in-progress file below
  # the kind folder is a legitimate choice.
  dir <- withr::local_tempdir()
  write_clean_template(dir, filename = "top.dta-template.yaml", id = "top_tpl")
  write_clean_below(dir, "by-study", filename = "nested.dta-template.yaml", id = "nested_tpl")

  expect_no_error(validate_template(dir, strict = TRUE))
})

test_that("a library holding ONLY a nested template reports it and no_templates", {
  # template_in_subdirectory is a warning that does not count as a misplaced
  # file, so it does not suppress no_templates: nothing is actually loaded.
  dir <- withr::local_tempdir()
  write_clean_below(dir, "archive", filename = "nested.dta-template.yaml", id = "nested_tpl")

  result <- validate_template(dir)
  expect_code_row(result, "template_in_subdirectory", "warning")
  expect_code_row(result, "no_templates", "error")
})

test_that("a top-level template alongside a nested one is validated normally, the nested one is reported, and no_templates does not fire", {
  dir <- withr::local_tempdir()
  write_clean_template(dir, filename = "top.dta-template.yaml", id = "top_tpl")
  write_clean_below(dir, "archive", filename = "old.dta-template.yaml", id = "old_tpl")

  result <- validate_template(dir)

  expect_code_row(result, "template_in_subdirectory", "warning")
  expect_no_code_row(result, "no_templates")
  # The directly-placed file's own row set stays empty -- it is a fully valid
  # template, so anything else reported against it would be a false positive.
  top_rows <- result[result$file == lib_file(dir, "top.dta-template.yaml"), , drop = FALSE]
  expect_equal(nrow(top_rows), 0)
})

test_that("files under a dot-directory are not reported as nested templates", {
  # A cloned repository's .git/ (or an IDE's .Rproj.user/) must not produce
  # noise just because it happens to contain something matching a template
  # filename suffix.
  dir <- withr::local_tempdir()
  write_clean_template(dir, filename = "top.dta-template.yaml", id = "top_tpl")
  write_clean_below(dir, file.path(".git", "refs"), filename = "phantom.dta-template.yaml", id = "phantom_tpl")
  # ... nor as misplaced, however the dot directory sits in the library.
  write_clean_at(file.path(dir, ".git"), "phantom2.dta-template.yaml", "phantom_tpl2")

  result <- validate_template(dir)
  expect_no_code_row(result, "template_in_subdirectory")
  expect_no_code_row(result, "template_misplaced")
  expect_false(any(grepl("phantom", result$file, fixed = TRUE)))
})

# ---- Regression guard: the bundled library ---------------------------------

test_that("the bundled inst/extdata/library validates with no error rows", {
  result <- validate_template(system.file("extdata", "library", package = "DTAtools"))
  errors <- result[result$severity == "error", , drop = FALSE]
  expect_equal(nrow(errors), 0, info = paste(utils::capture.output(print(errors)), collapse = "\n"))
})


# ---- The readers report by value, never by signal ---------------------------
#
# Both helpers below are documented as reporting failure through their return
# value: `.dta_template_read_raw()` hands the message back for the caller to
# attach to a file name, and `.dta_template_version_plain_is_exact()` says
# "cannot tell; do not manufacture a false positive". Each wrapped its read in
# `tryCatch(error = )` to achieve that, which does not intercept the warning a
# connection raises before it fails -- so a validator built to return findings
# also emitted one, in the session language, where nothing could match on it.
#
# Asserted as the ABSENCE of a warning. The text itself is base R's and is
# translated, so matching on it would pass in English and fail in German.

test_that(".dta_template_read_raw() does not signal on a file it cannot open", {
  for (bad in list(file.path(tempdir(), "no-such-template-xyz.yaml"), tempdir())) {
    res <- expect_no_warning(.dta_template_read_raw(bad))

    expect_false(res$ok)
    expect_null(res$def)
    # The message survives for the caller to report; it is only not signalled.
    expect_true(is.character(res$error) && nzchar(res$error))
  }
})


test_that(".dta_template_read_raw() still reads a real template unchanged", {
  dir <- withr::local_tempdir()
  path <- lib_file(dir, "clean.dta-template.yaml")
  write_clean_template(dir)

  res <- expect_no_warning(.dta_template_read_raw(path))

  expect_true(res$ok)
  expect_identical(res$id, "clean_tpl")
  expect_identical(res$version, "1.0")
  expect_true(is.list(res$def))
})


test_that(".dta_template_version_plain_is_exact() does not signal on an unreadable file", {
  # TRUE is the documented "cannot tell" answer, chosen so an unreadable file
  # never manufactures a false positive.
  expect_true(
    expect_no_warning(
      .dta_template_version_plain_is_exact(file.path(tempdir(), "no-such-template-xyz.yaml"))
    )
  )
})


test_that(".dta_template_version_plain_is_exact() still tells quoted from unquoted", {
  dir <- withr::local_tempdir()

  quoted <- file.path(dir, "quoted.yaml")
  writeLines(c("kind: dta_creation_template", "id: q", 'version: "1.10"'), quoted)
  expect_true(.dta_template_version_plain_is_exact(quoted))

  unquoted <- file.path(dir, "unquoted.yaml")
  writeLines(c("kind: dta_creation_template", "id: u", "version: 1.10"), unquoted)
  expect_false(.dta_template_version_plain_is_exact(unquoted))
})


# ---- Library layout ---------------------------------------------------------
#
# A library ROOT holds dta-app.yaml, templates/ (creation + dataset templates),
# parties/, vocabulary/ and export-templates/. Nothing flat or mixed is read.

test_that("a library root validates clean and strict stays silent", {
  dir <- withr::local_tempdir()
  write_clean_template(dir)
  expect_equal(nrow(validate_template(dir)), 0)
  expect_silent(validate_template(dir, strict = TRUE))
})

test_that("an empty or unrelated templates/ folder adds nothing to a valid library", {
  dir <- withr::local_tempdir()
  write_clean_template(dir)
  writeLines("not a template", file.path(dir, "templates", "notes.txt"))
  dir.create(file.path(dir, "parties"))
  dir.create(file.path(dir, "vocabulary"))
  expect_equal(nrow(validate_template(dir)), 0)
})

test_that("a kind folder given as the path is one library_subfolder_given error, whatever it holds", {
  dir <- withr::local_tempdir()
  write_clean_template(dir)
  write_clean_template(dir, filename = "second.dta-template.yaml", id = "second_tpl")
  write_vocab_file(dir)
  write_party_file(dir)

  for (sub in c("templates", "parties", "vocabulary")) {
    result <- validate_template(file.path(dir, sub))
    # One row for the folder, never one per file in it.
    expect_equal(nrow(result), 1, info = sub)
    expect_identical(result$code, "library_subfolder_given", info = sub)
    expect_identical(result$severity, "error", info = sub)
    expect_identical(result$file, file.path(dir, sub), info = sub)
    expect_match(result$message, "not a library root", fixed = TRUE)
    expect_match(result$message, "flat library", fixed = TRUE)
    expect_match(result$message, "Reorganising an older repository", fixed = TRUE)
    expect_match(result$message, "case-sensitive", fixed = TRUE)
    expect_error(
      validate_template(file.path(dir, sub), strict = TRUE),
      class = "rlang_error", regexp = "library_subfolder_given"
    )
  }
})

test_that("library_subfolder_given replaces both the per-file rows and no_templates", {
  # The folder holds files, none in a place the loader reads; the one row says
  # why, so "No template files found" would only repeat it.
  dir <- withr::local_tempdir()
  write_clean_template(dir)
  result <- validate_template(file.path(dir, "templates"))
  expect_no_code_row(result, "no_templates")
  expect_no_code_row(result, "template_misplaced")
})

test_that("a library root that happens to be called templates is not library_subfolder_given", {
  # It holds kind folders, so it is a root: no sub-folder verdict.
  dir <- file.path(withr::local_tempdir(), "templates")
  dir.create(dir)
  write_clean_template(dir)
  write_party_file(dir)
  result <- validate_template(dir)
  expect_no_code_row(result, "library_subfolder_given")
  expect_equal(nrow(result), 0)
})

test_that("a template file at the library root is template_misplaced, never scanned or checked for duplicate ids", {
  dir <- withr::local_tempdir()
  write_clean_template(dir)
  root_file <- file.path(dir, "clean.dta-template.yaml")
  for (id in c("root_only", "clean_tpl")) {
    writeLines(clean_template_lines(id), root_file)
    result <- validate_template(dir)
    expect_equal(nrow(result), 1)
    expect_identical(result$code, "template_misplaced")
    expect_identical(result$severity, "error")
    expect_identical(result$file, root_file)
    expect_identical(result$id, id)
    expect_match(result$message, "'templates/'", fixed = TRUE)
    expect_error(
      validate_template(dir, strict = TRUE),
      class = "rlang_error", regexp = "template_misplaced"
    )
  }
})

test_that("every kind is template_misplaced in another kind's folder or at the root, naming the right folder", {
  dir <- withr::local_tempdir()
  write_clean_template(dir)
  cases <- list(
    list(file = "m_party.dta-party.yaml", kind = "dta_party_profile", right = "parties"),
    list(file = "m_vocab.dta-vocabulary.yaml", kind = "dta_vocabulary", right = "vocabulary"),
    list(file = "m_tpl.dta-template.yaml", kind = "dta_creation_template", right = "templates"),
    list(file = "m_ds.dta-dataset-template.yaml", kind = "dta_dataset_template", right = "templates")
  )
  wrong_places <- list(
    list(where = "templates", applies = c("m_party.dta-party.yaml", "m_vocab.dta-vocabulary.yaml")),
    list(where = "parties", applies = c("m_tpl.dta-template.yaml", "m_ds.dta-dataset-template.yaml", "m_vocab.dta-vocabulary.yaml")),
    list(where = "vocabulary", applies = c("m_party.dta-party.yaml", "m_tpl.dta-template.yaml")),
    list(where = "", applies = vapply(cases, function(x) x$file, character(1)))
  )
  for (wp in wrong_places) {
    for (case in cases) {
      if (!case$file %in% wp$applies) next
      at <- if (nzchar(wp$where)) file.path(dir, wp$where) else dir
      dir.create(at, showWarnings = FALSE)
      f <- file.path(at, case$file)
      writeLines(c(sprintf("kind: %s", case$kind), "id: misplaced_one", "version: \"1.0\""), f)

      result <- validate_template(dir)
      label <- paste(case$file, "in", if (nzchar(wp$where)) wp$where else "root")
      expect_equal(nrow(result), 1, info = label)
      expect_identical(result$code, "template_misplaced", info = label)
      expect_identical(result$severity, "error", info = label)
      expect_identical(result$file, f, info = label)
      expect_identical(result$kind, case$kind, info = label)
      expect_match(result$message, sprintf("'%s/'", case$right), fixed = TRUE, info = label)
      expect_match(result$message, "case-sensitive", fixed = TRUE, info = label)
      file.remove(f)
    }
  }
})

test_that("a template under an unrelated folder is template_misplaced; unrelated yaml there is ignored", {
  dir <- withr::local_tempdir()
  write_clean_template(dir)
  write_clean_at(file.path(dir, "chart", "templates"), "stray.dta-template.yaml", "stray_tpl")
  writeLines("chart: value", file.path(dir, "chart", "templates", "foo.yaml"))

  result <- validate_template(dir)
  expect_equal(nrow(result), 1)
  expect_identical(result$code, "template_misplaced")
  expect_match(result$file, "stray.dta-template.yaml", fixed = TRUE)
})

test_that("a template nested below its own folder warns and says the scan is non-recursive", {
  dir <- withr::local_tempdir()
  write_clean_template(dir)
  write_clean_below(dir, "sub", filename = "deep.dta-template.yaml", id = "deep_tpl")
  result <- validate_template(dir)
  expect_equal(nrow(result), 1)
  expect_identical(result$code, "template_in_subdirectory")
  expect_identical(result$severity, "warning")
  expect_match(result$message, "non-recursive", fixed = TRUE)
  expect_match(result$message, "directly into 'templates/'", fixed = TRUE)
})

test_that("template_in_subdirectory names the folder of the kind, for a party below parties/", {
  dir <- withr::local_tempdir()
  write_clean_template(dir)
  write_lines_at(
    file.path(dir, "parties", "archive"), "old.dta-party.yaml",
    party_lines("old_party")
  )
  result <- validate_template(dir)
  expect_equal(nrow(result), 1)
  expect_identical(result$code, "template_in_subdirectory")
  expect_match(result$message, "'parties/'", fixed = TRUE)
})

test_that("a party nested below the WRONG kind folder is template_misplaced, not a subdirectory warning", {
  dir <- withr::local_tempdir()
  write_clean_template(dir)
  write_lines_at(
    file.path(dir, "templates", "archive"), "old.dta-party.yaml",
    party_lines("old_party")
  )
  result <- validate_template(dir)
  expect_equal(nrow(result), 1)
  expect_identical(result$code, "template_misplaced")
  expect_match(result$message, "'parties/'", fixed = TRUE)
})

test_that("the placement rows ignore `kinds`", {
  # Whether the loaders miss a file does not depend on which kinds the caller
  # asked for report rows on.
  dir <- withr::local_tempdir()
  write_clean_template(dir)
  write_vocab_file(dir)
  write_clean_at(dir, "root_tpl.dta-template.yaml", "root_tpl")
  write_clean_below(dir, "archive", filename = "old.dta-template.yaml", id = "old_tpl")

  for (kinds in list("dta_vocabulary", "dta_party_profile", c("dta_vocabulary", "dta_dataset_template"))) {
    result <- validate_template(dir, kinds = kinds)
    expect_code_row(result, "template_misplaced", "error")
    expect_code_row(result, "template_in_subdirectory", "warning")
  }
})

test_that("a library holding only misplaced files reports them but not no_templates", {
  dir <- withr::local_tempdir()
  write_clean_at(dir, "root_tpl.dta-template.yaml", "root_tpl")

  result <- validate_template(dir)
  expect_code_row(result, "template_misplaced", "error")
  expect_no_code_row(result, "no_templates")
  expect_equal(nrow(result), 1)
})

test_that("an empty library root is only no_templates", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "templates"))
  result <- validate_template(dir)
  expect_equal(result$code, "no_templates")
  expect_equal(result$severity, "error")
})

# ---- A single file is checked in isolation ---------------------------------

test_that("a single file outside its kind folder validates with no placement row", {
  dir <- withr::local_tempdir()
  write_clean_at(dir, "solo.dta-template.yaml", "solo_tpl")
  result <- validate_template(file.path(dir, "solo.dta-template.yaml"))
  expect_equal(nrow(result), 0)
  expect_no_code_row(result, "template_misplaced")
  expect_no_code_row(result, "template_in_subdirectory")
  expect_no_code_row(result, "no_templates")
})

test_that("a single file in the wrong kind folder is checked on its content only", {
  dir <- withr::local_tempdir()
  write_lines_at(file.path(dir, "templates"), "p.dta-party.yaml", party_lines("p_one"))
  result <- validate_template(file.path(dir, "templates", "p.dta-party.yaml"))
  expect_equal(nrow(result), 0)
})

test_that("a single file does no cross-file resolution, even when its parent sits next to it", {
  dir <- withr::local_tempdir()
  write_clean_template(dir) # clean_tpl@1.0 in templates/
  write_lines_at(
    file.path(dir, "templates"), "child.dta-template.yaml",
    c(
      "kind: dta_creation_template", "id: child_tpl", "version: \"1.0\"",
      "abstract: true", "extends: clean_tpl@1.0", "base: {metadata: {}}",
      "datasets:", "  - id: placeholder"
    )
  )

  as_library <- validate_template(dir)
  expect_no_code_row(as_library, "extends_unresolved")

  alone <- validate_template(file.path(dir, "templates", "child.dta-template.yaml"))
  expect_code_row(alone, "extends_unresolved", "warning")
})

# ---- export-templates/ -----------------------------------------------------

test_that("export_template_invalid flags a non-docx file in export-templates/ and skips clutter", {
  dir <- withr::local_tempdir()
  write_clean_template(dir)
  exp_dir <- file.path(dir, "export-templates")
  dir.create(exp_dir)
  file.copy(.make_template("{TITLE}"), file.path(exp_dir, "good.docx"))
  file.copy(.make_template("{TITLE}"), file.path(exp_dir, "GOOD2.DOCX"))
  writeLines("x", file.path(exp_dir, "README.md"))
  writeLines("x", file.path(exp_dir, "readme.txt"))
  writeLines("x", file.path(exp_dir, ".gitkeep"))
  writeLines("x", file.path(exp_dir, "~$good.docx"))
  writeLines("x", file.path(exp_dir, "~$old.doc"))
  dir.create(file.path(exp_dir, "a-subfolder"))
  expect_equal(nrow(validate_template(dir)), 0)

  writeLines("x", file.path(exp_dir, "notes.txt"))
  writeLines("x", file.path(exp_dir, "old.doc"))
  # Only a file NAMED README is clutter; README_old.pdf is not a README.
  writeLines("x", file.path(exp_dir, "README_old.pdf"))
  result <- validate_template(dir)
  rows <- expect_code_row(result, "export_template_invalid", "warning")
  expect_setequal(basename(rows$file), c("notes.txt", "old.doc", "README_old.pdf"))
  expect_true(all(rows$kind == "dta_export_template"))
  expect_equal(nrow(result), 3)
  # A warning: strict stays silent.
  expect_no_error(validate_template(dir, strict = TRUE))
})

test_that("export_template_invalid is not raised for .docx below export-templates/ or whatever `kinds` says", {
  dir <- withr::local_tempdir()
  write_clean_template(dir)
  exp_dir <- file.path(dir, "export-templates")
  dir.create(file.path(exp_dir, "deep"), recursive = TRUE)
  writeLines("x", file.path(exp_dir, "deep", "ignored.txt")) # non-recursive scan
  expect_equal(nrow(validate_template(dir)), 0)

  writeLines("x", file.path(exp_dir, "notes.txt"))
  rows <- validate_template(dir, kinds = "dta_vocabulary")
  expect_equal(rows$code, "export_template_invalid")
})

test_that("a stray non-docx file anywhere else is not an export_template_invalid row", {
  dir <- withr::local_tempdir()
  write_clean_template(dir)
  writeLines("x", file.path(dir, "notes.txt"))
  writeLines("x", file.path(dir, "templates", "notes.txt"))
  expect_equal(nrow(validate_template(dir)), 0)
})

test_that("a single file never gets export-template rows", {
  dir <- withr::local_tempdir()
  write_clean_template(dir)
  dir.create(file.path(dir, "export-templates"))
  writeLines("x", file.path(dir, "export-templates", "notes.txt"))
  result <- validate_template(file.path(dir, "templates", "clean.dta-template.yaml"))
  expect_equal(nrow(result), 0)
})

test_that("export_template_no_placeholders flags a .docx the app would not offer", {
  dir <- withr::local_tempdir()
  write_clean_template(dir)
  exp_dir <- file.path(dir, "export-templates")
  dir.create(exp_dir)
  file.copy(.make_template("{TITLE}"), file.path(exp_dir, "ok.docx"))
  writeLines("x", file.path(exp_dir, "~$x.docx")) # Word lock file: clutter
  expect_equal(nrow(validate_template(dir)), 0)

  file.copy(.make_template("No markers"), file.path(exp_dir, "plain.docx"))
  writeLines("x", file.path(exp_dir, "broken.docx")) # not a zip at all
  result <- validate_template(dir)
  rows <- expect_code_row(result, "export_template_no_placeholders", "warning")
  expect_setequal(basename(rows$file), c("plain.docx", "broken.docx"))
  expect_true(all(rows$kind == "dta_export_template"))
  expect_equal(nrow(result), 2)
  # A warning: strict stays silent.
  expect_no_error(validate_template(dir, strict = TRUE))
})

test_that("export_template_no_placeholders skips a marker-less .docx that dta-app.yaml lists", {
  dir <- withr::local_tempdir()
  write_clean_template(dir)
  exp_dir <- file.path(dir, "export-templates")
  dir.create(exp_dir)
  file.copy(.make_template("No markers"), file.path(exp_dir, "listed.docx"))
  file.copy(.make_template("No markers"), file.path(exp_dir, "unlisted.docx"))
  writeLines(
    c("exports:", "  word_templates:", "    - file: export-templates/listed.docx"),
    file.path(dir, "dta-app.yaml")
  )
  result <- validate_template(dir)
  rows <- expect_code_row(result, "export_template_no_placeholders", "warning")
  expect_identical(basename(rows$file), "unlisted.docx")
  expect_equal(nrow(result), 1)

  # Without a config file the listed file is reported again.
  file.remove(file.path(dir, "dta-app.yaml"))
  rows <- expect_code_row(validate_template(dir), "export_template_no_placeholders", "warning")
  expect_setequal(basename(rows$file), c("listed.docx", "unlisted.docx"))
})

# ---- kind_suffix_mismatch / party_profile_invalid ---------------------------

test_that("kind_suffix_mismatch flags a file whose name says another kind than `kind:`", {
  dir <- withr::local_tempdir()
  write_party_file(dir) # positive control: name and kind agree
  expect_no_code_row(validate_template(dir), "kind_suffix_mismatch")

  # A party profile saved under the creation-template suffix.
  writeLines(party_lines("mismatch"), lib_file(dir, "mismatch.dta-template.yaml"))
  result <- validate_template(dir)
  rows <- expect_code_row(result, "kind_suffix_mismatch", "error")
  expect_equal(nrow(rows), 1)
  expect_equal(basename(rows$file), "mismatch.dta-template.yaml")
  expect_equal(rows$kind, "dta_party_profile")
  expect_error(
    validate_template(dir, strict = TRUE),
    regexp = "found 1 error", fixed = TRUE, class = "rlang_error"
  )
  expect_error(
    validate_template(dir, strict = TRUE),
    regexp = "[kind_suffix_mismatch]", fixed = TRUE, class = "rlang_error"
  )
})

test_that("an unknown declared kind stays kind_unknown, not kind_suffix_mismatch", {
  dir <- withr::local_tempdir()
  writeLines(
    c("kind: something_else", "id: x", "version: \"1.0\""),
    lib_file(dir, "x.dta-template.yaml")
  )
  result <- validate_template(dir)
  expect_code_row(result, "kind_unknown", "error")
  expect_no_code_row(result, "kind_suffix_mismatch")
})

test_that("party_profile_invalid flags a profile the app's reader rejects", {
  dir <- withr::local_tempdir()
  write_party_file(dir, "good_party")
  expect_equal(nrow(validate_template(dir)), 0)

  writeLines(
    sub("role: supplier", "role: vendor", party_lines("bad_party"), fixed = TRUE),
    lib_file(dir, "bad_party.dta-party.yaml")
  )
  result <- validate_template(dir)
  rows <- expect_code_row(result, "party_profile_invalid", "error")
  expect_equal(nrow(rows), 1)
  expect_equal(basename(rows$file), "bad_party.dta-party.yaml")
  expect_equal(rows$id, "bad_party")
  expect_match(rows$message, "vendor", fixed = TRUE)
  expect_error(
    validate_template(dir, strict = TRUE),
    regexp = "found 1 error", fixed = TRUE, class = "rlang_error"
  )
  expect_error(
    validate_template(dir, strict = TRUE),
    regexp = "[party_profile_invalid]", fixed = TRUE, class = "rlang_error"
  )
})

test_that("party_contact_dropped names the malformed contacts the reader silently drops", {
  dir <- withr::local_tempdir()
  # Two bare strings where a contact mapping belongs, next to one good contact.
  writeLines(
    c(
      party_lines("lossy_party"),
      "contacts:",
      "  - Jane Doe",
      "  - name: Kept Contact",
      "    email: kept@example.com",
      "  - John Roe"
    ),
    lib_file(dir, "lossy_party.dta-party.yaml")
  )

  # the validator reports the finding; it does not also signal it
  expect_no_warning(result <- validate_template(dir))

  rows <- expect_code_row(result, "party_contact_dropped", "warning")
  expect_equal(nrow(rows), 1)
  expect_equal(basename(rows$file), "lossy_party.dta-party.yaml")
  expect_equal(rows$kind, "dta_party_profile")
  expect_equal(rows$id, "lossy_party")
  expect_match(rows$message, "dropping 2 malformed contacts", fixed = TRUE)
  # a dropped contact is a warning: the profile itself still loads
  expect_no_code_row(result, "party_profile_invalid")
  expect_no_error(validate_template(dir, strict = TRUE))

  # positive control: the same profile with well-formed contacts has no finding
  writeLines(
    c(party_lines("lossy_party"), "contacts:", "  - name: Kept Contact", "    email: kept@example.com"),
    lib_file(dir, "lossy_party.dta-party.yaml")
  )
  expect_equal(nrow(validate_template(dir)), 0)
})

test_that("a dropped contact of a profile a template builds with is reported once and is not also signalled by the builds", {
  # The bundled library: the biomarker templates build with supplier_acme, so
  # every dry build reads it again.
  dir <- withr::local_tempdir()
  lib <- system.file("extdata", "library", package = "DTAtools")
  expect_true(all(file.copy(list.files(lib, full.names = TRUE), dir, recursive = TRUE)))
  profile <- file.path(dir, "parties", "supplier_acme.dta-party.yaml")
  lines <- readLines(profile)
  at <- which(lines == "contacts:")
  expect_length(at, 1L)
  writeLines(append(lines, "  - Jane Bare", after = at), profile)

  expect_no_warning(result <- validate_template(dir))
  rows <- result[result$code == "party_contact_dropped", , drop = FALSE]
  expect_equal(nrow(rows), 1L)
  expect_equal(basename(rows$file), "supplier_acme.dta-party.yaml")
  expect_match(rows$message, "dropping 1 malformed contact", fixed = TRUE)

  # lint_template_repo() runs the same validation
  expect_no_warning(suppressMessages(lint_template_repo(dir, fail_on = "none")))
  # and so does the guide, whose builds read the profile too
  expect_no_warning(suppressMessages(.template_guide_collect(dir)))
})

# ---- The scaffold validates under the same layout --------------------------

test_that("all four starter kinds resolve across files in their own folders", {
  dir <- withr::local_tempdir()
  suppressMessages(create_template_repo(dir, ci = FALSE))
  expect_equal(nrow(validate_template(dir)), 0)
  expect_no_error(validate_template(dir, strict = TRUE))
})

test_that("misplaced diagnostics tolerate malformed YAML and literal cli braces", {
  dir <- file.path(withr::local_tempdir(), "repo-{stop('not evaluated')}")
  suppressMessages(create_template_repo(dir, ci = FALSE))
  writeLines("bad: [", file.path(dir, "broken.dta-template.yaml"))
  result <- validate_template(dir)
  expect_identical(result$code, "template_misplaced")
  expect_true(is.na(result$id))
  expect_error(
    validate_template(dir, strict = TRUE),
    class = "rlang_error", regexp = "template_misplaced"
  )
})

# ---- prior_versions_invalid --------------------------------------------------

test_that("prior_versions_invalid names each malformed entry and passes a good one", {
  dir <- withr::local_tempdir()
  write_clean_template(dir, version_line = "version: \"5.0\"")
  path <- lib_file(dir, "clean.dta-template.yaml")
  write(c(
    "prior_versions:",
    "  - { version: \"4.0\", date: 2024-03-01, changes: Fine. }",
    "  - { version: \"6.0\", changes: Newer than the file. }",
    "  - { version: \"3.0\", colour: red, changes: Extra key. }"
  ), path, append = TRUE)

  rows <- expect_code_row(validate_template(dir), "prior_versions_invalid", "error")
  expect_equal(nrow(rows), 2)
  expect_true(any(grepl("entry 2 (6.0) is not older than 5.0", rows$message, fixed = TRUE)))
  expect_true(any(grepl("entry 3 (3.0) has unknown key(s): colour", rows$message, fixed = TRUE)))
})

test_that("a well-formed prior_versions block raises nothing", {
  dir <- withr::local_tempdir()
  write_clean_template(dir, version_line = "version: \"5.0\"")
  write(
    c("prior_versions:", "  - { version: \"4.0\", changes: Fine. }"),
    lib_file(dir, "clean.dta-template.yaml"),
    append = TRUE
  )
  expect_equal(nrow(validate_template(dir)), 0)
})

test_that("prior_versions must precede the template's oldest version in the directory, as in the picker", {
  dir <- withr::local_tempdir()
  write_clean_template(dir, filename = "v4.dta-template.yaml", version_line = "version: \"4.0\"")
  write_clean_template(dir, filename = "v5.dta-template.yaml", version_line = "version: \"5.0\"")
  write(
    c("prior_versions:", "  - { version: \"4.5\", changes: Between the two. }"),
    lib_file(dir, "v5.dta-template.yaml"),
    append = TRUE
  )
  rows <- expect_code_row(validate_template(dir), "prior_versions_invalid", "error")
  expect_match(rows$message, "entry 1 (4.5) is not older than 4.0", fixed = TRUE)
})

# ---- mixin_unresolved / mixin_invalid / mixin_conflict ----------------------

write_mixin_file <- function(dir, id, body, abstract_line = "abstract: true") {
  writeLines(
    c(
      "kind: dta_creation_template", sprintf("id: %s", id), "version: \"1.0\"",
      abstract_line, "base: {}", body
    ),
    lib_file(dir, paste0(id, ".dta-template.yaml"))
  )
}

write_mixin_user <- function(dir, id, mixins, abstract = FALSE) {
  writeLines(
    c(
      "kind: dta_creation_template", sprintf("id: %s", id), "version: \"1.0\"",
      if (abstract) "abstract: true",
      sprintf("mixins: [%s]", mixins),
      "base:", "  metadata:", "    title: T"
    ),
    lib_file(dir, paste0(id, ".dta-template.yaml"))
  )
}

mixin_dataset_lines <- c(
  "datasets:", "  - id: ds1", "    type: tabular",
  "    files: {filename: x.csv, type: csv}", "    columns:", "      - {id: COL1, type: SAS Char}"
)

test_that("a template composed of valid disjoint mixins validates clean", {
  dir <- withr::local_tempdir()
  write_mixin_file(dir, "mx_a", mixin_dataset_lines)
  write_mixin_file(dir, "mx_b", c("options:", "  - id: opt_b", "    target: metadata.title"))
  write_mixin_user(dir, "composed", "mx_a, mx_b")

  result <- validate_template(dir)

  expect_equal(nrow(result), 0)
})

test_that("mixin_unresolved is a warning, and instantiate_failed only for a concrete template", {
  dir <- withr::local_tempdir()
  write_mixin_user(dir, "concrete_user", "no_such_mixin")
  write_mixin_user(dir, "abstract_user", "no_such_mixin", abstract = TRUE)

  result <- validate_template(dir)

  rows <- expect_code_row(result, "mixin_unresolved", "warning")
  expect_setequal(rows$id, c("concrete_user", "abstract_user"))
  failed <- expect_code_row(result, "instantiate_failed", "error")
  expect_identical(failed$id, "concrete_user")
  expect_no_code_row(result, "extends_unresolved")
  expect_no_code_row(result, "extends_cycle")
})

test_that("mixin_conflict is an error, and instantiate_failed only for a concrete template", {
  dir <- withr::local_tempdir()
  write_mixin_file(dir, "mx_a", c("options:", "  - id: same", "    target: metadata.title"))
  write_mixin_file(dir, "mx_b", c("options:", "  - id: same", "    target: metadata.header"))
  write_mixin_user(dir, "concrete_user", "mx_a, mx_b")
  write_mixin_user(dir, "abstract_user", "mx_a, mx_b", abstract = TRUE)

  result <- validate_template(dir)

  rows <- expect_code_row(result, "mixin_conflict", "error")
  expect_setequal(rows$id, c("concrete_user", "abstract_user"))
  failed <- expect_code_row(result, "instantiate_failed", "error")
  expect_identical(failed$id, "concrete_user")
})

test_that("mixin_invalid is an error when a listed mixin is not abstract", {
  dir <- withr::local_tempdir()
  write_mixin_file(dir, "mx_concrete", mixin_dataset_lines, abstract_line = "abstract: false")
  write_mixin_user(dir, "concrete_user", "mx_concrete")
  write_mixin_user(dir, "abstract_user", "mx_concrete", abstract = TRUE)

  result <- validate_template(dir)

  rows <- expect_code_row(result, "mixin_invalid", "error")
  expect_setequal(rows$id, c("concrete_user", "abstract_user"))
  failed <- expect_code_row(result, "instantiate_failed", "error")
  expect_identical(failed$id, "concrete_user")
})

test_that("a malformed mixins: value in the validated file is mixin_invalid, abstract or not", {
  # The reader rejects the shape inside dta_try(), which flattens the classed
  # condition to a string -- so this is the only route by which an ABSTRACT
  # template with a broken `mixins:` gets any diagnostic at all.
  dir <- withr::local_tempdir()
  write_mixin_file(dir, "mx_a", mixin_dataset_lines)
  write_mixin_user(dir, "concrete_user", "mx_a, mx_a")
  write_mixin_user(dir, "abstract_user", "mx_a, mx_a", abstract = TRUE)

  result <- validate_template(dir)

  rows <- expect_code_row(result, "mixin_invalid", "error")
  expect_setequal(rows$id, c("concrete_user", "abstract_user"))
  failed <- expect_code_row(result, "instantiate_failed", "error")
  expect_identical(failed$id, "concrete_user")
})

test_that("an id that merely contains 'cycle detected' is still classified by condition class", {
  dir <- withr::local_tempdir()
  write_mixin_file(dir, "mx_a", c("options:", "  - id: same", "    target: metadata.title"))
  write_mixin_file(dir, "mx_b", c("options:", "  - id: same", "    target: metadata.header"))
  writeLines(
    c(
      "kind: dta_creation_template", "id: cycle detected", "version: \"1.0\"",
      "abstract: true", "mixins: [mx_a, mx_b]", "base: {metadata: {}}"
    ),
    lib_file(dir, "odd.dta-template.yaml")
  )

  result <- validate_template(dir)

  expect_code_row(result, "mixin_conflict", "error")
  expect_no_code_row(result, "extends_cycle")
})

# ---- file_name_conflict (D16) ---------------------------------------------------

test_that("a creation template whose datasets conflict on a file name is an error", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: conflicting",
      "version: \"1.0\"",
      "base:",
      "  metadata:",
      "    title: Conflicting",
      "datasets:",
      "  - id: ae",
      "    type: tabular",
      "    files: {filename: '^a.*[.]csv$', type: csv, pattern: true}",
      "    columns:",
      "      - {id: COL1, type: SAS Char}",
      "  - id: dm",
      "    type: tabular",
      "    files: {filename: '^.*e[.]csv$', type: csv, pattern: true}",
      "    columns:",
      "      - {id: COL1, type: SAS Char}"
    ),
    lib_file(dir, "conflicting.dta-template.yaml")
  )
  result <- validate_template(dir)
  rows <- expect_code_row(result, "file_name_conflict", "error")
  expect_equal(nrow(rows), 1)
  expect_match(rows$message, "'ae'", fixed = TRUE)
  expect_match(rows$message, "'dm'", fixed = TRUE)
})

# ---- column ids with spaces ---------------------------------------------------
#
# A column id is the exact header text, so a template may declare "Subject ID".
# Every path a template takes to a column (inline, an imported dataset template,
# the add/modify/remove verbs) must keep the id as written. A matrix row-label
# id may not hold whitespace: its header text goes under `header`.

test_that("a library whose templates declare spaced column ids validates with no finding", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_dataset_template",
      "id: spaced_ds",
      "version: \"1.0\"",
      "dataset:",
      "  id: ds1",
      "  type: tabular",
      "  files: {filename: x.csv, type: csv}",
      "  columns:",
      "    - {id: Subject ID, type: SAS Char, nullable: No}",
      "    - {id: Visit Date (UTC), type: SAS Char}",
      "    - {id: Dose mg/kg, type: SAS Num}"
    ),
    lib_file(dir, "spaced_ds.dta-dataset-template.yaml")
  )
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: spaced_inline",
      "version: \"1.0\"",
      "base:",
      "  metadata:",
      "    title: Spaced",
      "datasets:",
      "  - id: ds2",
      "    type: tabular",
      "    files: {filename: y.csv, type: csv}",
      "    columns:",
      "      - {id: Subject ID, type: SAS Char, nullable: No}",
      "      - {id: Visit Date (UTC), type: SAS Char}",
      "    rules:",
      "      - {id: ukey, type: col_unique, columns: [Subject ID, Visit Date (UTC)]}"
    ),
    lib_file(dir, "spaced_inline.dta-template.yaml")
  )
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: spaced_patch",
      "version: \"1.0\"",
      "base:",
      "  metadata:",
      "    title: Patched",
      "datasets:",
      "  - template: spaced_ds@1.0",
      "    patch:",
      "      add_columns:",
      "        - {id: New Col (x), type: SAS Char}",
      "      modify_columns:",
      "        - {id: Subject ID, label: Subject}",
      "      remove_columns: [Dose mg/kg]"
    ),
    lib_file(dir, "spaced_patch.dta-template.yaml")
  )

  result <- validate_template(dir)
  expect_equal(nrow(result), 0, info = paste(utils::capture.output(print(result)), collapse = "\n"))
})

test_that("a patch that names a spaced column id that is not there is still patch_incoherent", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_dataset_template",
      "id: spaced_ds",
      "version: \"1.0\"",
      "dataset:",
      "  id: ds1",
      "  type: tabular",
      "  files: {filename: x.csv, type: csv}",
      "  columns:",
      "    - {id: Subject ID, type: SAS Char}"
    ),
    lib_file(dir, "spaced_ds.dta-dataset-template.yaml")
  )
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: bad_patch",
      "version: \"1.0\"",
      "abstract: true",
      "base: {metadata: {}}",
      "datasets:",
      "  - template: spaced_ds@1.0",
      "    patch:",
      "      remove_columns: [Subject  ID]"
    ),
    lib_file(dir, "bad_patch.dta-template.yaml")
  )

  expect_code_row(validate_template(dir), "patch_incoherent", "warning")
})

test_that("a dataset template whose matrix row label has a spaced id is a matrix_row_label_id_invalid error", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_dataset_template",
      "id: spaced_matrix",
      "version: \"1.0\"",
      "dataset:",
      "  id: counts",
      "  type: matrix",
      "  files: {filename: c.tsv, type: tsv}",
      "  row_labels:",
      "    - {id: Sample ID, type: SAS Char, nullable: No}",
      "  matrix:",
      "    cells: {type: SAS Num}"
    ),
    lib_file(dir, "spaced_matrix.dta-dataset-template.yaml")
  )

  rows <- expect_code_row(validate_template(dir), "matrix_row_label_id_invalid", "error")
  expect_equal(nrow(rows), 1)
  expect_equal(rows$id, "spaced_matrix")
})

test_that("the same matrix with id SAMPLE_ID and header 'Sample ID' validates with no finding", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_dataset_template",
      "id: headed_matrix",
      "version: \"1.0\"",
      "dataset:",
      "  id: counts",
      "  type: matrix",
      "  files: {filename: c.tsv, type: tsv}",
      "  row_labels:",
      "    - {id: SAMPLE_ID, header: Sample ID, type: SAS Char, nullable: No}",
      "  matrix:",
      "    cells: {type: SAS Num}"
    ),
    lib_file(dir, "headed_matrix.dta-dataset-template.yaml")
  )

  expect_equal(nrow(validate_template(dir)), 0)
})

test_that("an inline matrix with a spaced row-label id in a creation template is instantiate_failed", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: inline_matrix",
      "version: \"1.0\"",
      "base:",
      "  metadata:",
      "    title: Inline matrix",
      "datasets:",
      "  - id: counts",
      "    type: matrix",
      "    files: {filename: c.tsv, type: tsv}",
      "    row_labels:",
      "      - {id: Sample ID, type: SAS Char, nullable: No}",
      "    matrix:",
      "      cells: {type: SAS Num}"
    ),
    lib_file(dir, "inline_matrix.dta-template.yaml")
  )

  rows <- expect_code_row(validate_template(dir), "instantiate_failed", "error")
  expect_equal(rows$id, "inline_matrix")
  # the lint code, which is an identifier and not prose, names the cause
  expect_match(rows$message, "matrix_row_label_id_invalid", fixed = TRUE)
})

test_that("a patch that adds a spaced row label to an imported matrix is instantiate_failed", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_dataset_template",
      "id: plain_matrix",
      "version: \"1.0\"",
      "dataset:",
      "  id: counts",
      "  type: matrix",
      "  files: {filename: c.tsv, type: tsv}",
      "  row_labels:",
      "    - {id: GENE_ID, type: SAS Char, nullable: No}",
      "  matrix:",
      "    cells: {type: SAS Num}"
    ),
    lib_file(dir, "plain_matrix.dta-dataset-template.yaml")
  )
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: adds_spaced",
      "version: \"1.0\"",
      "base:",
      "  metadata:",
      "    title: Adds",
      "datasets:",
      "  - template: plain_matrix@1.0",
      "    patch:",
      "      add_columns:",
      "        - {id: Gene Name, type: SAS Char, nullable: Yes}"
    ),
    lib_file(dir, "adds_spaced.dta-template.yaml")
  )
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: adds_spaced_verb",
      "version: \"1.0\"",
      "base:",
      "  metadata:",
      "    title: Adds",
      "datasets:",
      "  - template: plain_matrix@1.0",
      "    patch:",
      "      columns:",
      "        add:",
      "          - {id: Gene Name, type: SAS Char, nullable: Yes}"
    ),
    lib_file(dir, "adds_spaced_verb.dta-template.yaml")
  )
  # the control: the same label under an unspaced id, its text under `header`
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: adds_headed",
      "version: \"1.0\"",
      "base:",
      "  metadata:",
      "    title: Adds",
      "datasets:",
      "  - template: plain_matrix@1.0",
      "    patch:",
      "      add_columns:",
      "        - {id: GENE_NAME, header: Gene Name, type: SAS Char, nullable: Yes}"
    ),
    lib_file(dir, "adds_headed.dta-template.yaml")
  )

  result <- validate_template(dir)
  rows <- expect_code_row(result, "instantiate_failed", "error")
  expect_setequal(rows$id, c("adds_spaced", "adds_spaced_verb"))
  # the space is what fails: the unspaced control and the matrix template itself are fine
  expect_false("adds_headed" %in% result$id)
  expect_false("plain_matrix" %in% result$id)
})

# ---- dataset_no_files: a dataset nothing can ever be loaded into -------------

# A dataset template whose body carries `files_lines` (already indented to sit
# under `dataset:`), or no file declaration at all when it is empty.
write_files_dataset_tpl <- function(dir, files_lines = character(0), id = "gf_files") {
  writeLines(
    c(
      "kind: dta_dataset_template",
      sprintf("id: %s", id),
      "version: \"1.0\"",
      "dataset:",
      "  id: gf_data",
      "  type: tabular",
      files_lines,
      "  columns:",
      "    - {id: C1, type: SAS Char}"
    ),
    lib_file(dir, paste0(id, ".dta-dataset-template.yaml"))
  )
}

# A creation template whose lone dataset is the inline body `dataset_lines`.
write_creation_with_dataset <- function(dir, dataset_lines, abstract = FALSE) {
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: files_tpl",
      "version: \"1.0\"",
      if (abstract) "abstract: true",
      "base:",
      "  metadata:",
      "    title: Files Template",
      "datasets:",
      dataset_lines
    ),
    lib_file(dir, "files_tpl.dta-template.yaml")
  )
}

test_that("a dataset template that declares no files is a dataset_no_files warning naming the dataset", {
  dir <- withr::local_tempdir()
  write_files_dataset_tpl(dir)

  result <- validate_template(dir)
  rows <- expect_code_row(result, "dataset_no_files", "warning")
  expect_equal(nrow(rows), 1L)
  expect_match(rows$message, "'gf_data'", fixed = TRUE)
  # Only a warning is raised: nothing else is wrong with the file, and strict
  # mode (which aborts on errors only) must not stop a pipeline over it.
  expect_identical(result$code, "dataset_no_files")
  expect_no_error(validate_template(dir, strict = TRUE))
})

test_that("an empty files: list is reported the same as an absent one", {
  dir <- withr::local_tempdir()
  write_files_dataset_tpl(dir, "  files: []")
  expect_code_row(validate_template(dir), "dataset_no_files", "warning")
})

test_that("a dataset template declaring its files, as a mapping or a sequence, is clean", {
  shapes <- list(
    mapping = "  files: {filename: one.tsv, type: tsv}",
    sequence = c("  files:", "    - {filename: one.tsv, type: tsv}", "    - {filename: two.tsv, type: tsv}")
  )
  for (shape in names(shapes)) {
    dir <- withr::local_tempdir()
    write_files_dataset_tpl(dir, shapes[[shape]])
    # No rows AT ALL, so a fixture that stopped parsing cannot pass by merely
    # lacking the one code under test.
    expect_equal(nrow(validate_template(dir)), 0L, info = shape)
  }
})

test_that("a dataset template writing the singular file: is reported as an unknown key with no files", {
  # `file:` is not a dataset key; it used to reach `files` by partial argument
  # matching.
  dir <- withr::local_tempdir()
  write_files_dataset_tpl(dir, "  file: {filename: one.tsv, type: tsv}")
  result <- validate_template(dir)
  rows <- expect_code_row(result, "dataset_field_unknown", "error")
  expect_match(rows$message, "'file'", fixed = TRUE)
  expect_code_row(result, "dataset_no_files", "warning")
})

test_that("a dataset template with no usable id is still reported, naming the template, and never aborts the run", {
  # An id that is a list is dataset_field_invalid's to report; the new check
  # must not trip over it while naming the dataset, or one malformed file
  # would hide every finding in the library.
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_dataset_template", "id: odd_id", "version: \"1.0\"",
      "dataset:", "  id: []", "  type: tabular",
      "  columns:", "    - {id: C1, type: SAS Char}"
    ),
    lib_file(dir, "odd_id.dta-dataset-template.yaml")
  )
  expect_no_error(result <- validate_template(dir))
  expect_true("dataset_field_invalid" %in% result$code)
  rows <- expect_code_row(result, "dataset_no_files", "warning")
  expect_match(rows$message, "'odd_id'", fixed = TRUE)

  # No id at all: dataset_id_missing is the error, the template names itself.
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_dataset_template", "id: nameless", "version: \"1.0\"",
      "dataset:", "  type: tabular",
      "  columns:", "    - {id: C1, type: SAS Char}"
    ),
    lib_file(dir, "nameless.dta-dataset-template.yaml")
  )
  result <- validate_template(dir)
  expect_true("dataset_id_missing" %in% result$code)
  rows <- expect_code_row(result, "dataset_no_files", "warning")
  expect_match(rows$message, "'nameless'", fixed = TRUE)
})

test_that("a dataset template with no dataset body reports dataset_missing and no dataset_no_files", {
  dir <- withr::local_tempdir()
  writeLines(
    c("kind: dta_dataset_template", "id: empty_body", "version: \"1.0\""),
    lib_file(dir, "empty_body.dta-dataset-template.yaml")
  )
  result <- validate_template(dir)
  expect_identical(result$code, "dataset_missing")
})

test_that("an inline dataset of a creation template without files is reported once, with files it is clean", {
  no_files <- c(
    "  - id: ds1",
    "    type: tabular",
    "    columns:",
    "      - {id: COL1, type: SAS Char}"
  )
  dir <- withr::local_tempdir()
  write_creation_with_dataset(dir, no_files)
  rows <- expect_code_row(validate_template(dir), "dataset_no_files", "warning")
  expect_equal(nrow(rows), 1L)
  expect_match(rows$message, "'ds1'", fixed = TRUE)

  dir <- withr::local_tempdir()
  write_creation_with_dataset(dir, append(no_files, "    files: {filename: x.csv, type: csv}", after = 2L))
  expect_equal(nrow(validate_template(dir)), 0L)
})

test_that("an abstract creation template is not judged, since it is never instantiated", {
  dir <- withr::local_tempdir()
  write_creation_with_dataset(
    dir,
    c("  - id: ds1", "    type: tabular", "    columns:", "      - {id: COL1, type: SAS Char}"),
    abstract = TRUE
  )
  expect_equal(nrow(validate_template(dir)), 0L)
})

test_that("a creation template whose patch supplies the files adds no row of its own", {
  # The dataset template is files-less and is itself reported, but the
  # document the creation template builds has a file, so that file is clean.
  dir <- withr::local_tempdir()
  write_files_dataset_tpl(dir, id = "bare_ds")
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: patched_tpl",
      "version: \"1.0\"",
      "base:",
      "  metadata:",
      "    title: Patched",
      "datasets:",
      "  - template: bare_ds@1.0",
      "    patch:",
      "      set:",
      "        files: {filename: x.tsv, type: tsv}"
    ),
    lib_file(dir, "patched_tpl.dta-template.yaml")
  )

  result <- validate_template(dir)
  rows <- expect_code_row(result, "dataset_no_files", "warning")
  expect_equal(basename(rows$file), "bare_ds.dta-dataset-template.yaml")
  # That one row is ALL there is: had the patch been rejected, the creation
  # template would have carried an instantiate_failed or patch_incoherent row
  # and no dataset_no_files row, which the check above alone cannot tell apart.
  expect_identical(result$code, "dataset_no_files")
})

test_that("a creation template importing a files-less dataset template is reported against the document it builds", {
  dir <- withr::local_tempdir()
  write_files_dataset_tpl(dir, id = "bare_ds")
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: bare_tpl",
      "version: \"1.0\"",
      "base:",
      "  metadata:",
      "    title: Bare",
      "datasets:",
      "  - template: bare_ds@1.0"
    ),
    lib_file(dir, "bare_tpl.dta-template.yaml")
  )

  rows <- expect_code_row(validate_template(dir), "dataset_no_files", "warning")
  expect_setequal(
    basename(rows$file),
    c("bare_ds.dta-dataset-template.yaml", "bare_tpl.dta-template.yaml")
  )
})

test_that("dataset_no_files names the variant whose built dataset has no files", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: variant_tpl",
      "version: \"1.0\"",
      "base:",
      "  metadata:",
      "    title: Variants",
      "variants:",
      "  id: platform",
      "  choices:",
      "    - value: with_file",
      "      datasets:",
      "        - id: ds1",
      "          type: tabular",
      "          files: {filename: x.csv, type: csv}",
      "          columns:",
      "            - {id: COL1, type: SAS Char}",
      "    - value: without_file",
      "      datasets:",
      "        - id: ds1",
      "          type: tabular",
      "          columns:",
      "            - {id: COL1, type: SAS Char}"
    ),
    lib_file(dir, "variant_tpl.dta-template.yaml")
  )

  rows <- expect_code_row(validate_template(dir), "dataset_no_files", "warning")
  expect_equal(nrow(rows), 1L)
  expect_match(rows$message, "^[[]without_file[]] ")
})

# ---- study tokens: ${study.id} / ${study.protocol_id} ------------------------

test_that("a dataset template using study tokens builds in the dry run and is not judged on the raw token text", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_dataset_template",
      "id: tok_dt",
      "version: \"1.0\"",
      "dataset:",
      "  id: tok",
      "  type: tabular",
      "  files:",
      "    filename: ^s${study.id}_[0-9]{12}\\.csv$",
      "    pattern: true",
      "    type: csv",
      "  columns:",
      # "${study.id}" is 11 characters; $9. holds 9. Only the stand-in ("STUDY-ID",
      # 8 characters) fits, so a lint that read the raw token text would object.
      "    - {id: STUDYID, type: SAS Char, format: SAS $9., values: \"${study.id}\"}"
    ),
    lib_file(dir, "tok.dta-dataset-template.yaml")
  )
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: tok_ct",
      "version: \"1.0\"",
      "base:",
      "  metadata:",
      "    title: Token CT",
      "datasets:",
      "  - template: tok_dt@1.0",
      "options:",
      "  - {id: study_id, label: Study ID, type: text, target: metadata.study.id}"
    ),
    lib_file(dir, "tok_ct.dta-template.yaml")
  )

  result <- validate_template(dir)
  expect_no_code_row(result, "instantiate_failed")
  expect_no_code_row(result, "column_spec_invalid")
  expect_no_code_row(result, "token_unknown")
  expect_equal(nrow(result), 0, info = paste(utils::capture.output(print(result)), collapse = "\n"))
})

test_that("a column built from a study token is judged with the study option's first suggestion, not the generic stand-in", {
  # A 4-character column cannot hold the generic stand-in STUDY-ID. On its own,
  # the dataset template is not judged on that column; the creation template's
  # dry run is, and its suggestion "1001" fits.
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_dataset_template",
      "id: narrow_dt",
      "version: \"1.0\"",
      "dataset:",
      "  id: narrow",
      "  type: tabular",
      "  files: {filename: n.csv, type: csv}",
      "  columns:",
      "    - {id: STUDYID, type: SAS Char, format: SAS $4., values: \"${study.id}\"}"
    ),
    lib_file(dir, "narrow.dta-dataset-template.yaml")
  )
  ct <- function(option) {
    writeLines(
      c(
        "kind: dta_creation_template", "id: narrow_ct", "version: \"1.0\"",
        "base:", "  metadata:", "    title: Narrow",
        "datasets:", "  - template: narrow_dt@1.0",
        "options:", option
      ),
      lib_file(dir, "narrow_ct.dta-template.yaml")
    )
  }

  ct("  - {id: study_id, type: text, target: metadata.study.id, choices: [\"1001\"]}")
  suggested <- validate_template(dir)
  expect_equal(nrow(suggested), 0, info = paste(utils::capture.output(print(suggested)), collapse = "\n"))

  ct("  - {id: study_id, type: text, target: metadata.study.id}")
  generic <- validate_template(dir)
  expect_no_code_row(generic, "column_spec_invalid")
  failed <- expect_code_row(generic, "instantiate_failed", "error")
  expect_match(failed$message, "STUDY-ID", fixed = TRUE)
  expect_match(failed$message, "choices:", fixed = TRUE)
})

test_that("study_token_unanswered names a study placeholder no option or base value answers", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template", "id: gap_ct", "version: \"1.0\"",
      "base:", "  metadata:", "    title: \"For ${study.protocol_id}\"",
      "datasets:",
      "  - id: ds1",
      "    type: tabular",
      "    files: {filename: 'g_${version}.csv', type: csv}",
      "    columns:",
      "      - {id: STUDYID, type: SAS Char, values: \"${study.id}\"}",
      "options:",
      "  - {id: study_id, type: text, target: metadata.study.id}"
    ),
    lib_file(dir, "gap_ct.dta-template.yaml")
  )
  result <- validate_template(dir)
  gap <- expect_code_row(result, "study_token_unanswered", "warning")
  expect_equal(nrow(gap), 1L)
  expect_match(gap$message, "${study.protocol_id}", fixed = TRUE)
  expect_match(gap$message, "metadata.study.protocol_id", fixed = TRUE)
  # ${version} is not filled in inside a dataset.
  late <- expect_code_row(result, "token_unknown", "warning")
  expect_match(late$message, "${version}", fixed = TRUE)

  # Setting the protocol id in base metadata answers it.
  txt <- readLines(lib_file(dir, "gap_ct.dta-template.yaml"))
  writeLines(append(txt, "    study: {protocol_id: P-1}", after = 5L), lib_file(dir, "gap_ct.dta-template.yaml"))
  expect_no_code_row(validate_template(dir), "study_token_unanswered")
})

test_that("study_token_unanswered also covers the _underscore forms, and names the study field they come from", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template", "id: us_ct", "version: \"1.0\"",
      "base:", "  metadata:", "    title: Underscore CT",
      "datasets:",
      "  - id: ds1",
      "    type: tabular",
      "    files: {filename: '^s${study.id_underscore}_[0-9]+\\.csv$', pattern: true, type: csv}",
      "    columns:",
      "      - {id: PROTID, type: SAS Char, values: \"${study.protocol_id_underscore}\"}",
      "options:",
      "  - {id: study_id, type: text, target: metadata.study.id}"
    ),
    lib_file(dir, "us_ct.dta-template.yaml")
  )
  result <- validate_template(dir)
  expect_no_code_row(result, "token_unknown")
  expect_no_code_row(result, "instantiate_failed")
  # The study id is asked for; the protocol id is not.
  gap <- expect_code_row(result, "study_token_unanswered", "warning")
  expect_equal(nrow(gap), 1L)
  expect_match(gap$message, "${study.protocol_id_underscore}", fixed = TRUE)
  expect_match(gap$message, "target: metadata.study.protocol_id`", fixed = TRUE)

  # The study id alone is answered by the option, the protocol id by a base value.
  txt <- readLines(lib_file(dir, "us_ct.dta-template.yaml"))
  writeLines(append(txt, "    study: {protocol_id: P-1}", after = 5L), lib_file(dir, "us_ct.dta-template.yaml"))
  expect_no_code_row(validate_template(dir), "study_token_unanswered")
})

test_that("a dry run that fails on the _underscore stand-in names it", {
  # A 4-character column cannot hold STUDY_ID, the stand-in as the token writes it.
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_dataset_template",
      "id: nus_dt",
      "version: \"1.0\"",
      "dataset:",
      "  id: nus",
      "  type: tabular",
      "  files: {filename: n.csv, type: csv}",
      "  columns:",
      "    - {id: STUDYID, type: SAS Char, format: SAS $4., values: \"${study.id_underscore}\"}"
    ),
    lib_file(dir, "nus.dta-dataset-template.yaml")
  )
  ct <- function(option) {
    writeLines(
      c(
        "kind: dta_creation_template", "id: nus_ct", "version: \"1.0\"",
        "base:", "  metadata:", "    title: Narrow",
        "datasets:", "  - template: nus_dt@1.0",
        "options:", option
      ),
      lib_file(dir, "nus_ct.dta-template.yaml")
    )
  }

  ct("  - {id: study_id, type: text, target: metadata.study.id}")
  failed <- expect_code_row(validate_template(dir), "instantiate_failed", "error")
  expect_match(failed$message, "stood in 'STUDY_ID'", fixed = TRUE)

  # A suggestion that fits, with a hyphen the token writes as an underscore.
  ct("  - {id: study_id, type: text, target: metadata.study.id, choices: [\"1-23\"]}")
  suggested <- validate_template(dir)
  expect_equal(nrow(suggested), 0, info = paste(utils::capture.output(print(suggested)), collapse = "\n"))
})

test_that("the dry-run hint looks for each stand-in only in the form its token writes it", {
  dry <- list(id = "STUDY-ID", protocol_id = "PROT-ID")
  hint <- .dta_template_dry_study_hint
  # A valid SAS column called STUDY_ID that failed for its own reasons is not the
  # stand-in of a template that only uses the plain token.
  expect_identical(hint("column 'STUDY_ID' is too long", dry, c(id = "${study.id}")), "")
  expect_match(
    hint("column 'STUDY_ID' is too long", dry, c(id = "${study.id_underscore}")),
    "stood in 'STUDY_ID'",
    fixed = TRUE
  )
  expect_match(hint("values 'STUDY-ID' is bad", dry, c(id = "${study.id}")), "stood in 'STUDY-ID'", fixed = TRUE)
  expect_identical(hint("values 'STUDY-ID' is bad", dry, c(id = "${study.id_underscore}")), "")
  # A field used in both forms is looked for in both.
  both <- c(id = "${study.id}", id = "${study.id_underscore}")
  expect_match(hint("'STUDY_ID' and 'STUDY-ID'", dry, both), "'STUDY-ID' / 'STUDY_ID'", fixed = TRUE)
  # ...and is reported once as unanswered, under its plain token.
  expect_identical(.dta_template_unanswered_study_tokens(list(), both), c(id = "${study.id}"))
})

test_that("text that merely looks like a stand-in is not taken for a study token", {
  # A column called STUDY-ID and a title naming PROT-ID, but no placeholder at all.
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template", "id: look_ct", "version: \"1.0\"",
      "base:", "  metadata:", "    title: \"Transfer for PROT-ID 12\"",
      "datasets:",
      "  - id: ds1",
      "    type: tabular",
      "    files: {filename: l.csv, type: csv}",
      "    columns:",
      "      - {id: STUDY-ID, type: SAS Char}"
    ),
    lib_file(dir, "look_ct.dta-template.yaml")
  )
  expect_no_code_row(validate_template(dir), "study_token_unanswered")
})

test_that("a study token in a column's description does not hide that column's other faults", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_dataset_template", "id: age_dt", "version: \"1.0\"",
      "dataset:",
      "  id: age",
      "  type: tabular",
      "  files: {filename: a.csv, type: csv}",
      "  columns:",
      "    - {id: AGE, type: SAS Num, format: SAS $20., description: \"Collected in study ${study.id}\"}"
    ),
    lib_file(dir, "age.dta-dataset-template.yaml")
  )
  bad <- expect_code_row(validate_template(dir), "column_spec_invalid", "error")
  expect_match(bad$message, "AGE", fixed = TRUE)
})

test_that("token_unknown fires once per file for a mistyped placeholder, and never for the six known ones", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_dataset_template",
      "id: typo_dt",
      "version: \"1.0\"",
      "dataset:",
      "  id: typo",
      "  type: tabular",
      "  files: {filename: x.csv, type: csv}",
      "  columns:",
      "    - {id: A, type: SAS Char, values: \"${studyid}\"}",
      "    - {id: B, type: SAS Char, description: \"${studyid} again\"}",
      "    - {id: C, type: SAS Char, values: \"${study.id}\"}",
      "    - {id: D, type: SAS Char, values: \"${study.protocol_id}\"}",
      "    - {id: E, type: SAS Char, values: \"${study.id_underscore}\"}",
      "    - {id: F, type: SAS Char, values: \"${study.protocol_id_underscore}\"}"
    ),
    lib_file(dir, "typo.dta-dataset-template.yaml")
  )
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: typo_ct",
      "version: \"1.0\"",
      "base:",
      "  metadata:",
      "    title: \"${today} ${version} ${study.id} ${study.protocol_id}\"",
      "    header: \"${studyid}\"",
      "datasets:",
      "  - id: ds1",
      "    type: tabular",
      "    files: {filename: x.csv, type: csv}",
      "    columns:",
      "      - {id: COL1, type: SAS Char}"
    ),
    lib_file(dir, "typo_ct.dta-template.yaml")
  )
  # Only the six known tokens: nothing to report.
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: known_ct",
      "version: \"1.0\"",
      "base:",
      "  metadata:",
      "    title: \"${today} ${version} ${study.id} ${study.protocol_id}\"",
      "    header: \"${study.id_underscore} ${study.protocol_id_underscore}\"",
      "datasets:",
      "  - id: ds1",
      "    type: tabular",
      "    files: {filename: x.csv, type: csv}",
      "    columns:",
      "      - {id: COL1, type: SAS Char}"
    ),
    lib_file(dir, "known_ct.dta-template.yaml")
  )

  result <- validate_template(dir)
  rows <- expect_code_row(result, "token_unknown", "warning")
  expect_equal(nrow(rows), 2L)
  expect_setequal(basename(rows$file), c("typo.dta-dataset-template.yaml", "typo_ct.dta-template.yaml"))
  expect_true(all(grepl("${studyid}", rows$message, fixed = TRUE)))
  expect_false(any(grepl("known_ct", rows$file, fixed = TRUE)))

  # A warning does not abort strict mode.
  strict <- validate_template(dir, strict = TRUE)
  expect_equal(sum(strict$code == "token_unknown"), 2L)
})

test_that("container option effects report unanswered and unknown template tokens", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template", "id: ctr_tokens", "version: \"1.0\"",
      "base:", "  metadata:", "    title: Container tokens",
      "datasets:",
      "  - id: ds1",
      "    type: tabular",
      "    files: {filename: x.csv, type: csv}",
      "    columns:",
      "      - {id: A, type: SAS Char}",
      "options:",
      "  - id: container",
      "    type: text",
      "    default: set",
      "    effects_all:",
      "      - {path: datasets.ds1.files.container, value: '${study.id_underscore}_${study.unknown}_<<yyyyMMddHHmm>>.zip'}"
    ),
    lib_file(dir, "ctr_tokens.dta-template.yaml")
  )

  result <- validate_template(dir)
  unanswered <- expect_code_row(result, "study_token_unanswered", "warning")
  expect_match(unanswered$message, "${study.id_underscore}", fixed = TRUE)
  unknown <- expect_code_row(result, "token_unknown", "warning")
  expect_match(unknown$message, "${study.unknown}", fixed = TRUE)
})

test_that("a malformed container mask in a creation dry run is instantiate_failed", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template", "id: bad_ctr_ct", "version: \"1.0\"",
      "base:", "  metadata:", "    title: Bad container",
      "datasets:",
      "  - id: ds1",
      "    type: tabular",
      "    files: {filename: x.csv, type: csv, container: 's_<<YYYYMMDD>>.zip'}",
      "    columns:",
      "      - {id: A, type: SAS Char}"
    ),
    lib_file(dir, "bad_ctr_ct.dta-template.yaml")
  )

  failed <- expect_code_row(validate_template(dir), "instantiate_failed", "error")
  expect_match(failed$message, "YYYYMMDD", fixed = TRUE)
})

test_that("a standalone dataset template rejects malformed container masks", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_dataset_template", "id: bad_ctr_dt", "version: \"1.0\"",
      "dataset:",
      "  id: ds1",
      "  type: tabular",
      "  files: {filename: x.csv, type: csv, container: 's_<<YYYYMMDD>>.zip'}",
      "  columns:",
      "    - {id: A, type: SAS Char}"
    ),
    lib_file(dir, "bad_ctr_dt.dta-dataset-template.yaml")
  )

  invalid <- expect_code_row(validate_template(dir), "file_container_invalid", "error")
  expect_match(invalid$message, "YYYYMMDD", fixed = TRUE)
})

# ---- Slots and options a child writes: verb form, partial entries --------------
#
# A child may write a keyed section as a verb mapping, or as a bare entry that
# changes one field of an inherited slot. Neither is a complete slot until it
# is merged, so the structural checks read the merged slot -- and only for the
# ids this file writes, so an inherited problem is reported where it was made.

# An abstract parent with one dataset (column STATUS), one optional supplier
# slot and one vocabulary slot; `supplier_extra` lines are added to the
# supplier slot.
write_slot_parent <- function(dir, supplier_extra = character(0)) {
  writeLines(
    c(
      "kind: dta_creation_template", "id: slot_parent", "version: \"1.0\"",
      "abstract: true",
      "base:", "  metadata:", "    title: Slot parent",
      "datasets:",
      "  - id: ds1",
      "    type: tabular",
      "    files: {filename: x.csv, type: csv}",
      "    columns:",
      "      - {id: STATUS, type: SAS Char}",
      "party_slots:",
      "  - id: supplier",
      "    target: metadata.supplier",
      if (length(supplier_extra) > 0) paste0("    ", supplier_extra),
      "vocabulary_slots:",
      "  - id: status_codes",
      "    target: datasets.ds1.columns.STATUS.values",
      "    vocabulary: visit@latest",
      "    mode: closed"
    ),
    lib_file(dir, "slot_parent.dta-template.yaml")
  )
}

# A concrete child of slot_parent whose body is `lines`.
write_slot_child <- function(dir, lines = character(0)) {
  writeLines(
    c(
      "kind: dta_creation_template", "id: slot_child", "version: \"1.0\"",
      "extends: slot_parent@latest",
      lines
    ),
    lib_file(dir, "slot_child.dta-template.yaml")
  )
}

# The library every test below starts from: the parent, the vocabulary its
# slot names (codes SCR, EOT) and one supplier profile, p_one.
slot_library <- function(supplier_extra = character(0)) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  write_slot_parent(dir, supplier_extra)
  write_vocab_file(dir)
  write_party_file(dir, "p_one")
  dir
}

test_that("the dry run fills a required party slot, so a buildable template is not instantiate_failed", {
  dir <- slot_library("required: true")
  write_slot_child(dir)

  expect_no_warning(result <- validate_template(dir))
  expect_equal(nrow(result), 0, info = paste(utils::capture.output(print(result)), collapse = "\n"))
})

test_that("a required party slot that no profile in the directory can fill is still instantiate_failed", {
  dir <- slot_library(c("required: true", "role: receiver"))
  write_slot_child(dir)

  rows <- expect_code_row(validate_template(dir), "instantiate_failed", "error")
  expect_identical(rows$id, "slot_child")
  expect_match(rows$message, "is required", fixed = TRUE)
})

test_that("a verb-form party_slots modify is checked as merged, and warns about nothing", {
  dir <- slot_library()
  write_slot_child(dir, c("party_slots:", "  modify:", "    - id: supplier", "      profiles: [p_nope]"))

  expect_no_warning(result <- validate_template(dir))
  rows <- expect_code_row(result, "party_slot_invalid", "warning")
  expect_identical(basename(rows$file), "slot_child.dta-template.yaml")
  expect_match(rows$message, "p_nope", fixed = TRUE)
})

test_that("a verb-form party_slots modify naming a real profile is clean", {
  dir <- slot_library()
  write_slot_child(dir, c("party_slots:", "  modify:", "    - id: supplier", "      profiles: [p_one]"))

  expect_no_warning(result <- validate_template(dir))
  expect_equal(nrow(result), 0, info = paste(utils::capture.output(print(result)), collapse = "\n"))
})

test_that("a bare entry changing one field of an inherited party slot is not reported as missing its target", {
  dir <- slot_library()
  write_slot_child(dir, c("party_slots:", "  - id: supplier", "    profiles: [p_one]"))

  result <- validate_template(dir)
  expect_equal(nrow(result), 0, info = paste(utils::capture.output(print(result)), collapse = "\n"))
})

test_that("a party slot problem is reported on the file that wrote it, not on every descendant", {
  dir <- slot_library("profiles: [p_nope]")
  write_slot_child(dir)

  rows <- expect_code_row(validate_template(dir), "party_slot_invalid", "warning")
  expect_identical(basename(rows$file), "slot_parent.dta-template.yaml")
})

test_that("an id-less party or vocabulary slot on a template with no parent and no mixins is reported", {
  # slot_library()'s own merge path only runs -- and only there does
  # dta_template_drop_unidentified() fire -- when a template extends or
  # mixes in something; an abstract root has nothing to merge against, so
  # own_slots() must fall back to the as-written entries instead of
  # filtering them away as "not this file's own".
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template", "id: slot_root_no_id", "version: \"1.0\"",
      "abstract: true",
      "base: {metadata: {title: No id}}",
      "party_slots:",
      "  - target: metadata.supplier",
      "vocabulary_slots:",
      "  - target: datasets.ds1.columns.STATUS.values"
    ),
    lib_file(dir, "slot_root_no_id.dta-template.yaml")
  )

  warned <- character(0)
  result <- withCallingHandlers(
    validate_template(dir),
    warning = function(w) {
      warned <<- c(warned, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  rows <- expect_code_row(result, "entry_id_missing", "error")
  expect_equal(nrow(rows), 2L)
  expect_match(rows$message, "The party slot at position 1", fixed = TRUE, all = FALSE)
  expect_match(rows$message, "The vocabulary slot at position 1", fixed = TRUE, all = FALSE)
  expect_match(warned, "Dropping 1 party slot with a missing or empty id", fixed = TRUE, all = FALSE)
  expect_match(warned, "Dropping 1 vocabulary slot with a missing or empty id", fixed = TRUE, all = FALSE)
})

test_that("a verb-form vocabulary_slots modify is checked as merged, and warns about nothing", {
  dir <- slot_library()
  write_slot_child(dir, c("vocabulary_slots:", "  modify:", "    - id: status_codes", "      default: [NOPE]"))

  expect_no_warning(result <- validate_template(dir))
  rows <- expect_code_row(result, "vocab_slot_invalid", "error")
  expect_identical(basename(rows$file), "slot_child.dta-template.yaml")
  expect_match(rows$message, "NOPE", fixed = TRUE)
})

test_that("a bare entry changing one field of an inherited vocabulary slot is not reported as missing its target", {
  dir <- slot_library()
  write_slot_child(dir, c("vocabulary_slots:", "  - id: status_codes", "    default: [SCR]"))

  result <- validate_template(dir)
  expect_equal(nrow(result), 0, info = paste(utils::capture.output(print(result)), collapse = "\n"))
})

test_that("an option added in the verb form has its target checked", {
  dir <- slot_library()
  write_slot_child(dir, c(
    "options:", "  add:", "    - id: bogus", "      type: text", "      target: metadata.not_a_field"
  ))

  rows <- expect_code_row(validate_template(dir), "target_invalid", "warning")
  expect_match(rows$message, "metadata.not_a_field", fixed = TRUE)
})

test_that("when the parent cannot be resolved, slots added in the verb form are still checked, modify fragments are not", {
  dir <- withr::local_tempdir()
  write_party_file(dir, "p_one")
  writeLines(
    c(
      "kind: dta_creation_template", "id: orphan", "version: \"1.0\"",
      "abstract: true",
      "extends: parent_elsewhere@latest",
      "party_slots:",
      "  add:",
      "    - id: second",
      "      target: metadata.receiver",
      "      profiles: [p_added_typo]",
      "  modify:",
      "    - id: supplier",
      "      profiles: [p_modified_typo]"
    ),
    lib_file(dir, "orphan.dta-template.yaml")
  )

  expect_no_warning(result <- validate_template(dir))
  expect_code_row(result, "extends_unresolved", "warning")
  rows <- expect_code_row(result, "party_slot_invalid", "warning")
  expect_match(rows$message, "p_added_typo", fixed = TRUE)
  expect_false(any(grepl("p_modified_typo", result$message, fixed = TRUE)))
})

# ---- a linter that aborts has judged nothing ----------------------------------
#
# Both places that run lint_dta() over a template turned ANY error of the linter
# into "no findings", so a template whose columns and rules were never examined
# came back clean, and the repository's CI went green. The abort is a finding of
# its own now.
#
# A creation template reaches the abort through a file-name pattern that is not a
# regular expression: the conflict scan compiles it, and the linter fails there.
# That is a real input, so it is a fixture. The body of a dataset template is
# linted without its files, so no such input reaches the linter there, and the
# linter is made to abort by a mock instead.

# A creation template with two datasets; `first_pattern` is the file name pattern
# of the first, the second is always a valid one that cannot clash with it.
write_pattern_template <- function(dir, first_pattern) {
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: pattern_tpl",
      "version: \"1.0\"",
      "base:",
      "  metadata:",
      "    title: Pattern Template",
      "datasets:",
      "  - id: a",
      "    type: tabular",
      sprintf("    files: {filename: '%s', type: csv, pattern: true}", first_pattern),
      "    columns:",
      "      - {id: COL1, type: SAS Char}",
      "  - id: b",
      "    type: tabular",
      "    files: {filename: 'vs_[0-9]+[.]csv$', type: csv, pattern: true}",
      "    columns:",
      "      - {id: COL1, type: SAS Char}"
    ),
    lib_file(dir, "pattern.dta-template.yaml")
  )
}

test_that("a creation template whose file name pattern is not a regular expression is an error, not a clean template", {
  dir <- withr::local_tempdir()

  # Control: the same template with a valid pattern validates clean, so the row
  # below comes from the pattern and from nothing else.
  write_pattern_template(dir, "lab_[0-9]+[.]csv$")
  expect_equal(nrow(validate_template(dir)), 0)

  write_pattern_template(dir, "lab_[0-9.csv")
  result <- validate_template(dir)

  # The linter judges it (file_pattern_invalid) instead of aborting in its
  # conflict scan, and the document is refused when the dry run builds it.
  rows <- expect_code_row(result, "instantiate_failed", "error")
  expect_equal(nrow(rows), 1)
  expect_match(rows$file, "pattern.dta-template.yaml", fixed = TRUE)
  # The finding and the pattern travel with it, so the author can find it.
  expect_match(rows$message, "file_pattern_invalid", fixed = TRUE)
  expect_match(rows$message, "lab_[0-9.csv", fixed = TRUE)
  expect_false("lint_failed" %in% result$code)
})

test_that("a linter that aborts on a built creation template is an error, not a clean template", {
  dir <- withr::local_tempdir()
  write_pattern_template(dir, "lab_[0-9]+[.]csv$")
  expect_equal(nrow(validate_template(dir)), 0)

  # The build lints the raw document and passes; only the BUILT document is
  # handed to the linter as an object, and that is the call that falls over.
  orig <- DTAtools::lint_dta
  testthat::local_mocked_bindings(
    lint_dta = function(x, ...) {
      if (inherits(x, "DTAtools::DTA")) stop("the linter fell over")
      orig(x, ...)
    },
    .package = "DTAtools"
  )
  result <- validate_template(dir)

  rows <- expect_code_row(result, "lint_failed", "error")
  expect_equal(nrow(rows), 1)
  expect_match(rows$message, "the linter fell over", fixed = TRUE)
})

test_that("a linter that aborts on a dataset template is an error, not a clean template", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_dataset_template",
      "id: has_dataset_body",
      "version: \"1.0\"",
      "dataset:",
      "  id: ds1",
      "  type: tabular",
      "  files: {filename: x.csv, type: csv}",
      "  columns:",
      "    - {id: COL1, type: SAS Char}"
    ),
    lib_file(dir, "has_dataset_body.dta-dataset-template.yaml")
  )
  expect_equal(nrow(validate_template(dir)), 0)

  testthat::local_mocked_bindings(
    lint_dta = function(...) stop("the linter fell over"),
    .package = "DTAtools"
  )
  result <- validate_template(dir)

  rows <- expect_code_row(result, "lint_failed", "error")
  expect_equal(nrow(rows), 1)
  expect_match(rows$message, "the linter fell over", fixed = TRUE)
})

test_that("a repository holding such a template does not pass lint_template_repo()", {
  dir <- withr::local_tempdir()
  write_pattern_template(dir, "lab_[0-9.csv")

  # `fail_on = "error"` is the CI default: an error row has to fail it.
  expect_error(
    suppressMessages(lint_template_repo(dir)),
    class = "dta_template_lint_error"
  )
})

test_that("a warning of the party reader that is not about a contact is not a finding", {
  dir <- withr::local_tempdir()
  # A valid profile whose last line has no line break: the YAML reader warns
  # about the incomplete final line, which says nothing about the profile.
  path <- lib_file(dir, "plain_party.dta-party.yaml")
  cat(paste(party_lines("plain_party"), collapse = "\n"), file = path)
  expect_no_warning(result <- validate_template(dir))
  expect_identical(nrow(result), 0L)
})

# ---- a misspelt key or code that would leave a constraint out ------------------

test_that("a misspelt key of a values_from mapping is values_from_invalid", {
  dir <- withr::local_tempdir()
  write_vocab_file(dir)
  write_bound_dataset_tpl(dir, c(
    "    - id: VISIT",
    "      type: SAS Char",
    "      values_from: {vocabulary: visit@1.0, exlude: [EOT]}"
  ))

  rows <- expect_code_row(validate_template(dir), "values_from_invalid", "error")
  expect_match(rows$message, "exlude", fixed = TRUE)
})

test_that("a misspelt key of a vocabulary slot is vocab_slot_invalid", {
  dir <- slot_library()
  write_slot_child(dir, c("vocabulary_slots:", "  modify:", "    - id: status_codes", "      exlude: [EOT]"))

  rows <- expect_code_row(validate_template(dir), "vocab_slot_invalid", "error")
  expect_match(rows$message, "exlude", fixed = TRUE)
})

test_that("remove_terms naming a code the parent lacks is an error of the file that wrote it", {
  dir <- withr::local_tempdir()
  write_vocab_file(dir, id = "visit")
  write_vocab_file(dir, id = "visit_onc", body = c("extends: visit@1.0", "remove_terms: [EOTT]"))
  write_vocab_file(dir, id = "visit_late", body = c("extends: visit_onc@1.0", "add_terms: [C9D1]"))

  expect_no_warning(result <- validate_template(dir))
  rows <- expect_code_row(result, "vocabulary_extends_failed", "error")
  expect_identical(basename(rows$file), "visit_onc.dta-vocabulary.yaml")
  expect_match(rows$message, "EOTT", fixed = TRUE)
})

test_that("remove_terms naming a code of a vocabulary that has none left is reported too", {
  dir <- withr::local_tempdir()
  write_vocab_file(dir, id = "one", body = c("terms:", "  - code: A"))
  write_vocab_file(dir, id = "none", body = c("extends: one@1.0", "remove_terms: [A]"))
  write_vocab_file(dir, id = "child", body = c("extends: none@1.0", "remove_terms: [A]", "add_terms: [B]"))

  rows <- expect_code_row(validate_template(dir), "vocabulary_extends_failed", "error")
  expect_identical(basename(rows$file), "child.dta-vocabulary.yaml")
})

test_that("an option without an id is an entry_id_missing error", {
  dir <- slot_library()
  write_slot_child(dir, c("options:", "  - label: Title", "    type: text", "    target: metadata.title"))

  rows <- expect_code_row(suppressWarnings(validate_template(dir)), "entry_id_missing", "error")
  expect_match(rows$message, "option at position 1", fixed = TRUE)
})

test_that("${version} in the metadata of a template that sets no version is version_token_unanswered", {
  dir <- withr::local_tempdir()
  write <- function(extra = character(0)) {
    writeLines(
      c(
        "kind: dta_creation_template", "id: ver_ct", "version: \"1.0\"",
        "base:", "  metadata:", "    title: \"Transfer ${version}\"", extra,
        "datasets:", "  - id: ds1", "    type: tabular", "    files: {filename: x.csv, type: csv}",
        "    columns:", "      - {id: A, type: SAS Char}"
      ),
      lib_file(dir, "ver_ct.dta-template.yaml")
    )
    validate_template(dir)
  }
  rows <- expect_code_row(write(), "version_token_unanswered", "warning")
  expect_equal(nrow(rows), 1L)
  expect_no_code_row(write("    version: \"2.0\""), "version_token_unanswered")
  expect_no_code_row(
    write(c("options:", "  - {id: v, type: text, target: metadata.version}")), "version_token_unanswered"
  )
})

test_that("${version} counts only where it is written to the metadata and filled in", {
  dir <- withr::local_tempdir()
  check <- function(...) {
    writeLines(
      c(
        "kind: dta_creation_template", "id: ver_ct", "version: \"1.0\"",
        "base:", "  metadata:", "    title: Transfer", ...,
        "datasets:", "  - id: ds1", "    type: tabular", "    files: {filename: x.csv, type: csv}",
        "    columns:", "      - {id: A, type: SAS Char}"
      ),
      lib_file(dir, "ver_ct.dta-template.yaml")
    )
    validate_template(dir)
  }
  option <- function(...) check("options:", "  - id: o", "    type: text", paste0("    ", c(...)))
  # Shown to the author, written nowhere.
  expect_no_code_row(
    option("label: \"As ${version}\"", "description: \"${version}\"", "target: metadata.title"), "version_token_unanswered"
  )
  expect_code_row(option("target: metadata.title", "default: \"T ${version}\""), "version_token_unanswered", "warning")
  expect_code_row(option("target: metadata.title", "choices: [\"T ${version}\", U]"), "version_token_unanswered", "warning")
  expect_code_row(
    option("choices: [a, b]", "effects:", "  b: [{path: metadata.title, value: \"T ${version}\"}]"),
    "version_token_unanswered", "warning"
  )
  expect_code_row(
    option("choices: [a, b]", "effects_all:", "  - set: {metadata.title: \"T ${version}\"}"),
    "version_token_unanswered", "warning"
  )
  # A field that an option clears holds no placeholder.
  expect_no_code_row(
    option("choices: [a, b]", "effects:", "  b: [{path: metadata.title, value: ~}]"), "version_token_unanswered"
  )

  # The study identity is not filled in: the text stays, it does not become empty.
  study <- check("    study: {id: \"S ${version}\"}")
  expect_no_code_row(study, "version_token_unanswered")
  expect_match(expect_code_row(study, "token_unknown", "warning")$message, "stays literal text", fixed = TRUE)
  written <- option("target: metadata.study.id", "default: \"S ${version}\"")
  expect_no_code_row(written, "version_token_unanswered")
  expect_code_row(written, "token_unknown", "warning")
})

test_that("an option of any shape leaves the other findings of the library standing", {
  dir <- withr::local_tempdir()
  body <- c(
    "datasets:", "  - id: ds1", "    type: tabular", "    files: {filename: x.csv, type: csv}",
    "    columns:", "      - {id: A, type: SAS Char}"
  )
  writeLines(
    c("kind: dta_creation_template", "id: other", "version: \"1.0\"", "base: {metadata: {title: \"${typo}\"}}", body),
    lib_file(dir, "other.dta-template.yaml")
  )
  check <- function(entry, type = "select") {
    writeLines(
      c(
        "kind: dta_creation_template", "id: shape", "version: \"1.0\"", "base: {metadata: {title: \"T ${version}\"}}",
        "options:", paste0("  - {id: o, type: ", type, ", ", entry, "}"), body
      ),
      lib_file(dir, "shape.dta-template.yaml")
    )
    suppressWarnings(validate_template(dir))
  }
  shapes <- c(
    "foo", "1", "1.5", "true", "~", "[]", "{}", "[1, 2]", "[true, false]", "[1, a, true, ~]", "[[1, 2], {a: 1}]",
    "{a: 1, b: x}", "[{value: 1}, {label: x}]", "{path: [metadata.title, a], value: x}", "{path: 1, value: x}",
    "[{path: ~}, 3, foo]", "{set: foo}", "{set: [a, b]}", "{set: {metadata.: x}}", "{a: foo, b: [1, 2], c: ~}"
  )
  for (key in c("choices", "effects", "effects_all", "default")) {
    for (shape in shapes) {
      found <- tryCatch(check(paste0(key, ": ", shape)), error = function(e) conditionMessage(e))
      expect_true(
        is.data.frame(found) && any(found$code == "token_unknown" & basename(found$file) == "other.dta-template.yaml"),
        info = paste0(key, ": ", shape, if (is.character(found)) paste(" stopped with", found))
      )
    }
  }
  # Numbers and booleans are sound choices: the file has no finding.
  for (sound in c("choices: [1, 2]", "choices: [true, false]")) {
    found <- check(paste0(sound, ", target: metadata.version"))
    expect_false("shape.dta-template.yaml" %in% basename(found$file), info = sound)
  }
})

test_that("`remove:` on a vocabulary slot of a template without a parent is no finding", {
  root <- function(flag) {
    dir <- withr::local_tempdir(.local_envir = parent.frame())
    write_vocab_file(dir, id = "visit")
    writeLines(
      c(
        "kind: dta_creation_template", "id: rm_ct", "version: \"1.0\"",
        "base: {metadata: {title: T}}",
        "vocabulary_slots:",
        paste0("  - {id: v, target: datasets.ds1.columns.VISIT.values, vocabulary: visit@1.0, remove: ", flag, "}"),
        "datasets:", "  - id: ds1", "    type: tabular", "    files: {filename: x.csv, type: csv}",
        "    columns:", "      - {id: VISIT, type: SAS Char}"
      ),
      lib_file(dir, "rm_ct.dta-template.yaml")
    )
    dir
  }
  for (flag in c("true", "false")) expect_equal(nrow(validate_template(root(flag))), 0L, info = flag)

  slot <- list(id = "v", target = "datasets.d.columns.A.values", vocabulary = "visit@1.0")
  normalise <- app_fn("normalise_vocabulary_slots")
  expect_length(normalise(list(c(slot, remove = TRUE))), 0L)
  expect_length(normalise(list(c(slot, remove = FALSE))), 1L)
})

test_that("an option of a dataset template without an id is an entry_id_missing error", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_dataset_template", "id: no_option_id", "version: \"1.0\"",
      "options:", "  - {type: text, target: dataset.columns.A.values, default: X}",
      "dataset:", "  id: ds1", "  type: tabular", "  files: {filename: x.csv, type: csv}",
      "  columns:", "    - {id: A, type: SAS Char}"
    ),
    lib_file(dir, "no_option_id.dta-dataset-template.yaml")
  )
  rows <- expect_code_row(validate_template(dir), "entry_id_missing", "error")
  expect_equal(nrow(rows), 1L)
})
