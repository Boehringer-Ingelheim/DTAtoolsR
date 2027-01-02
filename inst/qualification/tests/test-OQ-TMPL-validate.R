# validate_template(): the codes it emits, and its strict/kinds/path arguments.
# The requirements each case verifies are in its title.
#
# A fixture lives under fx/t/ or is written to qa_tempdir() by its case. Each is
# built to break the one rule its case names, so the expected code and severity
# are those the requirement gives that rule. Where a fixture is abstract: true, that is
# deliberate: it stops the dry-run instantiate step from adding an unrelated
# instantiate_failed row on top of the structural check under test.

tmpl_fixture <- function(...) file.path(qa_suite_root(), "fx", "t", ...)

# The severity recorded for one code, or NA if the code did not appear at all --
# so a test that expects a code absent can say so with the same helper.
tmpl_severity <- function(result, code) {
  hit <- result$severity[result$code == code]
  if (length(hit) == 0) NA_character_ else hit[[1]]
}

# A Word file with the given paragraphs; its default is a fill-in template.
tmpl_docx <- function(path, lines = c("Agreement {TITLE}", "{VERSION}")) {
  doc <- officer::read_docx()
  for (ln in lines) doc <- officer::body_add_par(doc, ln)
  print(doc, target = path)
  invisible(path)
}

# The text of a party profile with this id; role and kind are the free choices.
tmpl_party_text <- function(id, role = "supplier", kind = "dta_party_profile") {
  c(
    sprintf("kind: %s", kind),
    sprintf("id: %s", id),
    'version: "1.0"',
    sprintf("role: %s", role),
    sprintf("label: Party %s", id),
    "affiliation:",
    "  name: Example Inc.",
    "  country: DE"
  )
}

# Write one file below a library root, creating its folder.
tmpl_put <- function(root, rel, lines) {
  dir.create(dirname(file.path(root, rel)), recursive = TRUE, showWarnings = FALSE)
  writeLines(lines, file.path(root, rel))
  invisible(file.path(root, rel))
}

tmpl_message <- function(result, code) {
  hit <- result$message[result$code == code]
  if (length(hit) == 0) NA_character_ else hit[[1]]
}

# ---- REQ-TMPL-001: result shape and the severity domain --------------------

test_that("OQ-TMPL-001 | the result carries the documented columns and only two severities | REQ-TMPL-001", {
  clean <- validate_template(tmpl_fixture("base"))
  qa_step(
    "a clean directory still returns the full column set, zero rows",
    c("file", "kind", "id", "version", "severity", "code", "message"),
    names(clean)
  )
  qa_check("and genuinely zero rows", nrow(clean) == 0)

  # Every code fixture built for this file, in one pass: whatever severities
  # they produce between them, none may be a third value.
  code_dirs <- list.dirs(tmpl_fixture("c"), recursive = FALSE)
  all_severities <- unlist(lapply(code_dirs, function(d) validate_template(d)$severity))
  qa_step(
    "across every code fixture, only 'error' and 'warning' ever appear",
    character(0), setdiff(unique(all_severities), c("error", "warning"))
  )
})

# ---- REQ-TMPL-002: non-recursive scan ---------------------------------------

test_that("OQ-TMPL-002 | a template kept below the folder of its kind is reported, not silently dropped | REQ-TMPL-002", {
  # Fixture: templates/top.dta-template.yaml (id nest_top) and
  # templates/archive/n.dta-template.yaml (id nest_sub).
  dir <- tmpl_fixture("c", "template_in_subdir")
  result <- validate_template(dir)

  qa_step(
    "the template directly in templates/ is clean",
    0L, sum(basename(result$file) == "top.dta-template.yaml")
  )
  qa_step(
    "exactly one row is reported, for the nested file",
    "n.dta-template.yaml", basename(result$file)
  )
  qa_step(
    "it is reported template_in_subdirectory, at warning",
    "warning", tmpl_severity(result, "template_in_subdirectory")
  )
  qa_check(
    "naming the non-recursive scan as the reason",
    grepl("the template loader will not see it (the scan is non-recursive)", tmpl_message(result, "template_in_subdirectory"), fixed = TRUE)
  )
  qa_check(
    "and the folder to move it to",
    grepl("templates/", tmpl_message(result, "template_in_subdirectory"), fixed = TRUE)
  )

  # A reference into the nested file does not resolve: the scan does not see it.
  root <- qa_tempdir()
  dir.create(file.path(root, "templates", "archive"), recursive = TRUE)
  yaml::write_yaml(list(
    kind = "dta_creation_template", id = "nest_parent", version = "1.0", abstract = TRUE
  ), file.path(root, "templates", "archive", "parent.dta-template.yaml"))
  yaml::write_yaml(list(
    kind = "dta_creation_template", id = "nest_child", version = "1.0",
    abstract = TRUE, extends = "nest_parent@1.0"
  ), file.path(root, "templates", "child.dta-template.yaml"))
  nested_ref <- validate_template(root)
  qa_step(
    "a template extending the nested one finds no parent: the nested file takes no part in resolution",
    "extends_unresolved", nested_ref$code[nested_ref$code == "extends_unresolved"]
  )
})

# ---- REQ-TMPL-003: parse_failed ---------------------------------------------

test_that("OQ-TMPL-003 | YAML that will not parse is reported parse_failed | REQ-TMPL-003", {
  result <- validate_template(tmpl_fixture("c", "parse_failed"))
  qa_step("severity is error", "error", tmpl_severity(result, "parse_failed"))
  qa_check(
    "the file's own parser error is carried in the message",
    grepl("arser error", tmpl_message(result, "parse_failed"))
  )
})

# ---- REQ-TMPL-004: kind_unknown / id_missing / version_missing -------------

test_that("OQ-TMPL-004 | an unrecognised kind is reported kind_unknown, alone | REQ-TMPL-004", {
  result <- validate_template(tmpl_fixture("c", "kind_unknown"))
  qa_step("exactly one row", 1L, nrow(result))
  qa_step("severity is error, the file carrying a template suffix", "error", tmpl_severity(result, "kind_unknown"))
})

test_that("OQ-TMPL-005 | a missing id is reported id_missing, alone | REQ-TMPL-004", {
  result <- validate_template(tmpl_fixture("c", "id_missing"))
  qa_step("exactly one row", 1L, nrow(result))
  qa_step("severity is error, the file carrying a template suffix", "error", tmpl_severity(result, "id_missing"))
})

test_that("OQ-TMPL-006 | a missing version is reported version_missing, alone | REQ-TMPL-004", {
  result <- validate_template(tmpl_fixture("c", "version_missing"))
  qa_step("exactly one row", 1L, nrow(result))
  qa_step("severity is error, the file carrying a template suffix", "error", tmpl_severity(result, "version_missing"))
})

test_that("OQ-TMPL-187 | a header finding in a file named explicitly without a template suffix stays a warning, and strict does not stop on it | REQ-TMPL-004", {
  scratch <- file.path(qa_tempdir(), "scratch.yaml")
  writeLines(c("kind: not_a_real_kind", "id: foo", "version: \"1.0\""), scratch)
  qa_step("an unknown kind in it is a warning", "warning", tmpl_severity(validate_template(scratch), "kind_unknown"))

  writeLines(c("kind: dta_creation_template", "base: {metadata: {}}", "datasets: []"), scratch)
  result <- validate_template(scratch)
  qa_step("a missing id in it is a warning", "warning", tmpl_severity(result, "id_missing"))
  qa_step("a missing version in it is a warning", "warning", tmpl_severity(result, "version_missing"))

  writeLines(c("kind: not_a_real_kind", "id: foo", "version: \"1.0\""), scratch)
  qa_check(
    "validate_template(strict = TRUE) returns its rows instead of aborting",
    is.data.frame(validate_template(scratch, strict = TRUE))
  )
})

# ---- REQ-TMPL-005: version_unquoted (the important one) --------------------

test_that("OQ-TMPL-007 | an unquoted version is an error, because it silently loses precision | REQ-TMPL-005", {
  path <- tmpl_fixture("c", "version_unquoted", "templates", "v.dta-template.yaml")

  # Make the consequence concrete against the ACTUAL fixture file, not an
  # illustration: read it the naive way (no version-preserving handlers) and
  # show what a consumer trusting that value would get.
  naive_version <- yaml::read_yaml(path)$version
  qa_step(
    "read naively, the file's '1.10' silently becomes the double 1.1",
    1.1, naive_version,
    tolerance = 1e-9
  )
  qa_step(
    "and printed back for a human, that lost precision reads as \"1.1\", not \"1.10\"",
    "1.1", as.character(naive_version)
  )

  result <- validate_template(dirname(dirname(path)))
  qa_step(
    "validate_template() reports this as an error, not a warning",
    "error", tmpl_severity(result, "version_unquoted")
  )
  qa_check(
    "and the message states the 1.10 -> 1.1 risk by name",
    grepl("1.10 reads as 1.1", tmpl_message(result, "version_unquoted"), fixed = TRUE)
  )
})

test_that("OQ-TMPL-008 | a quoted but unparseable version is a warning, not the unquoted error | REQ-TMPL-006", {
  result <- validate_template(tmpl_fixture("c", "version_unparseable"))
  qa_step("exactly one row", 1L, nrow(result))
  qa_step("severity is warning", "warning", tmpl_severity(result, "version_unparseable"))
  qa_check(
    "version_unquoted is NOT also raised -- the version text was quoted as written",
    is.na(tmpl_severity(result, "version_unquoted"))
  )
})

# ---- REQ-TMPL-007: duplicate_id_version -------------------------------------

test_that("OQ-TMPL-009 | two files sharing kind+id+version are reported once, naming the earlier one | REQ-TMPL-007", {
  result <- validate_template(tmpl_fixture("c", "duplicate_id_version"))
  qa_step("exactly one row", 1L, nrow(result))
  qa_step(
    "reported against the file that sorts later",
    "two.dta-template.yaml", basename(result$file[[1]])
  )
  qa_check(
    "naming the earlier file as the one it duplicates",
    grepl("one.dta-template.yaml", result$message[[1]], fixed = TRUE)
  )
})

# ---- REQ-TMPL-008: no_templates ---------------------------------------------

test_that("OQ-TMPL-010 | a directory with no recognised template files is reported, not accepted silently | REQ-TMPL-008", {
  dir <- tmpl_fixture("c", "no_templates")
  qa_check("the directory is non-empty (a decoy file), yet still trips the check", length(list.files(dir)) > 0)
  result <- validate_template(dir)
  qa_step("exactly one row", 1L, nrow(result))
  qa_step("severity is error", "error", tmpl_severity(result, "no_templates"))
})

# ---- REQ-TMPL-009: strict = TRUE --------------------------------------------

test_that("OQ-TMPL-011 | strict = TRUE raises a condition summarising the errors | REQ-TMPL-009", {
  err <- tryCatch(
    validate_template(tmpl_fixture("c", "target_machine_owned"), strict = TRUE),
    error = function(e) e
  )
  qa_check("a condition is raised", inherits(err, "condition"))
  msg <- conditionMessage(err)
  qa_check("naming the count of errors", grepl("found 1 error", msg, fixed = TRUE))
  qa_check("and the offending code", grepl("target_machine_owned", msg, fixed = TRUE))
})

test_that("OQ-TMPL-012 | strict = TRUE does not abort when only warnings were found | REQ-TMPL-009", {
  outcome <- tryCatch(
    {
      validate_template(tmpl_fixture("c", "target_invalid"), strict = TRUE)
      "no condition"
    },
    error = function(e) "condition"
  )
  qa_step("a warnings-only result raises nothing", "no condition", outcome)
})

# ---- REQ-TMPL-010: kinds ------------------------------------------------------

test_that("OQ-TMPL-013 | kinds restricts which files get a report row | REQ-TMPL-010", {
  dir <- tmpl_fixture("ca", "kinds_filter")

  both <- validate_template(dir)
  qa_step("with no kinds filter, both files report", c("dta_creation_template", "dta_vocabulary"), sort(both$kind))

  voc_only <- validate_template(dir, kinds = "dta_vocabulary")
  qa_step("kinds = 'dta_vocabulary' reports only the vocabulary's own row", "dta_vocabulary", voc_only$kind[[1]])
  qa_step("exactly one row", 1L, nrow(voc_only))

  creation_only <- validate_template(dir, kinds = "dta_creation_template")
  qa_step("kinds = 'dta_creation_template' reports only the creation template's row", "dta_creation_template", creation_only$kind[[1]])
})

test_that("OQ-TMPL-014 | kinds also narrows the duplicate_id_version check | REQ-TMPL-010", {
  dir <- tmpl_fixture("ca", "kinds_duplicate_scope")

  default_run <- validate_template(dir)
  qa_step(
    "by default, the two same-id creation templates are flagged duplicates",
    "duplicate_id_version", default_run$code[[1]]
  )

  vocab_only <- validate_template(dir, kinds = "dta_vocabulary")
  qa_step(
    "excluding creation templates from the report also excludes them from the duplicate check",
    0L, nrow(vocab_only)
  )
})

test_that("OQ-TMPL-015 | an unrecognised kind in `kinds` raises a condition naming the known set | REQ-TMPL-010", {
  err <- tryCatch(
    validate_template(tmpl_fixture("ca", "kinds_filter"), kinds = "not_a_kind"),
    error = function(e) e
  )
  qa_check("a condition is raised", inherits(err, "condition"))
  msg <- conditionMessage(err)
  qa_check("naming the bad value", grepl("not_a_kind", msg, fixed = TRUE))
  qa_check("and every known kind", grepl("dta_vocabulary", msg, fixed = TRUE))
})

test_that("OQ-TMPL-016 | kinds has no effect when path names a single file | REQ-TMPL-010", {
  file <- tmpl_fixture("ca", "kinds_filter", "templates", "t.dta-template.yaml")
  result <- validate_template(file, kinds = "dta_vocabulary")
  qa_step(
    "the explicitly named creation-template file is still checked",
    "target_invalid", result$code[[1]]
  )
})

# ---- REQ-TMPL-011: independence from the private-template-source env vars --

test_that("OQ-TMPL-017 | validate_template() ignores the app's private-template-source variables | REQ-TMPL-011", {
  dir <- tmpl_fixture("ca", "kinds_filter")
  baseline <- validate_template(dir)

  under_env <- withr::with_envvar(
    c(
      DTATOOLS_TEMPLATE_SOURCES = "dir:/nonexistent/bogus/path",
      DTATOOLS_TEMPLATE_INCLUDE_BUILTIN = "0",
      DTATOOLS_TEMPLATE_REFRESH_SECONDS = "-1",
      DTATOOLS_TEMPLATE_CACHE_DIR = "/nonexistent/cache",
      DTATOOLS_TEMPLATE_GIT_TOKEN = "bogus",
      DTATOOLS_TEMPLATE_GIT_USER = "bogus",
      DTATOOLS_TEMPLATE_GIT_AUTH = "bearer"
    ),
    validate_template(dir)
  )

  qa_step(
    "the result is identical whether or not the app's source variables are set",
    baseline[, c("kind", "severity", "code")], under_env[, c("kind", "severity", "code")]
  )
})

# ---- REQ-TMPL-012: target_machine_owned / target_invalid -------------------

test_that("OQ-TMPL-018 | an option targeting a machine-owned metadata field is an error | REQ-TMPL-012", {
  result <- validate_template(tmpl_fixture("c", "target_machine_owned"))
  qa_step("exactly one row", 1L, nrow(result))
  qa_step("severity is error", "error", tmpl_severity(result, "target_machine_owned"))
  qa_check(
    "naming the machine-owned field",
    grepl("metadata.template", tmpl_message(result, "target_machine_owned"), fixed = TRUE)
  )
})

test_that("OQ-TMPL-154 | an option targeting the recorded DTAtools version is an error, because the application owns that field | REQ-TMPL-012", {
  result <- validate_template(tmpl_fixture("c", "target_machine_owned_stamp"))
  qa_step("exactly one row", 1L, nrow(result))
  qa_step("severity is error", "error", tmpl_severity(result, "target_machine_owned"))
  qa_check(
    "naming the machine-owned field",
    grepl("metadata.dtatools_version", tmpl_message(result, "target_machine_owned"), fixed = TRUE)
  )
})

test_that("OQ-TMPL-019 | an option targeting no known metadata field is a warning | REQ-TMPL-012", {
  result <- validate_template(tmpl_fixture("c", "target_invalid"))
  qa_step("exactly one row", 1L, nrow(result))
  qa_step("severity is warning", "warning", tmpl_severity(result, "target_invalid"))
})

test_that("OQ-TMPL-020 | a dataset-template option not rooted at 'dataset.' is target_invalid too | REQ-TMPL-012", {
  result <- validate_template(tmpl_fixture("c", "target_invalid_dataset"))
  qa_step("severity is warning", "warning", tmpl_severity(result, "target_invalid"))
  qa_check(
    "naming the wrong root",
    grepl("not rooted at 'dataset.'", tmpl_message(result, "target_invalid"), fixed = TRUE)
  )
})

# ---- REQ-TMPL-013: party_slot_invalid --------------------------------------

test_that("OQ-TMPL-021 | a party slot naming an unknown profile id is a warning | REQ-TMPL-013", {
  result <- validate_template(tmpl_fixture("c", "party_slot_invalid"))
  qa_step("exactly one row", 1L, nrow(result))
  qa_step("severity is warning", "warning", tmpl_severity(result, "party_slot_invalid"))
  qa_check(
    "naming the unknown id",
    grepl("nonexistent_profile", tmpl_message(result, "party_slot_invalid"), fixed = TRUE)
  )
})

test_that("OQ-TMPL-022 | a party slot with a malformed target is party_slot_invalid too | REQ-TMPL-013", {
  result <- validate_template(tmpl_fixture("c", "party_slot_invalid_shape"))
  qa_step("severity is warning", "warning", tmpl_severity(result, "party_slot_invalid"))
  qa_check(
    "naming the two legal targets",
    grepl("metadata.supplier", tmpl_message(result, "party_slot_invalid"), fixed = TRUE)
  )
})

# ---- REQ-TMPL-014: vocab_slot_invalid / vocab_slot_unresolved --------------

test_that("OQ-TMPL-023 | a malformed vocabulary slot is an error | REQ-TMPL-014", {
  result <- validate_template(tmpl_fixture("c", "vocab_slot_invalid"))
  qa_step("severity is error", "error", tmpl_severity(result, "vocab_slot_invalid"))
})

test_that("OQ-TMPL-024 | a vocabulary slot naming an unresolved vocabulary is a warning | REQ-TMPL-014", {
  result <- validate_template(tmpl_fixture("c", "vocab_slot_unresolved"))
  qa_step("severity is warning", "warning", tmpl_severity(result, "vocab_slot_unresolved"))
  qa_check(
    "naming the unresolved reference",
    grepl("nonexistent_vocab@1.0", tmpl_message(result, "vocab_slot_unresolved"), fixed = TRUE)
  )
})

# ---- REQ-TMPL-061: required party slots in the dry run ----------------------

# validate_template() over `dir`, with every R warning it raises collected
# rather than printed: REQ-TMPL-062 says there are none.
tmpl_validate_quietly <- function(dir) {
  warned <- character(0)
  result <- withCallingHandlers(
    validate_template(dir),
    warning = function(w) {
      warned <<- c(warned, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  list(result = result, warned = warned)
}

test_that("OQ-TMPL-141 | an inherited required party slot that a profile can fill builds in the dry run | REQ-TMPL-061", {
  # Fixture: abstract psr_parent with a required supplier slot, concrete
  # psr_child extending it, one supplier profile.
  result <- validate_template(tmpl_fixture("c", "party_slot_required"))
  qa_step("no instantiate_failed row is reported", 0L, sum(result$code == "instantiate_failed"))
})

test_that("OQ-TMPL-142 | a required party slot that no profile can fill is still instantiate_failed | REQ-TMPL-061", {
  # The same family with no parties/ folder at all.
  result <- validate_template(tmpl_fixture("c", "party_slot_unfillable"))
  qa_step("exactly one row", 1L, nrow(result))
  qa_step("severity is error", "error", tmpl_severity(result, "instantiate_failed"))
  qa_step("reported on the concrete child", "psu_child", result$id[[1]])
  qa_check("saying the slot is required", grepl("required", tmpl_message(result, "instantiate_failed"), fixed = TRUE))
})

# ---- REQ-TMPL-062: entries a child writes, in either form ------------------

test_that("OQ-TMPL-143 | a party slot modified in the verb form is checked, without an R warning | REQ-TMPL-062", {
  # psv_child: party_slots: {modify: [{id: supplier, profiles: [nonexistent_profile]}]}
  run <- tmpl_validate_quietly(tmpl_fixture("c", "party_slot_verb_form"))
  qa_step("no R warning is raised", character(0), run$warned)
  qa_step("exactly one row", 1L, nrow(run$result))
  qa_step("severity is warning", "warning", tmpl_severity(run$result, "party_slot_invalid"))
  qa_step("reported on the child that wrote it", "psv_child", run$result$id[[1]])
  qa_check(
    "naming the unknown id",
    grepl("nonexistent_profile", tmpl_message(run$result, "party_slot_invalid"), fixed = TRUE)
  )
})

test_that("OQ-TMPL-144 | entries that change one field of an inherited party or vocabulary slot are not findings | REQ-TMPL-062", {
  # spe_child, plain sequences: the supplier slot with only profiles:, the
  # vocabulary slot with only default:. Neither writes the target it inherits.
  run <- tmpl_validate_quietly(tmpl_fixture("c", "slot_partial_entries"))
  qa_step("no R warning is raised", character(0), run$warned)
  qa_step("no row is reported", 0L, nrow(run$result))
})

test_that("OQ-TMPL-145 | an option added in the verb form has its target checked | REQ-TMPL-062", {
  # tiv_child (abstract): options: {add: [{target: metadata.not_a_field}]}
  result <- validate_template(tmpl_fixture("c", "target_invalid_verb_form"))
  qa_step("exactly one row", 1L, nrow(result))
  qa_step("severity is warning", "warning", tmpl_severity(result, "target_invalid"))
  qa_check("naming the target", grepl("metadata.not_a_field", tmpl_message(result, "target_invalid"), fixed = TRUE))
})

test_that("OQ-TMPL-146 | with the parent unresolved, slots added in the verb form are checked and modify fragments are not | REQ-TMPL-062", {
  # svu1 (abstract) extends parent_elsewhere@latest, which is not in the
  # directory. add: [{id: second, profiles: [nonexistent_profile]}],
  # modify: [{id: supplier, profiles: [other_missing_profile]}].
  run <- tmpl_validate_quietly(tmpl_fixture("c", "slot_verb_form_unresolved"))
  qa_step("no R warning is raised", character(0), run$warned)
  qa_step("the unresolved parent is a warning", "warning", tmpl_severity(run$result, "extends_unresolved"))
  qa_step("the added slot is party_slot_invalid", "warning", tmpl_severity(run$result, "party_slot_invalid"))
  qa_check(
    "naming the added slot's unknown id",
    grepl("nonexistent_profile", tmpl_message(run$result, "party_slot_invalid"), fixed = TRUE)
  )
  qa_check(
    "and no row names the modify fragment's id",
    !any(grepl("other_missing_profile", run$result$message, fixed = TRUE))
  )
})

# ---- REQ-TMPL-015: dataset_template_unresolved / patch_incoherent ---------

test_that("OQ-TMPL-025 | an unresolved dataset-template reference is a warning | REQ-TMPL-015", {
  result <- validate_template(tmpl_fixture("c", "dataset_template_unresolved"))
  qa_step("exactly one row", 1L, nrow(result))
  qa_step("severity is warning", "warning", tmpl_severity(result, "dataset_template_unresolved"))
})

test_that("OQ-TMPL-026 | a patch naming a column the dataset template lacks is patch_incoherent | REQ-TMPL-015", {
  result <- validate_template(tmpl_fixture("c", "patch_incoherent"))
  qa_step("severity is warning", "warning", tmpl_severity(result, "patch_incoherent"))
  qa_check(
    "naming the unknown column",
    grepl("NOSUCHCOLUMN", tmpl_message(result, "patch_incoherent"), fixed = TRUE)
  )
})

# ---- REQ-TMPL-016: dataset_missing ------------------------------------------

test_that("OQ-TMPL-027 | a dataset template with no dataset body is an error | REQ-TMPL-016", {
  result <- validate_template(tmpl_fixture("c", "dataset_missing"))
  qa_step("exactly one row", 1L, nrow(result))
  qa_step("severity is error", "error", tmpl_severity(result, "dataset_missing"))

  hinted <- validate_template(tmpl_fixture("c", "dataset_missing_plural"))
  qa_check(
    "authoring the plural 'datasets:' by mistake earns a specific hint",
    grepl("Found 'datasets:' (plural) instead", tmpl_message(hinted, "dataset_missing"), fixed = TRUE)
  )
})

# ---- REQ-TMPL-017: values_and_values_from / values_from_pattern -----------

test_that("OQ-TMPL-028 | a column setting both values and values_from is a warning, the binding wins | REQ-TMPL-017", {
  result <- validate_template(tmpl_fixture("c", "values_and_values_from"))
  qa_step("exactly one row", 1L, nrow(result))
  qa_step("severity is warning", "warning", tmpl_severity(result, "values_and_values_from"))
})

test_that("OQ-TMPL-029 | combining values_from with pattern is an error, and short-circuits | REQ-TMPL-017", {
  result <- validate_template(tmpl_fixture("c", "values_from_pattern"))
  qa_step("exactly one row -- the unresolved vocabulary is never even reached", 1L, nrow(result))
  qa_step("severity is error", "error", tmpl_severity(result, "values_from_pattern"))
})

# ---- REQ-TMPL-018: values_from_invalid / _unresolved / _terms_invalid -----

test_that("OQ-TMPL-030 | a malformed values_from mapping is an error | REQ-TMPL-018", {
  result <- validate_template(tmpl_fixture("c", "values_from_invalid"))
  qa_step("severity is error", "error", tmpl_severity(result, "values_from_invalid"))
})

test_that("OQ-TMPL-031 | values_from naming an unresolved vocabulary is a warning | REQ-TMPL-018", {
  result <- validate_template(tmpl_fixture("c", "values_from_unresolved"))
  qa_step("severity is warning", "warning", tmpl_severity(result, "values_from_unresolved"))
})

test_that("OQ-TMPL-032 | include naming a code the vocabulary lacks is an error | REQ-TMPL-018", {
  result <- validate_template(tmpl_fixture("c", "values_terms_invalid"))
  qa_step("severity is error", "error", tmpl_severity(result, "values_from_terms_invalid"))
  qa_check(
    "naming the unknown code",
    grepl("NOPE", tmpl_message(result, "values_from_terms_invalid"), fixed = TRUE)
  )
})


# ---- REQ-TMPL-031: placement of template files -----------------------------
# Fixture contents and expected findings are specified independently of the
# engine: one clean abstract creation template per layout (layout/folder adds
# a dataset template, a party profile and a vocabulary, one per kind folder);
# mixed adds a copy of the template with an identical id and version at the
# root, to prove that file is excluded from resolution and the duplicate check.

# A copy of a fixture library in a fresh temporary directory, so a test can
# damage it without touching the committed fixture.
tmpl_copy_library <- function(from) {
  to <- qa_tempdir(parent.frame())
  file.copy(list.files(from, full.names = TRUE, all.files = TRUE, no.. = TRUE), to, recursive = TRUE)
  to
}

# Rewrite `version: "1.0"` to the unquoted `version: 1.10` in the given
# files: a defect validate_template() reports as version_unquoted for every
# file it actually reads, whatever that file's kind.
tmpl_unquote_versions <- function(files) {
  for (f in files) {
    writeLines(sub('version: "1.0"', "version: 1.10", readLines(f), fixed = TRUE), f)
  }
}

test_that("OQ-TMPL-062 | a library root with a folder per kind validates cleanly, and each kind is read from its own folder | REQ-TMPL-031", {
  root <- tmpl_fixture("lay", "folder")
  result <- validate_template(root)
  qa_step("the four-folder library has no findings", 0L, nrow(result))
  strict <- tryCatch(
    {
      validate_template(root, strict = TRUE)
      "no condition"
    },
    error = function(e) conditionMessage(e)
  )
  qa_step("strict validation accepts the repository root", "no condition", strict)

  # Proof that every folder is read, not merely that nothing was found: break
  # the version of the one file in each of templates/ (a creation template and
  # a dataset template), parties/ and vocabulary/, and each must be reported.
  copy <- tmpl_copy_library(root)
  files <- c(
    file.path(copy, "templates", "example.dta-template.yaml"),
    file.path(copy, "templates", "example_dataset.dta-dataset-template.yaml"),
    file.path(copy, "parties", "example.dta-party.yaml"),
    file.path(copy, "vocabulary", "example.dta-vocabulary.yaml")
  )
  tmpl_unquote_versions(files)
  damaged <- validate_template(copy)
  qa_step(
    "each of the four kinds is read from the folder of its kind",
    c("dta_creation_template", "dta_dataset_template", "dta_party_profile", "dta_vocabulary"),
    damaged$kind[match(files, damaged$file)]
  )
  qa_step("each of the four is reported version_unquoted", rep("version_unquoted", 4L), damaged$code[match(files, damaged$file)])
})

test_that("OQ-TMPL-063 | a template left in the root is an error and never a duplicate candidate, while the folders are still read | REQ-TMPL-031", {
  root <- tmpl_fixture("lay", "mixed")
  result <- validate_template(root)
  qa_step("exactly one finding, not a duplicate or nested warning", 1L, nrow(result))
  qa_step("the code identifies a misplaced file", "template_misplaced", result$code)
  qa_step("the severity fails CI", "error", result$severity)
  qa_step("the finding names the root file", file.path(root, "leftover.dta-template.yaml"), result$file)
  qa_step("the readable kind is retained", "dta_creation_template", result$kind)
  qa_step("the readable id is retained", "layout_example", result$id)
  qa_step("the readable version is retained", "1.0", result$version)
  qa_check(
    "the message names the folder the file belongs in and explains invisibility",
    grepl("templates/", result$message, fixed = TRUE) &&
      grepl("this file is invisible", result$message, fixed = TRUE)
  )
  qa_check(
    "and says that folder names are case-sensitive on the server",
    grepl("case-sensitive", result$message, fixed = TRUE)
  )
  err <- tryCatch(validate_template(root, strict = TRUE), error = function(e) e)
  qa_check("strict validation raises a package-authored condition", inherits(err, "rlang_error"))
  qa_check(
    "the condition names the misplaced-file code",
    grepl("template_misplaced", conditionMessage(err), fixed = TRUE)
  )

  # The valid template in templates/ is still read: damaged, it is reported.
  copy <- tmpl_copy_library(root)
  tmpl_unquote_versions(file.path(copy, "templates", "example.dta-template.yaml"))
  damaged <- validate_template(copy)
  qa_step(
    "a defect in the valid template is still found, beside the misplaced file",
    c("template_misplaced", "version_unquoted"), sort(damaged$code)
  )
})

test_that("OQ-TMPL-064 | templates kept directly in the root are no library: each is misplaced and nothing else is reported | REQ-TMPL-031", {
  root <- tmpl_fixture("lay", "root")
  result <- validate_template(root)
  qa_step("exactly one finding for the one root-level template", 1L, nrow(result))
  qa_step("it is template_misplaced", "template_misplaced", result$code)
  qa_step("at severity error", "error", result$severity)
  qa_step(
    "and no_templates is not reported on top: the misplaced row already explains the empty library",
    NA_character_, tmpl_severity(result, "no_templates")
  )
  err <- tryCatch(validate_template(root, strict = TRUE), error = function(e) e)
  qa_check("strict validation rejects the old layout", inherits(err, "rlang_error"))
})

test_that("OQ-TMPL-065 | kind folders holding nothing of their kind are no_templates, and a template in the root turns that into template_misplaced | REQ-TMPL-031", {
  root <- qa_tempdir()
  dir.create(file.path(root, "templates"))
  qa_step("an empty templates/ folder is no_templates", "no_templates", validate_template(root)$code)
  writeLines("Supporting notes, not a template.", file.path(root, "templates", "notes.txt"))
  qa_step("a folder holding only notes is still no_templates", "no_templates", validate_template(root)$code)
  file.copy(
    file.path(tmpl_fixture("lay", "root"), "example.dta-template.yaml"),
    file.path(root, "example.dta-template.yaml")
  )
  qa_step(
    "a template in the root does not make the library non-empty: it is misplaced",
    "template_misplaced", validate_template(root)$code
  )
})

# ---- REQ-TMPL-033: dataset_id_missing / dataset_field_invalid --------------

test_that("OQ-TMPL-068 | a dataset with no id, or a list for a field, is reported, the pre-id shape included | REQ-TMPL-033", {
  tpl <- validate_template(tmpl_fixture("c", "dataset_id_missing"))
  qa_step("dataset template without id: exactly one row", 1L, nrow(tpl))
  qa_step("dataset template without id: severity is error", "error", tmpl_severity(tpl, "dataset_id_missing"))

  inline <- validate_template(tmpl_fixture("c", "dataset_id_missing_inline"))
  qa_step("inline dataset without id, abstract template: severity is error", "error", tmpl_severity(inline, "dataset_id_missing"))

  field <- validate_template(tmpl_fixture("c", "dataset_field_invalid"))
  qa_step("a list for name: severity is error", "error", tmpl_severity(field, "dataset_field_invalid"))
  qa_check("a list for name: the message names 'name'", grepl("'name'", tmpl_message(field, "dataset_field_invalid"), fixed = TRUE))

  field_legacy <- validate_template(tmpl_fixture("c", "dataset_field_legacy"))
  qa_check(
    "a list for a pre-id name: the message names 'name', the key as written",
    grepl("'name'", tmpl_message(field_legacy, "dataset_field_invalid"), fixed = TRUE)
  )

  legacy <- validate_template(tmpl_fixture("c", "dataset_legacy_shape"))
  qa_step("pre-id shape (name: with no id:): dataset_id_missing is an error", "error", tmpl_severity(legacy, "dataset_id_missing"))
  qa_step("pre-id shape: its scalar fields are not dataset_field_invalid", NA_character_, tmpl_severity(legacy, "dataset_field_invalid"))

  verbs <- validate_template(tmpl_fixture("c", "dataset_verb_form"))
  qa_step("verb-form datasets: with ids under add:/modify:: no row is reported", 0L, nrow(verbs))

  verb_add <- validate_template(tmpl_fixture("c", "dataset_id_no_verb_add"))
  qa_step("verb-form add: entry without id: exactly one dataset_id_missing row", 1L, sum(verb_add$code == "dataset_id_missing"))
  qa_step("verb-form add: entry without id: severity is error", "error", tmpl_severity(verb_add, "dataset_id_missing"))
})

# ---- REQ-TMPL-034: column_spec_invalid ---------------------------------------

test_that("OQ-TMPL-069 | a dataset template column that cannot be built is reported, alone and by name | REQ-TMPL-034", {
  # C1 declares length 3 and the example ABCD; C2 is the same with ABC. The
  # first contradicts itself, the second does not.
  result <- validate_template(tmpl_fixture("c", "column_spec_invalid"))
  qa_step("exactly one row is reported", "column_spec_invalid", result$code)
  qa_step("at severity error", "error", tmpl_severity(result, "column_spec_invalid"))
  qa_step(
    "naming the column that cannot be built and not the one that can",
    c(c1 = TRUE, c2 = FALSE),
    c(
      c1 = grepl("column 'C1'", tmpl_message(result, "column_spec_invalid"), fixed = TRUE),
      c2 = grepl("C2", tmpl_message(result, "column_spec_invalid"), fixed = TRUE)
    )
  )

  # The control: a dataset template whose columns all build is not reported.
  qa_step("a dataset template with buildable columns is not reported", 0L, nrow(validate_template(tmpl_fixture("base"))))

  err <- tryCatch(validate_template(tmpl_fixture("c", "column_spec_invalid"), strict = TRUE), error = function(e) e)
  qa_check("under strict = TRUE the finding aborts with the package's own error", inherits(err, "rlang_error"))
  qa_check(
    "and the abort names the code and the error count",
    is.character(tryCatch(conditionMessage(err), error = function(e) NULL)) &&
      grepl("Template validation found 1 error", conditionMessage(err), fixed = TRUE) &&
      grepl("[column_spec_invalid]", conditionMessage(err), fixed = TRUE)
  )
})

test_that("OQ-TMPL-070 | an inline column that cannot be built is an instantiate_failed, not a column_spec_invalid | REQ-TMPL-034", {
  result <- validate_template(tmpl_fixture("c", "column_spec_invalid_inline"))
  qa_step("the build failure is the one row reported", "instantiate_failed", result$code)
  qa_step("at severity error", "error", tmpl_severity(result, "instantiate_failed"))
  qa_step("and the dataset-template code is absent", NA_character_, tmpl_severity(result, "column_spec_invalid"))
})

# ---- REQ-TMPL-035: the linter's findings become template rows ---------------

test_that("OQ-TMPL-071 | a dataset template's rules are checked against its columns, under the linter's codes | REQ-TMPL-035", {
  # lint_a: rule r1 names C2, but only C1 is declared.
  # lint_b: a col_range on C1, a Char column.
  # lint_c: a rule, but no column at all, so there is nothing to check it against.
  result <- validate_template(tmpl_fixture("c", "lint_rules"))
  by_file <- function(prefix) result[startsWith(basename(result$file), prefix), , drop = FALSE]

  qa_step("one row per template, three in all", 3L, nrow(result))
  qa_step("an undeclared column is rule_column_undeclared", "rule_column_undeclared", by_file("a.")$code)
  qa_step("at severity error", "error", by_file("a.")$severity)
  qa_check("naming the rule and the column", grepl("r1", by_file("a.")$message, fixed = TRUE) && grepl("C2", by_file("a.")$message, fixed = TRUE))
  qa_step("a range on a text column is rule_range_non_numeric", "rule_range_non_numeric", by_file("b.")$code)
  qa_step("at severity error", "error", by_file("b.")$severity)
  qa_step("rules without any column are rules_without_columns", "rules_without_columns", by_file("c.")$code)
  qa_step("at severity warning", "warning", by_file("c.")$severity)

  only_warning <- tryCatch(
    validate_template(file.path(tmpl_fixture("c", "lint_rules"), "templates", "c.dta-dataset-template.yaml"), strict = TRUE),
    error = function(e) e
  )
  qa_check("strict = TRUE does not abort on a warning alone", is.data.frame(only_warning))
  aborted <- tryCatch(
    validate_template(file.path(tmpl_fixture("c", "lint_rules"), "templates", "a.dta-dataset-template.yaml"), strict = TRUE),
    error = function(e) e
  )
  qa_check("but aborts on the error", inherits(aborted, "error"))
})

test_that("OQ-TMPL-072 | a creation template whose instance breaks the invariant is instantiate_failed alone | REQ-TMPL-035", {
  # The only dataset has column C1 and a rule on NOPE, which the collection
  # refuses to build.
  result <- validate_template(tmpl_fixture("c", "lint_instance_invalid"))
  qa_step("the build failure is the one row reported", "instantiate_failed", result$code)
  qa_step("at severity error", "error", result$severity)
  qa_step(
    "and the linter's code is not reported on top of it",
    0L, sum(result$code == "rule_column_undeclared")
  )
})

# ---- REQ-TMPL-036: prior_versions_invalid ----------------------------------

test_that("OQ-TMPL-073 | a malformed prior_versions entry is prior_versions_invalid, a good one is not | REQ-TMPL-036", {
  # Entry 1 (4.0) is well formed; entry 2 (3.0) has no changes; entry 3 (5.0)
  # is not older than the file's own version 5.0.
  result <- validate_template(tmpl_fixture("c", "prior_versions_invalid"))
  rows <- result[result$code == "prior_versions_invalid", , drop = FALSE]
  qa_step("one row per malformed entry", 2L, nrow(rows))
  qa_step("at severity error", "error", unique(rows$severity))
  qa_check("the entry without changes is named", any(grepl("entry 2 (3.0)", rows$message, fixed = TRUE)))
  qa_check("the entry not older than 5.0 is named", any(grepl("entry 3 (5.0)", rows$message, fixed = TRUE)))
  qa_check("the well-formed entry is not reported", !any(grepl("(4.0)", rows$message, fixed = TRUE)))
})

# ---- REQ-TMPL-037: app configuration (dta-app.yaml) -------------------------

test_that("OQ-TMPL-074 | a valid app configuration adds no rows, and is not read as a template | REQ-TMPL-037", {
  result <- validate_template(tmpl_fixture("appconfig", "valid"))
  qa_step("no issue is reported for a valid dta-app.yaml", 0L, nrow(result))
})

test_that("OQ-TMPL-075 | a colour that could break out of the stylesheet is app_config_invalid | REQ-TMPL-037", {
  result <- validate_template(tmpl_fixture("appconfig", "invalid"))
  rows <- result[result$code == "app_config_invalid", , drop = FALSE]
  qa_step("exactly one rejected value", 1L, nrow(rows))
  qa_step("at severity error", "error", rows$severity)
  qa_check("naming the key", grepl("colors.primary", rows$message, fixed = TRUE))
  qa_step(
    "and nothing else is reported",
    character(0), setdiff(result$code, "app_config_invalid")
  )
})

test_that("OQ-TMPL-076 | an unknown app configuration key is a warning, not an error | REQ-TMPL-037", {
  result <- validate_template(tmpl_fixture("appconfig", "unknown_key"))
  qa_step("severity", "warning", tmpl_severity(result, "app_config_unknown_key"))
  qa_check("naming the misspelled section", grepl("colours", tmpl_message(result, "app_config_unknown_key"), fixed = TRUE))
  qa_step(
    "strict validation does not abort on it", "no condition",
    tryCatch(
      {
        validate_template(tmpl_fixture("appconfig", "unknown_key"), strict = TRUE)
        "no condition"
      },
      error = function(e) "aborted"
    )
  )
})

test_that("OQ-TMPL-077 | a dta-app.yaml kept in templates/ instead of the library root is app_config_misplaced | REQ-TMPL-037", {
  result <- validate_template(tmpl_fixture("appconfig", "outside"))
  rows <- result[result$code == "app_config_misplaced", , drop = FALSE]
  qa_step("exactly one misplaced configuration file", 1L, nrow(rows))
  qa_step("severity", "error", rows$severity)
  qa_step(
    "the finding names the file in templates/",
    file.path(tmpl_fixture("appconfig", "outside"), "templates", "dta-app.yaml"), rows$file
  )
  qa_step(
    "and the library's one template is clean",
    character(0), setdiff(result$code, "app_config_misplaced")
  )
})

test_that("OQ-TMPL-078 | an invalid document name or abbreviation in dta-app.yaml is app_config_invalid naming its key | REQ-TMPL-037", {
  lib <- file.path(qa_tempdir(), "doclib")
  dir.create(file.path(lib, "templates"), recursive = TRUE)
  file.copy(tmpl_fixture("appconfig", "invalid", "templates", "t.dta-template.yaml"), file.path(lib, "templates"))
  writeLines(c(
    "kind: dta_app_config",
    "document:",
    "  name: [A, B, C, D]",
    "  abbreviation: ABCDEFGHIJKLM",
    "features:",
    "  raw_yaml_editable: maybe"
  ), file.path(lib, "dta-app.yaml"))
  result <- validate_template(lib)
  rows <- result[result$code == "app_config_invalid", , drop = FALSE]
  qa_step("one row per rejected value", 3L, nrow(rows))
  qa_step("at severity error", "error", unique(rows$severity))
  qa_check("naming features.raw_yaml_editable", any(grepl("features.raw_yaml_editable", rows$message, fixed = TRUE)))
  qa_check("naming document.name", any(grepl("document.name", rows$message, fixed = TRUE)))
  qa_check("naming document.abbreviation", any(grepl("document.abbreviation", rows$message, fixed = TRUE)))

  ok <- file.path(qa_tempdir(), "doclib_ok")
  dir.create(file.path(ok, "templates"), recursive = TRUE)
  file.copy(tmpl_fixture("appconfig", "invalid", "templates", "t.dta-template.yaml"), file.path(ok, "templates"))
  writeLines(c(
    "kind: dta_app_config",
    "document:",
    "  name: [Data Transfer Agreement, Data Transmission Specification]",
    "  abbreviation: [DTA, DTS]"
  ), file.path(ok, "dta-app.yaml"))
  qa_step("a valid pair of lists adds no rows", 0L, nrow(validate_template(ok)))
})

test_that("OQ-TMPL-115 | an invalid header_tag label or colour in dta-app.yaml is app_config_invalid naming its key | REQ-TMPL-037", {
  lib <- file.path(qa_tempdir(), "taglib")
  dir.create(file.path(lib, "templates"), recursive = TRUE)
  file.copy(tmpl_fixture("appconfig", "invalid", "templates", "t.dta-template.yaml"), file.path(lib, "templates"))
  writeLines(c(
    "kind: dta_app_config",
    "header_tag:",
    paste0("  label: ", strrep("G", 33L)), # one over the 32-character limit
    "  color: red"
  ), file.path(lib, "dta-app.yaml"))
  result <- validate_template(lib)
  rows <- result[result$code == "app_config_invalid", , drop = FALSE]
  qa_step("one row per rejected value", 2L, nrow(rows))
  qa_step("at severity error", "error", unique(rows$severity))
  qa_check("naming header_tag.label", any(grepl("header_tag.label", rows$message, fixed = TRUE)))
  qa_check("naming header_tag.color", any(grepl("header_tag.color", rows$message, fixed = TRUE)))

  ok <- file.path(qa_tempdir(), "taglib_ok")
  dir.create(file.path(ok, "templates"), recursive = TRUE)
  file.copy(tmpl_fixture("appconfig", "invalid", "templates", "t.dta-template.yaml"), file.path(ok, "templates"))
  writeLines(c(
    "kind: dta_app_config",
    "header_tag:",
    paste0("  label: ", strrep("G", 32L)), # exactly at the limit
    '  color: "#C0392B"'
  ), file.path(ok, "dta-app.yaml"))
  qa_step("a label of exactly 32 characters and a hex colour add no rows", 0L, nrow(validate_template(ok)))
})

# ---- REQ-TMPL-031 / REQ-TMPL-037 / REQ-TMPL-042: the layout codes ----------

test_that("OQ-TMPL-100 | a template in the wrong folder is template_misplaced and invisible, a single file is not placed | REQ-TMPL-031", {
  # Fixture: templates/ok.dta-template.yaml (id misplaced_ok, in its folder),
  # templates/stray.dta-party.yaml (a party profile in templates/) and
  # stray_root.dta-vocabulary.yaml (a vocabulary directly in the root).
  root <- tmpl_fixture("c", "template_misplaced")
  result <- validate_template(root)

  qa_step(
    "one row per misplaced file, and none for the file in its own folder",
    c("stray.dta-party.yaml", "stray_root.dta-vocabulary.yaml"), sort(basename(result$file))
  )
  qa_step("both are template_misplaced", c("template_misplaced", "template_misplaced"), result$code)
  qa_step("both at severity error", c("error", "error"), result$severity)
  rows <- result[order(basename(result$file)), , drop = FALSE]
  qa_step(
    "the readable kind of each file is retained",
    c("dta_party_profile", "dta_vocabulary"), rows$kind
  )
  qa_step("and its readable id", c("stray_party", "stray_terms"), rows$id)
  qa_check(
    "the party profile's message names parties/, the folder it belongs in",
    grepl("parties/", rows$message[[1]], fixed = TRUE)
  )
  qa_check(
    "the vocabulary's message names vocabulary/",
    grepl("vocabulary/", rows$message[[2]], fixed = TRUE)
  )
  qa_step(
    "no_templates is not reported: the file in templates/ is a template, and the misplaced rows explain the rest",
    NA_character_, tmpl_severity(result, "no_templates")
  )
  err <- tryCatch(validate_template(root, strict = TRUE), error = function(e) e)
  qa_check(
    "strict validation rejects the library and names the code",
    inherits(err, "rlang_error") && grepl("template_misplaced", conditionMessage(err), fixed = TRUE)
  )

  # A single file is checked in isolation: it is not placed, whatever folder
  # it sits in.
  single <- validate_template(file.path(root, "templates", "stray.dta-party.yaml"))
  qa_step("a misplaced file given by itself adds no placement row", 0L, nrow(single))

  # Invisible means invisible to resolution too: a creation template in the
  # root cannot be the parent another template extends.
  lib <- qa_tempdir()
  dir.create(file.path(lib, "templates"))
  yaml::write_yaml(list(
    kind = "dta_creation_template", id = "root_parent", version = "1.0", abstract = TRUE
  ), file.path(lib, "root_parent.dta-template.yaml"))
  yaml::write_yaml(list(
    kind = "dta_creation_template", id = "folder_child", version = "1.0",
    abstract = TRUE, extends = "root_parent@1.0"
  ), file.path(lib, "templates", "folder_child.dta-template.yaml"))
  hidden <- validate_template(lib)
  qa_step(
    "a template extending one that sits in the root finds no parent",
    c("extends_unresolved", "template_misplaced"), sort(hidden$code)
  )
})

test_that("OQ-TMPL-101 | a kind folder given instead of the library root is one library_subfolder_given error | REQ-TMPL-031", {
  # Fixture: codes/library_subfolder_given/templates/t.dta-template.yaml. The
  # directory handed over is the templates/ folder itself.
  lib_root <- tmpl_fixture("c", "library_subfolder_given")
  folder <- file.path(lib_root, "templates")
  result <- validate_template(folder)
  qa_step("exactly one row, not one per file", 1L, nrow(result))
  qa_step("it is library_subfolder_given", "library_subfolder_given", result$code)
  qa_step("at severity error", "error", result$severity)
  qa_check(
    "the message says to validate the parent directory",
    grepl("Validate its parent directory instead", result$message, fixed = TRUE)
  )
  qa_check(
    "and advises a flat library to move its files into the kind sub-folders, noting that folder names are case-sensitive",
    grepl("flat library", result$message, fixed = TRUE) &&
      grepl("Reorganising an older repository", result$message, fixed = TRUE) &&
      grepl("case-sensitive", result$message, fixed = TRUE)
  )
  err <- tryCatch(validate_template(folder, strict = TRUE), error = function(e) e)
  qa_check(
    "strict validation rejects it and names the code",
    inherits(err, "rlang_error") && grepl("library_subfolder_given", conditionMessage(err), fixed = TRUE)
  )
  qa_step("the parent directory of the same folder is a clean library", 0L, nrow(validate_template(lib_root)))

  # The same mistake with parties/ and vocabulary/.
  copy <- qa_tempdir()
  dir.create(file.path(copy, "parties"))
  file.copy(
    file.path(tmpl_fixture("lay", "folder"), "parties", "example.dta-party.yaml"),
    file.path(copy, "parties")
  )
  dir.create(file.path(copy, "vocabulary"))
  file.copy(
    file.path(tmpl_fixture("lay", "folder"), "vocabulary", "example.dta-vocabulary.yaml"),
    file.path(copy, "vocabulary")
  )
  qa_step(
    "parties/ given by itself is the same error",
    "library_subfolder_given", validate_template(file.path(copy, "parties"))$code
  )
  qa_step(
    "so is vocabulary/",
    "library_subfolder_given", validate_template(file.path(copy, "vocabulary"))$code
  )
})

test_that("OQ-TMPL-102 | a dta-app.yaml outside the root is app_config_misplaced and unread; both spellings in the root are app_config_duplicate | REQ-TMPL-037", {
  # Fixture: dta-app.yaml in templates/ holding a bad colour, dta-app.yml in
  # parties/ holding nothing but its kind line, and one creation template.
  root <- tmpl_fixture("c", "app_config_misplaced")
  result <- validate_template(root)
  rows <- result[result$code == "app_config_misplaced", , drop = FALSE]
  qa_step(
    "both files are reported, one row each, whichever folder and spelling",
    c(file.path(root, "parties", "dta-app.yml"), file.path(root, "templates", "dta-app.yaml")),
    sort(rows$file)
  )
  qa_step("at severity error", c("error", "error"), rows$severity)
  qa_step(
    "the bad colour in the misplaced file is not parsed: no app_config_invalid",
    0L, sum(result$code == "app_config_invalid")
  )

  # Both spellings directly in the root.
  lib <- qa_tempdir()
  dir.create(file.path(lib, "templates"))
  file.copy(
    file.path(tmpl_fixture("lay", "folder"), "templates", "example.dta-template.yaml"),
    file.path(lib, "templates")
  )
  writeLines("kind: dta_app_config", file.path(lib, "dta-app.yaml"))
  writeLines("kind: dta_app_config", file.path(lib, "dta-app.yml"))
  dup <- validate_template(lib)
  qa_step(
    "each of the two spellings in the root is reported",
    c(file.path(lib, "dta-app.yaml"), file.path(lib, "dta-app.yml")),
    sort(dup$file[dup$code == "app_config_duplicate"])
  )
  qa_step("at severity error", "error", unique(dup$severity[dup$code == "app_config_duplicate"]))
  qa_step("and nothing else is reported", character(0), setdiff(dup$code, "app_config_duplicate"))
})

test_that("OQ-TMPL-103 | a file in export-templates/ that is not a .docx is an export_template_invalid warning, clutter files are not | REQ-TMPL-042", {
  # Fixture export-templates/: notes.txt, legacy.doc, README.md. The ".keep"
  # dotfile is added here, not committed: R CMD check flags hidden files
  # inside the package.
  root <- qa_tempdir()
  file.copy(
    list.files(tmpl_fixture("c", "export_template_invalid"), full.names = TRUE),
    root,
    recursive = TRUE
  )
  writeLines("", file.path(root, "export-templates", ".keep"))
  result <- validate_template(root)
  qa_step(
    "exactly the two files the app would ignore are reported",
    c("legacy.doc", "notes.txt"), sort(basename(result$file))
  )
  qa_step("as export_template_invalid", c("export_template_invalid", "export_template_invalid"), result$code)
  qa_step("at severity warning", c("warning", "warning"), result$severity)
  qa_step("with the export-template kind", c("dta_export_template", "dta_export_template"), result$kind)
  qa_step(
    "strict validation does not abort on warnings alone", "no condition",
    tryCatch(
      {
        validate_template(root, strict = TRUE)
        "no condition"
      },
      error = function(e) "aborted"
    )
  )
  qa_step(
    "the check runs whatever kinds says",
    2L, nrow(validate_template(root, kinds = "dta_vocabulary"))
  )

  # Names that are never reported: .docx files (also in capitals), Word's
  # "~$" lock files, a dotfile, files named README (.md, .txt), and a sub-folder.
  copy <- qa_tempdir()
  file.copy(list.files(root, full.names = TRUE, all.files = TRUE, no.. = TRUE), copy, recursive = TRUE)
  folder <- file.path(copy, "export-templates")
  file.remove(file.path(folder, c("notes.txt", "legacy.doc")))
  # Real Word files with a marker: a .docx without one is its own finding
  # (export_template_no_placeholders, OQ-TMPL-106).
  tmpl_docx(file.path(folder, "good.docx"))
  tmpl_docx(file.path(folder, "CAPITALS.DOCX"))
  writeLines("x", file.path(folder, "~$good.tmp"))
  dir.create(file.path(folder, "sub"))
  writeLines("x", file.path(folder, "readme.TXT"))
  writeLines("x", file.path(folder, "sub", "inner.txt"))
  qa_step("none of those is reported", 0L, nrow(validate_template(copy)))
  writeLines("x", file.path(folder, "README_old.pdf"))
  qa_step(
    "but a file that merely begins with README is",
    "README_old.pdf", basename(validate_template(copy)$file)
  )
  file.remove(file.path(folder, "README_old.pdf"))
  qa_check(
    "the base fixture library has no export-templates/ folder",
    !dir.exists(file.path(tmpl_fixture("base"), "export-templates"))
  )
  qa_step("and a library without that folder adds no row", 0L, nrow(validate_template(tmpl_fixture("base"))))
})

# ---- REQ-TMPL-045: findings the app answers by skipping the file --------------

test_that("OQ-TMPL-104 | a file whose name says one kind and whose content declares another is kind_suffix_mismatch, an error | REQ-TMPL-045", {
  root <- qa_tempdir()
  tmpl_put(root, "templates/mismatch.dta-template.yaml", tmpl_party_text("mismatch"))
  result <- validate_template(root)
  hit <- result[result$code == "kind_suffix_mismatch", ]
  qa_step("exactly one kind_suffix_mismatch row", 1L, nrow(hit))
  qa_step("at severity error", "error", hit$severity)
  qa_step("on the file with the wrong suffix", "mismatch.dta-template.yaml", basename(hit$file))
  qa_step("recording the kind the file declares", "dta_party_profile", hit$kind)
  qa_step(
    "strict validation aborts with an error condition", "aborted",
    tryCatch(
      {
        validate_template(root, strict = TRUE)
        "no condition"
      },
      error = function(e) "aborted"
    )
  )

  # Positive control: the same content under its own suffix, in its own folder.
  right <- qa_tempdir()
  tmpl_put(right, "parties/mismatch.dta-party.yaml", tmpl_party_text("mismatch"))
  qa_step(
    "the same content under the party suffix has no kind_suffix_mismatch row",
    0L, sum(validate_template(right)$code == "kind_suffix_mismatch")
  )

  # A declared kind that is not a known kind stays kind_unknown only.
  unknown <- qa_tempdir()
  tmpl_put(unknown, "templates/odd.dta-template.yaml", tmpl_party_text("odd", kind = "dta_nonsense"))
  odd <- validate_template(unknown)
  qa_step("an unknown declared kind adds no kind_suffix_mismatch row", 0L, sum(odd$code == "kind_suffix_mismatch"))
  qa_step("and is reported as kind_unknown", 1L, sum(odd$code == "kind_unknown"))
})

test_that("OQ-TMPL-105 | a party profile the reader rejects is party_profile_invalid naming the reason; a valid one beside it is not | REQ-TMPL-045", {
  root <- qa_tempdir()
  tmpl_put(root, "parties/vendor_co.dta-party.yaml", tmpl_party_text("vendor_co", role = "vendor"))
  tmpl_put(root, "parties/good_co.dta-party.yaml", tmpl_party_text("good_co"))
  result <- validate_template(root)
  hit <- result[result$code == "party_profile_invalid", ]
  qa_step("exactly one party_profile_invalid row", 1L, nrow(hit))
  qa_step("at severity error", "error", hit$severity)
  qa_step("on the profile with the unknown role", "vendor_co.dta-party.yaml", basename(hit$file))
  qa_check("whose message names the rejected value", grepl("vendor", hit$message, fixed = TRUE))
  qa_step(
    "the valid profile beside it has no row of any code",
    0L, sum(basename(result$file) == "good_co.dta-party.yaml")
  )

  # The row is added to, not instead of, the missing-field findings.
  bare <- qa_tempdir()
  tmpl_put(bare, "parties/bare.dta-party.yaml", c("kind: dta_party_profile", "role: vendor"))
  codes <- validate_template(bare)$code
  qa_check("a rejected profile without id and version also reports id_missing", "id_missing" %in% codes)
  qa_check("and version_missing", "version_missing" %in% codes)
  qa_check("and party_profile_invalid", "party_profile_invalid" %in% codes)
})

test_that("OQ-TMPL-106 | a .docx in export-templates/ without a {PLACEHOLDER} marker, or not a Word document, is export_template_no_placeholders, a warning | REQ-TMPL-045", {
  root <- qa_tempdir()
  # A valid party profile, so that no_templates does not fire on a folder with
  # nothing but Word files.
  tmpl_put(root, "parties/ok_co.dta-party.yaml", tmpl_party_text("ok_co"))
  folder <- file.path(root, "export-templates")
  dir.create(folder)
  tmpl_docx(file.path(folder, "no_markers.docx"), "Prose without any marker.")
  writeLines("not a zip archive", file.path(folder, "corrupt.docx"))
  tmpl_docx(file.path(folder, "fill_in.docx"))
  writeLines("x", file.path(folder, "~$lock.docx"))

  result <- validate_template(root)
  hit <- result[result$code == "export_template_no_placeholders", ]
  qa_step(
    "the Word file without a marker and the unreadable one are reported",
    c("corrupt.docx", "no_markers.docx"), sort(basename(hit$file))
  )
  qa_step("each at severity warning", c("warning", "warning"), hit$severity)
  qa_step("the fill-in template and the lock file are not reported, so these are the only rows", 2L, nrow(result))
  qa_step(
    "strict validation does not abort on warnings alone", "no condition",
    tryCatch(
      {
        validate_template(root, strict = TRUE)
        "no condition"
      },
      error = function(e) "aborted"
    )
  )

  # The app offers a file dta-app.yaml lists whatever it contains, so listing
  # the marker-less file removes its row and leaves the unreadable one.
  writeLines(
    c("exports:", "  word_templates:", "    - file: export-templates/no_markers.docx"),
    file.path(root, "dta-app.yaml")
  )
  listed <- validate_template(root)
  qa_step(
    "a marker-less file that dta-app.yaml lists is no longer reported",
    "corrupt.docx",
    basename(listed$file[listed$code == "export_template_no_placeholders"])
  )
})

# ---- REQ-TMPL-057: a template dataset that declares no files ------------------

# A dataset template whose body carries `files_lines`, or no file declaration.
tmpl_files_dataset_text <- function(files_lines = character(0), id = "no_files_ds") {
  c(
    "kind: dta_dataset_template",
    sprintf("id: %s", id),
    'version: "1.0"',
    "dataset:",
    "  id: obs",
    "  type: tabular",
    files_lines,
    "  columns:",
    "    - {id: C1, type: SAS Char}"
  )
}

# A creation template whose `datasets:` section is `dataset_lines`.
tmpl_files_creation_text <- function(dataset_lines, id = "files_tpl", extra = character(0)) {
  c(
    "kind: dta_creation_template",
    sprintf("id: %s", id),
    'version: "1.0"',
    extra,
    "base:",
    "  metadata:",
    "    title: Files Template",
    dataset_lines
  )
}

test_that("OQ-TMPL-132 | a dataset template that declares no files is dataset_no_files, a warning naming the dataset; one that declares files is not | REQ-TMPL-057", {
  root <- qa_tempdir()
  tmpl_put(root, "templates/no_files_ds.dta-dataset-template.yaml", tmpl_files_dataset_text())
  result <- validate_template(root)
  hit <- result[result$code == "dataset_no_files", ]
  qa_step("exactly one dataset_no_files row", 1L, nrow(hit))
  qa_step("and no other row", 1L, nrow(result))
  qa_step("at severity warning", "warning", hit$severity)
  qa_step("on the dataset template file", "no_files_ds.dta-dataset-template.yaml", basename(hit$file))
  qa_check("whose message names the dataset id", grepl("'obs'", hit$message, fixed = TRUE))
  qa_step(
    "strict validation does not abort on a warning", "no condition",
    tryCatch(
      {
        validate_template(root, strict = TRUE)
        "no condition"
      },
      error = function(e) "aborted"
    )
  )

  empty <- qa_tempdir()
  tmpl_put(empty, "templates/no_files_ds.dta-dataset-template.yaml", tmpl_files_dataset_text("  files: []"))
  qa_step(
    "an empty files list is reported the same way", 1L,
    sum(validate_template(empty)$code == "dataset_no_files")
  )

  odd <- qa_tempdir()
  tmpl_put(odd, "templates/odd_id.dta-dataset-template.yaml", c(
    "kind: dta_dataset_template", "id: odd_id", 'version: "1.0"',
    "dataset:", "  id: []", "  type: tabular",
    "  columns:", "    - {id: C1, type: SAS Char}"
  ))
  odd_result <- validate_template(odd)
  qa_check(
    "a body whose id is not usable text still gets the findings it always did",
    "dataset_field_invalid" %in% odd_result$code
  )
  qa_check(
    "and the no-files warning names the template instead of the dataset",
    grepl("'odd_id'", odd_result$message[odd_result$code == "dataset_no_files"], fixed = TRUE)
  )

  shapes <- list(
    mapping = "  files: {filename: one.tsv, type: tsv}",
    sequence = c("  files:", "    - {filename: one.tsv, type: tsv}", "    - {filename: two.tsv, type: tsv}")
  )
  for (shape in names(shapes)) {
    declared <- qa_tempdir()
    tmpl_put(
      declared, "templates/no_files_ds.dta-dataset-template.yaml",
      tmpl_files_dataset_text(shapes[[shape]])
    )
    qa_step(
      sprintf("a files entry written as a %s gives no row at all", shape), 0L,
      nrow(validate_template(declared))
    )
  }
})

test_that("OQ-TMPL-133 | a creation template is judged on the datasets it builds: reported, named by variant, unless abstract or its patch supplies the files | REQ-TMPL-057", {
  bare <- c("datasets:", "  - id: ds1", "    type: tabular", "    columns:", "      - {id: COL1, type: SAS Char}")
  root <- qa_tempdir()
  tmpl_put(root, "templates/files_tpl.dta-template.yaml", tmpl_files_creation_text(bare))
  inline <- validate_template(root)
  hit <- inline[inline$code == "dataset_no_files", ]
  qa_step("an inline dataset without files gives exactly one row", 1L, nrow(hit))
  qa_step("at severity warning", "warning", hit$severity)
  qa_check("whose message names the dataset id", grepl("'ds1'", hit$message, fixed = TRUE))

  declared <- qa_tempdir()
  tmpl_put(
    declared, "templates/files_tpl.dta-template.yaml",
    tmpl_files_creation_text(append(bare, "    files: {filename: x.csv, type: csv}", after = 3L))
  )
  qa_step(
    "the same dataset with a files entry gives no row at all", 0L,
    nrow(validate_template(declared))
  )

  abstract <- qa_tempdir()
  tmpl_put(abstract, "templates/files_tpl.dta-template.yaml", tmpl_files_creation_text(bare, extra = "abstract: true"))
  qa_step(
    "an abstract template is never instantiated, so it gives no row at all", 0L,
    nrow(validate_template(abstract))
  )

  variants <- qa_tempdir()
  tmpl_put(variants, "templates/variant_tpl.dta-template.yaml", c(
    "kind: dta_creation_template",
    "id: variant_tpl",
    'version: "1.0"',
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
  ))
  vall <- validate_template(variants)
  vrows <- vall[vall$code == "dataset_no_files", ]
  qa_step("only the variant that builds a dataset without files is reported", "dataset_no_files", vall$code)
  qa_check("and the message begins with that variant's value", startsWith(vrows$message, "[without_file] "))

  imported <- qa_tempdir()
  tmpl_put(imported, "templates/bare_ds.dta-dataset-template.yaml", tmpl_files_dataset_text(id = "bare_ds"))
  tmpl_put(
    imported, "templates/bare_tpl.dta-template.yaml",
    tmpl_files_creation_text(c("datasets:", "  - template: bare_ds@1.0"), id = "bare_tpl")
  )
  irows <- validate_template(imported)
  qa_step(
    "an imported files-less dataset is reported on the dataset template and on the creation template that builds it",
    c("bare_ds.dta-dataset-template.yaml", "bare_tpl.dta-template.yaml"),
    sort(basename(irows$file[irows$code == "dataset_no_files"]))
  )

  patched <- qa_tempdir()
  tmpl_put(patched, "templates/bare_ds.dta-dataset-template.yaml", tmpl_files_dataset_text(id = "bare_ds"))
  tmpl_put(
    patched, "templates/patched_tpl.dta-template.yaml",
    tmpl_files_creation_text(
      c(
        "datasets:", "  - template: bare_ds@1.0", "    patch:", "      set:",
        "        files: {filename: x.tsv, type: tsv}"
      ),
      id = "patched_tpl"
    )
  )
  prows <- validate_template(patched)
  qa_step(
    "a creation template whose patch supplies the files is not reported for them",
    "bare_ds.dta-dataset-template.yaml",
    basename(prows$file[prows$code == "dataset_no_files"])
  )
  qa_step(
    "and the patch itself is accepted: that one row is all there is",
    "dataset_no_files", prows$code
  )
})

test_that("OQ-TMPL-134 | a dataset template using study tokens builds in the dry run and is not judged on the token text | REQ-TMPL-058", {
  root <- qa_tempdir()
  # "${study.id}" is 11 characters and format SAS $9. holds 9: only the stand-in
  # value STUDY-ID (8 characters) fits, so a check that read the placeholder text
  # would report this column.
  tmpl_put(root, "templates/tok.dta-dataset-template.yaml", c(
    "kind: dta_dataset_template", "id: tok_dt", 'version: "1.0"',
    "dataset:", "  id: tok", "  type: tabular",
    "  files:",
    "    filename: ^s${study.id}_[0-9]{12}\\.csv$",
    "    pattern: true",
    "    type: csv",
    "  columns:",
    '    - {id: STUDYID, type: SAS Char, format: SAS $9., values: "${study.id}"}',
    '    - {id: PROTID, type: SAS Char, format: SAS $9., values: "${study.protocol_id}"}'
  ))
  tmpl_put(root, "templates/tok_ct.dta-template.yaml", c(
    "kind: dta_creation_template", "id: tok_ct", 'version: "1.0"',
    "base:", "  metadata:", "    title: Token template",
    "datasets:", "  - template: tok_dt@1.0",
    "options:",
    "  - {id: study_id, label: Study ID, type: text, target: metadata.study.id}",
    "  - {id: protocol_id, label: Protocol ID, type: text, target: metadata.study.protocol_id}"
  ))
  result <- validate_template(root)
  qa_step("no instantiate_failed row", 0L, sum(result$code == "instantiate_failed"))
  qa_step("no column_spec_invalid row", 0L, sum(result$code == "column_spec_invalid"))
  qa_step("no row at all", 0L, nrow(result))
})

test_that("OQ-TMPL-135 | token_unknown is a warning once per file and distinct placeholder, and the six known placeholders give none | REQ-TMPL-059", {
  root <- qa_tempdir()
  tmpl_put(root, "templates/typo.dta-dataset-template.yaml", c(
    "kind: dta_dataset_template", "id: typo_dt", 'version: "1.0"',
    "dataset:", "  id: typo", "  type: tabular",
    "  files: {filename: x.csv, type: csv}",
    "  columns:",
    '    - {id: A, type: SAS Char, values: "${studyid}"}',
    '    - {id: B, type: SAS Char, description: "${studyid} again"}',
    '    - {id: C, type: SAS Char, values: "${study.id}"}',
    '    - {id: D, type: SAS Char, values: "${study.protocol_id_underscore}"}'
  ))
  # Both creation templates set the study identity and the version in base
  # metadata, so the placeholders in their titles have a value (see OQ-TMPL-137
  # and OQ-TMPL-193 for templates that set none).
  tmpl_put(root, "templates/typo_ct.dta-template.yaml", c(
    "kind: dta_creation_template", "id: typo_ct", 'version: "1.0"',
    "base:", "  metadata:",
    '    title: "${today} ${version} ${study.id} ${study.protocol_id}"',
    '    header: "${studyid}"',
    "    study: {id: S-1, protocol_id: P-1}", '    version: "2.0"',
    "datasets:", "  - id: ds1", "    type: tabular",
    "    files: {filename: x.csv, type: csv}",
    "    columns:", "      - {id: COL1, type: SAS Char}"
  ))
  tmpl_put(root, "templates/known_ct.dta-template.yaml", c(
    "kind: dta_creation_template", "id: known_ct", 'version: "1.0"',
    "base:", "  metadata:",
    '    title: "${today} ${version} ${study.id} ${study.protocol_id}"',
    '    header: "${study.id_underscore} ${study.protocol_id_underscore}"',
    "    study: {id: S-1, protocol_id: P-1}", '    version: "2.0"',
    "datasets:", "  - id: ds1", "    type: tabular",
    "    files: {filename: x.csv, type: csv}",
    "    columns:", "      - {id: COL1, type: SAS Char}"
  ))
  result <- validate_template(root)
  hit <- result[result$code == "token_unknown", ]
  qa_step(
    "one row for the dataset template and one for the creation template",
    c("typo.dta-dataset-template.yaml", "typo_ct.dta-template.yaml"),
    sort(basename(hit$file))
  )
  qa_step("at severity warning", "warning", unique(hit$severity))
  qa_check("each message contains the placeholder as written", all(grepl("${studyid}", hit$message, fixed = TRUE)))
  qa_step("the template with only known placeholders gives no row", 0L, sum(grepl("known_ct", result$file, fixed = TRUE)))
  qa_step("and no other row is reported", 2L, nrow(result))
  qa_step(
    "strict validation does not abort on a warning", "no condition",
    tryCatch(
      {
        validate_template(root, strict = TRUE)
        "no condition"
      },
      error = function(e) "aborted"
    )
  )
})

test_that("OQ-TMPL-137 | the dry run flags a study placeholder nothing can answer and a dataset ${version}, and takes the study option's first suggestion as its stand-in | REQ-TMPL-058 REQ-TMPL-059", {
  # No option and no base metadata sets the protocol id, and a file name uses
  # ${version}, which is filled in only in the document metadata.
  unanswered <- qa_tempdir()
  tmpl_put(unanswered, "templates/u.dta-template.yaml", c(
    "kind: dta_creation_template", "id: u_ct", 'version: "1.0"',
    "base:", "  metadata:", "    title: U", '    version: "1.0"',
    "datasets:", "  - id: ds1", "    type: tabular",
    "    files: {filename: 'u_${version}.csv', type: csv}",
    "    columns:",
    '      - {id: PROTID, type: SAS Char, values: "${study.protocol_id}"}',
    "options:",
    "  - {id: study_id, label: Study ID, type: text, target: metadata.study.id}"
  ))
  result <- validate_template(unanswered)
  gap <- result[result$code == "study_token_unanswered", ]
  qa_step("one study_token_unanswered row", 1L, nrow(gap))
  qa_step("at severity warning", "warning", gap$severity)
  qa_check(
    "naming the placeholder and the target that would answer it",
    grepl("${study.protocol_id}", gap$message, fixed = TRUE) &&
      grepl("metadata.study.protocol_id", gap$message, fixed = TRUE)
  )
  late <- result[result$code == "token_unknown", ]
  qa_step("one token_unknown row for the dataset ${version}", 1L, nrow(late))
  qa_check("naming ${version}", grepl("${version}", late$message, fixed = TRUE))

  # A column four characters wide cannot hold the generic stand-in STUDY-ID.
  narrow <- function(choices) {
    root <- qa_tempdir()
    tmpl_put(root, "templates/n.dta-template.yaml", c(
      "kind: dta_creation_template", "id: n_ct", 'version: "1.0"',
      "base:", "  metadata:", "    title: Narrow",
      "datasets:", "  - id: ds1", "    type: tabular",
      "    files: {filename: n.csv, type: csv}",
      "    columns:",
      '      - {id: STUDYID, type: SAS Char, format: SAS $4., values: "${study.id}"}',
      "options:",
      paste0("  - {id: study_id, label: Study ID, type: text, target: metadata.study.id", choices, "}")
    ))
    validate_template(root)
  }
  without <- narrow("")
  failed <- without[without$code == "instantiate_failed", ]
  qa_step("without a suggestion the dry run fails on the stand-in", 1L, nrow(failed))
  qa_check(
    "and says it stood in STUDY-ID and how to suggest a realistic id",
    grepl("STUDY-ID", failed$message, fixed = TRUE) && grepl("choices:", failed$message, fixed = TRUE)
  )
  with <- narrow(', choices: ["1001"]')
  qa_step("with a fitting first suggestion the dry run builds", 0L, sum(with$code == "instantiate_failed"))
})

test_that("OQ-TMPL-155 | the _underscore study placeholders are known, count as a use of their study field, and the dry run names the stand-in as they write it | REQ-TMPL-058 REQ-TMPL-059", {
  # No option and no base metadata sets the protocol id.
  unanswered <- qa_tempdir()
  tmpl_put(unanswered, "templates/u.dta-template.yaml", c(
    "kind: dta_creation_template", "id: u_ct", 'version: "1.0"',
    "base:", "  metadata:", "    title: U",
    "datasets:", "  - id: ds1", "    type: tabular",
    "    files: {filename: 'u_${study.id_underscore}.csv', type: csv}",
    "    columns:",
    '      - {id: PROTID, type: SAS Char, values: "${study.protocol_id_underscore}"}',
    "options:",
    "  - {id: study_id, label: Study ID, type: text, target: metadata.study.id}"
  ))
  result <- validate_template(unanswered)
  qa_step("neither underscore placeholder is reported as unknown", 0L, sum(result$code == "token_unknown"))
  gap <- result[result$code == "study_token_unanswered", ]
  qa_step("one study_token_unanswered row, for the protocol id only", 1L, nrow(gap))
  qa_step("at severity warning", "warning", gap$severity)
  qa_check(
    "naming the placeholder as written and the target that would answer it",
    grepl("${study.protocol_id_underscore}", gap$message, fixed = TRUE) &&
      grepl("metadata.study.protocol_id", gap$message, fixed = TRUE)
  )

  # A column four characters wide cannot hold STUDY_ID, the stand-in as the
  # underscore placeholder writes it.
  narrow <- function(choices) {
    root <- qa_tempdir()
    tmpl_put(root, "templates/n.dta-template.yaml", c(
      "kind: dta_creation_template", "id: n_ct", 'version: "1.0"',
      "base:", "  metadata:", "    title: Narrow",
      "datasets:", "  - id: ds1", "    type: tabular",
      "    files: {filename: n.csv, type: csv}",
      "    columns:",
      '      - {id: STUDYID, type: SAS Char, format: SAS $4., values: "${study.id_underscore}"}',
      "options:",
      paste0("  - {id: study_id, label: Study ID, type: text, target: metadata.study.id", choices, "}")
    ))
    validate_template(root)
  }
  without <- narrow("")
  failed <- without[without$code == "instantiate_failed", ]
  qa_step("without a suggestion the dry run fails on the stand-in", 1L, nrow(failed))
  qa_check(
    "and says it stood in STUDY_ID and how to suggest a realistic id",
    grepl("stood in 'STUDY_ID'", failed$message, fixed = TRUE) && grepl("choices:", failed$message, fixed = TRUE)
  )
  with <- narrow(', choices: ["1-23"]')
  qa_step("with a fitting first suggestion the dry run builds", 0L, sum(with$code == "instantiate_failed"))
})

# ---- REQ-TMPL-064: data_types.default in dta-app.yaml ------------------------

test_that("OQ-TMPL-148 | data_types.default of SAS or R, in any letter case and with blanks around it, adds no rows | REQ-TMPL-064", {
  qa_step(
    "the fixture, which writes the lower-case r, is not reported",
    0L, nrow(validate_template(tmpl_fixture("appconfig", "data_types_valid")))
  )

  for (value in c("SAS", "R", "sas", "Sas", "'  R  '", "' sAs'")) {
    lib <- file.path(qa_tempdir(), "dtlib")
    dir.create(file.path(lib, "templates"), recursive = TRUE)
    file.copy(tmpl_fixture("appconfig", "data_types_valid", "templates", "t.dta-template.yaml"), file.path(lib, "templates"))
    writeLines(c("kind: dta_app_config", "data_types:", paste0("  default: ", value)), file.path(lib, "dta-app.yaml"))
    qa_step(sprintf("default: %s adds no rows", value), 0L, nrow(validate_template(lib)))
  }
})

test_that("OQ-TMPL-149 | any other data_types.default is app_config_invalid naming the key, once, and strict validation aborts | REQ-TMPL-064 REQ-TMPL-037", {
  result <- validate_template(tmpl_fixture("appconfig", "data_types_invalid"))
  rows <- result[result$code == "app_config_invalid", , drop = FALSE]
  qa_step("Python is one rejected value", 1L, nrow(rows))
  qa_step("at severity error", "error", rows$severity)
  qa_check("naming data_types.default", grepl("data_types.default", rows$message, fixed = TRUE))
  qa_step("and nothing else is reported", character(0), setdiff(result$code, "app_config_invalid"))
  qa_step(
    "strict validation aborts on it", "aborted",
    tryCatch(
      {
        validate_template(tmpl_fixture("appconfig", "data_types_invalid"), strict = TRUE)
        "no condition"
      },
      error = function(e) "aborted"
    )
  )

  # The other kinds of value the key can be given: a number, an empty text, a
  # blank one and a list.
  for (value in c("3", "''", "'   '", "[]", "[SAS, R]")) {
    lib <- file.path(qa_tempdir(), "dtlib")
    dir.create(file.path(lib, "templates"), recursive = TRUE)
    file.copy(tmpl_fixture("appconfig", "data_types_invalid", "templates", "t.dta-template.yaml"), file.path(lib, "templates"))
    writeLines(c("kind: dta_app_config", "data_types:", paste0("  default: ", value)), file.path(lib, "dta-app.yaml"))
    got <- validate_template(lib)
    qa_step(
      sprintf("default: %s is one app_config_invalid error naming the key", value),
      list(code = "app_config_invalid", severity = "error", names_key = TRUE),
      list(
        code = unique(got$code), severity = unique(got$severity),
        names_key = all(grepl("data_types.default", got$message, fixed = TRUE))
      )
    )
    qa_step(sprintf("...and only one row, for %s", value), 1L, nrow(got))
  }
})

test_that("OQ-TMPL-150 | an unknown key under data_types is an app_config_unknown_key warning naming it, and strict validation does not abort | REQ-TMPL-064", {
  result <- validate_template(tmpl_fixture("appconfig", "data_types_unknown_key"))
  qa_step("severity", "warning", tmpl_severity(result, "app_config_unknown_key"))
  qa_check("naming the misspelled key under its section", grepl("data_types.defualt", tmpl_message(result, "app_config_unknown_key"), fixed = TRUE))
  qa_step("and nothing else is reported", character(0), setdiff(result$code, "app_config_unknown_key"))
  qa_step(
    "strict validation does not abort on it", "no condition",
    tryCatch(
      {
        validate_template(tmpl_fixture("appconfig", "data_types_unknown_key"), strict = TRUE)
        "no condition"
      },
      error = function(e) "aborted"
    )
  )
})

# ---- a file dataset template refuses columns and rules ------------------------

test_that("OQ-TMPL-160 | validate_template() reports columns and rules on a file dataset template the way lint_dta() does | REQ-TMPL-067", {
  validate <- function(extra = NULL) {
    root <- file.path(qa_tempdir(), paste0("lib", sample.int(1e6, 1L)))
    dir.create(file.path(root, "templates"), recursive = TRUE)
    writeLines(
      c(
        "kind: dta_dataset_template", "id: fd", "version: \"1.0\"",
        "dataset:", "  id: report", "  type: file",
        "  files: {filename: report.pdf, type: any}",
        extra
      ),
      file.path(root, "templates", "fd.dta-dataset-template.yaml")
    )
    validate_template(root)
  }

  res <- validate(c(
    "  columns:", "    - {id: ID, type: SAS Char}",
    "  rules:", "    - {id: u, type: col_unique, columns: [ID]}"
  ))
  expected <- c("file_columns_key", "file_rules_key")
  qa_step("both codes are reported", expected, intersect(expected, res$code))
  qa_step("each at severity error", c("error", "error"), res$severity[match(expected, res$code)])

  body <- list(
    id = "report", type = "file", files = list(filename = "report.pdf", type = "any"),
    columns = list(list(id = "ID", type = "SAS Char")),
    rules = list(list(id = "u", type = "col_unique", columns = "ID"))
  )
  linted <- lint_dta(list(datasets = list(body)))
  qa_step(
    "lint_dta() on the same dataset reports the same two codes at the same severity",
    c("error", "error"), linted$severity[match(expected, linted$code)]
  )

  # The controls: neither key, and an empty list of each, are not reported.
  qa_step("a file dataset template with neither key is clean", 0L, nrow(validate()))
  qa_step(
    "and an empty columns and an empty rules declare nothing",
    0L, sum(validate(c("  columns: []", "  rules: []"))$code %in% expected)
  )
})

test_that("OQ-TMPL-161 | validate_template() reports a misspelt or abbreviated column key of a dataset template, but not values_from | REQ-TMPL-068", {
  validate <- function(column) {
    root <- file.path(qa_tempdir(), paste0("lib", sample.int(1e6, 1L)))
    dir.create(file.path(root, "templates"), recursive = TRUE)
    writeLines(
      c(
        "kind: dta_dataset_template", "id: tpl", "version: \"1.0\"",
        "dataset:", "  id: ds1", "  type: tabular",
        "  files: {filename: x.csv, type: csv}",
        "  columns:", paste0("    - ", column)
      ),
      file.path(root, "templates", "tpl.dta-dataset-template.yaml")
    )
    validate_template(root)
  }

  typo <- validate("{id: A, type: SAS Char, exmaples: x}")
  qa_step("a misspelt key is one column_spec_invalid finding, an error", "error", typo$severity[typo$code == "column_spec_invalid"])
  qa_check("whose message names the key", grepl("exmaples", typo$message[typo$code == "column_spec_invalid"], fixed = TRUE))

  abbreviated <- validate("{id: A, type: SAS Char, example: x}")
  qa_step(
    "an abbreviated key is the same finding, not completed to examples",
    "error", abbreviated$severity[abbreviated$code == "column_spec_invalid"]
  )

  bound <- validate("{id: A, type: SAS Char, values_from: {vocabulary: nowhere}}")
  qa_step("values_from alone is not reported for the column", 0L, sum(bound$code == "column_spec_invalid"))
  exact <- validate("{id: A, type: SAS Char, examples: x}")
  qa_step("and the exact spelling is clean", 0L, sum(exact$code == "column_spec_invalid"))
})

test_that("OQ-TMPL-162 | a creation template whose linter aborts is reported as the error lint_failed, and fails the repository lint | REQ-TMPL-069 | tags: white-box", {
  # The linter judges every pattern, so no template makes it abort any more; it
  # is replaced by one that aborts when it is handed the BUILT document (the
  # build itself lints the raw document, which must keep working).
  pattern_lines <- function(first) {
    c(
      "kind: dta_creation_template",
      "id: pattern_tpl",
      'version: "1.0"',
      "base:",
      "  metadata:",
      "    title: Pattern Template",
      "datasets:",
      "  - id: a",
      "    type: tabular",
      sprintf("    files: {filename: '%s', type: csv, pattern: true}", first),
      "    columns:",
      "      - {id: COL1, type: SAS Char}",
      "  - id: b",
      "    type: tabular",
      "    files: {filename: 'vs_[0-9]+[.]csv$', type: csv, pattern: true}",
      "    columns:",
      "      - {id: COL1, type: SAS Char}"
    )
  }
  root <- qa_tempdir()
  tmpl_put(root, "templates/pattern.dta-template.yaml", pattern_lines("lab_[0-9]+[.]csv$"))
  qa_step("control: with a valid pattern the template is clean", 0L, nrow(validate_template(root)))

  original <- DTAtools::lint_dta
  testthat::local_mocked_bindings(
    lint_dta = function(x, ...) {
      if (inherits(x, "DTAtools::DTA")) stop("the linter fell over")
      original(x, ...)
    },
    .package = "DTAtools"
  )
  result <- validate_template(root)

  qa_step("the abort is the one row reported", "lint_failed", result$code)
  qa_step("at severity error", "error", result$severity)
  qa_step("naming the file", "pattern.dta-template.yaml", basename(result$file))
  qa_check("and carrying the cause", grepl("the linter fell over", result$message, fixed = TRUE))

  aborted <- tryCatch(suppressMessages(lint_template_repo(root)), error = function(e) e)
  qa_check("the repository lint aborts on it", inherits(aborted, "dta_template_lint_error"))
})

test_that("OQ-TMPL-166 | a creation template with a file name pattern that is not a regular expression is reported as the error instantiate_failed, naming the pattern, and fails the repository lint | REQ-TMPL-071", {
  pattern_lines <- function(first) {
    c(
      "kind: dta_creation_template",
      "id: pattern_tpl",
      'version: "1.0"',
      "base:",
      "  metadata:",
      "    title: Pattern Template",
      "datasets:",
      "  - id: a",
      "    type: tabular",
      sprintf("    files: {filename: '%s', type: csv, pattern: true}", first),
      "    columns:",
      "      - {id: COL1, type: SAS Char}",
      "  - id: b",
      "    type: tabular",
      "    files: {filename: 'vs_[0-9]+[.]csv$', type: csv, pattern: true}",
      "    columns:",
      "      - {id: COL1, type: SAS Char}"
    )
  }
  root <- qa_tempdir()
  tmpl_put(root, "templates/pattern.dta-template.yaml", pattern_lines("lab_[0-9]+[.]csv$"))
  qa_step("control: with a valid pattern the template is clean", 0L, nrow(validate_template(root)))

  # The first dataset's pattern has an unclosed bracket.
  tmpl_put(root, "templates/pattern.dta-template.yaml", pattern_lines("lab_[0-9.csv"))
  result <- validate_template(root)

  qa_step("the refusal is the one row reported", "instantiate_failed", result$code)
  qa_step("at severity error", "error", result$severity)
  qa_step("naming the file", "pattern.dta-template.yaml", basename(result$file))
  qa_check("naming the linter's finding", grepl("file_pattern_invalid", result$message, fixed = TRUE))
  qa_check("and the pattern that is not a regular expression", grepl("lab_[0-9.csv", result$message, fixed = TRUE))

  aborted <- tryCatch(suppressMessages(lint_template_repo(root)), error = function(e) e)
  qa_check("the repository lint aborts on it", inherits(aborted, "dta_template_lint_error"))
})

test_that("OQ-TMPL-163 | a dataset template whose linter aborts is reported as the error lint_failed | REQ-TMPL-069 | tags: white-box", {
  # The body of a dataset template is linted without its files, so no template
  # makes the linter abort here; it is replaced by one that does.
  root <- qa_tempdir()
  tmpl_put(root, "templates/body.dta-dataset-template.yaml", c(
    "kind: dta_dataset_template",
    "id: body_tpl",
    'version: "1.0"',
    "dataset:",
    "  id: ds2",
    "  type: tabular",
    "  files: {filename: y.csv, type: csv}",
    "  columns:",
    "    - {id: COL2, type: SAS Char}"
  ))
  qa_step("control: the template is clean while the linter works", 0L, nrow(validate_template(root)))

  testthat::local_mocked_bindings(
    lint_dta = function(...) stop("the linter fell over"),
    .package = "DTAtools"
  )
  result <- validate_template(root)

  qa_step("the abort is the one row reported", "lint_failed", result$code)
  qa_step("at severity error", "error", result$severity)
  qa_check("carrying the cause", grepl("the linter fell over", result$message, fixed = TRUE))
})

test_that("OQ-TMPL-173 | validate_template() reports an unknown dataset key of a dataset template, and an option target that names none | REQ-TMPL-075", {
  validate <- function(dataset, options = NULL) {
    root <- file.path(qa_tempdir(), paste0("lib", sample.int(1e6, 1L)))
    dir.create(file.path(root, "templates"), recursive = TRUE)
    writeLines(
      c("kind: dta_dataset_template", "id: tpl", "version: \"1.0\"", options, "dataset:", paste0("  ", dataset)),
      file.path(root, "templates", "tpl.dta-dataset-template.yaml")
    )
    validate_template(root)
  }
  head <- c("id: ds1", "type: tabular")
  files <- "files: {filename: x.csv, type: csv}"
  columns <- c("columns:", "  - {id: A, type: SAS Char}")

  typo <- validate(c(head, files, columns, "desc: x"))
  qa_step("an abbreviated key is one dataset_field_unknown error", "error", typo$severity[typo$code == "dataset_field_unknown"])
  qa_check("naming the key", grepl("desc", typo$message[typo$code == "dataset_field_unknown"], fixed = TRUE))

  singular <- validate(c(head, "file: {filename: x.csv, type: csv}", columns))
  qa_step("a singular file is no dataset key", "error", singular$severity[singular$code == "dataset_field_unknown"])
  qa_step("and the template then has no files", 1L, sum(singular$code == "dataset_no_files"))

  target <- function(path) validate(c(head, files, columns), c("options:", "  - id: o", paste0("    target: ", path)))
  unnamed <- target("dataset.desc")
  qa_step("an option target that names no dataset key is a target_invalid warning", "warning", unnamed$severity[unnamed$code == "target_invalid"])
  qa_step("while dataset.description is a target", 0L, sum(target("dataset.description")$code == "target_invalid"))
  deeper <- target("dataset.colums.A.label")
  qa_step("also where that name is not the last of the target", "warning", deeper$severity[deeper$code == "target_invalid"])
  qa_step("while a column of the template is a target", 0L, sum(target("dataset.columns.A.label")$code == "target_invalid"))

  qa_step("the exact keys are clean", 0L, nrow(validate(c(head, files, columns, "description: x"))))
})

test_that("OQ-TMPL-178 | a creation template's dataset entries, patches and option answers take only their own keys, and a misspelt one is neither completed nor dropped | REQ-TMPL-079 | tags: white-box", {
  base <- qa_tempdir()
  dataset_template <- c(
    "kind: dta_dataset_template", "id: dstpl", 'version: "1.0"',
    "options:",
    "  - {id: vendor, label: Vendor, type: text, default: DEF, target: dataset.columns.A.values}",
    "dataset:", "  id: gf", "  type: tabular", "  files: {filename: x.csv, type: csv}",
    "  columns:", "    - {id: A, type: SAS Char}", "    - {id: B, type: SAS Char}"
  )
  library_of <- function(entries, child = NULL) {
    root <- tempfile("lib", base)
    tmpl_put(root, "templates/dstpl.dta-dataset-template.yaml", dataset_template)
    tmpl_put(root, "templates/ct.dta-template.yaml", c(
      "kind: dta_creation_template", "id: ct", 'version: "1.0"',
      "base:", '  metadata: {title: T, version: "1.0"}', "datasets:", entries
    ))
    if (!is.null(child)) {
      tmpl_put(root, "templates/child.dta-template.yaml", c(
        "kind: dta_creation_template", "id: child", 'version: "1.0"', "extends: ct", "datasets:", child
      ))
    }
    root
  }
  # The document the application makes from `ref` of the library at `root`.
  create <- function(root, ref = "ct") {
    withr::local_envvar(
      c(DTATOOLS_TEMPLATE_SOURCES = paste0("qualification=dir:", root), DTATOOLS_TEMPLATE_INCLUDE_BUILTIN = "false")
    )
    engine <- getFromNamespace(".dta_template_engine", "DTAtools")()
    index <- engine$build_template_index()
    loaded <- engine$load_template_definition(ref, index = index)
    if (!loaded$ok) {
      return(loaded)
    }
    engine$create_dta_from_template(loaded$value$def, loaded$value$path, selections = list(), index = index)
  }
  secret <- "SENTINEL_Q77"
  cases <- list(
    list("{template: dstpl, descripton: SENTINEL_Q77}", "dataset_entry_unknown_key", "descripton"),
    list("{template: dstpl, patchh: {remove_columns: [A]}}", "dataset_entry_unknown_key", "patchh"),
    list("{templatex: dstpl}", "dataset_entry_unknown_key", "templatex"),
    list("{source: gf.yaml, patch: {remove_columns: [A]}}", "dataset_entry_unknown_key", "patch"),
    list("{template: dstpl, patch: {remove_column: [A]}}", "patch_unknown_key", "remove_column"),
    list("{template: dstpl, options: {vendr: SENTINEL_Q77}}", "dataset_option_unknown", "vendr")
  )
  for (case in cases) {
    root <- library_of(paste0("  - ", case[[1]]))
    found <- validate_template(root)
    hit <- found[found$code == case[[2]], ]
    qa_step(paste(case[[3]], "is one", case[[2]], "error"), "error", hit$severity)
    qa_check("naming the key", grepl(case[[3]], hit$message, fixed = TRUE))
    built <- create(root)
    qa_check("creating a document fails and names it", isFALSE(built$ok) && grepl(case[[3]], built$error, fixed = TRUE))
    qa_check("no message prints a value", !any(grepl(secret, c(found$message, built$error), fixed = TRUE)))
  }

  entries <- c("  - {template: dstpl, as: gf2}", "  - {template: dstpl, as: gf3}")
  misspelt <- create(library_of(entries, "  - {as: gf2, removed: true}"), "child")
  qa_check("removed is not read as remove", isFALSE(misspelt$ok) && grepl("removed", misspelt$error, fixed = TRUE))
  exact <- create(library_of(entries, "  - {as: gf2, remove: true}"), "child")
  qa_step("remove drops that dataset", "gf3", names(datasets(exact$value)))

  clean <- library_of(c(
    "  - template: dstpl", "    as: renamed", "    options: {vendor: ACME}",
    "    patch:", "      remove_columns: [B]", "      add_columns: [{id: C, type: SAS Char}]"
  ))
  qa_step(
    "the exact keys raise none of the three findings", 0L,
    sum(validate_template(clean)$code %in% c("dataset_entry_unknown_key", "patch_unknown_key", "dataset_option_unknown"))
  )
  built <- create(clean)
  qa_check("and the document is created", isTRUE(built$ok))
  columns <- datasets(built$value)[["renamed"]]@specs@columns
  qa_step("with the patch applied", c("A", "C"), names(columns))
  qa_step("and the option answered", "ACME", columns[["A"]]@values)

  unset <- library_of("  - {template: dstpl, as: gf2}", "  - {as: gf2, source: ~, template: dstpl}")
  qa_step("a key taken away with ~ is not reported", 0L, sum(validate_template(unset)$code == "dataset_entry_unknown_key"))
  qa_check("and the child creates its document", isTRUE(create(unset, "child")$ok))
  unknown <- library_of("  - {template: dstpl, as: gf2}", "  - {as: gf2, descripton: ~}")
  qa_check("a name no entry has is reported even when it holds ~", "dataset_entry_unknown_key" %in% validate_template(unknown)$code)

  for (op in c("add_columns", "modify_columns")) {
    root <- library_of(paste0("  - {template: dstpl, patch: {", op, ": [{idd: C, type: SENTINEL_Q77}]}}"))
    built <- create(root)
    qa_check(paste("an", op, "entry without an id names the keys it writes"), isFALSE(built$ok) && grepl("idd, type", built$error, fixed = TRUE))
    qa_check("and no value", !grepl(secret, built$error, fixed = TRUE))
  }

  malformed <- validate_template(library_of("  - {source: [a, b]}"))
  qa_check("a malformed neighbouring shape still gives findings", "error" %in% malformed$severity)
})

test_that("OQ-TMPL-179 | a target or a party profile naming a key the mappings nested in metadata do not have is reported | REQ-TMPL-080", {
  base <- qa_tempdir()
  with_target <- function(target) {
    root <- tempfile("target", base)
    tmpl_put(root, "templates/ct.dta-template.yaml", c(
      "kind: dta_creation_template", "id: ct", 'version: "1.0"',
      "base:", '  metadata: {title: T, version: "1.0"}',
      "datasets:", "  - id: report", "    type: file", "    files: {type: any, filename: report.pdf}",
      "options:", "  - id: o", "    type: text", "    default: x", paste0("    target: ", target)
    ))
    validate_template(root)
  }
  refused <- c(
    "metadata.transmission.frequncy", "metadata.receiver.nme", "metadata.supplier.affiliation.nme",
    "metadata.supplier.contacts.1.emial", "metadata.supplier.contacts.first"
  )
  for (target in refused) {
    qa_step(paste(target, "is a target_invalid warning"), "warning", tmpl_severity(with_target(target), "target_invalid"))
  }
  accepted <- c(
    "metadata.transmission.frequency", "metadata.supplier.affiliation.name",
    "metadata.supplier.contacts.1.email", "metadata.receiver.contacts.2.name"
  )
  for (target in accepted) {
    qa_step(paste(target, "is a target"), 0L, sum(with_target(target)$code == "target_invalid"))
  }

  profile <- function(lines) {
    root <- tempfile("party", base)
    tmpl_put(root, "parties/p.dta-party.yaml", c(tmpl_party_text("p"), lines))
    validate_template(root)
  }
  contact <- profile(c("contacts:", "  - {nme: SENTINEL_Q78}"))
  qa_step("a contact with a misspelt name is a party_profile_invalid error", "error", tmpl_severity(contact, "party_profile_invalid"))
  qa_check("naming the key", grepl("nme", tmpl_message(contact, "party_profile_invalid"), fixed = TRUE))
  qa_check("without its value", !any(grepl("SENTINEL_Q78", contact$message, fixed = TRUE)))
  qa_step(
    "so is a misspelt affiliation key", "error",
    tmpl_severity(profile("  cntry: DE"), "party_profile_invalid")
  )
  qa_step("the exact keys are clean", 0L, sum(profile(c("contacts:", "  - {name: Jane}"))$code == "party_profile_invalid"))

  for (key in c("contactss", "affiliaton")) {
    found <- profile(paste0(key, ": [{name: SENTINEL_Q78}]"))
    qa_step(paste("a profile key", key, "is a party_profile_invalid error"), "error", tmpl_severity(found, "party_profile_invalid"))
    qa_check("naming it", grepl(key, tmpl_message(found, "party_profile_invalid"), fixed = TRUE))
    qa_check("without its value", !any(grepl("SENTINEL_Q78", found$message, fixed = TRUE)))
  }
  mapping <- profile("contacts: {name: Jane, emial: SENTINEL_Q78}")
  qa_step("a mapping where the contact list belongs is refused", "error", tmpl_severity(mapping, "party_profile_invalid"))
  qa_check("naming the list", grepl("contacts", tmpl_message(mapping, "party_profile_invalid"), fixed = TRUE))
  qa_check("without a value", !any(grepl("SENTINEL_Q78", mapping$message, fixed = TRUE)))
})

test_that("OQ-TMPL-181 | template validation rejects malformed container masks and reports unresolved or unknown container tokens | REQ-TMPL-059 REQ-TMPL-081", {
  base <- qa_tempdir()
  standalone <- tempfile("bad_dataset_container", base)
  tmpl_put(standalone, "templates/bad_dt.dta-dataset-template.yaml", c(
    "kind: dta_dataset_template", "id: bad_dt", 'version: "1.0"',
    "dataset:", "  id: ds1", "  type: tabular",
    "  files: {filename: x.csv, type: csv, container: 's_<<YYYYMMDD>>.zip'}",
    "  columns:", "    - {id: A, type: SAS Char}"
  ))
  standalone_result <- validate_template(standalone)
  qa_step(
    "a standalone malformed mask is a file_container_invalid error",
    "error", tmpl_severity(standalone_result, "file_container_invalid")
  )
  qa_check(
    "the standalone finding names the malformed mask",
    grepl("YYYYMMDD", tmpl_message(standalone_result, "file_container_invalid"), fixed = TRUE)
  )

  creation <- tempfile("bad_creation_container", base)
  tmpl_put(creation, "templates/bad_ct.dta-template.yaml", c(
    "kind: dta_creation_template", "id: bad_ct", 'version: "1.0"',
    "base:", "  metadata: {title: Bad container}",
    "datasets:", "  - id: ds1", "    type: tabular",
    "    files: {filename: x.csv, type: csv, container: 's_<<YYYYMMDD>>.zip'}",
    "    columns:", "      - {id: A, type: SAS Char}"
  ))
  creation_result <- validate_template(creation)
  qa_step(
    "a malformed mask in the creation dry run is an instantiate_failed error",
    "error", tmpl_severity(creation_result, "instantiate_failed")
  )
  qa_check(
    "the creation finding names the malformed mask",
    grepl("YYYYMMDD", tmpl_message(creation_result, "instantiate_failed"), fixed = TRUE)
  )

  tokens <- tempfile("container_tokens", base)
  tmpl_put(tokens, "templates/container_tokens.dta-template.yaml", c(
    "kind: dta_creation_template", "id: container_tokens", 'version: "1.0"',
    "base:", "  metadata: {title: Container tokens}",
    "datasets:", "  - id: ds1", "    type: tabular",
    "    files: {filename: x.csv, type: csv}",
    "    columns:", "      - {id: A, type: SAS Char}",
    "options:", "  - id: container", "    type: text", "    default: set",
    "    effects_all:",
    "      - {path: datasets.ds1.files.container, value: '${study.id_underscore}_${study.unknown}_<<yyyyMMddHHmm>>.zip'}"
  ))
  token_result <- validate_template(tokens)
  qa_step(
    "a missing study source leaves a study_token_unanswered warning",
    "warning", tmpl_severity(token_result, "study_token_unanswered")
  )
  qa_check(
    "the warning names the container's study token",
    grepl("${study.id_underscore}", tmpl_message(token_result, "study_token_unanswered"), fixed = TRUE)
  )
  qa_step("an unknown container token is a warning", "warning", tmpl_severity(token_result, "token_unknown"))
  qa_check(
    "the unknown-token warning preserves the token as authored",
    grepl("${study.unknown}", tmpl_message(token_result, "token_unknown"), fixed = TRUE)
  )
})

# ---- REQ-TMPL-086: a party contact the reader drops is a finding --------------

test_that("OQ-TMPL-188 | a party profile contact the reader drops is party_contact_dropped, a warning, and the profile still counts as read | REQ-TMPL-086", {
  root <- qa_tempdir()
  # Two bare strings where a contact mapping belongs, around one good contact.
  tmpl_put(root, "parties/lossy_co.dta-party.yaml", c(
    tmpl_party_text("lossy_co"),
    "contacts:",
    "  - Jane Doe",
    "  - name: Kept Contact",
    "    email: kept@example.com",
    "  - John Roe"
  ))
  tmpl_put(root, "parties/whole_co.dta-party.yaml", c(
    tmpl_party_text("whole_co"),
    "contacts:",
    "  - name: Kept Contact",
    "    email: kept@example.com"
  ))

  warned <- FALSE
  result <- withCallingHandlers(
    validate_template(root),
    warning = function(w) {
      warned <<- TRUE
      invokeRestart("muffleWarning")
    }
  )
  qa_check("validate_template() does not itself signal the reader's warning", !warned)

  hit <- result[result$code == "party_contact_dropped", ]
  qa_step("exactly one party_contact_dropped row", 1L, nrow(hit))
  qa_step("at severity warning", "warning", hit$severity)
  qa_step("on the profile with the bare strings", "lossy_co.dta-party.yaml", basename(hit$file))
  qa_check("whose message says how many contacts are dropped", grepl("dropping 2 malformed contacts", hit$message, fixed = TRUE))
  qa_step("the profile is still read, so it has no party_profile_invalid row", 0L, sum(result$code == "party_profile_invalid"))
  qa_step(
    "the profile whose contacts are all well formed has no row of any code",
    0L, sum(basename(result$file) == "whole_co.dta-party.yaml")
  )

  # A profile a creation template builds with is read again by every dry build
  # of it: the bundled library, with a bare string among the contacts of
  # supplier_acme, which the biomarker templates use.
  lib <- file.path(qa_tempdir(), "library")
  dir.create(lib)
  qa_check(
    "the bundled library is copied",
    all(file.copy(list.files(system.file("extdata", "library", package = "DTAtools"), full.names = TRUE), lib, recursive = TRUE))
  )
  profile <- file.path(lib, "parties", "supplier_acme.dta-party.yaml")
  lines <- readLines(profile)
  writeLines(append(lines, "  - Jane Bare", after = which(lines == "contacts:")), profile)
  warned_used <- 0L
  result_used <- withCallingHandlers(
    validate_template(lib),
    warning = function(w) {
      warned_used <<- warned_used + 1L
      invokeRestart("muffleWarning")
    }
  )
  qa_step("validating the library that uses the profile signals no warning of the reader's", 0L, warned_used)
  qa_step(
    "and reports the dropped contact once, against the profile",
    "supplier_acme.dta-party.yaml", basename(result_used$file[result_used$code == "party_contact_dropped"])
  )
})

test_that("OQ-TMPL-193 | a misspelt key, a code to remove that is not there, an entry without an id and a version nobody sets are findings | REQ-TMPL-087", {
  root <- qa_tempdir()
  terms <- c("terms:", "  - code: SCR", "  - code: EOT")
  vocabulary <- function(id, ...) c("kind: dta_vocabulary", paste0("id: ", id), "version: \"1.0\"", paste0("label: ", id), ...)
  tmpl_put(root, "vocabulary/visit.dta-vocabulary.yaml", vocabulary("visit", terms))
  tmpl_put(root, "vocabulary/fewer.dta-vocabulary.yaml", vocabulary("fewer", "extends: visit@1.0", "remove_terms: [EOTT]"))
  tmpl_put(root, "vocabulary/more.dta-vocabulary.yaml", vocabulary("more", "extends: fewer@1.0", "add_terms: [C1]"))
  tmpl_put(root, "templates/bound.dta-dataset-template.yaml", c(
    "kind: dta_dataset_template", "id: bound", "version: \"1.0\"",
    "dataset:", "  id: ds1", "  type: tabular", "  files: {filename: x.csv, type: csv}",
    "  columns:", "    - {id: VISIT, type: SAS Char, values_from: {vocabulary: visit@1.0, exlude: [EOT]}}"
  ))
  creation <- function(id, title, ...) {
    c(
      "kind: dta_creation_template", paste0("id: ", id), "version: \"1.0\"",
      "base:", "  metadata:", paste0("    title: \"", title, "\""),
      "datasets:", "  - id: ds1", "    type: tabular", "    files: {filename: x.csv, type: csv}",
      "    columns:", "      - {id: VISIT, type: SAS Char}", ...
    )
  }
  tmpl_put(root, "templates/slot.dta-template.yaml", creation(
    "slot", "Slot", "vocabulary_slots:",
    "  - {id: v, target: datasets.ds1.columns.VISIT.values, vocabulary: visit@1.0, exlude: [EOT]}"
  ))
  tmpl_put(root, "templates/unnamed.dta-template.yaml", creation(
    "unnamed", "Unnamed", "party_slots:", "  - {target: metadata.supplier, required: true}"
  ))
  tmpl_put(root, "templates/versionless.dta-template.yaml", creation("versionless", "Transfer ${version}"))
  tmpl_put(root, "templates/versioned.dta-template.yaml", creation(
    "versioned", "Transfer ${version}", "options:", "  - {id: v, type: text, target: metadata.version}"
  ))
  # ${version} in a label is written nowhere; `remove: true` drops the slot.
  tmpl_put(root, "templates/label.dta-template.yaml", creation(
    "label", "Label", "options:", "  - {id: o, label: \"As ${version}\", type: text, target: metadata.title}",
    "vocabulary_slots:",
    "  - {id: v, target: datasets.ds1.columns.VISIT.values, vocabulary: visit@1.0, remove: true}"
  ))
  tmpl_put(root, "templates/study.dta-template.yaml", sub(
    "    title: \"Study\"", "    title: Study\n    study: {id: \"S ${version}\"}",
    creation("study", "Study"),
    fixed = TRUE
  ))
  # Sound choices that are not text, and an effects_all that is no list of effects.
  tmpl_put(root, "templates/numbers.dta-template.yaml", creation(
    "numbers", "Numbers", "options:", "  - {id: num, type: select, choices: [1, 2], target: metadata.version}",
    "  - {id: b, type: select, choices: [true, false], target: metadata.title}"
  ))
  tmpl_put(root, "templates/shapeless.dta-template.yaml", creation(
    "shapeless", "Shapeless", "options:", "  - {id: s, type: text, target: metadata.title, effects_all: foo}"
  ))

  # The reader warns about the entry it drops; the rows are what is judged here.
  result <- suppressWarnings(validate_template(root))
  finding <- function(code, severity, file, text) {
    hit <- result[result$code == code, ]
    qa_step(paste(code, "is reported once, on the file that wrote it"), file, basename(hit$file))
    qa_step("at its severity", severity, hit$severity)
    qa_check("naming what is wrong", all(grepl(text, hit$message, fixed = TRUE)))
  }
  finding("values_from_invalid", "error", "bound.dta-dataset-template.yaml", "exlude")
  finding("vocab_slot_invalid", "error", "slot.dta-template.yaml", "exlude")
  finding("vocabulary_extends_failed", "error", "fewer.dta-vocabulary.yaml", "EOTT")
  finding("entry_id_missing", "error", "unnamed.dta-template.yaml", "party slot")
  finding("version_token_unanswered", "warning", "versionless.dta-template.yaml", "${version}")
  finding("token_unknown", "warning", "study.dta-template.yaml", "stays literal text")
  qa_step("a label and a slot to remove give no row", 0L, sum(basename(result$file) == "label.dta-template.yaml"))
  qa_step("nor do numbers and booleans as choices", 0L, sum(basename(result$file) == "numbers.dta-template.yaml"))
})

test_that("OQ-TMPL-194 | an unquoted number for the version or the study identity and a default with several values are refused | REQ-TMPL-089", {
  root <- qa_tempdir()
  creation <- function(id, base = character(0), option = character(0)) {
    c(
      "kind: dta_creation_template", paste0("id: ", id), "version: \"1.0\"",
      "base:", "  metadata:", "    title: T", base,
      "datasets:", "  - id: ds1", "    type: tabular", "    files: {filename: x.csv, type: csv}",
      "    columns:", "      - {id: A, type: SAS Char}",
      if (length(option)) c("options:", paste0("  - {id: o, ", option, "}"))
    )
  }
  tmpl_put(root, "templates/ver.dta-template.yaml", creation("ver", base = "    version: 1.10"))
  tmpl_put(root, "templates/study.dta-template.yaml", creation(
    "study",
    option = "type: text, default: 0123, target: metadata.study.id"
  ))
  tmpl_put(root, "templates/several.dta-template.yaml", creation(
    "several",
    option = "type: text, default: [a, b], target: metadata.header"
  ))
  tmpl_put(root, "templates/quoted.dta-template.yaml", creation(
    "quoted",
    option = "type: text, default: \"0123\", target: metadata.study.id"
  ))

  tmpl_put(root, "templates/history.dta-template.yaml", creation(
    "history",
    base = "    version_history: [{version: 1.10, date: \"2025-01-01\", changes: first}]"
  ))
  tmpl_put(root, "templates/header.dta-template.yaml", creation(
    "header",
    option = "type: text, default: No, target: metadata.header"
  ))
  tmpl_put(root, "templates/whole.dta-template.yaml", creation(
    "whole",
    option = "type: text, default: 7, target: metadata.header"
  ))

  result <- validate_template(root)
  errors <- result[result$severity == "error", ]
  code_of <- function(file) errors$code[basename(errors$file) == file]
  qa_step("an unquoted version of a history record", "version_unquoted", code_of("history.dta-template.yaml"))
  qa_step("an unquoted yes/no in another text field", "text_unquoted", code_of("header.dta-template.yaml"))
  qa_step("a whole number there is taken as its text", 0L, length(code_of("whole.dta-template.yaml")))
  qa_step("an unquoted version", "version_unquoted", code_of("ver.dta-template.yaml"))
  qa_step("an unquoted study id", "study_unquoted", code_of("study.dta-template.yaml"))
  qa_step("several values for one header", "instantiate_failed", code_of("several.dta-template.yaml"))
  qa_step("a quoted study id is sound", 0L, length(code_of("quoted.dta-template.yaml")))
})

test_that("OQ-TMPL-195 | a large unquoted number, a party profile and a listed version are judged | REQ-TMPL-089 REQ-TMPL-090", {
  root <- qa_tempdir()
  creation <- function(id, ..., base = character(0), length = 8) {
    c(
      "kind: dta_creation_template", paste0("id: ", id), "version: \"1.0\"",
      "base:", "  metadata:", "    title: T", base,
      "datasets:", "  - id: ds1", "    type: tabular", "    files: {filename: x.csv, type: csv}",
      "    columns:", sprintf("      - {id: A, type: SAS Char, length: %s}", length), ...
    )
  }
  phone <- function(value) sprintf("    supplier: {contacts: [{name: J, phone: %s}]}", value)
  put <- function(id, ...) tmpl_put(root, paste0("templates/", id, ".dta-template.yaml"), creation(id, ...))
  put("large", base = phone("4915112345678"))
  put("negative", base = phone("-2147483648"))
  put("largest", base = phone("2147483647"))
  put("quoted", base = phone("\"4915112345678\""))
  put("length", length = "4915112345678")
  put("longer", length = "9007199254740993")
  put("choice", "options:", "  - {id: o, type: select, choices: [1.10, 2.0], target: metadata.version}")
  profile <- c("kind: dta_party_profile", "version: \"1.0\"", "role: supplier")
  tmpl_put(root, "parties/changed.dta-party.yaml", c(
    profile, "id: changed", "affiliation: {name: No}", "contacts: [{name: J, phone: 1.10}, {name: K, phone: 4915112345678}]"
  ))
  tmpl_put(root, "parties/sound.dta-party.yaml", c(
    profile, "id: sound", "affiliation: {name: \"No\"}", "contacts: [{name: J, phone: \"1.10\", signature: yes}]"
  ))

  result <- validate_template(root)
  errors <- result[result$severity == "error", ]
  of <- function(file) errors[basename(errors$file) == file, ]
  for (id in c("large", "negative")) {
    found <- of(paste0(id, ".dta-template.yaml"))
    qa_step(paste(id, "number: the finding"), "text_unquoted", found$code)
    qa_check(paste(id, "number: names the path"), any(grepl("metadata.supplier.contacts.1.phone", found$message, fixed = TRUE)))
  }
  qa_step("the largest whole number R holds is accepted", 0L, nrow(of("largest.dta-template.yaml")))
  qa_step("a quoted number is sound", 0L, nrow(of("quoted.dta-template.yaml")))
  for (case in list(c("length", "4915112345678"), c("longer", "9007199254740993"))) {
    found <- of(paste0(case[[1]], ".dta-template.yaml"))
    qa_check(paste("a length of", case[[2]], "is an error naming it"), any(grepl(case[[2]], found$message, fixed = TRUE)))
  }
  qa_step("a listed choice for the version", "version_unquoted", of("choice.dta-template.yaml")$code)
  party <- of("changed.dta-party.yaml")
  qa_step("the party profile's findings", rep("text_unquoted", 3L), party$code)
  for (path in c("affiliation.name", "contacts.1.phone", "contacts.2.phone")) {
    qa_check(paste("one names", path), any(grepl(path, party$message, fixed = TRUE)))
  }
  qa_step("a quoted party profile is sound", 0L, nrow(of("sound.dta-party.yaml")))
})

test_that("OQ-TMPL-196 | an option that is no mapping or whose id or target is not one text is a finding | REQ-TMPL-091", {
  root <- qa_tempdir()
  malformed <- c(
    id_list = "{id: [a, b], target: metadata.title}", id_number = "{id: 5, target: metadata.title}",
    id_boolean = "{id: n, target: metadata.title}",
    target_list = "{id: o, target: [metadata.title, metadata.header]}", target_none = "{id: o, target: []}",
    target_empty = "{id: o, target: \"\"}", no_mapping = "hello"
  )
  creation <- function(id, option) {
    c(
      "kind: dta_creation_template", paste0("id: ", id), "version: \"1.0\"", "base: {metadata: {title: T}}",
      "datasets: [{id: d, type: tabular, files: {filename: d.csv, type: csv}, columns: [{id: A, type: SAS Char}]}]",
      "options:", paste0("  - ", option)
    )
  }
  for (id in names(malformed)) {
    tmpl_put(root, paste0("templates/", id, ".dta-template.yaml"), creation(id, malformed[[id]]))
    tmpl_put(root, paste0("templates/ds_", id, ".dta-dataset-template.yaml"), c(
      "kind: dta_dataset_template", paste0("id: ds_", id), "version: \"1.0\"",
      "dataset: {id: d, type: tabular, files: {filename: d.csv, type: csv}, columns: [{id: A, type: SAS Char}]}",
      "options:", paste0("  - ", malformed[[id]])
    ))
  }
  tmpl_put(root, "templates/parent.dta-template.yaml", creation("parent", "{id: o, default: x, target: metadata.title}"))
  tmpl_put(root, "templates/child.dta-template.yaml", c(
    "kind: dta_creation_template", "id: child", "version: \"1.0\"", "extends: parent",
    "options:", "  - {id: o, target: ~, effects_all: [{path: metadata.header, value: H}]}"
  ))

  result <- validate_template(root)
  codes <- function(file) result$code[basename(result$file) == file & result$severity == "error"]
  for (id in names(malformed)) {
    qa_step(paste(id, "in a creation template"), "option_invalid", codes(paste0(id, ".dta-template.yaml")))
    qa_step(paste(id, "in a dataset template"), "option_invalid", codes(paste0("ds_", id, ".dta-dataset-template.yaml")))
  }
  qa_step("a child that takes an inherited target away is sound", 0L, length(codes("child.dta-template.yaml")))
})
