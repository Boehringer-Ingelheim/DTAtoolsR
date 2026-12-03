# Coverage for inst/shiny/dta_app/R/template_diff.R -- the diff engine
# (dta_metadata_leaves()/dta_dataset_leaves()/dta_diff()) and the three-way
# rebase built on top of it (materialise_template()/dta_template_provenance()/
# rebase_plan()/rebase_apply()). Reached via the app_env()/app_fn() harness in
# helper-shinyapp.R (see that file for why the app's helper files must be
# sourced into a private environment for testing).

# Build the index over a fixture root, invalidating the memoised index first
# (a memoised index leaking between tests is the most likely source of
# flakiness here) and using build_template_index() directly rather than the
# cached accessor, so no test's index can leak into another's via the shared
# TTL cache.
index_over <- function(root) {
  local_clean_template_env()
  app_fn("dta_template_index_invalidate")()
  withr::local_envvar(DTATOOLS_TEMPLATE_SOURCES = paste0("dir:", root))
  app_fn("build_template_index")()
}

# ---- Fixture family: `demo_ct` at 1.0 and 1.1 --------------------------------
#
# One creation template id, two versions, differing in exactly the metadata
# fields the rebase classification tests need to move independently:
#   header                      -- changes 1.0 -> 1.1 (template-only edits)
#   error_handling              -- changes 1.0 -> 1.1
#   supplier.affiliation.name   -- changes 1.0 -> 1.1
#   title, metadata.version     -- IDENTICAL across 1.0/1.1 (a stable baseline
#                                  a hand edit can be layered onto without a
#                                  template-side change muddying the picture)
# Each carries one trivial inline dataset entry (the same minimal shape the
# template_create.R test suite uses) so read_dta_creation_template()'s "must
# define at least one dataset" check is satisfied without depending on the
# dataset-template machinery this file has nothing to do with.
write_demo_ct <- function(root, version, header, error_handling, supplier_name,
                          title = "Ancestor Title") {
  path <- lib_path(root, paste0("demo_ct_", gsub("[.]", "_", version, fixed = FALSE), ".dta-template.yaml"))
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: demo_ct",
      sprintf('version: "%s"', version),
      "label: Demo CT",
      "base:",
      "  metadata:",
      sprintf('    title: "%s"', title),
      '    version: "1.0"',
      sprintf('    header: "%s"', header),
      sprintf('    error_handling: "%s"', error_handling),
      "    supplier:",
      "      affiliation:",
      sprintf('        name: "%s"', supplier_name),
      "datasets:",
      "  - id: mini_ds",
      "    type: file",
      "    files: { filename: mini.csv, type: csv }",
      "options: []"
    ),
    path
  )
  invisible(path)
}

# Both versions in one root -- the ordinary case, ancestor resolvable.
setup_demo_family <- function(root) {
  write_demo_ct(root, "1.0", header = "Header A", error_handling = "Standard handling", supplier_name = "ACME v1")
  write_demo_ct(root, "1.1", header = "Header B", error_handling = "Updated handling", supplier_name = "Template ACME v2")
  invisible(root)
}

# ONLY 1.1 -- for the missing-ancestor degradation test: a document recorded
# as built from 1.0, rebased through an index where 1.0 has since been pruned.
setup_demo_target_only <- function(root) {
  write_demo_ct(root, "1.1", header = "Header B", error_handling = "Updated handling", supplier_name = "Template ACME v2")
  invisible(root)
}

# Build the "current" document for the classification fixture: create it from
# demo_ct@1.0 (stamping REAL provenance, exactly like the "Create new from
# template" flow does), then layer on the three kinds of hand edit the
# classification tests need:
#   title           -- USER edits it; the template never touches it (1.0 and
#                      1.1 agree) -> keep_user.
#   error_handling  -- USER edits it to the SAME text 1.1 independently
#                      changes it to -> agree.
#   supplier.affiliation.name -- USER edits it to a THIRD value, different
#                      from both the ancestor's and 1.1's -> conflict.
#   header          -- left untouched by the user -> take_template (1.1
#                      changes it, current does not).
# `lineage` is injected directly onto the freshly-stamped provenance (via
# S7::prop(), the same route test-DTAMetaData-template.R uses) so the
# "preserving lineage" behaviour of rebase_plan()/rebase_apply() has something
# non-empty to actually preserve -- template_provenance() omits `lineage`
# entirely when it is character(0), which would make that assertion trivially
# true for the wrong reason.
build_demo_current <- function(idx, lineage = "grandparent_ct@1.0") {
  load_fn <- app_fn("load_template_definition")
  create_fn <- app_fn("create_dta_from_template")
  prov_fn <- app_fn("template_provenance")

  loaded <- load_fn("demo_ct@1.0", index = idx)
  testthat::expect_true(loaded$ok)

  prov <- prov_fn(loaded$value$def, loaded$value)
  built <- create_fn(loaded$value$def, loaded$value$path, selections = list(), index = idx, provenance = prov)
  testthat::expect_true(built$ok)

  dta <- built$value
  md <- DTAtools::metadata(dta)
  tpl <- S7::prop(md, "template")
  tpl$lineage <- lineage
  S7::prop(md, "template") <- tpl
  dta@metadata <- md

  # The three hand edits.
  md <- DTAtools::metadata(dta)
  S7::prop(md, "title") <- "User's Own Title"
  S7::prop(md, "error_handling") <- "Updated handling" # matches 1.1 exactly -> agree
  supplier <- S7::prop(md, "supplier")
  supplier$affiliation$name <- "User's ACME"
  S7::prop(md, "supplier") <- supplier
  dta@metadata <- md

  dta
}

# ---- dta_metadata_leaves() ---------------------------------------------------

test_that("dta_metadata_leaves() flattens nested paths, including array-style version_history", {
  md <- DTAtools::DTAMetaData(
    title = "T", version = "1.0", header = "H",
    supplier = list(affiliation = list(name = "Sup Name")),
    version_history = list(list(version = "0.9", date = as.Date("2024-01-01"), changes = "Initial"))
  )

  leaves <- app_fn("dta_metadata_leaves")(md)

  expect_equal(leaves[["title"]], "T")
  expect_equal(leaves[["header"]], "H")
  expect_equal(leaves[["supplier.affiliation.name"]], "Sup Name")
  expect_equal(leaves[["version_history.1.version"]], "0.9")
  expect_equal(leaves[["version_history.1.changes"]], "Initial")
})

test_that("dta_metadata_leaves() excludes template and import_issues", {
  md <- DTAtools::DTAMetaData(title = "T", version = "1.0")
  S7::prop(md, "template") <- list(id = "tpl", version = "1.0")

  leaves <- app_fn("dta_metadata_leaves")(md)

  expect_false(any(grepl("^template(\\.|$)", names(leaves))))
  expect_false(any(grepl("^import_issues(\\.|$)", names(leaves))))
  # Sanity: the exclusion did not also eat unrelated top-level fields.
  expect_equal(leaves[["title"]], "T")
})

test_that("dtatools_version is never a change: not a leaf, not a diff row", {
  # The app overwrites the stamp on every save, so a document loaded from an
  # older release and the same document saved now always differ in it. Reported,
  # it would head every version summary and put a conflict into every rebase.
  older <- DTAtools::DTAMetaData(title = "T", version = "1.0", dtatools_version = "0.0.1")
  newer <- DTAtools::DTAMetaData(title = "T", version = "1.0", dtatools_version = "9.9.9")

  expect_false(any(grepl("dtatools_version", names(app_fn("dta_metadata_leaves")(older)))))
  expect_identical(app_fn("dta_metadata_leaves")(older), app_fn("dta_metadata_leaves")(newer))

  diff <- app_fn("dta_diff")(
    DTAtools::DTA(datasets = list(), metadata = older),
    DTAtools::DTA(datasets = list(), metadata = newer)
  )
  expect_identical(nrow(diff$metadata), 0L)
})

# ---- dta_dataset_leaves() -----------------------------------------------------

test_that("dta_dataset_leaves() keys columns by id and is stable across a column insertion", {
  read_text <- app_fn("dta_read_yaml_text")

  before <- read_text(paste(
    "metadata:",
    "  title: DS Test",
    '  version: "1.0"',
    "datasets:",
    "  - id: ds1",
    "    type: tabular",
    "    files: { filename: a.csv, type: csv }",
    "    columns:",
    "      - { id: COL_A, label: A, type: SAS Char }",
    "      - { id: COL_B, label: B, type: SAS Char }",
    sep = "\n"
  ))
  after <- read_text(paste(
    "metadata:",
    "  title: DS Test",
    '  version: "1.0"',
    "datasets:",
    "  - id: ds1",
    "    type: tabular",
    "    files: { filename: a.csv, type: csv }",
    "    columns:",
    "      - { id: COL_A, label: A, type: SAS Char }",
    "      - { id: COL_NEW, label: New Col, type: SAS Char }",
    "      - { id: COL_B, label: B, type: SAS Char }",
    sep = "\n"
  ))
  expect_true(before$ok)
  expect_true(after$ok)

  leaves_before <- app_fn("dta_dataset_leaves")(before$value)
  leaves_after <- app_fn("dta_dataset_leaves")(after$value)

  expect_equal(leaves_before[["ds1.columns.COL_A.label"]], "A")
  expect_equal(leaves_before[["ds1.columns.COL_B.label"]], "B")
  # COL_B moved from position 2 to position 3 -- its own leaf must be
  # UNCHANGED by that shift, which a positional key would have broken.
  expect_equal(leaves_after[["ds1.columns.COL_B.label"]], leaves_before[["ds1.columns.COL_B.label"]])
  expect_equal(leaves_after[["ds1.columns.COL_NEW.label"]], "New Col")
})

# ---- dta_diff() ---------------------------------------------------------------

test_that("dta_diff() reports added/removed/changed and omits unchanged keys", {
  read_text <- app_fn("dta_read_yaml_text")

  a <- read_text(paste(
    "metadata:",
    "  title: Same Title",
    '  version: "1.0"',
    "  header: Header A",
    "  error_handling: Old Handling",
    "datasets:",
    "  - id: ds1",
    "    type: file",
    "    files: { filename: a.csv, type: csv }",
    sep = "\n"
  ))
  b <- read_text(paste(
    "metadata:",
    "  title: Same Title",
    '  version: "1.0"',
    "  header: Header Changed",
    "  authorized_for_corrections: New Person",
    "datasets:",
    "  - id: ds1",
    "    type: file",
    "    files: { filename: a.csv, type: csv }",
    sep = "\n"
  ))
  expect_true(a$ok)
  expect_true(b$ok)

  diff <- app_fn("dta_diff")(a$value, b$value)
  md_diff <- diff$metadata

  expect_false("title" %in% md_diff$key) # unchanged -- omitted

  header_row <- md_diff[md_diff$key == "header", , drop = FALSE]
  expect_equal(header_row$change, "changed")
  expect_equal(header_row$from, "Header A")
  expect_equal(header_row$to, "Header Changed")

  removed_row <- md_diff[md_diff$key == "error_handling", , drop = FALSE]
  expect_equal(removed_row$change, "removed")
  expect_equal(removed_row$from, "Old Handling")
  expect_true(is.na(removed_row$to))

  added_row <- md_diff[md_diff$key == "authorized_for_corrections", , drop = FALSE]
  expect_equal(added_row$change, "added")
  expect_true(is.na(added_row$from))
  expect_equal(added_row$to, "New Person")
})

# ---- rebase_plan(): three-way classification ---------------------------------

test_that("rebase_plan() classifies take_template / keep_user / agree / conflict correctly", {
  root <- withr::local_tempdir()
  setup_demo_family(root)
  idx <- index_over(root)

  current <- build_demo_current(idx)

  plan <- app_fn("rebase_plan")(current, "1.1", index = idx)

  expect_true(plan$ok)
  expect_equal(plan$from_version, "1.0")
  expect_equal(plan$to_version, "1.1")
  expect_true(plan$ancestor_available)

  changes <- plan$changes
  conflicts <- plan$conflicts

  header_row <- changes[changes$key == "header", , drop = FALSE]
  expect_equal(nrow(header_row), 1)
  expect_equal(header_row$resolution, "take_template")
  expect_equal(header_row$target, "Header B")

  title_row <- changes[changes$key == "title", , drop = FALSE]
  expect_equal(nrow(title_row), 1)
  expect_equal(title_row$resolution, "keep_user")
  expect_equal(title_row$current, "User's Own Title")

  eh_row <- changes[changes$key == "error_handling", , drop = FALSE]
  expect_equal(nrow(eh_row), 1)
  expect_equal(eh_row$resolution, "agree")

  # Both changed error_handling to the identical text -- NOT a conflict.
  expect_false("error_handling" %in% conflicts$key)

  supplier_row <- conflicts[conflicts$key == "supplier.affiliation.name", , drop = FALSE]
  expect_equal(nrow(supplier_row), 1)
  expect_equal(supplier_row$ancestor, "ACME v1")
  expect_equal(supplier_row$current, "User's ACME")
  expect_equal(supplier_row$target, "Template ACME v2")
})

# ---- rebase_plan(): missing / partial provenance -----------------------------

test_that("rebase_plan() gives a clear error for a document with no template provenance", {
  root <- withr::local_tempdir()
  setup_demo_family(root)
  idx <- index_over(root)

  dta <- app_fixture_dta() # a real DTA, never built from a template

  plan <- app_fn("rebase_plan")(dta, "1.1", index = idx)

  expect_false(plan$ok)
  expect_true(nzchar(plan$error))
  expect_match(flat_message(plan$error), "template provenance", ignore.case = TRUE)
})

test_that("rebase_option_answer() inverts single-path, value-keyed and boolean options", {
  answer <- app_fn("rebase_option_answer")
  md <- list(
    header = "Mine", blank = character(0),
    transmission = list(blinded = TRUE, blinded_description = "Kept blind")
  )

  expect_identical(answer(list(id = "h", target = "metadata.header"), md), "Mine")
  # Nothing to read back: the option falls back to its default.
  expect_null(answer(list(id = "b", target = "metadata.blank"), md))
  expect_null(answer(list(id = "m", target = "metadata.missing"), md))

  toggle <- list(
    id = "blind", type = "boolean",
    effects = list(
      "TRUE" = list(
        list(path = "metadata.transmission.blinded", value = TRUE),
        list(path = "metadata.transmission.blinded_description", value = "Kept blind")
      ),
      "FALSE" = list(
        list(path = "metadata.transmission.blinded", value = FALSE),
        list(path = "metadata.transmission.blinded_description", value = "")
      )
    )
  )
  expect_identical(answer(toggle, md), TRUE)
  md$transmission <- list(blinded = FALSE, blinded_description = "")
  expect_identical(answer(toggle, md), FALSE)
  # A document matching neither key cannot be told apart: default.
  md$transmission <- list(blinded = TRUE, blinded_description = "Edited")
  expect_null(answer(toggle, md))
})

test_that("rebase_derive_selections() reads options a variant choice contributes", {
  derive <- app_fn("rebase_derive_selections")
  def <- list(
    id = "v", version = "1.0", options = list(),
    variants = list(id = "platform", label = "Platform", choices = list(
      list(value = "a", label = "A", datasets = list("a.yaml"), options = list(
        list(id = "hdr", type = "text", target = "metadata.header")
      )),
      list(value = "b", label = "B", datasets = list("b.yaml"))
    ))
  )
  dta <- app_fixture_dta()
  md <- DTAtools::metadata(dta)
  S7::prop(md, "header") <- "Variant header"
  dta@metadata <- md
  prov <- list(id = "v", version = "1.0", variant = list(id = "platform", value = "a"))

  sel <- derive(dta, prov, list(def))
  expect_identical(sel$hdr, "Variant header")
  expect_identical(sel$platform, "a")
})

test_that("rebase_plan() re-derives option answers from the document, so they survive a rebase", {
  root <- withr::local_tempdir()
  # An option writing `header`, whose default moves between the versions.
  for (v in c("1.0", "1.1")) {
    writeLines(c(
      "kind: dta_creation_template",
      "id: opt_ct",
      sprintf('version: "%s"', v),
      "base:",
      "  metadata:",
      '    title: "T"',
      '    version: "1.0"',
      "datasets:",
      "  - id: mini_ds",
      "    type: file",
      "    files: { filename: mini.csv, type: csv }",
      "options:",
      "  - id: hdr",
      "    type: text",
      "    target: metadata.header",
      sprintf('    default: "Default %s"', v)
    ), lib_path(root, paste0("opt_ct_", sub(".", "_", v, fixed = TRUE), ".dta-template.yaml")))
  }
  idx <- index_over(root)

  loaded <- app_fn("load_template_definition")("opt_ct@1.0", index = idx)
  expect_true(loaded$ok)
  prov <- app_fn("template_provenance")(loaded$value$def, loaded$value)
  built <- app_fn("create_dta_from_template")(
    loaded$value$def, loaded$value$path,
    selections = list(hdr = "Chosen header"), index = idx, provenance = prov
  )
  expect_true(built$ok)
  expect_false("selections" %in% names(DTAtools::metadata(built$value)@template))

  plan <- app_fn("rebase_plan")(built$value, "1.1", index = idx)
  expect_true(plan$ok)
  # The author's answer is neither overwritten by 1.1's default nor a conflict.
  expect_false("header" %in% plan$conflicts$key)
  expect_false("header" %in% plan$changes$key[plan$changes$resolution == "take_template"])

  applied <- app_fn("rebase_apply")(built$value, plan, resolutions = list())
  expect_true(applied$ok)
  expect_identical(DTAtools::metadata(applied$value)@header, "Chosen header")
})

# ---- rebase_plan(): missing-ancestor degradation -----------------------------

test_that("rebase_plan() degrades to a two-way, all-conflicts comparison when the ancestor cannot be resolved", {
  full_root <- withr::local_tempdir()
  setup_demo_family(full_root)
  full_idx <- index_over(full_root)

  current <- build_demo_current(full_idx)

  target_only_root <- withr::local_tempdir()
  setup_demo_target_only(target_only_root)
  target_only_idx <- index_over(target_only_root)

  plan <- app_fn("rebase_plan")(current, "1.1", index = target_only_idx)

  expect_true(plan$ok)
  expect_false(plan$ancestor_available)
  expect_equal(nrow(plan$changes), 0) # no three-way classification is attempted

  # Every one of the four fields the user/template touched differently must
  # show up as a conflict -- including "header", which was cleanly
  # take_template-able in the three-way case above: with no ancestor, that
  # confidence is gone, and the task's own rule is "every differing key is a
  # conflict requiring an explicit choice".
  expect_true("header" %in% plan$conflicts$key)
  expect_true("title" %in% plan$conflicts$key)
  expect_true("supplier.affiliation.name" %in% plan$conflicts$key)

  header_row <- plan$conflicts[plan$conflicts$key == "header", , drop = FALSE]
  expect_true(is.na(header_row$ancestor))
  expect_equal(header_row$current, "Header A")
  expect_equal(header_row$target, "Header B")

  # error_handling: current and target happen to agree ("Updated handling")
  # even in degraded mode -- that is still not a difference, and must not be
  # reported as a conflict just because the ancestor is unknown.
  expect_false("error_handling" %in% plan$conflicts$key)
})

# ---- rebase_apply() -----------------------------------------------------------

test_that("rebase_apply() with every conflict resolved applies correctly, appends history, and updates provenance", {
  root <- withr::local_tempdir()
  setup_demo_family(root)
  idx <- index_over(root)

  current <- build_demo_current(idx)
  plan <- app_fn("rebase_plan")(current, "1.1", index = idx)
  expect_true(plan$ok)

  applied <- app_fn("rebase_apply")(
    current, plan,
    resolutions = list("supplier.affiliation.name" = "target")
  )

  expect_true(applied$ok)
  md <- DTAtools::metadata(applied$value)

  expect_equal(md@header, "Header B") # take_template
  expect_equal(md@title, "User's Own Title") # keep_user, untouched
  expect_equal(md@error_handling, "Updated handling") # agree
  expect_equal(md@supplier$affiliation$name, "Template ACME v2") # conflict -> target

  expect_length(md@version_history, 1)
  expect_equal(md@version_history[[1]]$version, "1.1")
  expect_true(nzchar(md@version_history[[1]]$changes))

  expect_equal(md@template$id, "demo_ct")
  expect_equal(md@template$version, "1.1")
  expect_equal(md@template$lineage, "grandparent_ct@1.0") # preserved, not re-derived
})

test_that("rebase_apply() errors on an unresolved conflict and leaves the input DTA untouched", {
  root <- withr::local_tempdir()
  setup_demo_family(root)
  idx <- index_over(root)

  current <- build_demo_current(idx)
  plan <- app_fn("rebase_plan")(current, "1.1", index = idx)
  expect_true(plan$ok)

  before_header <- DTAtools::metadata(current)@header
  before_template_version <- DTAtools::metadata(current)@template$version
  before_history_len <- length(DTAtools::metadata(current)@version_history)

  applied <- app_fn("rebase_apply")(current, plan, resolutions = list())

  expect_false(applied$ok)
  expect_true(nzchar(applied$error))
  expect_match(flat_message(applied$error), "supplier.affiliation.name", fixed = TRUE)

  # `current` itself -- the object the caller still holds -- must be
  # byte-for-byte what it was before the failed call: a half-applied rebase
  # would silently corrupt a signed specification.
  after_md <- DTAtools::metadata(current)
  expect_equal(after_md@header, before_header)
  expect_equal(after_md@template$version, before_template_version)
  expect_length(after_md@version_history, before_history_len)
  expect_equal(after_md@title, "User's Own Title")
})

test_that("a rebase round-trips through dta_to_yaml_text() / dta_read_yaml_text(), including the updated provenance", {
  root <- withr::local_tempdir()
  setup_demo_family(root)
  idx <- index_over(root)

  current <- build_demo_current(idx)
  plan <- app_fn("rebase_plan")(current, "1.1", index = idx)
  expect_true(plan$ok)

  applied <- app_fn("rebase_apply")(
    current, plan,
    resolutions = list("supplier.affiliation.name" = "current")
  )
  expect_true(applied$ok)

  serialized <- app_fn("dta_to_yaml_text")(applied$value)
  expect_true(serialized$ok)

  round <- app_fn("dta_read_yaml_text")(serialized$value)
  expect_true(round$ok)

  rt_md <- DTAtools::metadata(round$value)
  expect_equal(rt_md@template$id, "demo_ct")
  expect_equal(rt_md@template$version, "1.1")
  expect_equal(rt_md@template$lineage, "grandparent_ct@1.0")
  expect_equal(rt_md@header, "Header B")
  expect_equal(rt_md@supplier$affiliation$name, "User's ACME") # resolved to "current"
  expect_length(rt_md@version_history, 1)
  expect_equal(rt_md@version_history[[1]]$version, "1.1")
})

# ---- materialise_template() / dta_template_provenance() ---------------------

test_that("materialise_template() rebuilds exactly what the template would produce", {
  root <- withr::local_tempdir()
  setup_demo_family(root)
  idx <- index_over(root)

  res <- app_fn("materialise_template")("demo_ct@1.0", index = idx, selections = list())

  expect_true(res$ok)
  md <- DTAtools::metadata(res$value)
  expect_equal(md@header, "Header A")
  expect_equal(md@supplier$affiliation$name, "ACME v1")
})

test_that("materialise_template() reports a clear, non-throwing error for an unresolvable ref", {
  root <- withr::local_tempdir()
  setup_demo_family(root)
  idx <- index_over(root)

  res <- app_fn("materialise_template")("demo_ct@9.9", index = idx, selections = list())

  expect_false(res$ok)
  expect_null(res$value)
  expect_true(nzchar(res$error))
})

test_that("dta_template_provenance() returns NULL when absent and the record when present", {
  fn <- app_fn("dta_template_provenance")

  plain <- app_fixture_dta()
  expect_null(fn(plain))

  root <- withr::local_tempdir()
  setup_demo_family(root)
  idx <- index_over(root)
  current <- build_demo_current(idx)

  prov <- fn(current)
  expect_equal(prov$id, "demo_ct")
  expect_equal(prov$version, "1.0")
})

# ---- version_history is never rebased ---------------------------------------

# A template family whose base.metadata carries a version_history block, with
# the entry's `version` tracking the template version. This is exactly what the
# packaged biomarker_gf template does via `version: "${version}"`, and it is the
# shape that produces a `version_history.1.version` leaf on any rebase.
write_vh_ct <- function(root, version, header) {
  path <- lib_path(root, sprintf("vh_ct_%s.dta-template.yaml", gsub("[.]", "_", version)))
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: vh_ct",
      sprintf('version: "%s"', version),
      "label: VH CT",
      "base:",
      "  metadata:",
      '    title: "VH Title"',
      sprintf('    version: "%s"', version),
      sprintf('    header: "%s"', header),
      "    version_history:",
      sprintf('      - version: "%s"', version),
      '        date: "2026-01-01"',
      '        changes: "Initial template-generated version"',
      "datasets:",
      "  - id: mini_ds",
      "    type: file",
      "    files: { filename: mini.csv, type: csv }",
      "options: []"
    ),
    path
  )
  invisible(path)
}

# Build a document from vh_ct@1.0 WITH provenance -- rebase_plan() requires it,
# and materialise_template() deliberately does not stamp any (it rebuilds what a
# template would produce, which is not the same thing as a saved document).
build_vh_current <- function(idx) {
  loaded <- app_fn("load_template_definition")("vh_ct@1.0", index = idx)
  testthat::expect_true(loaded$ok)
  prov <- app_fn("template_provenance")(loaded$value$def, loaded$value)
  built <- app_fn("create_dta_from_template")(
    loaded$value$def, loaded$value$path,
    selections = list(), index = idx, provenance = prov
  )
  testthat::expect_true(built$ok)
  built$value
}

test_that("list_set_path() writes a positional version_history key into the entry it names", {
  # The leaf key is positional -- `version_history.1.version`. list_set_path()
  # used to index a list by NAME, so writing that key did not update entry one:
  # it APPENDED a second, stub entry literally named "1" holding only that
  # field. It now addresses the position, which is what lets a rebase write any
  # other array (a supplier's contacts) at all. version_history stays out of a
  # rebase for its MEANING (next test), not because it cannot be written.
  set_path <- app_fn("list_set_path")
  vh <- list(list(version = "1.0", date = "2026-01-01", changes = "Initial"))

  updated <- set_path(vh, c("1", "version"), "1.1")

  expect_length(updated, 1)
  expect_null(names(updated))
  expect_equal(updated[[1]], list(version = "1.1", date = "2026-01-01", changes = "Initial"))
})

test_that("rebase_plan() never offers a version_history key as a change or conflict", {
  local_clean_template_env()
  root <- withr::local_tempdir()
  write_vh_ct(root, "1.0", "Old Header")
  write_vh_ct(root, "1.1", "New Header")
  idx <- index_over(root)

  current <- build_vh_current(idx)

  plan <- app_fn("rebase_plan")(current, "1.1", index = idx)
  expect_true(plan$ok)

  # The template really does move this field between versions -- so the guard
  # is doing work here, not passing vacuously.
  expect_true(any(grepl("^version_history", plan$not_rebased$key)))

  # ...and it reaches neither list a caller can act on.
  expect_false(any(grepl("^version_history", plan$changes$key)))
  expect_false(any(grepl("^version_history", plan$conflicts$key)))

  # The ordinary field still rebases normally, so the exclusion is targeted.
  expect_true("header" %in% plan$changes$key)
})

test_that("rebase_apply() leaves the existing version history intact and appends to it", {
  local_clean_template_env()
  root <- withr::local_tempdir()
  write_vh_ct(root, "1.0", "Old Header")
  write_vh_ct(root, "1.1", "New Header")
  idx <- index_over(root)

  current <- build_vh_current(idx)
  before <- DTAtools::metadata(current)@version_history
  expect_length(before, 1)

  plan <- app_fn("rebase_plan")(current, "1.1", index = idx)
  applied <- app_fn("rebase_apply")(current, plan, resolutions = list())
  expect_true(applied$ok)
  out <- applied$value

  after <- DTAtools::metadata(out)@version_history
  # Exactly one entry added, and the original is untouched -- a rebase is a new
  # event in this document's history, never a rewrite of what already happened.
  expect_length(after, length(before) + 1L)
  expect_equal(after[[1]], before[[1]])
  # No stub entry named "1": a rebase appends one entry to the history.
  expect_null(names(after))
})

test_that("rebase keeps the document's own mixins, as it keeps its lineage", {
  root <- withr::local_tempdir()
  setup_demo_family(root)
  idx <- index_over(root)

  current <- build_demo_current(idx)
  md <- DTAtools::metadata(current)
  tpl <- S7::prop(md, "template")
  # The target templates (1.0 and 1.1) have no mixins at all, so anything the
  # document keeps can only have come from the document.
  tpl$mixins <- c("doc_mixin_a@1.0", "doc_mixin_b@2.0")
  S7::prop(md, "template") <- tpl
  current@metadata <- md

  plan <- app_fn("rebase_plan")(current, "1.1", index = idx)
  expect_true(plan$ok)
  expect_identical(
    plan$target_provenance$mixins,
    c("doc_mixin_a@1.0", "doc_mixin_b@2.0")
  )

  applied <- app_fn("rebase_apply")(
    current, plan,
    resolutions = list("supplier.affiliation.name" = "target")
  )
  expect_true(applied$ok)
  rebased <- DTAtools::metadata(applied$value)@template
  expect_identical(rebased$version, "1.1")
  expect_identical(rebased$mixins, c("doc_mixin_a@1.0", "doc_mixin_b@2.0"))
  expect_identical(rebased$lineage, "grandparent_ct@1.0")
})

test_that("a document without mixins rebases to one without a mixins key", {
  root <- withr::local_tempdir()
  setup_demo_family(root)
  idx <- index_over(root)

  current <- build_demo_current(idx)
  plan <- app_fn("rebase_plan")(current, "1.1", index = idx)
  expect_true(plan$ok)
  applied <- app_fn("rebase_apply")(
    current, plan,
    resolutions = list("supplier.affiliation.name" = "target")
  )
  expect_true(applied$ok)
  expect_false("mixins" %in% names(DTAtools::metadata(applied$value)@template))
})

test_that("rebase_plan() answers a study token from the document's own study identity", {
  root <- withr::local_tempdir()
  # No option asks for the study identity: the document got it by carry-over,
  # so the target version can only resolve ${study.id} from the document.
  for (v in c("1.0", "1.1")) {
    writeLines(c(
      "kind: dta_creation_template",
      "id: stu_ct",
      sprintf('version: "%s"', v),
      "base:",
      "  metadata:",
      '    title: "T"',
      sprintf('    header: "Header %s"', v),
      "datasets:",
      "  - id: stu_ds",
      "    type: tabular",
      "    files: { filename: '^s${study.id}_[0-9]+\\.csv$', pattern: true, type: csv }",
      "    columns:",
      "      - { id: STUDYID, type: SAS Char, values: '${study.id}' }"
    ), lib_path(root, paste0("stu_ct_", sub(".", "_", v, fixed = TRUE), ".dta-template.yaml")))
  }
  idx <- index_over(root)

  loaded <- app_fn("load_template_definition")("stu_ct@1.0", index = idx)
  expect_true(loaded$ok, info = loaded$error)
  source_md <- DTAtools::DTAMetaData(study = list(id = "1199.187", protocol_id = "P-1"))
  built <- app_fn("create_dta_from_template")(
    loaded$value$def, loaded$value$path,
    selections = list(), index = idx,
    carry_over = list(metadata = source_md, fields = "study"),
    provenance = app_fn("template_provenance")(loaded$value$def, loaded$value)
  )
  expect_true(built$ok, info = built$error)
  expect_identical(DTAtools::metadata(built$value)@study$id, "1199.187")

  # Without the document's identity the target cannot be built at all.
  bare <- app_fn("materialise_template")("stu_ct@1.1", idx, list())
  expect_false(bare$ok)

  plan <- app_fn("rebase_plan")(built$value, "1.1", index = idx)
  expect_true(plan$ok, info = plan$error)
  # The dataset is identical on all three sides, so nothing is a conflict; the
  # template's header moves, and the carried study identity stays the user's.
  expect_identical(nrow(plan$conflicts), 0L)
  res <- stats::setNames(plan$changes$resolution, plan$changes$key)
  expect_identical(
    res[order(names(res))],
    c(header = "take_template", study.id = "keep_user", study.protocol_id = "keep_user")
  )

  applied <- app_fn("rebase_apply")(built$value, plan, resolutions = list())
  expect_true(applied$ok, info = applied$error)
  expect_identical(DTAtools::metadata(applied$value)@header, "Header 1.1")
  f <- DTAtools::datasets(applied$value)[["stu_ds"]]@files[[1]]
  expect_identical(f@filename, "^s1199\\.187_[0-9]+\\.csv$")
})

# ---- a required party slot ----------------------------------------------------

# A creation template whose supplier is a required party slot. validate_template()
# fills such a slot with the first suitable profile in its dry run and passes the
# template; the rebase builds the target and the ancestor the same way, so it
# does not stop at "Party slot ... is required".
write_required_slot_rb <- function(root, version, header, slot = TRUE, allow = character(0)) {
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: req_rb",
      sprintf('version: "%s"', version),
      "label: Required slot",
      "base:",
      "  metadata:",
      '    title: "Required Title"',
      sprintf('    header: "%s"', header),
      if (slot) {
        c(
          "party_slots:",
          "  - id: supplier_choice",
          "    target: metadata.supplier",
          "    role: supplier",
          "    required: true",
          if (length(allow) > 0) sprintf("    profiles: [%s]", paste(allow, collapse = ", "))
        )
      },
      "datasets:",
      "  - id: mini_ds",
      "    type: file",
      "    files: { filename: mini.csv, type: csv }",
      "options: []"
    ),
    lib_path(root, paste0("req_rb_", gsub("[.]", "_", version), ".dta-template.yaml"))
  )
}

write_rb_party <- function(root, id, label) {
  writeLines(
    c(
      "kind: dta_party_profile", paste0("id: ", id), 'version: "1.0"', "role: supplier",
      paste0("label: ", label), "affiliation:", paste0("  name: ", label)
    ),
    lib_path(root, paste0(id, ".dta-party.yaml"))
  )
}

# The document as the app makes it: from req_rb@1.0 with the supplier the author
# chose, provenance stamped.
build_required_slot_current <- function(idx, party) {
  loaded <- app_fn("load_template_definition")("req_rb@1.0", index = idx)
  testthat::expect_true(loaded$ok)
  built <- app_fn("create_dta_from_template")(
    loaded$value$def, loaded$value$path,
    selections = list(), index = idx,
    party_selections = if (!is.null(party)) list(supplier_choice = party),
    provenance = app_fn("template_provenance")(loaded$value$def, loaded$value)
  )
  testthat::expect_true(built$ok, info = built$error)
  built$value
}

test_that("a template with a required party slot can be rebased, and the document keeps the supplier its author chose", {
  root <- withr::local_tempdir()
  write_required_slot_rb(root, "1.0", "Header A")
  write_required_slot_rb(root, "1.1", "Header B")
  # By label the picker lists Alpha first; the document's author chose Beta.
  write_rb_party(root, "p_alpha", "Alpha Labs")
  write_rb_party(root, "p_beta", "Beta Corp")
  idx <- index_over(root)
  current <- build_required_slot_current(idx, "p_beta")
  expect_equal(DTAtools::metadata(current)@supplier$affiliation$name, "Beta Corp")

  plan <- app_fn("rebase_plan")(current, "1.1", index = idx)

  expect_true(plan$ok, info = plan$error)
  expect_true(plan$ancestor_available)
  expect_equal(plan$changes$key[plan$changes$resolution == "take_template"], "header")
  expect_equal(nrow(plan$conflicts), 0)

  applied <- app_fn("rebase_apply")(current, plan, resolutions = list())
  expect_true(applied$ok, info = applied$error)
  md <- DTAtools::metadata(applied$value)
  expect_equal(md@header, "Header B")
  # The template never knew which supplier the author picked; the rebase must
  # not replace it with the stand-in the builds used.
  expect_equal(md@supplier$affiliation$name, "Beta Corp")
  # What the supplier slot fills is the author's own choice, so the plan lists
  # it as not rebased instead of reporting "you changed the supplier".
  expect_false(any(grepl("^supplier", plan$changes$key)))
  expect_true(any(grepl("^supplier", plan$not_rebased$key)))
})

test_that("a supplier a new version starts to REQUIRE is not filled in with the stand-in profile", {
  root <- withr::local_tempdir()
  write_required_slot_rb(root, "1.0", "Header A", slot = FALSE)
  write_required_slot_rb(root, "1.1", "Header B")
  write_rb_party(root, "p_alpha", "Alpha Labs")
  idx <- index_over(root)
  current <- build_required_slot_current(idx, party = NULL)
  expect_length(DTAtools::metadata(current)@supplier, 0)

  plan <- app_fn("rebase_plan")(current, "1.1", index = idx)

  expect_true(plan$ok, info = plan$error)
  expect_false(any(grepl("^supplier", c(plan$changes$key, plan$conflicts$key))))
  applied <- app_fn("rebase_apply")(current, plan, resolutions = list())
  expect_true(applied$ok, info = applied$error)
  md <- DTAtools::metadata(applied$value)
  expect_equal(md@header, "Header B")
  # Nobody chose Alpha Labs; a rebase has no way to, so the document is left
  # without a supplier for its author to fill in.
  expect_length(md@supplier, 0)
})

test_that("a supplier the author chose survives a new version that no longer has the slot", {
  root <- withr::local_tempdir()
  write_required_slot_rb(root, "1.0", "Header A")
  write_required_slot_rb(root, "1.1", "Header B", slot = FALSE)
  write_rb_party(root, "p_alpha", "Alpha Labs")
  idx <- index_over(root)
  # The author chose the very profile the ancestor build stood in with, so the
  # document equals the ancestor on every supplier leaf and the target (no
  # supplier at all) would, compared leaf by leaf, take it away.
  current <- build_required_slot_current(idx, "p_alpha")

  plan <- app_fn("rebase_plan")(current, "1.1", index = idx)

  expect_true(plan$ok, info = plan$error)
  expect_false(any(grepl("^supplier", c(plan$changes$key, plan$conflicts$key))))
  applied <- app_fn("rebase_apply")(current, plan, resolutions = list())
  expect_true(applied$ok, info = applied$error)
  expect_equal(DTAtools::metadata(applied$value)@header, "Header B")
  expect_equal(DTAtools::metadata(applied$value)@supplier$affiliation$name, "Alpha Labs")
})

test_that("a supplier the author chose survives a new version that narrows the profiles the slot offers", {
  root <- withr::local_tempdir()
  write_required_slot_rb(root, "1.0", "Header A", allow = c("p_alpha", "p_beta"))
  write_required_slot_rb(root, "1.1", "Header B", allow = "p_beta")
  write_rb_party(root, "p_alpha", "Alpha Labs")
  write_rb_party(root, "p_beta", "Beta Corp")
  idx <- index_over(root)
  # The stand-in is Alpha for 1.0 but Beta for 1.1; the author chose Alpha.
  current <- build_required_slot_current(idx, "p_alpha")

  plan <- app_fn("rebase_plan")(current, "1.1", index = idx)

  expect_true(plan$ok, info = plan$error)
  expect_false(any(grepl("^supplier", c(plan$changes$key, plan$conflicts$key))))
  applied <- app_fn("rebase_apply")(current, plan, resolutions = list())
  expect_true(applied$ok, info = applied$error)
  expect_equal(DTAtools::metadata(applied$value)@supplier$affiliation$name, "Alpha Labs")
})

test_that("a rebase of a required-slot template stops, saying so, when no profile can fill the slot", {
  root <- withr::local_tempdir()
  write_required_slot_rb(root, "1.0", "Header A")
  write_required_slot_rb(root, "1.1", "Header B")
  write_rb_party(root, "p_alpha", "Alpha Labs")
  idx <- index_over(root)
  current <- build_required_slot_current(idx, "p_alpha")
  # The profile is withdrawn from the directory after the document was made.
  unlink(lib_path(root, "p_alpha.dta-party.yaml"))
  idx <- index_over(root)

  plan <- app_fn("rebase_plan")(current, "1.1", index = idx)

  expect_false(plan$ok)
  expect_match(gsub("\\s+", " ", plan$error), "is required", fixed = TRUE)
})

# ---- positional metadata keys -------------------------------------------------

# supplier.contacts is an array of records, so its leaves are keyed by position
# (`supplier.contacts.1.email`). A rebase writes a leaf back through
# list_set_path(); before it understood positions it appended an element
# literally named "1" holding that one field.
write_contacts_ct <- function(root, version, contacts) {
  lines <- unlist(lapply(contacts, function(ct) {
    c(
      paste0("        - name: ", ct[["name"]]),
      paste0("          email: ", ct[["email"]])
    )
  }))
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: ct_contacts",
      sprintf('version: "%s"', version),
      "label: Contacts",
      "base:",
      "  metadata:",
      '    title: "Contacts Title"',
      "    supplier:",
      "      contacts:",
      lines,
      "datasets:",
      "  - id: mini_ds",
      "    type: file",
      "    files: { filename: mini.csv, type: csv }",
      "options: []"
    ),
    lib_path(root, paste0("ct_contacts_", gsub("[.]", "_", version), ".dta-template.yaml"))
  )
}

contact <- function(name, email) c(name = name, email = email)

build_contacts_current <- function(idx) {
  loaded <- app_fn("load_template_definition")("ct_contacts@1.0", index = idx)
  testthat::expect_true(loaded$ok)
  built <- app_fn("create_dta_from_template")(
    loaded$value$def, loaded$value$path,
    selections = list(), index = idx,
    provenance = app_fn("template_provenance")(loaded$value$def, loaded$value)
  )
  testthat::expect_true(built$ok, info = built$error)
  built$value
}

# The contacts of a document as plain name/email pairs, whatever order the
# fields of one record were written in.
contacts_of <- function(dta) {
  contacts <- DTAtools::metadata(dta)@supplier$contacts
  lapply(contacts, function(ct) ct[c("name", "email")])
}

test_that("rebasing a changed contact field updates that contact instead of appending a record named '1'", {
  root <- withr::local_tempdir()
  write_contacts_ct(root, "1.0", list(contact("Data Desk", "dd@acme.com")))
  write_contacts_ct(root, "1.1", list(contact("Data Desk", "desk@acme.com")))
  idx <- index_over(root)
  current <- build_contacts_current(idx)

  plan <- app_fn("rebase_plan")(current, "1.1", index = idx)
  expect_true(plan$ok, info = plan$error)
  expect_equal(plan$changes$key[plan$changes$resolution == "take_template"], "supplier.contacts.1.email")

  applied <- app_fn("rebase_apply")(current, plan, resolutions = list())
  expect_true(applied$ok, info = applied$error)
  contacts <- DTAtools::metadata(applied$value)@supplier$contacts
  expect_null(names(contacts))
  expect_length(contacts, 1)
  expect_equal(contacts[[1]]$name, "Data Desk")
  expect_equal(contacts[[1]]$email, "desk@acme.com")
})

test_that("the rebased contacts are written to YAML as a sequence of records, and read back as one", {
  root <- withr::local_tempdir()
  write_contacts_ct(root, "1.0", list(contact("Data Desk", "dd@acme.com")))
  write_contacts_ct(root, "1.1", list(contact("Data Desk", "desk@acme.com"), contact("Backup", "bk@acme.com")))
  idx <- index_over(root)
  current <- build_contacts_current(idx)

  plan <- app_fn("rebase_plan")(current, "1.1", index = idx)
  applied <- app_fn("rebase_apply")(current, plan, resolutions = list())
  expect_true(applied$ok, info = applied$error)

  # What the app saves, read the way the file would be read by anyone else.
  text <- app_fn("dta_to_yaml_text")(applied$value)
  expect_true(text$ok, info = text$error)
  contacts <- yaml::yaml.load(text$value)$metadata$supplier$contacts
  expect_null(names(contacts))
  expect_equal(
    lapply(contacts, function(ct) ct[c("name", "email")]),
    list(
      list(name = "Data Desk", email = "desk@acme.com"),
      list(name = "Backup", email = "bk@acme.com")
    )
  )
})

test_that("a contact the new template version adds is appended whole, one record, in order", {
  root <- withr::local_tempdir()
  write_contacts_ct(root, "1.0", list(contact("Data Desk", "dd@acme.com")))
  write_contacts_ct(root, "1.1", list(
    contact("Data Desk", "dd@acme.com"), contact("Backup", "bk@acme.com"), contact("Third", "t@acme.com")
  ))
  idx <- index_over(root)
  current <- build_contacts_current(idx)

  plan <- app_fn("rebase_plan")(current, "1.1", index = idx)
  applied <- app_fn("rebase_apply")(current, plan, resolutions = list())

  expect_true(applied$ok, info = applied$error)
  expect_null(names(DTAtools::metadata(applied$value)@supplier$contacts))
  expect_equal(contacts_of(applied$value), list(
    list(name = "Data Desk", email = "dd@acme.com"),
    list(name = "Backup", email = "bk@acme.com"),
    list(name = "Third", email = "t@acme.com")
  ))
})

test_that("a contact the new template version drops is removed whole, and no empty record is left behind", {
  root <- withr::local_tempdir()
  write_contacts_ct(root, "1.0", list(
    contact("Data Desk", "dd@acme.com"), contact("Backup", "bk@acme.com"), contact("Third", "t@acme.com")
  ))
  write_contacts_ct(root, "1.1", list(contact("Data Desk", "dd@acme.com")))
  idx <- index_over(root)
  current <- build_contacts_current(idx)

  plan <- app_fn("rebase_plan")(current, "1.1", index = idx)
  applied <- app_fn("rebase_apply")(current, plan, resolutions = list())

  expect_true(applied$ok, info = applied$error)
  expect_equal(contacts_of(applied$value), list(list(name = "Data Desk", email = "dd@acme.com")))
})

test_that("a hand edit to one field of a contact survives a template change to another field of it", {
  root <- withr::local_tempdir()
  write_contacts_ct(root, "1.0", list(contact("Data Desk", "dd@acme.com")))
  write_contacts_ct(root, "1.1", list(contact("Data Desk", "desk@acme.com")))
  idx <- index_over(root)
  current <- build_contacts_current(idx)
  md <- DTAtools::metadata(current)
  supplier <- md@supplier
  supplier$contacts[[1]]$name <- "Jane Doe"
  md@supplier <- supplier
  current@metadata <- md

  plan <- app_fn("rebase_plan")(current, "1.1", index = idx)
  applied <- app_fn("rebase_apply")(current, plan, resolutions = list())

  expect_true(applied$ok, info = applied$error)
  expect_equal(contacts_of(applied$value), list(list(name = "Jane Doe", email = "desk@acme.com")))
})

test_that("a conflict on a contact field is written to the contact when resolved to the template", {
  root <- withr::local_tempdir()
  write_contacts_ct(root, "1.0", list(contact("Data Desk", "dd@acme.com")))
  write_contacts_ct(root, "1.1", list(contact("Data Desk", "desk@acme.com")))
  idx <- index_over(root)
  current <- build_contacts_current(idx)
  md <- DTAtools::metadata(current)
  supplier <- md@supplier
  supplier$contacts[[1]]$email <- "mine@acme.com"
  md@supplier <- supplier
  current@metadata <- md

  plan <- app_fn("rebase_plan")(current, "1.1", index = idx)
  expect_equal(plan$conflicts$key, "supplier.contacts.1.email")

  to_template <- app_fn("rebase_apply")(current, plan, list(supplier.contacts.1.email = "target"))
  expect_true(to_template$ok, info = to_template$error)
  expect_equal(contacts_of(to_template$value), list(list(name = "Data Desk", email = "desk@acme.com")))

  keep_mine <- app_fn("rebase_apply")(current, plan, list(supplier.contacts.1.email = "current"))
  expect_true(keep_mine$ok, info = keep_mine$error)
  expect_equal(contacts_of(keep_mine$value), list(list(name = "Data Desk", email = "mine@acme.com")))
})

test_that("a conflict resolved to the template and an addition after it are written in position order", {
  # The author removed contact 2 of the ancestor's two; the new version changes
  # that contact's email AND adds a third. Contact 2 comes back through the
  # conflict (resolved to the template), so contact 3 can only be appended once
  # it has: written the other way round, position 3 would leave a gap.
  root <- withr::local_tempdir()
  write_contacts_ct(root, "1.0", list(contact("Data Desk", "dd@acme.com"), contact("Backup", "bk@acme.com")))
  write_contacts_ct(root, "1.1", list(
    contact("Data Desk", "dd@acme.com"), contact("Backup", "bk2@acme.com"), contact("Third", "t@acme.com")
  ))
  idx <- index_over(root)
  current <- build_contacts_current(idx)
  md <- DTAtools::metadata(current)
  supplier <- md@supplier
  supplier$contacts <- supplier$contacts[1]
  md@supplier <- supplier
  current@metadata <- md

  plan <- app_fn("rebase_plan")(current, "1.1", index = idx)
  expect_true(plan$ok, info = plan$error)
  expect_equal(plan$conflicts$key, "supplier.contacts.2.email")

  applied <- app_fn("rebase_apply")(current, plan, list(supplier.contacts.2.email = "target"))

  expect_true(applied$ok, info = applied$error)
  got <- DTAtools::metadata(applied$value)@supplier$contacts
  expect_null(names(got))
  expect_length(got, 3)
  expect_equal(got[[1]][c("name", "email")], list(name = "Data Desk", email = "dd@acme.com"))
  expect_equal(got[[2]]$email, "bk2@acme.com")
  expect_equal(got[[3]][c("name", "email")], list(name = "Third", email = "t@acme.com"))
})

test_that("a rebase that would leave a gap in the contacts fails, naming the position, and writes nothing", {
  # The author removed contact 2 of the ancestor's two; the new version keeps it
  # and adds a third. The removal is the author's and stands (keep_user), so
  # contact 3 would land at position 3 of a list of one.
  root <- withr::local_tempdir()
  both <- list(contact("Data Desk", "dd@acme.com"), contact("Backup", "bk@acme.com"))
  write_contacts_ct(root, "1.0", both)
  write_contacts_ct(root, "1.1", c(both, list(contact("Third", "t@acme.com"))))
  idx <- index_over(root)
  current <- build_contacts_current(idx)
  md <- DTAtools::metadata(current)
  supplier <- md@supplier
  supplier$contacts <- supplier$contacts[1]
  md@supplier <- supplier
  current@metadata <- md
  before <- contacts_of(current)

  plan <- app_fn("rebase_plan")(current, "1.1", index = idx)
  expect_true(plan$ok, info = plan$error)
  applied <- app_fn("rebase_apply")(current, plan, resolutions = list())

  expect_false(applied$ok)
  expect_match(gsub("\\s+", " ", applied$error), "position 3", fixed = TRUE)
  expect_equal(contacts_of(current), before)
})

test_that("positions past nine are written in numeric order, so ten contacts rebase as one list", {
  root <- withr::local_tempdir()
  base <- lapply(1:2, function(i) contact(paste0("C", i), paste0("c", i, "@acme.com")))
  more <- lapply(1:11, function(i) contact(paste0("C", i), paste0("c", i, "@acme.com")))
  write_contacts_ct(root, "1.0", base)
  write_contacts_ct(root, "1.1", more)
  idx <- index_over(root)
  current <- build_contacts_current(idx)

  plan <- app_fn("rebase_plan")(current, "1.1", index = idx)
  applied <- app_fn("rebase_apply")(current, plan, resolutions = list())

  expect_true(applied$ok, info = applied$error)
  got <- contacts_of(applied$value)
  expect_length(got, 11)
  expect_equal(vapply(got, `[[`, "", "name"), paste0("C", 1:11))
  expect_equal(vapply(got, `[[`, "", "email"), paste0("c", 1:11, "@acme.com"))
})

# ---- a vocabulary slot that must be filled --------------------------------------

# The vocabulary counterpart of a required party slot: `min: 1` and no default
# means "the author must pick", so a build nobody answers has to pick for them
# or it stops at "requires at least 1 selection".
write_min_vocab_ct <- function(root, version, header) {
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: vocab_rb",
      sprintf('version: "%s"', version),
      "label: Vocabulary slot",
      "base:",
      "  metadata:",
      '    title: "Vocab Title"',
      sprintf('    header: "%s"', header),
      "datasets:",
      "  - id: ds",
      "    name: ds",
      "    type: tabular",
      "    files: { filename: a.csv, type: csv }",
      "    columns:",
      "      - { id: VISIT, type: SAS Char }",
      "    rules: []",
      "vocabulary_slots:",
      "  - id: visit_terms",
      "    target: datasets.ds.columns.VISIT.values",
      "    vocabulary: visit@1.0",
      "    mode: closed",
      "    min: 1"
    ),
    lib_path(root, paste0("vocab_rb_", gsub("[.]", "_", version), ".dta-template.yaml"))
  )
}

test_that("a template whose vocabulary slot must be filled can be rebased", {
  root <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_vocabulary", "id: visit", 'version: "1.0"', "label: Visits",
      "terms:", "  - code: SCR", "  - code: EOT"
    ),
    lib_path(root, "visit.dta-vocabulary.yaml")
  )
  write_min_vocab_ct(root, "1.0", "Header A")
  write_min_vocab_ct(root, "1.1", "Header B")
  idx <- index_over(root)
  loaded <- app_fn("load_template_definition")("vocab_rb@1.0", index = idx)
  expect_true(loaded$ok)
  built <- app_fn("create_dta_from_template")(
    loaded$value$def, loaded$value$path,
    selections = list(), index = idx, vocab_selections = list(visit_terms = "EOT"),
    provenance = app_fn("template_provenance")(loaded$value$def, loaded$value)
  )
  expect_true(built$ok, info = built$error)

  plan <- app_fn("rebase_plan")(built$value, "1.1", index = idx)

  expect_true(plan$ok, info = plan$error)
  expect_equal(plan$changes$key[plan$changes$resolution == "take_template"], "header")
  applied <- app_fn("rebase_apply")(built$value, plan, resolutions = list())
  expect_true(applied$ok, info = applied$error)
  expect_equal(DTAtools::metadata(applied$value)@header, "Header B")
  # The datasets are reported, never rebased: the author's pick stays.
  expect_identical(applied$value@datasets[[1]]@specs@columns[[1]]@values, "EOT")
})

test_that("dropping eleven contacts removes them from the highest position down, so none is left behind", {
  root <- withr::local_tempdir()
  write_contacts_ct(root, "1.0", lapply(1:12, function(i) contact(paste0("C", i), sprintf("c%d@acme.com", i))))
  write_contacts_ct(root, "1.1", list(contact("C1", "c1@acme.com")))
  idx <- index_over(root)
  current <- build_contacts_current(idx)

  plan <- app_fn("rebase_plan")(current, "1.1", index = idx)
  applied <- app_fn("rebase_apply")(current, plan, resolutions = list())

  expect_true(applied$ok, info = applied$error)
  expect_equal(contacts_of(applied$value), list(list(name = "C1", email = "c1@acme.com")))
})

test_that("a contact the new version adds keeps the order of its fields in the template", {
  root <- withr::local_tempdir()
  write_contacts_ct(root, "1.0", list(contact("Data Desk", "dd@acme.com")))
  write_contacts_ct(root, "1.1", list(contact("Data Desk", "dd@acme.com"), contact("Backup", "bk@acme.com")))
  idx <- index_over(root)
  current <- build_contacts_current(idx)

  plan <- app_fn("rebase_plan")(current, "1.1", index = idx)
  applied <- app_fn("rebase_apply")(current, plan, resolutions = list())

  expect_true(applied$ok, info = applied$error)
  contacts <- DTAtools::metadata(applied$value)@supplier$contacts
  expect_equal(names(contacts[[2]]), c("name", "email"))
})
