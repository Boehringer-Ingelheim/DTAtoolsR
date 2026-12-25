# Coverage for inst/shiny/dta_app/R/template_core.R, reached via the
# app_env()/app_fn() harness in helper-shinyapp.R (see that file for why this
# is necessary: the app's helper files are auto-sourced by Shiny at launch and
# are not part of the package namespace, and for how app_env() binds a
# caller-visible system.file() into the sourced environment so unqualified
# system.file() calls inside the app helpers resolve bundled assets correctly
# under both devtools::test() and R CMD check).

# Detach this test from any template source configured on the developer's
# machine, for the tests that build from the REAL bundled biomarker_gf
# template. That template imports a dataset template and declares vocabulary
# slots, so create_dta_from_template() takes the `needs_index` branch in
# template_core.R and falls back to the ambient dta_template_index_cached().
# An exported DTATOOLS_TEMPLATE_SOURCES flips that index into private-only
# mode -- "private replaces public" -- dropping the packaged directory these
# tests read from, and they fail locally while CI stays green.
#
# Only the two variables that decide the ROOT SET are cleared, not the seven
# that test-shinyapp-template-sources.R's local_clean_template_env() clears:
# the rest tune git fetching, which cannot matter once no source is
# configured. This file is about template_core.R, not about source resolution.
local_packaged_templates_only <- function(.local_envir = parent.frame()) {
  withr::local_envvar(
    c(
      DTATOOLS_TEMPLATE_SOURCES = NA,
      DTATOOLS_TEMPLATE_INCLUDE_BUILTIN = NA
    ),
    .local_envir = .local_envir
  )
}

# ---- dta_creation_templates_dir ----

test_that("dta_creation_templates_dir() resolves to a library root that exists", {
  fn <- app_fn("dta_creation_templates_dir")
  dir <- fn()

  expect_true(nzchar(dir))
  expect_true(dir.exists(dir))
  # A library ROOT: the template sits in its templates/ folder, not beside it.
  expect_true(file.exists(file.path(dir, "templates", "biomarker_gf.dta-template.yaml")))
  expect_false(file.exists(file.path(dir, "biomarker_gf.dta-template.yaml")))
})

# ---- read_dta_creation_template --------------------------------------------

test_that("read_dta_creation_template() parses the real bundled template", {
  real_path <- system.file(
    "extdata", "library", "templates", "biomarker_gf.dta-template.yaml",
    package = "DTAtools"
  )
  expect_true(nzchar(real_path))

  fn <- app_fn("read_dta_creation_template")
  res <- fn(real_path)

  expect_true(res$ok)
  expect_null(res$error)
  expect_equal(res$value$id, "biomarker_gf")
  expect_equal(res$value$label, "Biomarker GF DTS")
  expect_length(res$value$datasets, 1)
  # CHANGED (biomarker_gf refactor, see gf_smrnaseq.dta-dataset-template.yaml):
  # the ~300-line inline dataset was extracted into a reusable dataset
  # template, so this entry is now a `{template:, as:}` IMPORT, not an inline
  # dataset with its own `name:` field -- res$value$datasets[[1]]$name would
  # be NULL post-refactor. See test-bundled-templates.R for full coverage of
  # what this import actually builds.
  expect_equal(res$value$datasets[[1]]$template, "gf_smrnaseq@3.0")
  expect_equal(res$value$datasets[[1]]$as, "gf_data_specs_pattern")
  expect_length(res$value$options, 12)
})

test_that("read_dta_creation_template() fails when 'kind' is missing", {
  tmp <- tempfile(fileext = ".yaml")
  on.exit(unlink(tmp, force = TRUE), add = TRUE)
  writeLines(
    c(
      "base:",
      "  metadata: {}",
      "datasets:",
      "  - id: x",
      "    type: file",
      "    files: {filename: a.csv, type: csv}"
    ),
    tmp
  )

  fn <- app_fn("read_dta_creation_template")
  res <- fn(tmp)

  expect_false(res$ok)
  expect_null(res$value)
  expect_true(nzchar(res$error))
  # App's own hardcoded string, not a base R/yaml message -- fine to assert.
  expect_equal(res$error, "Template 'kind' must be 'dta_creation_template'.")
})

test_that("read_dta_creation_template() fails when 'base' is missing", {
  tmp <- tempfile(fileext = ".yaml")
  on.exit(unlink(tmp, force = TRUE), add = TRUE)
  writeLines(
    c(
      "kind: dta_creation_template",
      "datasets:",
      "  - id: x",
      "    type: file",
      "    files: {filename: a.csv, type: csv}"
    ),
    tmp
  )

  fn <- app_fn("read_dta_creation_template")
  res <- fn(tmp)

  expect_false(res$ok)
  expect_true(nzchar(res$error))
  expect_equal(res$error, "Template must contain a 'base' section.")
})

test_that("read_dta_creation_template() fails on syntactically malformed YAML", {
  tmp <- tempfile(fileext = ".yaml")
  on.exit(unlink(tmp, force = TRUE), add = TRUE)
  writeLines(c("kind: dta_creation_template", "base: {", "  bad: ["), tmp)

  fn <- app_fn("read_dta_creation_template")
  res <- fn(tmp)

  expect_false(res$ok)
  expect_null(res$value)
  # yaml package error, translated under a German locale -- do not assert text.
  expect_true(nzchar(res$error))
})

test_that("read_dta_creation_template() fails for a nonexistent path", {
  fn <- app_fn("read_dta_creation_template")
  res <- fn(file.path(tempdir(), "no-such-template-xyz-123.yaml"))

  expect_false(res$ok)
  expect_true(nzchar(res$error))
  expect_equal(res$error, "Template file not found.")
})

# ---- dta_template_metadata_fields ------------------------------------------

test_that("dta_template_metadata_fields() lists the exact allowed DTAMetaData fields", {
  fn <- app_fn("dta_template_metadata_fields")
  expect_equal(
    fn(),
    c(
      "title", "version", "date", "header",
      "version_history", "receiver", "supplier", "transmission",
      "error_handling", "authorized_for_corrections", "study", "sections"
    )
  )
})

test_that("dta_template_metadata_fields() is derived from the S7 class, not mirrored", {
  fields <- app_fn("dta_template_metadata_fields")
  props <- app_fn("dta_metadata_properties")
  machine <- app_fn("dta_metadata_machine_fields")
  # The point of deriving: a new DTAMetaData property becomes settable from a
  # template automatically, instead of silently being rejected until someone
  # remembers to update a hand-written vector.
  expect_equal(fields(), setdiff(names(props()), machine()))
  # The machine-owned fields are the deliberate exception, and they are named in
  # ONE place rather than repeated here -- so this assertion keeps testing that
  # the set is derived, rather than re-mirroring the exclusion list it exists to
  # rule out.
  expect_true(all(machine() %in% names(props())))
  expect_false(any(machine() %in% fields()))
})

test_that("the machine-owned metadata fields are exactly import_issues, template and dtatools_version", {
  machine <- app_fn("dta_metadata_machine_fields")
  # import_issues records how a file was read; template records which template
  # produced the document; dtatools_version records which release last saved it.
  # A template that could set any of them could forge its own provenance, which
  # is what the rebase feature would then trust. Pinning the exact set makes
  # adding another one a deliberate act.
  expect_setequal(machine(), c("import_issues", "template", "dtatools_version"))
})

test_that("dta_template_list_fields() names the container metadata fields", {
  list_fields <- app_fn("dta_template_list_fields")
  expect_setequal(
    list_fields(),
    c("version_history", "receiver", "supplier", "transmission", "study", "sections")
  )
  # authorized_for_corrections is a union of character, list and NULL, and
  # defaults to NULL, so it must stay a scalar field. Getting this wrong turns a
  # scalar assignment into a nested-path merge.
  expect_false("authorized_for_corrections" %in% list_fields())

  # REGRESSION: this used to be decided by identical(prop$class, S7::class_list),
  # which compares S7 class OBJECTS by identity. That holds under
  # pkgload::load_all() but not once the class is restored from an installed
  # package, so devtools::test() passed while R CMD check failed with
  # "@transmission must be <list>, not <character>". The set must be non-empty
  # under both, which is what actually catches a regression here.
  expect_gt(length(list_fields()), 0)
})

test_that("a nested path into a scalar metadata field is rejected", {
  fn <- app_fn("apply_template_metadata_path")
  dta <- DTA(datasets = list(create_example_DTADataSetTabular(2)))
  expect_error(
    fn(dta, "metadata.title.nested", "x"),
    "holds a single value, not a nested path"
  )
})

# ---- template expressions ($ {today} / $ {version}) -------------------------

test_that("resolve_template_expressions() substitutes without losing names or types", {
  fn <- app_fn("resolve_template_expressions")
  out <- fn(
    list(version = "${version}", nested = list(date = "${today}", keep = 1L)),
    list("${version}" = "9.9", "${today}" = "2026-01-02")
  )
  expect_equal(out$version, "9.9")
  expect_equal(out$nested$date, "2026-01-02")
  # The lapply() recursion must not drop names or coerce non-character leaves.
  expect_equal(names(out), c("version", "nested"))
  expect_equal(out$nested$keep, 1L)
})

test_that("${version} reaches version_history after the options are applied", {
  # REGRESSION: apply_template_expressions() was written, documented and then
  # never called, so metadata.version took the chosen value while
  # version_history[[1]]$version kept the literal "${version}". Nothing caught
  # it because no test overrode version and then read the history back.
  local_packaged_templates_only()
  create <- app_fn("create_dta_from_template")
  read_tpl <- app_fn("read_dta_creation_template")
  path <- system.file("extdata", "library", "templates", "biomarker_gf.dta-template.yaml", package = "DTAtools")
  expect_true(nzchar(path))

  def <- read_tpl(path)
  expect_true(def$ok)

  res <- create(def$value, path, list(version = "3.7"))
  expect_true(res$ok)
  md <- DTAtools::metadata(res$value)
  expect_equal(S7::prop(md, "version"), "3.7")

  hist <- S7::prop(md, "version_history")
  expect_gt(length(hist), 0)
  expect_equal(hist[[1]]$version, "3.7")
})

test_that("${today} resolves to the creation date, not a literal token", {
  local_packaged_templates_only()
  create <- app_fn("create_dta_from_template")
  read_tpl <- app_fn("read_dta_creation_template")
  path <- system.file("extdata", "library", "templates", "biomarker_gf.dta-template.yaml", package = "DTAtools")
  expect_true(nzchar(path))

  res <- create(read_tpl(path)$value, path, list())
  expect_true(res$ok)
  md <- DTAtools::metadata(res$value)
  expect_s3_class(S7::prop(md, "date"), "Date")
  expect_equal(S7::prop(md, "date"), Sys.Date())
  expect_equal(
    S7::prop(md, "version_history")[[1]]$date,
    format(Sys.Date(), "%Y-%m-%d")
  )
})

# ---- target: shorthand and inherited defaults -------------------------------

test_that("target: is shorthand for a __selection__ effect", {
  fn <- app_fn("collect_option_effects")
  eff <- fn(list(id = "x", target = "metadata.title"), "New Title")
  expect_length(eff, 1)
  expect_equal(eff[[1]]$path, "metadata.title")
  expect_equal(eff[[1]]$value, "__selection__")
})

test_that("an explicit effects block wins over target:", {
  fn <- app_fn("collect_option_effects")
  opt <- list(
    id = "x",
    target = "metadata.title",
    effects = list(
      "__selection__" = list(list(path = "metadata.header", value = "__selection__"))
    )
  )
  eff <- fn(opt, "v")
  expect_length(eff, 1)
  expect_equal(eff[[1]]$path, "metadata.header")
})

test_that("an option with no default inherits it from base.metadata", {
  fn <- app_fn("dta_template_default")
  base <- list(title = "From Base", transmission = list(test_upload = TRUE))
  expect_equal(fn(list(id = "t", target = "metadata.title"), base), "From Base")
  expect_true(fn(list(id = "u", target = "metadata.transmission.test_upload"), base))
  # An explicit default still wins over the base value.
  expect_equal(
    fn(list(id = "t", target = "metadata.title", default = "Own"), base),
    "Own"
  )
  # A target with nothing at that path inherits nothing.
  expect_null(fn(list(id = "z", target = "metadata.header"), base))
})

test_that("effect_key_candidates() covers both YAML spellings of a boolean", {
  fn <- app_fn("effect_key_candidates")
  # An unquoted `yes:` key becomes the name "TRUE"; a quoted one stays "yes".
  expect_true(all(c("TRUE", "yes") %in% fn(TRUE)))
  expect_true(all(c("FALSE", "no") %in% fn(FALSE)))
  expect_equal(fn("plain"), "plain")
  expect_length(fn(NULL), 0)
  expect_length(fn(""), 0)
})

# ---- template search path ---------------------------------------------------

test_that("dta_creation_template_dirs() puts DTAtools.template_dir first", {
  fn <- app_fn("dta_creation_template_dirs")
  tmp <- tempfile()
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

  old <- options(DTAtools.template_dir = tmp)
  on.exit(options(old), add = TRUE)
  dirs <- fn()
  expect_equal(normalizePath(dirs[[1]]), normalizePath(tmp))
  expect_gt(length(dirs), 1)
})

# ---- resolve_template_dataset_path -----------------------------------------

test_that("resolve_template_dataset_path() does not resolve an absolute path", {
  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)
  ds_file <- file.path(tmp_dir, "dataset.yaml")
  writeLines("id: x", ds_file)

  fn <- app_fn("resolve_template_dataset_path")
  # An absolute ref names a file outside the template's own directory, so it
  # is no longer honored -- see the dedicated path-traversal test below for
  # the rest of that contract.
  result <- fn(ds_file, "/some/unrelated/dir/template.yaml")

  expect_identical(result, "")
})

test_that("resolve_template_dataset_path() resolves a path relative to the template file", {
  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)
  ds_file <- file.path(tmp_dir, "dataset.yaml")
  writeLines("id: x", ds_file)
  template_path <- file.path(tmp_dir, "template.yaml") # need not exist

  fn <- app_fn("resolve_template_dataset_path")
  result <- fn("dataset.yaml", template_path)

  expect_equal(result, normalizePath(ds_file, winslash = "/", mustWork = TRUE))
})

test_that("resolve_template_dataset_path() falls back to the package extdata root", {
  # Neither absolute nor next to the (nonexistent) template file -- only
  # reachable via the third branch's system.file("extdata", ref) fallback.
  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)
  template_path <- file.path(tmp_dir, "template.yaml")

  fn <- app_fn("resolve_template_dataset_path")
  result <- fn("gf_dataset.yaml", template_path)

  expect_equal(
    result,
    normalizePath(
      system.file("extdata", "gf_dataset.yaml", package = "DTAtools"),
      winslash = "/", mustWork = TRUE
    )
  )
})

test_that("resolve_template_dataset_path() returns '' when the reference resolves nowhere", {
  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)
  template_path <- file.path(tmp_dir, "template.yaml")

  fn <- app_fn("resolve_template_dataset_path")
  expect_equal(fn("does-not-exist-anywhere.yaml", template_path), "")
  expect_equal(fn("", template_path), "")
})

test_that("a template dataset reference cannot escape the template directory", {
  root <- tempfile()
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  tpl_dir <- file.path(root, "tpl")
  dir.create(tpl_dir)
  tpl <- file.path(tpl_dir, "t.yaml")
  writeLines("kind: dta_creation_template", tpl)
  ds <- file.path(tpl_dir, "ds.yaml")
  writeLines("id: x", ds)
  secret <- file.path(root, "secret.yaml")
  writeLines("id: secret", secret)

  fn <- app_fn("resolve_template_dataset_path")
  under <- app_fn(".dta_path_under")

  # Regression half: the legitimate sibling must still resolve, or the guard
  # below is too strict to be usable.
  legit <- fn("ds.yaml", tpl)
  expect_true(file.exists(legit))
  expect_true(under(legit, tpl_dir))

  expect_identical(fn("../secret.yaml", tpl), "")
  expect_identical(fn("..\\secret.yaml", tpl), "")

  climb <- paste(rep("..", 8), collapse = "/")
  expect_identical(fn(file.path(climb, "Windows/win.ini"), tpl), "")

  # The branch this removed: an absolute path to a file that genuinely exists
  # must not resolve either.
  expect_identical(fn(normalizePath(secret, winslash = "/", mustWork = TRUE), tpl), "")
})

test_that("a reference with a directory part never falls back to a bundled file of that name", {
  root <- tempfile()
  dir.create(file.path(root, "tpl"), recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  tpl <- file.path(root, "tpl", "t.yaml")

  fn <- app_fn("resolve_template_dataset_path")
  # The bare name reaches the bundled file; no other spelling of it does.
  expect_identical(basename(fn("gf_dataset.yaml", tpl)), "gf_dataset.yaml")
  refused <- c(
    "../gf_dataset.yaml", "..\\gf_dataset.yaml", "sub/gf_dataset.yaml",
    paste0(normalizePath(root, winslash = "/"), "/gf_dataset.yaml"), "..", "."
  )
  for (ref in refused) {
    expect_identical(fn(ref, tpl), "", info = ref)
  }
})

test_that("a link beside the template that leads outside it is not replaced by a bundled file", {
  root <- withr::local_tempdir()
  folder <- file.path(root, "tpl")
  outside <- file.path(root, "outside")
  dir.create(folder)
  dir.create(outside)
  link <- file.path(folder, "gf_dataset.yaml")
  # A file symlink needs a privilege on Windows; a junction (to a folder) none.
  made <- if (.Platform$OS.type == "windows") {
    Sys.junction(outside, link)
  } else {
    file.create(file.path(outside, "gf_dataset.yaml"))
    file.symlink(file.path(outside, "gf_dataset.yaml"), link)
  }
  skip_if_not(isTRUE(made), "links cannot be created here")

  fn <- app_fn("resolve_template_dataset_path")
  expect_identical(fn("gf_dataset.yaml", file.path(folder, "t.yaml")), "")
  # Nor is a file reached through a link to a folder, whatever its name.
  writeLines("id: x", file.path(outside, "ds.yaml"))
  link_folder <- if (.Platform$OS.type == "windows") Sys.junction else file.symlink
  expect_true(link_folder(outside, file.path(folder, "away")))
  expect_identical(fn("away/ds.yaml", file.path(folder, "t.yaml")), "")
  # And when the link leads nowhere.
  unlink(outside, recursive = TRUE)
  expect_identical(fn("gf_dataset.yaml", file.path(folder, "t.yaml")), "")
})

# ---- dta_template_choices / default / allow_custom -------------------------

test_that("dta_template_choices() expands a plain character vector of choices", {
  fn <- app_fn("dta_template_choices")
  expect_equal(fn(list(choices = c("yes", "no"))), c(yes = "yes", no = "no"))
})

test_that("dta_template_choices() expands value/label list entries", {
  fn <- app_fn("dta_template_choices")
  opt <- list(choices = list(
    list(value = "a", label = "Alpha"),
    list(value = "b", label = "Beta")
  ))
  expect_equal(fn(opt), c(Alpha = "a", Beta = "b"))
})

test_that("dta_template_choices() takes numbers and booleans, and skips an entry without a value", {
  fn <- app_fn("dta_template_choices")
  expect_equal(fn(list(choices = c(1L, 2L))), c("1" = "1", "2" = "2"))
  expect_equal(fn(list(choices = c(100000, 0.5))), c("100000" = "100000", "0.5" = "0.5"))
  expect_equal(fn(list(choices = c(TRUE, FALSE))), c("TRUE" = "TRUE", "FALSE" = "FALSE"))
  mixed <- list("a", 2L, TRUE, NULL, NA, list(1), list(label = "none"), list(value = 3L, label = "Three"))
  expect_equal(fn(list(choices = mixed)), c(a = "a", "2" = "2", "TRUE" = "TRUE", Three = "3"))
})

test_that("dta_template_choices() returns an empty named vector when choices is absent", {
  fn <- app_fn("dta_template_choices")
  result <- fn(list())
  expect_length(result, 0)
  expect_type(result, "character")
})

test_that("dta_template_default() returns the first default value, or NULL when absent", {
  fn <- app_fn("dta_template_default")
  expect_equal(fn(list(default = "foo")), "foo")
  expect_null(fn(list()))
})

test_that("dta_template_allow_custom() reads the field and falls back to the default arg", {
  fn <- app_fn("dta_template_allow_custom")
  expect_true(fn(list(allow_custom = TRUE)))
  expect_false(fn(list(allow_custom = FALSE)))
  # field absent -> function's own default (FALSE) unless overridden
  expect_false(fn(list()))
  expect_true(fn(list(), default = TRUE))
})

# ---- list_set_path -----------------------------------------------------

test_that("list_set_path() sets a two-level path into an empty list", {
  fn <- app_fn("list_set_path")
  expect_equal(fn(list(), c("a", "b"), 1), list(a = list(b = 1)))
})

test_that("list_set_path() overwrites an existing leaf and leaves siblings untouched", {
  fn <- app_fn("list_set_path")
  result <- fn(list(a = list(b = 2, c = 3)), c("a", "b"), 99)
  expect_equal(result, list(a = list(b = 99, c = 3)))
})

test_that("list_set_path() creates missing intermediate levels and keeps unrelated keys", {
  fn <- app_fn("list_set_path")
  result <- fn(list(existing = "keep"), c("p", "q", "r"), 5)
  expect_equal(result, list(existing = "keep", p = list(q = list(r = 5))))
})

test_that("list_set_path() handles a single-element key path", {
  fn <- app_fn("list_set_path")
  expect_equal(fn(list(a = 1), "b", 2), list(a = 1, b = 2))
  expect_equal(fn(list(a = 1), "a", 99), list(a = 99))
})

test_that("list_set_path() builds a deep nested path", {
  fn <- app_fn("list_set_path")
  result <- fn(list(), c("a", "b", "c", "d"), "deep")
  expect_equal(result, list(a = list(b = list(c = list(d = "deep")))))
})

test_that("list_set_path() removes the key when value is NULL", {
  fn <- app_fn("list_set_path")
  result <- fn(list(a = 1, b = 2), "a", NULL)
  expect_equal(result, list(b = 2))
})

# ---- collect_option_effects -------------------------------------------

test_that("collect_option_effects() returns the effects for the selected value", {
  fn <- app_fn("collect_option_effects")
  opt <- list(effects = list(yes = list(list(path = "metadata.title", value = "A"))))
  expect_equal(
    fn(opt, "yes"),
    list(list(path = "metadata.title", value = "A"))
  )
})

test_that("collect_option_effects() returns no effects for a selected value with none defined", {
  fn <- app_fn("collect_option_effects")
  opt <- list(effects = list(yes = list(list(path = "metadata.title", value = "A"))))
  expect_equal(fn(opt, "unknown"), list())
})

test_that("collect_option_effects() returns no effects when the option declares none", {
  fn <- app_fn("collect_option_effects")
  expect_equal(fn(list(), "yes"), list())
})

test_that("collect_option_effects() falls back to __selection__ for values outside the choice list", {
  fn <- app_fn("collect_option_effects")
  opt <- list(effects = list(
    `__selection__` = list(list(path = "metadata.title", value = "__selection__"))
  ))
  expect_equal(
    fn(opt, "My Custom Title"),
    list(list(path = "metadata.title", value = "__selection__"))
  )
})

test_that("collect_option_effects() appends effects_all to the per-value effects", {
  fn <- app_fn("collect_option_effects")
  opt <- list(
    effects = list(yes = list(list(path = "a", value = 1))),
    effects_all = list(list(path = "b", value = 2))
  )
  expect_equal(
    fn(opt, "yes"),
    list(list(path = "a", value = 1), list(path = "b", value = 2))
  )
})

test_that("an option with `target:` and only `effects_all:` still writes its target", {
  # `opt$effects` partially matched `effects_all`, so the effects_all block
  # stood in for `effects:` and the `target:` shorthand was never applied.
  opt <- list(
    target = "metadata.title",
    effects_all = list(list(path = "metadata.header", value = "H"))
  )
  expect_equal(
    app_fn("collect_option_effects")(opt, "My Title"),
    list(
      list(path = "metadata.title", value = "__selection__"),
      list(path = "metadata.header", value = "H")
    )
  )
  expect_equal(app_fn("dta_template_option_path")(opt), "metadata.title")
})

# ---- apply_template_metadata_path --------------------------------------

test_that("apply_template_metadata_path() sets a scalar metadata field", {
  fn <- app_fn("apply_template_metadata_path")
  dta <- app_fixture_dta()

  updated <- fn(dta, "metadata.title", "New Title")

  expect_equal(metadata(updated)@title, "New Title")
})

test_that("apply_template_metadata_path() parses and sets a date field", {
  fn <- app_fn("apply_template_metadata_path")
  dta <- app_fixture_dta()

  updated <- fn(dta, "metadata.date", "2026-01-01")

  expect_equal(metadata(updated)@date, as.Date("2026-01-01"))
})

test_that("apply_template_metadata_path() rejects an unparseable date value", {
  fn <- app_fn("apply_template_metadata_path")
  dta <- app_fixture_dta()

  # App's own hardcoded message -- fine to assert.
  expect_error(fn(dta, "metadata.date", "not-a-date"), "Invalid date value")
})

test_that("apply_template_metadata_path() sets a nested field under a list-valued top-level property", {
  fn <- app_fn("apply_template_metadata_path")
  dta <- app_fixture_dta()

  updated <- fn(dta, "metadata.transmission.type", "Secure S3 bucket")

  expect_equal(metadata(updated)@transmission$type, "Secure S3 bucket")
})

test_that("apply_template_metadata_path() rejects a path that does not start with 'metadata'", {
  fn <- app_fn("apply_template_metadata_path")
  dta <- app_fixture_dta()

  expect_error(fn(dta, "notmetadata.foo", 1), "Unsupported effect path")
})

test_that("apply_template_metadata_path() rejects an unsupported metadata top-level field", {
  fn <- app_fn("apply_template_metadata_path")
  dta <- app_fixture_dta()

  expect_error(fn(dta, "metadata.bogus_field", 1), "Unsupported metadata top-level field")
})

# ---- create_dta_from_template -------------------------------------------

test_that("create_dta_from_template() builds a DTA from the real bundled template", {
  local_packaged_templates_only()
  real_path <- system.file(
    "extdata", "library", "templates", "biomarker_gf.dta-template.yaml",
    package = "DTAtools"
  )
  read_fn <- app_fn("read_dta_creation_template")
  create_fn <- app_fn("create_dta_from_template")

  parsed <- read_fn(real_path)
  expect_true(parsed$ok)

  selections <- list(
    title = "GENOMIC FINDINGS (GF) DATA TRANSFER SPECIFICATIONS",
    transmission_notification = "none"
  )
  result <- create_fn(parsed$value, real_path, selections = selections)

  expect_true(result$ok)
  expect_null(result$error)
  expect_equal(names(result$value@datasets), "gf_data_specs_pattern")
  # The dataset arrives with its id and its name (label) as the dataset
  # template wrote them, and no long description, since that template sets none
  # -- its migration to `id:` was kept content-preserving on purpose, so the
  # refactor-equivalence test in test-bundled-templates.R still compares like
  # with like.
  ds <- result$value@datasets[[1]]
  expect_equal(ds@id, "gf_data_specs_pattern")
  expect_equal(ds@name, "Genomic Findings data table with pattern for filename")
  expect_null(ds@description)

  md <- metadata(result$value)
  # selection override applied
  expect_equal(md@title, "GENOMIC FINDINGS (GF) DATA TRANSFER SPECIFICATIONS")
  expect_equal(md@transmission$notification, "none")
  # base default left untouched by selections
  expect_equal(md@header, "Test Company 1")
})

test_that("create_dta_from_template() accepts a plain string dataset reference", {
  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)
  writeLines(
    c(
      "id: mini_ds", "type: file", "name: Mini dataset",
      "files:", "  filename: mini.csv", "  type: csv"
    ),
    file.path(tmp_dir, "dataset.yaml")
  )
  template_path <- file.path(tmp_dir, "template.yaml") # need not exist on disk

  template_def <- list(base = list(), datasets = list("dataset.yaml"))
  create_fn <- app_fn("create_dta_from_template")

  result <- create_fn(template_def, template_path, selections = list())

  expect_true(result$ok)
  expect_equal(names(result$value@datasets), "mini_ds")
  expect_equal(result$value@datasets[["mini_ds"]]@id, "mini_ds")
  expect_equal(result$value@datasets[["mini_ds"]]@name, "Mini dataset")
})

test_that("create_dta_from_template() refuses a referenced dataset file without an id", {
  # A `name:` without `id:` is no longer read as the identifier: there is no
  # old shape to fall back on, so the file is refused rather than reshaped.
  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)
  writeLines(
    c(
      "name: mini_ds", "type: file", "description: Mini dataset",
      "files:", "  filename: mini.csv", "  type: csv"
    ),
    file.path(tmp_dir, "dataset.yaml")
  )
  template_path <- file.path(tmp_dir, "template.yaml")

  template_def <- list(base = list(), datasets = list("dataset.yaml"))
  create_fn <- app_fn("create_dta_from_template")

  result <- create_fn(template_def, template_path, selections = list())

  expect_false(result$ok)
  expect_match(result$error, "needs an", fixed = TRUE)
})

test_that("create_dta_from_template() accepts a {source: ...} dataset reference", {
  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)
  writeLines(
    c("id: mini_ds", "type: file", "files:", "  filename: mini.csv", "  type: csv"),
    file.path(tmp_dir, "dataset.yaml")
  )
  template_path <- file.path(tmp_dir, "template.yaml")

  template_def <- list(base = list(), datasets = list(list(source = "dataset.yaml")))
  create_fn <- app_fn("create_dta_from_template")

  result <- create_fn(template_def, template_path, selections = list())

  expect_true(result$ok)
  expect_equal(names(result$value@datasets), "mini_ds")
})

test_that("create_dta_from_template() accepts an inline dataset definition", {
  template_path <- file.path(tempdir(), "template.yaml")

  template_def <- list(
    base = list(),
    datasets = list(list(
      id = "inline_ds",
      type = "file",
      name = "Inline dataset",
      description = "Defined in the template itself.",
      files = list(filename = "mini2.csv", type = "csv")
    ))
  )
  create_fn <- app_fn("create_dta_from_template")

  result <- create_fn(template_def, template_path, selections = list())

  expect_true(result$ok)
  expect_equal(names(result$value@datasets), "inline_ds")
  ds <- result$value@datasets[["inline_ds"]]
  expect_equal(ds@id, "inline_ds")
  expect_equal(ds@name, "Inline dataset")
  expect_equal(ds@description, "Defined in the template itself.")
})

test_that("create_dta_from_template() fails without throwing when a dataset reference cannot be resolved", {
  template_path <- file.path(tempdir(), "template.yaml")
  template_def <- list(base = list(), datasets = list("does-not-exist.yaml"))
  create_fn <- app_fn("create_dta_from_template")

  result <- create_fn(template_def, template_path, selections = list())

  expect_false(result$ok)
  expect_null(result$value)
  expect_true(nzchar(result$error))
  expect_match(result$error, "Could not resolve dataset source", fixed = TRUE)
})

test_that("create_dta_from_template() rejects an unknown base.metadata field without throwing", {
  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)
  writeLines(
    c("id: mini_ds", "type: file", "files:", "  filename: mini.csv", "  type: csv"),
    file.path(tmp_dir, "dataset.yaml")
  )
  template_path <- file.path(tmp_dir, "template.yaml")

  template_def <- list(
    base = list(metadata = list(bogus_field = "x")),
    datasets = list("dataset.yaml")
  )
  create_fn <- app_fn("create_dta_from_template")

  result <- create_fn(template_def, template_path, selections = list())

  expect_false(result$ok)
  expect_true(nzchar(result$error))
  expect_match(result$error, "Unknown base.metadata field", fixed = TRUE)
})

test_that("dta_template_version_string() keeps a quoted version exactly as written", {
  fn <- app_fn("dta_template_version_string")
  # A quoted version is unambiguous, so it passes through untouched and
  # silently -- including the multi-part forms numeric_version understands.
  expect_no_warning(out <- fn("1.10"))
  expect_identical(out, "1.10")
  expect_identical(fn("2.5.1"), "2.5.1")
  expect_identical(fn("1.0"), "1.0")
})

test_that("dta_template_version_string() restores the trailing zero an unquoted version loses", {
  fn <- app_fn("dta_template_version_string")
  # yaml reads an unquoted `version: 1.0` as the double 1.0, and R renders that
  # as "1" -- so as.character() alone would silently turn version 1.0 into
  # version 1, which sorts and displays as a different release.
  expect_identical(as.character(1.0), "1")
  expect_warning(out <- fn(1.0, what = "demo"), regexp = "Quote it")
  expect_identical(out, "1.0")
})

test_that("dta_template_version_string() warns when handed an already-parsed number", {
  fn <- app_fn("dta_template_version_string")
  # By the time a value is a double, 1.10 and 1.1 really are the same object
  # and no coercion can separate them -- so this fallback path warns instead of
  # pretending it knew. The FIX is not to reach this path at all: read the
  # field from the file text (see the next test), which loses nothing.
  expect_identical(yaml::yaml.load("v: 1.10")$v, 1.1)
  expect_warning(out <- fn(yaml::yaml.load("v: 1.10")$v), regexp = "cannot be recovered")
  expect_identical(out, "1.1")
})

test_that("dta_template_yaml_handlers() preserve a number's source text exactly", {
  handlers <- app_fn("dta_template_yaml_handlers")()
  y <- "a: 1.0
b: 1.10
c: 1.9
d: 3
e: true
f: 1e3
"

  # The tag names are the whole trick. libyaml never invokes a handler
  # registered under the obvious name "float" -- probe it with that and the
  # feature looks impossible. The tags that fire are int, float#fix, float#exp.
  expect_setequal(names(handlers), c("int", "float#fix", "float#exp"))
  expect_null(yaml::yaml.load(y, handlers = list(float = as.character))$b |> attr("class"))
  expect_type(yaml::yaml.load(y, handlers = list(float = as.character))$b, "double")

  out <- yaml::yaml.load(y, handlers = handlers)
  expect_identical(out$a, "1.0")
  expect_identical(out$b, "1.10")
  expect_identical(out$c, "1.9")
  expect_identical(out$d, "3")
  expect_identical(out$f, "1e3")
  # Booleans are left alone, so these handlers are safe on a whole document.
  expect_true(is.logical(out$e))
})

test_that("dta_template_read_field_exact() reads a version verbatim from the file", {
  fn <- app_fn("dta_template_read_field_exact")
  path <- withr::local_tempfile(fileext = ".yaml")
  writeLines(c("kind: dta_creation_template", "id: demo", "version: 1.10"), path)

  # 1.10 is a LATER release than 1.9; a plain parse collapses it to 1.1 and
  # would silently resolve the wrong file.
  expect_identical(fn(path, "version"), "1.10")
  expect_identical(fn(path, "id"), "demo")
  # A missing field and an unreadable file are the caller's problem to report
  # with a file name in hand, not an error thrown from inside a reader -- and
  # not a warning from inside one either. This assertion used to pass while the
  # reader raised base R's connection warning on its way to returning NA:
  # `tryCatch(error = )` does not intercept the warning channel, so a reader
  # documented as reporting by return value signalled anyway. Asserted as the
  # ABSENCE of a warning rather than by matching its text, which arrives in the
  # session language.
  expect_identical(fn(path, "nope"), NA_character_)
  expect_no_warning(
    expect_identical(fn(file.path(tempdir(), "no-such-file-xyz.yaml"), "version"), NA_character_)
  )
})

test_that("dta_template_read_yaml_quiet() reports failure by value, never by signal", {
  fn <- app_fn("dta_template_read_yaml_quiet")

  path <- withr::local_tempfile(fileext = ".yaml")
  writeLines(c("id: demo", "version: 1.10"), path)

  ok <- fn(path)
  expect_true(ok$ok)
  expect_identical(ok$value$id, "demo")
  expect_null(ok$error)

  # A path that does not exist, and one that exists but is not a readable file.
  # Both raise a connection warning before the error; neither may escape.
  for (bad in list(file.path(tempdir(), "no-such-file-xyz.yaml"), tempdir())) {
    res <- expect_no_warning(fn(bad))
    expect_false(res$ok)
    expect_null(res$value)
    # The message is kept for the caller to report with its own file name in
    # hand -- it is simply not signalled from here.
    expect_true(is.character(res$error) && nzchar(res$error))
  }
})

test_that("dta_template_read_yaml_quiet() still applies the version-preserving handlers", {
  fn <- app_fn("dta_template_read_yaml_quiet")
  handlers <- app_fn("dta_template_yaml_handlers")()

  path <- withr::local_tempfile(fileext = ".yaml")
  writeLines("version: 1.10", path)

  # Muffling the warning channel must not disturb what the read produces:
  # 1.10 is a later release than 1.9 and a plain parse collapses it to 1.1.
  expect_identical(fn(path, handlers = handlers)$value$version, "1.10")
  expect_identical(fn(path)$value$version, 1.1)
})

test_that("dta_template_version_string() reports a missing version as NA, not an error", {
  fn <- app_fn("dta_template_version_string")
  # A file with no version is a validation problem for the caller to report
  # with its own file name in hand, not something to abort deep inside a
  # coercion helper that has no idea which file it is looking at.
  expect_identical(fn(NULL), NA_character_)
  expect_identical(fn(list()), NA_character_)
})

test_that("dta_template_version_is_exact() distinguishes a quoted version from a parsed number", {
  fn <- app_fn("dta_template_version_is_exact")
  # validate_template() uses this to fail a private template repository's CI on
  # an ambiguous version, without re-parsing the file or catching a warning.
  expect_true(fn("1.10"))
  expect_false(fn(1.1))
  expect_false(fn(NULL))
})

test_that("a template that extends another may omit base and datasets entirely", {
  fn <- app_fn("read_dta_creation_template")
  tmp <- withr::local_tempfile(fileext = ".yaml")
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: acme_deviation",
      'version: "1.0"',
      "extends: biomarker_gf@1.0",
      "options:",
      "  - id: header",
      "    type: text",
      "    target: metadata.header",
      "    default: ACME"
    ),
    tmp
  )

  res <- fn(tmp)

  # A deviation template that only overrides one option inherits its parent's
  # base and datasets. Requiring it to restate either would make the most
  # useful kind of child template impossible to write -- and there is no way
  # to write "inherit verbatim" otherwise: omitting `base:` used to fail this
  # check, while `base: {}` is an EXPLICITLY empty section that the inheritance
  # merge correctly reads as "replace the parent's with nothing", silently
  # wiping every field the parent set.
  expect_true(res$ok)
  expect_null(res$value$base)
  expect_length(res$value$datasets, 0)
  expect_equal(res$value$id, "acme_deviation")
})

test_that("a template that extends nothing still must declare base and datasets", {
  fn <- app_fn("read_dta_creation_template")
  tmp <- withr::local_tempfile(fileext = ".yaml")
  writeLines(c("kind: dta_creation_template", "id: orphan", 'version: "1.0"'), tmp)

  # The relaxation above is scoped to `extends:`. A root template with no base
  # has nothing to inherit one from, so the original error must still fire.
  res <- fn(tmp)
  expect_false(res$ok)
  expect_equal(res$error, "Template must contain a 'base' section.")
})

test_that("a non-list base is rejected whether or not the template extends", {
  fn <- app_fn("read_dta_creation_template")
  tmp <- withr::local_tempfile(fileext = ".yaml")
  writeLines(
    c(
      "kind: dta_creation_template", "id: bad", 'version: "1.0"',
      "extends: parent@1.0", "base: just a string"
    ),
    tmp
  )

  # Absent is now legal; malformed never was. Letting a scalar through here
  # would push the failure into the merge, far from the file that caused it.
  res <- fn(tmp)
  expect_false(res$ok)
  expect_equal(res$error, "Template 'base' must be a mapping/object.")
})

# ---- required ----------------------------------------------------------------

# `required:` is checked at INSTANTIATION rather than at merge, because an
# abstract parent is allowed to leave a required field unset -- being required
# of someone further down is the whole point. These build a real document to
# exercise that, since the check runs after every selection has been applied.

required_fixture <- function(dir) {
  writeLines(
    c("id: mini_ds", "type: file", "files:", "  filename: mini.csv", "  type: csv"),
    file.path(dir, "dataset.yaml")
  )
  list(
    path = file.path(dir, "template.yaml"), # need not exist on disk
    def = list(
      id = "req_tpl",
      base = list(),
      datasets = list("dataset.yaml"),
      required = "base.metadata.header",
      options = list(list(
        id = "header", label = "Header", type = "text", target = "metadata.header"
      ))
    )
  )
}

test_that("create_dta_from_template() refuses to build while a required field is unfilled", {
  create_fn <- app_fn("create_dta_from_template")
  fx <- required_fixture(withr::local_tempdir())

  result <- create_fn(fx$def, fx$path, selections = list())

  expect_false(result$ok)
  expect_match(result$error, "required field", fixed = TRUE)
  expect_match(result$error, "base.metadata.header", fixed = TRUE)
})

test_that("a required field the TEMPLATE fills is satisfied", {
  create_fn <- app_fn("create_dta_from_template")
  fx <- required_fixture(withr::local_tempdir())
  fx$def$base <- list(metadata = list(header = "Set by the template"))

  result <- create_fn(fx$def, fx$path, selections = list())

  expect_true(result$ok)
  expect_equal(DTAtools::metadata(result$value)@header, "Set by the template")
})

test_that("a required field only the USER fills is satisfied too", {
  # This is what the `base.` resolution rule buys, and the assertion that would
  # fail if `required:` were checked against the template definition instead of
  # the built document: the template leaves `base:` empty, and the requirement
  # is met purely by a selection made at creation time.
  create_fn <- app_fn("create_dta_from_template")
  fx <- required_fixture(withr::local_tempdir())

  result <- create_fn(fx$def, fx$path, selections = list(header = "Chosen by the user"))

  expect_true(result$ok)
  expect_equal(DTAtools::metadata(result$value)@header, "Chosen by the user")
})

test_that("a blank value does not satisfy a required field", {
  # "" is a legitimate present-but-blank value everywhere else in the four
  # states, but the point of `required:` is that somebody made a real choice.
  create_fn <- app_fn("create_dta_from_template")
  fx <- required_fixture(withr::local_tempdir())

  result <- create_fn(fx$def, fx$path, selections = list(header = ""))

  expect_false(result$ok)
  expect_match(result$error, "required field", fixed = TRUE)
})

test_that("a required path outside base. is resolved against the template itself", {
  # `options.…` and `datasets.…` have no counterpart in the built document, so
  # they are checked against the resolved definition rather than the DTA.
  create_fn <- app_fn("create_dta_from_template")
  fx <- required_fixture(withr::local_tempdir())
  fx$def$base <- list(metadata = list(header = "h"))
  fx$def$required <- "options.header.default"

  unset <- create_fn(fx$def, fx$path, selections = list())
  expect_false(unset$ok)
  expect_match(unset$error, "options.header.default", fixed = TRUE)

  fx$def$options[[1]]$default <- "A default"
  expect_true(create_fn(fx$def, fx$path, selections = list())$ok)
})

test_that("every unfilled required path is named at once, not one per run", {
  create_fn <- app_fn("create_dta_from_template")
  fx <- required_fixture(withr::local_tempdir())
  fx$def$required <- c("base.metadata.header", "options.header.default")

  result <- create_fn(fx$def, fx$path, selections = list())

  expect_false(result$ok)
  expect_match(result$error, "base.metadata.header", fixed = TRUE)
  expect_match(result$error, "options.header.default", fixed = TRUE)
})

# ---- mixins at read time -----------------------------------------------------

read_yaml_text <- function(lines) {
  tmp <- tempfile(fileext = ".yaml")
  writeLines(lines, tmp)
  withr::defer(unlink(tmp, force = TRUE), envir = parent.frame())
  app_fn("read_dta_creation_template")(tmp)
}

test_that("read_dta_creation_template() lets a mixins-only template omit base and datasets", {
  res <- read_yaml_text(c(
    "kind: dta_creation_template",
    "id: only_mixins",
    "mixins: [a@1.0, b]"
  ))

  expect_true(res$ok, info = res$error)
  expect_identical(res$value$mixins, c("a@1.0", "b"))
})

test_that("read_dta_creation_template() accepts a single mixin string", {
  res <- read_yaml_text(c("kind: dta_creation_template", "id: t", "mixins: a@1.0"))
  expect_true(res$ok, info = res$error)
})

test_that("read_dta_creation_template() still demands base when there are neither extends nor mixins", {
  res <- read_yaml_text(c("kind: dta_creation_template", "id: t", "mixins: []"))
  expect_false(res$ok)
  expect_equal(res$error, "Template must contain a 'base' section.")
})

test_that("read_dta_creation_template() rejects malformed mixins: values", {
  bad <- list(
    number = "mixins: 7",
    mapping = c("mixins:", "  a: b"),
    nested = c("mixins:", "  - [a, b]"),
    blank = c("mixins:", "  - a", "  - ''"),
    duplicate = "mixins: [a@1.0, a@1.0]"
  )
  for (nm in names(bad)) {
    res <- read_yaml_text(c(
      "kind: dta_creation_template", "id: t", "base: {}", "datasets: [x]", bad[[nm]]
    ))
    expect_false(res$ok, info = nm)
    expect_match(res$error, "mixins", fixed = TRUE, info = nm)
  }
})

# ---- list_set_path: positions in an unnamed list ----------------------------
#
# A rebase flattens a document's metadata to dotted keys, and an array of
# records (the contacts of a supplier) is keyed by position: `contacts.1.email`.
# Writing such a key back has to address the first element, not append an
# element literally named "1".

test_that("list_set_path() writes a digit key into an unnamed list by position", {
  fn <- app_fn("list_set_path")
  contacts <- list(
    list(name = "Data Desk", email = "dd@acme.com"),
    list(name = "Backup", email = "bk@acme.com")
  )

  result <- fn(contacts, c("2", "email"), "new@acme.com")

  expect_null(names(result))
  expect_length(result, 2)
  expect_equal(result[[1]], list(name = "Data Desk", email = "dd@acme.com"))
  expect_equal(result[[2]], list(name = "Backup", email = "new@acme.com"))
})

test_that("list_set_path() reaches a positional element from inside a named list", {
  fn <- app_fn("list_set_path")
  supplier <- list(
    affiliation = list(name = "ACME"),
    contacts = list(list(name = "Data Desk", email = "dd@acme.com"))
  )

  result <- fn(supplier, c("contacts", "1", "email"), "new@acme.com")

  expect_named(result, c("affiliation", "contacts"))
  expect_null(names(result$contacts))
  expect_equal(result$contacts, list(list(name = "Data Desk", email = "new@acme.com")))
})

test_that("list_set_path() appends at the next position, and into an empty list", {
  fn <- app_fn("list_set_path")
  one <- list(list(name = "Data Desk"))

  grown <- fn(one, c("2", "name"), "Backup")
  expect_null(names(grown))
  expect_equal(grown, list(list(name = "Data Desk"), list(name = "Backup")))

  from_nothing <- fn(list(), c("1", "name"), "Data Desk")
  expect_null(names(from_nothing))
  expect_equal(from_nothing, list(list(name = "Data Desk")))
})

test_that("list_set_path() writes a scalar element of an unnamed list by position", {
  fn <- app_fn("list_set_path")
  expect_equal(fn(list("a", "b"), "2", "B"), list("a", "B"))
  expect_equal(fn(list("a", "b"), "3", "c"), list("a", "b", "c"))
})

test_that("list_set_path() removing the last field of a positional element removes the element", {
  fn <- app_fn("list_set_path")
  contacts <- list(list(name = "Data Desk"), list(email = "bk@acme.com"))

  result <- fn(contacts, c("2", "email"), NULL)

  expect_equal(result, list(list(name = "Data Desk")))
  # A field removed from an element that keeps others leaves the element.
  expect_equal(
    fn(list(list(name = "Data Desk", email = "dd@acme.com")), c("1", "email"), NULL),
    list(list(name = "Data Desk"))
  )
  # Removing a position past the end removes nothing.
  expect_equal(fn(list(list(name = "Data Desk")), c("2", "email"), NULL), list(list(name = "Data Desk")))
})

test_that("list_set_path() refuses a position that would leave a gap, naming it", {
  fn <- app_fn("list_set_path")

  expect_error(
    fn(list(list(name = "Data Desk")), c("3", "name"), "Far"),
    class = "dta_list_path_gap"
  )
  expect_error(fn(list(), c("2", "name"), "Far"), class = "dta_list_path_gap")
})

test_that("list_set_path() still treats a digit key of a NAMED list as a name", {
  fn <- app_fn("list_set_path")

  result <- fn(list(a = 1), "1", "x")

  expect_equal(result, list(a = 1, `1` = "x"))
})

# ---- list_get_path: the reader agrees with the writer ---------------------------

test_that("list_get_path() reads a digit key of an unnamed list by position, as list_set_path() writes it", {
  fn <- app_fn("list_get_path")
  contacts <- list(list(name = "Data Desk", email = "dd@acme.com"), list(name = "Backup"))

  expect_equal(fn(contacts, c("1", "email")), "dd@acme.com")
  expect_equal(fn(contacts, "2"), list(name = "Backup"))
  # Past the end, or a field the record lacks: nothing, never an error.
  expect_null(fn(contacts, c("3", "name")))
  expect_null(fn(contacts, c("2", "email")))
  # In a mapping a digit key is still a name.
  expect_equal(fn(list(`1` = "x"), "1"), "x")
  expect_null(fn(list(a = "x"), "1"))
})

test_that("list_set_path() and list_get_path() are inverse over a positional path", {
  set <- app_fn("list_set_path")
  get <- app_fn("list_get_path")
  path <- c("contacts", "2", "email")
  base <- list(contacts = list(list(name = "A", email = "a@x"), list(name = "B")))

  expect_equal(get(set(base, path, "b@x"), path), "b@x")
  expect_null(get(set(base, path, NULL), path))
})

test_that("list_set_path() does not warn about a position that is not an integer, and still refuses it", {
  fn <- app_fn("list_set_path")
  warned <- FALSE
  err <- withCallingHandlers(
    tryCatch(fn(list(), c("99999999999", "a"), "x"), error = identity),
    warning = function(w) {
      warned <<- TRUE
      invokeRestart("muffleWarning")
    }
  )

  expect_s3_class(err, "dta_list_path_gap")
  expect_false(warned)
  expect_match(conditionMessage(err), "99999999999", fixed = TRUE)
})

test_that("an option that targets a field of a listed record keeps the template's value when it has no default and nobody answers", {
  # `metadata.supplier.contacts.1.email` has no default of its own, so the
  # default is read back from the template's own base metadata -- by the same
  # position the effect then writes. Read by name it found nothing, and the
  # unanswered option removed the email it was meant to offer.
  create <- app_fn("create_dta_from_template")
  def <- list(
    id = "pos_tpl", version = "1.0",
    base = list(metadata = list(
      title = "T",
      supplier = list(contacts = list(list(name = "Data Desk", email = "dd@acme.com")))
    )),
    options = list(list(id = "desk_email", type = "text", target = "metadata.supplier.contacts.1.email")),
    datasets = list(list(id = "d", type = "file", files = list(filename = "x.csv", type = "csv")))
  )

  unanswered <- create(def, tempfile(), list())
  expect_true(unanswered$ok, info = unanswered$error)
  expect_equal(DTAtools::metadata(unanswered$value)@supplier$contacts[[1]]$email, "dd@acme.com")

  answered <- create(def, tempfile(), list(desk_email = "desk@acme.com"))
  expect_true(answered$ok, info = answered$error)
  contacts <- DTAtools::metadata(answered$value)@supplier$contacts
  expect_null(names(contacts))
  expect_equal(contacts[[1]][c("name", "email")], list(name = "Data Desk", email = "desk@acme.com"))
})
