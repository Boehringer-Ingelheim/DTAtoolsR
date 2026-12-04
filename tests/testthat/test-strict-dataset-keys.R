# The sites test-strict-spec-keys.R left open: a dataset's own keys, the
# arguments of DTARuleFactory(), the top-level keys of a document, and a
# group-condition constraint list assigned after construction. Each used to
# read a key as another, as a default or as nothing.
#
# Every case has a typo, an abbreviation or a misplaced key as its input.
# Expected key lists are written out by hand from DTA_YAML_GUIDE.md. No
# assertion is on translated text.

sd_files <- list(type = "csv", filename = "a.csv")
sd_columns <- list(list(id = "A", type = "SAS Char", nullable = FALSE))
sd_tabular <- function(...) list(id = "t", type = "tabular", files = sd_files, columns = sd_columns, ...)
sd_file <- function(...) list(id = "f", type = "file", files = list(type = "any", filename = "r.pdf"), ...)
sd_matrix <- function(...) {
  list(
    id = "m", type = "matrix", files = sd_files,
    row_labels = list(list(id = "G", type = "SAS Char")),
    matrix = list(columns = list(pattern = "^S"), cells = list(type = "SAS Num")),
    ...
  )
}
# The documented keys of a dataset, by type (DTA_YAML_GUIDE.md, section 3).
sd_common_keys <- c(
  "id", "type", "name", "description", "files",
  "template_source", "template_version", "template_date"
)
sd_keys <- list(
  tabular = c(sd_common_keys, "columns", "rules"),
  matrix = c(sd_common_keys, "row_labels", "matrix", "rules"),
  file = sd_common_keys
)
sd_provenance <- list(template_source = "templates/x.yaml", template_version = "1.0", template_date = "2026-01-02")

# ---- The keys of a dataset -----------------------------------------------------

test_that("a misspelt dataset key is refused by name, with the keys of its type in the message", {
  e <- expect_error(
    dta_dataset_from_list(list(id = "t", type = "tabular", files = sd_files, colums = sd_columns)),
    class = "dta_dataset_unknown_key"
  )
  expect_identical(e$keys, "colums")
  # Quoted, as the message lists them: the bare word "name" is also in its hint.
  for (key in sd_keys$tabular) expect_match(conditionMessage(e), paste0("\"", key, "\""), fixed = TRUE)
  # ... and none that only a matrix dataset has.
  for (key in setdiff(sd_keys$matrix, sd_keys$tabular)) {
    expect_no_match(conditionMessage(e), paste0("\"", key, "\""), fixed = TRUE)
  }
})

test_that("the error names an unknown dataset key and never prints its value", {
  e <- expect_error(
    dta_dataset_from_list(sd_tabular(zz = "SENTINEL_VALUE_Q7")),
    class = "dta_dataset_unknown_key"
  )
  expect_identical(e$keys, "zz")
  expect_false(grepl("SENTINEL_VALUE_Q7", conditionMessage(e), fixed = TRUE))
})

test_that("an abbreviated or singular dataset key is refused, not completed from its first letters", {
  cases <- list(
    list(sd_tabular(), "desc"),
    list(sd_tabular(), "template_vers"),
    list(list(id = "t", type = "tabular", files = sd_files), "column"),
    list(list(id = "t", type = "tabular", columns = sd_columns), "file"),
    list(sd_tabular(), "rule"),
    list(sd_file(), "rule"),
    list(sd_file(), "column"),
    list(sd_matrix(), "row_label")
  )
  for (case in cases) {
    entry <- case[[1]]
    entry[[case[[2]]]] <- "x"
    e <- expect_error(dta_dataset_from_list(entry), class = "dta_dataset_unknown_key")
    expect_identical(e$keys, case[[2]])
  }
})

test_that("every unknown dataset key is named at once, an unnamed one too", {
  e <- expect_error(
    dta_dataset_from_list(c(sd_tabular(lable = "x", nme = "y"), list("stray"))),
    class = "dta_dataset_unknown_key"
  )
  expect_setequal(e$keys, c("lable", "nme", ""))
})

test_that("a misspelt `type` is named as unknown, not only reported as a missing type", {
  e <- expect_error(
    dta_dataset_from_list(list(id = "t", typ = "tabular", files = sd_files)),
    class = "dta_dataset_unknown_key"
  )
  expect_identical(e$keys, "typ")
})

test_that("`container` on a dataset is refused with the place it belongs", {
  e <- expect_error(
    dta_dataset_from_list(sd_file(container = "a.zip")),
    class = "dta_dataset_unknown_key"
  )
  expect_identical(e$keys, "container")
  expect_match(conditionMessage(e), "files", fixed = TRUE)
  l <- lint_dta(sd_file(container = "a.zip"))
  expect_identical(sum(l$code == "file_container_misplaced"), 1L)
  expect_false("dataset_field_unknown" %in% l$code)
})

test_that("DTADataSetFactory() refuses a misspelt or abbreviated argument itself", {
  for (key in c("colums", "desc", "file", "zz")) {
    args <- list("tabular", id = "t", files = sd_files)
    args[[key]] <- "x"
    e <- expect_error(do.call(DTADataSetFactory, args), class = "dta_dataset_unknown_key")
    expect_identical(e$keys, key)
  }
  e <- expect_error(
    DTADataSetFactory(ty = "tabular", id = "t", files = sd_files),
    class = "dta_dataset_unknown_key"
  )
  expect_identical(e$keys, "ty")
  e <- expect_error(
    DTADataSetFactory("file", id = "f", files = sd_files, rul = list()),
    class = "dta_dataset_unknown_key"
  )
  expect_identical(e$keys, "rul")
})

test_that("DTADataSetFactory() keeps taking its arguments positionally and through a wrapper", {
  ds <- DTADataSetFactory("tabular", sd_columns, id = "t", files = sd_files)
  expect_identical(names(ds@specs@columns), "A")
  wrap <- function(...) DTADataSetFactory(...)
  expect_identical(wrap("file", id = "f", files = sd_files)@id, "f")
})

test_that("a dataset with every documented key of its type builds and lints clean of unknown keys", {
  rules <- list(list(id = "u", type = "col_unique", columns = "A"))
  tab <- c(sd_tabular(name = "N", description = "D", rules = rules), sd_provenance)
  mat <- c(
    sd_matrix(name = "N", description = "D", rules = list(list(id = "u", type = "col_unique", columns = "G"))),
    sd_provenance
  )
  fil <- c(sd_file(name = "N", description = "D"), sd_provenance)
  for (x in list(tab, mat, fil)) {
    expect_setequal(names(x), sd_keys[[x$type]])
    ds <- dta_dataset_from_list(x)
    expect_identical(ds@description, "D")
    expect_identical(ds@template_version, "1.0")
    expect_false("dataset_field_unknown" %in% lint_dta(x)$code)
  }
})

test_that("a key that belongs to another dataset type keeps its own class and code", {
  expect_error(
    dta_dataset_from_list(sd_tabular(row_labels = list(list(id = "G", type = "SAS Char")))),
    class = "dta_row_labels_key"
  )
  expect_error(dta_dataset_from_list(sd_matrix(columns = sd_columns)), class = "dta_matrix_columns_key")
  expect_false("dataset_field_unknown" %in% lint_dta(sd_matrix(columns = sd_columns))$code)
  expect_false("dataset_field_unknown" %in% lint_dta(sd_file(columns = sd_columns))$code)
  # A runtime key is a known one with its own refusal.
  expect_false("dataset_field_unknown" %in% lint_dta(sd_file(paths = "x"))$code)
  expect_error(dta_dataset_from_list(sd_file(paths = "x")), class = "dta_dataset_runtime_key")
})

test_that("lint_dta() reports a dataset's unknown keys as one error that names them and no value", {
  l <- lint_dta(sd_tabular(colums = "SENTINEL_VALUE_Q7", desc = "x"))
  hit <- l[l$code == "dataset_field_unknown", ]
  expect_identical(nrow(hit), 1L)
  expect_identical(hit$severity, "error")
  expect_match(hit$message, "'colums'", fixed = TRUE)
  expect_match(hit$message, "'desc'", fixed = TRUE)
  expect_false(any(grepl("SENTINEL_VALUE_Q7", l$message, fixed = TRUE)))

  # An unsupported type does not hide the unknown key beside it.
  l <- lint_dta(list(id = "x", type = "tabelar", files = sd_files, colums = sd_columns))
  expect_true(all(c("dataset_invalid", "dataset_field_unknown") %in% l$code))
})

test_that("a misspelt or singular dataset key is a lint error, so both YAML readers refuse it as one", {
  for (case in list(
    list(sd_file(), "rule"),
    list(sd_file(), "column"),
    list(list(id = "t", type = "tabular", files = sd_files), "colums")
  )) {
    body <- case[[1]]
    body[[case[[2]]]] <- sd_columns
    expect_identical(lint_dta(body)$severity[lint_dta(body)$code == "dataset_field_unknown"], "error")

    path <- withr::local_tempfile(fileext = ".yaml")
    yaml::write_yaml(body, path)
    e <- expect_error(read_dataset_from_yaml(path), class = "dta_lint_error")
    expect_true("dataset_field_unknown" %in% e$findings$code)

    doc <- withr::local_tempfile(fileext = ".yaml")
    yaml::write_yaml(list(metadata = list(title = "T", version = "1.0"), datasets = list(body)), doc)
    e <- expect_error(read_dta_from_yaml(doc), class = "dta_lint_error")
    expect_true("dataset_field_unknown" %in% e$findings$code)
  }
})

sd_validate_template <- function(body, extra = NULL) {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(root, "templates"))
  writeLines(
    c("kind: dta_dataset_template", "id: tpl", "version: \"1.0\"", "dataset:", paste0("  ", body), extra),
    file.path(root, "templates", "tpl.dta-dataset-template.yaml")
  )
  validate_template(root)
}
sd_template_body <- c("id: ds1", "type: tabular", "files: {filename: x.csv, type: csv}", "columns:", "  - {id: A, type: SAS Char}")

test_that("validate_template() reports unknown keys of a dataset template, and nothing for a clean one", {
  res <- sd_validate_template(c(sd_template_body, "desc: shortened", "colums: []"))
  hit <- res[res$code == "dataset_field_unknown", ]
  expect_identical(nrow(hit), 1L)
  expect_identical(hit$severity, "error")
  expect_match(hit$message, "'desc'", fixed = TRUE)
  expect_match(hit$message, "'colums'", fixed = TRUE)

  res <- sd_validate_template(c("id: report", "type: file", "files: {filename: r.pdf, type: any}", "rule: []"))
  expect_identical(res$severity[res$code == "dataset_field_unknown"], "error")

  expect_false("dataset_field_unknown" %in% sd_validate_template(sd_template_body)$code)
})

test_that("validate_template() reports an option target that names no dataset key", {
  option <- function(target) c("options:", "  - id: o", paste0("    target: ", target))
  res <- sd_validate_template(sd_template_body, option("dataset.desc"))
  expect_identical(res$severity[res$code == "target_invalid"], "warning")
  expect_false("target_invalid" %in% sd_validate_template(sd_template_body, option("dataset.description"))$code)
})

# ---- The arguments of DTARuleFactory() -----------------------------------------

test_that("an abbreviated `type` or `id` is refused, not completed from its first letters", {
  for (key in c("t", "ty", "typ")) {
    args <- list(id = "r", columns = "A")
    args[[key]] <- "col_unique"
    e <- expect_error(do.call(DTARuleFactory, args), class = "dta_rule_unknown_argument")
    expect_identical(e$keys, key)
  }
  e <- expect_error(
    DTARuleFactory(i = "r", type = "col_unique", columns = "A"),
    class = "dta_rule_unknown_argument"
  )
  expect_identical(e$keys, "i")
  wrap <- function(...) DTARuleFactory(...)
  e <- expect_error(wrap(id = "r", ty = "col_unique", columns = "A"), class = "dta_rule_unknown_argument")
  expect_identical(e$keys, "ty")
})

test_that("a misspelt `type` is named, rather than failing as a missing argument", {
  e <- expect_error(
    DTARuleFactory(id = "r", tpye = "col_unique", columns = "A"),
    class = "dta_rule_unknown_argument"
  )
  expect_identical(e$keys, "tpye")
})

test_that("an argument the rule type does not take is refused with the same class", {
  e <- expect_error(
    DTARuleFactory("r", "col_unique", column = "A"),
    class = "dta_rule_unknown_argument"
  )
  expect_identical(e$keys, "column")
  e <- expect_error(
    DTARuleFactory("r", "col_unique", columns = "A", min = 1),
    class = "dta_rule_unknown_argument"
  )
  expect_identical(e$keys, "min")
})

test_that("DTARuleFactory() keeps taking `id` and `type` positionally and through a wrapper", {
  expect_identical(DTARuleFactory("r", "col_unique", columns = "A")@id, "r")
  wrap <- function(...) DTARuleFactory(...)
  expect_identical(wrap("r", "col_range", columns = "A", min = 1, max = 2)@type, "col_range")
  expect_identical(do.call(DTARuleFactory, list("r", "col_unique", columns = "A"))@id, "r")
})

test_that("lint_dta() and the column reader refuse a rule whose `type` is abbreviated", {
  rule <- list(id = "u", ty = "col_unique", columns = "A")
  l <- lint_dta(sd_tabular(rules = list(rule)))
  bad <- l[l$code == "rule_invalid", ]
  expect_identical(nrow(bad), 1L)
  expect_match(bad$message, "\"ty\"", fixed = TRUE)
  expect_error(specs_from_list(sd_columns, list(rule)), class = "dta_rule_unknown_argument")
})

# ---- The top-level keys of a document ------------------------------------------

test_that("an unknown top-level key of a document is a lint error and both readers refuse it", {
  md <- list(title = "T", version = "1.0")
  cases <- list(
    datasetsX = list(metadata = md, datasetsX = list(sd_tabular())),
    metadata_old = list(metadata_old = md, datasets = list(sd_tabular())),
    containers_x = list(metadata = md, datasets = list(sd_tabular()), containers_x = list(list(id = "c", filename = "a.zip"))),
    dataset = list(metadata = md, dataset = list(sd_tabular()))
  )
  for (key in names(cases)) {
    l <- lint_dta(cases[[key]])
    expect_identical(l$severity[l$code == "document_field_unknown"], "error", info = key)
    e <- expect_error(suppressMessages(dta_from_list(cases[[key]])), class = "dta_lint_error")
    expect_true("document_field_unknown" %in% e$findings$code)
    path <- withr::local_tempfile(fileext = ".yaml")
    yaml::write_yaml(cases[[key]], path)
    e <- expect_error(suppressMessages(read_dta_from_yaml(path)), class = "dta_lint_error")
    expect_true("document_field_unknown" %in% e$findings$code)
  }
})

test_that("the document builder reads the top-level keys exactly, never by their first letters", {
  for (key in c("datasetsX", "metadata_old", "containers_x")) {
    x <- list()
    x[[key]] <- list(list(id = "c", filename = "a.zip"))
    e <- expect_error(
      suppressMessages(DTAtools:::dta_from_list_build(x)),
      class = "dta_document_unknown_key"
    )
    expect_identical(e$keys, key)
  }
})

test_that("a bare dataset, bare columns or a list of datasets is not read as an empty document", {
  for (x in list(sd_tabular(), list(columns = sd_columns), list(sd_tabular()))) {
    expect_error(suppressMessages(dta_from_list(x)), class = "dta_document_unknown_key")
  }
  bare <- system.file("extdata", "gf_dataset.yaml", package = "DTAtools")
  e <- expect_error(suppressMessages(read_dta_from_yaml(bare)), class = "dta_document_unknown_key")
  expect_match(conditionMessage(e), "read_dataset_from_yaml", fixed = TRUE)
})

test_that("an empty list still builds an empty document", {
  expect_length(suppressMessages(dta_from_list(list()))@datasets, 0L)
})

# ---- Constraints assigned after construction -----------------------------------

sd_group_rule <- function() {
  DTARuleFactory(
    "g", "group_condition",
    group_by = "A",
    conditions = list(c1 = list(A = list(equals = "x")), c2 = list(B = list(equals = "y"))),
    constraints = list(list(id = "k", type = "mutually_exclusive", left = "c1", right = "c2"))
  )
}

test_that("a misspelt key assigned into a built constraint is refused", {
  rule <- sd_group_rule()
  e <- expect_error(
    rule@constraints[[1]]$left_scop <- "all",
    class = "dta_group_constraint_unknown_key"
  )
  expect_identical(e$keys, "left_scop")
})

test_that("an assigned constraint of an unknown or alias type is refused, not stored and never evaluated", {
  rule <- sd_group_rule()
  for (type in c("not_both", "exclusive")) {
    changed <- rule@constraints
    changed[[1]]$type <- type
    expect_error(rule@constraints <- changed, class = "dta_group_constraint_unsupported_type")
  }
})

test_that("an assigned scope that is neither any nor all is refused", {
  rule <- sd_group_rule()
  expect_error(rule@constraints[[1]]$left_scope <- "al", class = "dta_group_constraint_invalid_scope")
  # Both of them at once is not one of them either.
  expect_error(rule@constraints[[1]]$left_scope <- c("any", "all"), class = "dta_group_constraint_invalid_scope")
})

test_that("an assigned constraint that lost a condition name is refused", {
  rule <- sd_group_rule()
  expect_error(rule@constraints[[1]]$right <- NULL, class = "dta_group_constraint_missing_condition")
})

test_that("the constructor refuses an unsupported type and a bad scope with the same classes", {
  make <- function(constraint) {
    DTARuleGroupCondition(
      id = "g", group_by = "A",
      conditions = list(c1 = list(A = list(equals = "x"))),
      constraints = list(constraint)
    )
  }
  expect_error(make(list(type = "exclusive", left = "c1", right = "c1")), class = "dta_group_constraint_unsupported_type")
  expect_error(
    make(list(type = "requires", `if` = "c1", then = "c1", if_scope = "al")),
    class = "dta_group_constraint_invalid_scope"
  )
})

test_that("the constraints a rule holds can be read, changed within the grammar and assigned back", {
  rule <- sd_group_rule()
  kept <- rule@constraints
  rule@constraints <- kept
  expect_identical(rule@constraints, kept)
  kept[[1]]$left_scope <- "all"
  rule@constraints <- kept
  expect_identical(rule@constraints[[1]]$left_scope, "all")
})

# ---- Values the evaluation would not read as written ---------------------------

sd_make_requires <- function(...) {
  DTARuleGroupCondition(
    id = "g", group_by = "A",
    conditions = list(c1 = list(A = list(equals = "x"))),
    constraints = list(list(id = "k", type = "requires", `if` = "c1", then = "c1", ...))
  )
}

test_that("a scope that merely compares equal to a word is refused, since it would be read as any", {
  for (scope in list(list(k = "all"), factor("all"), c(k = "all"))) {
    expect_error(sd_make_requires(if_scope = scope), class = "dta_group_constraint_invalid_scope")
  }
  rule <- sd_group_rule()
  for (scope in list(list("all"), factor("all"), c(k = "all"))) {
    expect_error(rule@constraints[[1]]$left_scope <- scope, class = "dta_group_constraint_invalid_scope")
  }
})

test_that("a scope that is not one plain word is refused without printing what it holds", {
  holds <- list(token = "SENTINEL_VALUE_Q7", other = "SENTINEL_VALUE_Q8")
  e <- expect_error(sd_make_requires(then_scope = holds), class = "dta_group_constraint_invalid_scope")
  expect_no_match(conditionMessage(e), "SENTINEL", fixed = TRUE)
  rule <- sd_group_rule()
  e <- expect_error(
    rule@constraints[[1]]$left_scope <- c("SENTINEL_VALUE_Q7", "any"),
    class = "dta_group_constraint_invalid_scope"
  )
  expect_no_match(conditionMessage(e), "SENTINEL", fixed = TRUE)
})

test_that("an assigned type that is not the plain word is refused, not stored and never evaluated", {
  rule <- sd_group_rule()
  types <- list(
    factor("mutually_exclusive"), c(k = "mutually_exclusive"), list("mutually_exclusive"),
    c("mutually_exclusive", "requires"), list()
  )
  for (type in types) {
    expect_error(rule@constraints[[1]]$type <- type, class = "dta_group_constraint_unsupported_type")
  }
  expect_error(
    DTARuleGroupCondition(
      id = "g", group_by = "A",
      conditions = list(c1 = list(A = list(equals = "x"))),
      constraints = list(list(type = c("requires", "requires"), `if` = "c1", then = "c1"))
    ),
    class = "dta_group_constraint_unsupported_type"
  )
})

test_that("an assigned constraint without a plain id is refused: construction would have given it one", {
  rule <- sd_group_rule()
  expect_error(rule@constraints[[1]]$id <- NULL, class = "dta_group_constraint_missing_id")
  expect_error(rule@constraints[[1]]$id <- factor("k"), class = "dta_group_constraint_missing_id")
})

test_that("a misspelt id or type is named, not reported as a missing one", {
  e <- expect_error(
    dta_dataset_from_list(list(idd = "t", type = "tabular", files = sd_files, columns = sd_columns)),
    class = "dta_dataset_unknown_key"
  )
  expect_identical(e$keys, "idd")
  e <- expect_error(dta_dataset_from_list(list(type = "tabular", colums = sd_columns)), class = "dta_dataset_unknown_key")
  expect_identical(e$keys, "colums")
})

test_that("DTADataSetFactory() lists the keys of the type it was asked for", {
  e <- expect_error(DTADataSetFactory("file", id = "f", zz = 1), class = "dta_dataset_unknown_key")
  expect_no_match(conditionMessage(e), "\"row_labels\"", fixed = TRUE)
})

test_that("DTARuleFactory() names every refused argument at once", {
  e <- expect_error(DTARuleFactory("u", "col_unique", columns = "A", min = 1, zz = 1), class = "dta_rule_unknown_argument")
  expect_setequal(e$keys, c("min", "zz"))
})

test_that("validate_template() reports an option target below a name that is no dataset key", {
  option <- function(target) c("options:", "  - id: o", paste0("    target: ", target))
  for (target in c("dataset.colums.A.label", "dataset.rule.r.description")) {
    res <- sd_validate_template(sd_template_body, option(target))
    expect_identical(res$severity[res$code == "target_invalid"], "warning", info = target)
  }
  expect_false("target_invalid" %in% sd_validate_template(sd_template_body, option("dataset.columns.A.label"))$code)
})
