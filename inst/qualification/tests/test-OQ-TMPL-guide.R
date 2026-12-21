# write_template_guide(): one readable document per usable template.
# REQ-TMPL-040.
#
# Every expected value below is read straight from the bundled template YAML
# (qa_read_yaml) or taken from the requirement text -- never from the function
# under qualification or its internals. Output goes to qa_tempdir() only.

guide_lib <- function() system.file("extdata", "library", package = "DTAtools")
guide_folder <- function(name) {
  if (grepl("[.]dta-vocabulary[.]", name)) "vocabulary" else if (grepl("[.]dta-party[.]", name)) "parties" else "templates"
}
guide_yaml <- function(name) qa_read_yaml(file.path(guide_lib(), guide_folder(name), name))

# The usable (non-abstract) creation templates of the bundled library, with the
# file name each must be written to: `<id>_v<version>_template_guide.docx`.
guide_templates <- function() {
  files <- list.files(file.path(guide_lib(), "templates"), pattern = "[.]dta-template[.]yaml$")
  docs <- Filter(function(d) !isTRUE(d[["abstract"]]), lapply(files, guide_yaml))
  stats::setNames(
    vapply(docs, function(d) sprintf("%s_v%s_template_guide.docx", d[["id"]], d[["version"]]), ""),
    vapply(docs, function(d) as.character(d[["id"]]), "")
  )
}

guide_write <- function(root, ...) {
  dir <- tempfile("guides", tmpdir = root)
  paths <- suppressMessages(write_template_guide(guide_lib(), dir, quiet = TRUE, ...))
  list(dir = dir, paths = paths)
}

# The raw XML of every header and footer part of a .docx.
guide_hf_xml <- function(file) {
  out <- tempfile("unz", tmpdir = dirname(file))
  utils::unzip(file, exdir = out)
  parts <- list.files(file.path(out, "word"), pattern = "^(header|footer)[0-9]*[.]xml$", full.names = TRUE)
  vapply(parts, function(p) paste(readLines(p, warn = FALSE, encoding = "UTF-8"), collapse = ""), "")
}

# Table rows of a document, each as a character vector of its cells.
guide_rows <- function(file) {
  rows <- list()
  for (tb in qa_docx_tables(file)) {
    for (i in seq_len(nrow(tb))) rows[[length(rows) + 1L]] <- as.character(unlist(tb[i, ]))
  }
  rows
}

# ---- REQ-TMPL-040: what the guide says ---------------------------------------

test_that("OQ-TMPL-086 | one document is written per usable template, named from its id and version | REQ-TMPL-040", {
  expected <- guide_templates()
  res <- guide_write(qa_tempdir())

  qa_check("the library has at least two usable templates", length(expected) >= 2L)
  qa_step("the result is named by template id", sort(names(expected)), sort(names(res$paths)))
  qa_step("the files written are <id>_v<version>_template_guide.docx", sort(unname(expected)), sort(list.files(res$dir)))
  qa_check("each file is a readable document with text", all(vapply(
    res$paths, function(f) nchar(qa_docx_text(f)) > 0L, logical(1)
  )))
})

test_that("OQ-TMPL-087 | a question card shows the option label together with its pre-filled answer | REQ-TMPL-040", {
  parent <- guide_yaml("biomarker_gf.dta-template.yaml")
  child <- guide_yaml("biomarker_gf_acme.dta-template.yaml")
  header_id <- as.character(child[["options"]][[1]][["id"]])
  header_label <- as.character(Filter(function(o) identical(o[["id"]], header_id), parent[["options"]])[[1]][["label"]])
  prefilled <- as.character(child[["options"]][[1]][["default"]])
  res <- guide_write(qa_tempdir())
  # One card is one table: its heading row carries the label, a body row the answer.
  together <- vapply(qa_docx_tables(res$paths[["biomarker_gf_acme"]]), function(tb) {
    cells <- as.matrix(tb)
    has_label <- any(startsWith(as.character(cells[, ncol(cells)]), header_label))
    has_answer <- any(cells[, 1] %in% "Pre-filled answer" & cells[, ncol(cells)] %in% prefilled)
    has_label && has_answer
  }, logical(1))

  qa_step("the child YAML pre-fills the header with ACME Labs", "ACME Labs", prefilled)
  qa_check("a single table holds both the question label and the pre-filled answer", any(together))
})

test_that("OQ-TMPL-088 | each page has a running header and footer with page fields, the organisation, and the template id and version | REQ-TMPL-040", {
  parent <- guide_yaml("biomarker_gf.dta-template.yaml")
  res <- guide_write(qa_tempdir(), organisation = "Qualification Org")
  all <- paste(guide_hf_xml(res$paths[["biomarker_gf"]]), collapse = " ")

  qa_check("a PAGE field is present", grepl("PAGE", all, fixed = TRUE))
  qa_check("a NUMPAGES field is present", grepl("NUMPAGES", all, fixed = TRUE))
  qa_check("the organisation passed in is printed", grepl("Qualification Org", all, fixed = TRUE))
  qa_check("the template id is printed", grepl(parent[["id"]], all, fixed = TRUE))
  qa_check("the template version is printed", grepl(as.character(parent[["version"]]), all, fixed = TRUE))
})

test_that("OQ-TMPL-089 | every column of a dataset template is listed, and a column the DTA template adds is tagged | REQ-TMPL-040", {
  ds <- guide_yaml("gf_smrnaseq.dta-dataset-template.yaml")
  ids <- vapply(ds[["dataset"]][["columns"]], function(cl) as.character(cl[["id"]]), "")
  child <- guide_yaml("biomarker_gf_acme.dta-template.yaml")
  added <- as.character(child[["datasets"]][[1]][["patch"]][["add_columns"]][[1]][["id"]])
  file <- guide_write(qa_tempdir())$paths[["biomarker_gf_acme"]]
  text <- qa_docx_text(file)
  # The tag and the id share one table row.
  tagged <- vapply(guide_rows(file), function(cells) {
    any(startsWith(cells, added)) && any(grepl("Added by this template", cells, fixed = TRUE))
  }, logical(1))

  qa_check("the dataset template declares columns", length(ids) > 0L)
  qa_step("no column id of the dataset template is missing", character(0), ids[!vapply(ids, grepl, NA, x = text, fixed = TRUE)])
  qa_check("the added column's row carries 'Added by this template'", any(tagged))
})

# ---- REQ-TMPL-040: what the guide refuses ------------------------------------

test_that("OQ-TMPL-090 | an abstract template gets no document of its own and is refused when asked for | REQ-TMPL-040", {
  lib <- file.path(qa_tempdir(), "abstractlib")
  dir.create(file.path(lib, "templates"), recursive = TRUE)
  src <- readLines(file.path(guide_lib(), "templates", "biomarker_gf.dta-template.yaml"), encoding = "UTF-8")
  writeLines(
    sub("^id: biomarker_gf$", "id: building_block\nabstract: true", src),
    file.path(lib, "templates", "building_block.dta-template.yaml")
  )
  file.copy(file.path(guide_lib(), "templates", "biomarker_gf.dta-template.yaml"), file.path(lib, "templates"))
  dir <- file.path(qa_tempdir(), "abstractout")

  err <- tryCatch(write_template_guide(lib, dir, templates = "building_block", quiet = TRUE), error = function(e) e)
  qa_check("asking for the abstract template is refused with the abstract condition", inherits(err, "dta_template_guide_abstract"))
  suppressMessages(write_template_guide(lib, dir, quiet = TRUE))
  qa_step("a run over the library writes only the usable template", "biomarker_gf_v1.0_template_guide.docx", list.files(dir))
})

test_that("OQ-TMPL-091 | an existing output file is not replaced unless overwrite = TRUE | REQ-TMPL-040", {
  dir <- file.path(qa_tempdir(), "exists")
  dir.create(dir)
  file <- file.path(dir, guide_templates()[["biomarker_gf"]])
  writeLines("precious", file)
  before <- unname(tools::md5sum(file))

  err <- tryCatch(write_template_guide(guide_lib(), dir, quiet = TRUE), error = function(e) e)
  qa_check("the call is refused with the exists condition", inherits(err, "dta_template_guide_exists"))
  qa_step("and the file is byte-for-byte unchanged", before, unname(tools::md5sum(file)))
})

test_that("OQ-TMPL-092 | a format other than docx or pdf is refused | REQ-TMPL-040", {
  dir <- file.path(qa_tempdir(), "badformat")
  err <- tryCatch(write_template_guide(guide_lib(), dir, format = "html", quiet = TRUE), error = function(e) e)
  qa_check("html is refused with the format condition", inherits(err, "dta_template_guide_format"))
  qa_check("and nothing was written", length(list.files(dir)) == 0L)
})

# ---- REQ-TMPL-040: a single template file ------------------------------------

test_that("OQ-TMPL-099 | one template file is guided from inside its library folder and refused anywhere else | REQ-TMPL-040", {
  src <- file.path(guide_lib(), "templates", "biomarker_gf.dta-template.yaml")
  labels <- vapply(guide_yaml("biomarker_gf.dta-template.yaml")[["options"]], function(o) as.character(o[["label"]]), "")
  out_dir <- file.path(qa_tempdir(), "single")
  got <- suppressMessages(write_template_guide(src, out_dir, quiet = TRUE))
  text <- qa_docx_text(got[["biomarker_gf"]])
  qa_check("the template declares options to look for", length(labels) > 0L)
  qa_step(
    "a file in templates/ of its library is guided, with every option label of that template",
    character(0), labels[!vapply(labels, grepl, NA, x = text, fixed = TRUE)]
  )

  # The same file copied into the root of a directory sits in no kind folder.
  stray_dir <- qa_tempdir()
  stray <- file.path(stray_dir, "biomarker_gf.dta-template.yaml")
  file.copy(src, stray)
  out <- file.path(qa_tempdir(), "refused")
  err <- tryCatch(write_template_guide(stray, out, quiet = TRUE), error = function(e) e)
  qa_check(
    "a file outside the folder of its kind is refused with the no-templates condition",
    inherits(err, "dta_template_guide_no_templates")
  )
  qa_check("and nothing was written", !dir.exists(out))
})

# ---- REQ-TMPL-040 / REQ-EXPORT-039: the rules, in the shared words ----------
#
# The rule parameters are read from the bundled dataset template's YAML; the
# sentences are written by hand from the wording specification restated in
# REQ-EXPORT-036 (the condition form, the operator table and the missing-value
# notes, typographic double quotes around text values, lists read "a, b and
# c"). The guide's cell is then compared with the Word cell write_dataset_metadata()
# writes for the same rule: REQ-EXPORT-039 asks for the same lines in both.

test_that("OQ-TMPL-114 | the guide's rules table describes each rule in the same plain-English lines as the Word documents | REQ-TMPL-040 REQ-EXPORT-039", {
  rules <- guide_yaml("gf_smrnaseq.dta-dataset-template.yaml")[["dataset"]][["rules"]]
  rule <- function(id) Filter(function(r) identical(r[["id"]], id), rules)[[1]]
  eq <- rule("check_equals")
  uq <- rule("unique_check")
  lq <- intToUtf8(0x201c)
  rq <- intToUtf8(0x201d)
  bullet <- intToUtf8(0x2022)
  if_col <- names(eq[["condition"]])[[1]]
  then_col <- names(eq[["then"]])[[1]]
  expected <- list(
    check_equals = c(
      paste0("Purpose: ", eq[["description"]]),
      paste0(
        "When ", if_col, " is equal to ", lq, eq[["condition"]][[1]][["equals"]], rq, ", ",
        then_col, " must be equal to ", lq, eq[["then"]][[1]][["equals"]], rq, "."
      ),
      "Missing values:",
      paste(bullet, "If", if_col, "is missing, the condition is not met and the row is not checked."),
      paste(bullet, "If", then_col, "is missing in a row that meets the condition, the rule is violated.")
    ),
    unique_check = c(
      paste0(
        "No two rows may have the same combination of values in columns ",
        paste(utils::head(unlist(uq[["columns"]]), -1), collapse = ", "), " and ",
        utils::tail(unlist(uq[["columns"]]), 1), "."
      ),
      paste(
        "Missing values: Two missing values are equal; so are two",
        paste0(lq, "not a number", rq, " (NaN) values, which are not missing.")
      )
    )
  )

  out <- guide_write(qa_tempdir(), templates = "biomarker_gf")
  rule_tabs <- Filter(function(t) nrow(t) > 0 && identical(t$col1[[1]], "Rule ID"), qa_docx_tables(out$paths[["biomarker_gf"]]))
  qa_step("the guide has one rules table for the dataset with rules", 1L, length(rule_tabs))
  tab <- rule_tabs[[1]]
  qa_step("with exactly the columns Rule ID and Description", c("Rule ID", "Description"), unname(unlist(tab[1, ])))
  ids <- vapply(names(expected), function(id) match(TRUE, startsWith(tab$col1, id)), integer(1))
  guide_cells <- tab$col2[ids]
  for (i in seq_along(expected)) {
    qa_step(
      paste0("guide: rule ", names(expected)[[i]], " is described in the specified lines"),
      paste(expected[[i]], collapse = "\n"), guide_cells[[i]]
    )
  }

  # The same two rules in a Word document of write_dataset_metadata().
  cols <- unique(c(if_col, then_col, unlist(uq[["columns"]])))
  ds <- DTADataSetTabular(
    id = "gf_rules",
    specs = DTAColumnSpecCollection(
      columns = stats::setNames(lapply(cols, function(nm) DTAColumnSpec(id = nm, type = "SAS Char", nullable = TRUE)), cols),
      rules = list(
        DTARuleColCondition(
          id = "check_equals", description = eq[["description"]],
          condition = stats::setNames(list(list(equals = eq[["condition"]][[1]][["equals"]])), if_col),
          then = stats::setNames(list(list(equals = eq[["then"]][[1]][["equals"]])), then_col)
        ),
        DTARuleColUnique(id = "unique_check", columns = unlist(uq[["columns"]]))
      )
    )
  )
  word <- file.path(qa_tempdir(), "gf_rules.docx")
  write_dataset_metadata(ds, file = word, quiet = TRUE)
  word_tab <- Filter(function(t) nrow(t) > 0 && identical(t$col1[[1]], "Rule ID"), qa_docx_tables(word))[[1]]
  qa_step(
    "the guide's cells hold the same lines as the Word document's cells",
    word_tab$col2[match(names(expected), word_tab$col1)], guide_cells
  )
  qa_check(
    "no guide rule cell holds a YAML key of the rule definition",
    !any(grepl("(^|\\s)(type|columns|condition|then):", tab$col2[-1]))
  )
})

# ---- REQ-TMPL-070: a problem in a guide is a warning --------------------------

# A library root with the given files, each written into its kind folder.
guide_scratch_library <- function(files, env = parent.frame()) {
  root <- qa_tempdir(env)
  for (name in names(files)) {
    folder <- file.path(root, guide_folder(name))
    dir.create(folder, recursive = TRUE, showWarnings = FALSE)
    writeLines(files[[name]], file.path(folder, name))
  }
  root
}

test_that("OQ-TMPL-164 | a guide that lists a problem warns, and its document lists the same problem with its cause | REQ-TMPL-070 | tags: white-box", {
  dataset_template <- c(
    "kind: dta_dataset_template", "id: stu_dt", "version: '1.0'", "label: Study data",
    "dataset:", "  id: stu", "  name: Study data", "  type: tabular",
    "  files:", "    filename: stu.csv", "    type: csv",
    "  columns:",
    "    - {id: A, type: SAS Char, format: SAS $9., nullable: false}"
  )
  creation_template <- c(
    "kind: dta_creation_template", "id: stu_ct", "version: '1.0'", "label: Study CT",
    "base:", "  metadata:", "    title: T",
    "datasets:", "  - template: stu_dt@1.0"
  )

  # (1) A problem that does not stop the guide: only the comparison with the
  # dataset template failed, so no template has a note of its own. The problem
  # is still a row of the document, and the guide warns because of that row.
  lib <- guide_scratch_library(list(
    "stu.dta-dataset-template.yaml" = dataset_template,
    "stu_ct.dta-template.yaml" = creation_template
  ))
  testthat::local_mocked_bindings(
    .tgc_template_dataset = function(ds, ctx, overrides = list(), token_env = NULL) {
      ctx$problem("ignored", "COMPARISON-WITH-THE-DATASET-TEMPLATE-FAILED")
      NULL
    }
  )
  out <- tempfile("guides", tmpdir = qa_tempdir())
  caught <- NULL
  suppressMessages(withCallingHandlers(
    write_template_guide(lib, out, templates = "stu_ct", quiet = TRUE),
    warning = function(w) {
      if (inherits(w, "dta_template_guide_problems")) caught <<- w
      invokeRestart("muffleWarning")
    }
  ))
  qa_check("the guide warns with class dta_template_guide_problems", !is.null(caught))
  doc_text <- qa_docx_text(list.files(out, full.names = TRUE)[[1]])
  qa_check(
    "and the document lists the same problem",
    grepl("COMPARISON-WITH-THE-DATASET-TEMPLATE-FAILED", doc_text, fixed = TRUE)
  )
})

test_that("OQ-TMPL-165 | a dataset template that the strict reader refuses is listed in the guide as a problem of that template, with the key it refused | REQ-TMPL-070", {
  lib <- guide_scratch_library(list(
    "bad_dt.dta-dataset-template.yaml" = c(
      "kind: dta_dataset_template", "id: bad_dt", "version: '1.0'", "label: Bad",
      "dataset:", "  id: bad", "  name: Bad", "  type: tabular",
      "  files:", "    filename: bad.csv", "    type: csv",
      "  columns:",
      "    - {id: A, type: SAS Char, format: SAS $9., nullble: true}"
    ),
    "bad_ct.dta-template.yaml" = c(
      "kind: dta_creation_template", "id: bad_ct", "version: '1.0'", "label: Bad CT",
      "base:", "  metadata:", "    title: T",
      "datasets:", "  - template: bad_dt@1.0"
    )
  ))
  out <- tempfile("guides", tmpdir = qa_tempdir())
  caught <- NULL
  suppressMessages(withCallingHandlers(
    write_template_guide(lib, out, templates = "bad_ct", quiet = TRUE),
    warning = function(w) {
      if (inherits(w, "dta_template_guide_problems")) caught <<- w
      invokeRestart("muffleWarning")
    }
  ))
  qa_check("the guide of a template that cannot be built warns", !is.null(caught))

  # The problems table of the document: one row per problem, the file it belongs
  # to in the first cell. The creation template's own row names the key as well;
  # what REQ-TMPL-070 adds is a row for the dataset template FILE that names it.
  rows <- guide_rows(list.files(out, full.names = TRUE)[[1]])
  own_rows <- Filter(function(r) identical(r[[1]], "bad_dt.dta-dataset-template.yaml"), rows)
  qa_check("the document lists a problem row for the dataset template's own file", length(own_rows) > 0L)
  qa_check(
    "and that row names the key the reader refused",
    any(vapply(own_rows, function(r) any(grepl("nullble", r, fixed = TRUE)), logical(1)))
  )
})

# ---- REQ-TMPL-072: a required party slot in the guide's sample build ----------

# A creation template whose supplier is a required party slot, over one dataset
# with one column, and the party profiles `profiles` (role, label).
guide_required_slot_library <- function(profiles, env = parent.frame()) {
  files <- list(
    "req.dta-template.yaml" = c(
      "kind: dta_creation_template", "id: req_ct", "version: '1.0'", "label: Required supplier",
      "base:", "  metadata:", "    title: T",
      "party_slots:",
      "  - {id: sup, label: The supplier, target: metadata.supplier, role: supplier, required: true}",
      "datasets:",
      "  - id: tiny", "    name: Tiny", "    type: tabular",
      "    files: {filename: t.csv, type: csv}",
      "    columns:", "      - {id: ZZCOL, type: SAS Char}", "    rules: []"
    )
  )
  for (id in names(profiles)) {
    files[[paste0(id, ".dta-party.yaml")]] <- c(
      "kind: dta_party_profile", paste0("id: ", id), "version: '1.0'",
      paste0("role: ", profiles[[id]][[1]]), paste0("label: ", profiles[[id]][[2]]),
      "affiliation:", paste0("  name: ", profiles[[id]][[2]])
    )
  }
  guide_scratch_library(files, env)
}

# The guide of `req_ct` in `lib`: its warnings by class, and the text of its document.
guide_required_slot_run <- function(lib, env = parent.frame()) {
  out <- tempfile("guides", tmpdir = qa_tempdir(env))
  classes <- character(0)
  suppressMessages(withCallingHandlers(
    write_template_guide(lib, out, templates = "req_ct", quiet = TRUE),
    warning = function(w) {
      classes <<- c(classes, class(w))
      invokeRestart("muffleWarning")
    }
  ))
  list(warned = classes, text = qa_docx_text(list.files(out, full.names = TRUE)[[1]]))
}

test_that("OQ-TMPL-168 | the guide of a template with a required party slot describes the datasets validate_template() builds | REQ-TMPL-072 REQ-TMPL-061", {
  lib <- guide_required_slot_library(list(p_acme = c("supplier", "ACME Labs")))
  qa_step("validate_template() passes the template", 0L, nrow(validate_template(lib)))

  run <- guide_required_slot_run(lib)
  qa_check("the document lists the dataset's column", grepl("ZZCOL", run$text, fixed = TRUE))
  qa_check("and has no note that the sample could not be built", !grepl("could not be built", run$text, fixed = TRUE))
  qa_check("and the guide warns about no problem", !("dta_template_guide_problems" %in% run$warned))
})

test_that("OQ-TMPL-169 | a required party slot no profile can fill is still reported by the guide as a sample that could not be built | REQ-TMPL-072 REQ-TMPL-061", {
  # The only profile is for a receiver, so nothing in the library fills the
  # supplier slot: validate_template() fails the template, and so does the guide.
  lib <- guide_required_slot_library(list(r_one = c("receiver", "Receiver Ltd")))
  validated <- validate_template(lib)
  qa_step("validate_template() reports the template as not buildable", "instantiate_failed", validated$code)

  run <- guide_required_slot_run(lib)
  qa_check("the guide warns, listing the problem", "dta_template_guide_problems" %in% run$warned)
  qa_check("its document says the sample could not be built", grepl("could not be built", run$text, fixed = TRUE))
  qa_check("and names the slot as required", grepl("is required", gsub("\\s+", " ", run$text), fixed = TRUE))
  qa_check("and has no dataset chapter for it", !grepl("ZZCOL", run$text, fixed = TRUE))
})

test_that("OQ-TMPL-182 | the guide explains a study token in a date-masked container answer without exposing the raw token | REQ-TMPL-058", {
  lib <- guide_scratch_library(list(
    "mask_ct.dta-template.yaml" = c(
      "kind: dta_creation_template", "id: mask_ct", "version: '1.0'", "label: Masked container",
      "base:", "  metadata:", "    title: Masked container", "    study: {id: 1199-187-a}",
      "datasets:", "  - id: ds1", "    name: Study data", "    type: tabular",
      "    files: {filename: data.tsv, type: tsv}",
      "    columns:", "      - {id: A, type: SAS Char}",
      "options:", "  - id: archive", "    label: Archive pattern", "    type: text",
      "    default: 's${study.id_underscore}_<<yyyyMMddHHmm>>_???_pgx.zip'",
      "    target: datasets.ds1.files.container"
    )
  ))
  out <- tempfile("guides", tmpdir = qa_tempdir())
  warnings <- character(0)
  suppressMessages(withCallingHandlers(
    write_template_guide(lib, out, templates = "mask_ct", quiet = TRUE),
    warning = function(w) {
      warnings <<- c(warnings, class(w))
      invokeRestart("muffleWarning")
    }
  ))
  text <- qa_docx_text(list.files(out, full.names = TRUE)[[1]])
  qa_check("the guide renders without a template-problem warning", !("dta_template_guide_problems" %in% warnings))
  qa_check(
    "the guide explains the underscore form of the study id",
    grepl("the study ID you enter, hyphens written as underscores", text, fixed = TRUE)
  )
  qa_check("the authored date mask remains readable", grepl("<<yyyyMMddHHmm>>", text, fixed = TRUE))
  qa_check("the glob question marks remain visible", grepl("_???_pgx.zip", text, fixed = TRUE))
  qa_check("the raw study token is not shown", !grepl("${study.id_underscore}", text, fixed = TRUE))
})

test_that("OQ-TMPL-189 | the problem of a dataset template whose file name carries a qualifier after its id is listed in the guide as a problem of that file, and one of a version nothing references is not | REQ-TMPL-070", {
  # The library lint accepts `<id>_<qualifier>.<suffix>` as a file name; the
  # row of a file named that way must not be dropped for not starting `<id>.`.
  lib <- guide_scratch_library(list(
    "bad_dt_v1.dta-dataset-template.yaml" = c(
      "kind: dta_dataset_template", "id: bad_dt", "version: '1.0'", "label: Bad",
      "dataset:", "  id: bad", "  name: Bad", "  type: tabular",
      "  files:", "    filename: bad.csv", "    type: csv",
      "  columns:",
      "    - {id: A, type: SAS Char, format: SAS $9., nullble: true}"
    ),
    # another version of the same id, broken too, which bad_ct does not reference
    "bad_dt_v2.dta-dataset-template.yaml" = c(
      "kind: dta_dataset_template", "id: bad_dt", "version: '2.0'", "label: Bad 2",
      "dataset:", "  id: bad", "  name: Bad", "  type: tabular",
      "  files:", "    filename: bad.csv", "    type: csv",
      "  columns:",
      "    - {id: A, type: SAS Char, format: SAS $9., otherkey: true}"
    ),
    "bad_ct.dta-template.yaml" = c(
      "kind: dta_creation_template", "id: bad_ct", "version: '1.0'", "label: Bad CT",
      "base:", "  metadata:", "    title: T",
      "datasets:", "  - template: bad_dt@1.0"
    )
  ))
  out <- tempfile("guides", tmpdir = qa_tempdir())
  suppressMessages(suppressWarnings(write_template_guide(lib, out, templates = "bad_ct", quiet = TRUE)))

  rows <- guide_rows(list.files(out, full.names = TRUE)[[1]])
  own_rows <- Filter(function(r) identical(r[[1]], "bad_dt_v1.dta-dataset-template.yaml"), rows)
  qa_check("the document lists a problem row for the qualified file name", length(own_rows) > 0L)
  qa_check(
    "and that row names the key the reader refused",
    any(vapply(own_rows, function(r) any(grepl("nullble", r, fixed = TRUE)), logical(1)))
  )
  qa_check(
    "no row is listed for the file of the version the template does not reference",
    !any(vapply(rows, function(r) any(grepl("bad_dt_v2", r, fixed = TRUE) | grepl("otherkey", r, fixed = TRUE)), logical(1)))
  )
})
