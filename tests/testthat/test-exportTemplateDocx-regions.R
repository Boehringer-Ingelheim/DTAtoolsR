# Tests for repeating regions ({#DATASETS} ... {/DATASETS}) in
# export_with_template() -- a span of the document body repeated once per
# dataset in the DTA, with per-dataset placeholders resolved inside each
# repetition and a bare dataset block bound to the current dataset.
#
# helper-docx.R (.make_template(), .docx_text(), .docx_paragraphs(),
# .read_docx_body_xml()) is sourced automatically by testthat before this
# file; it is reused rather than duplicated here.

# officer::docx_summary() of a filled-in template, for structural assertions
# (content_type / doc_index / text). Reused by every test below instead of
# repeating the read_docx() + docx_summary() pair.
.region_docx_summary <- function(path) {
  officer::docx_summary(officer::read_docx(path))
}

# The text of every table cell in a docx_summary() data frame, in document
# order.
.region_table_cells <- function(summary) {
  summary$text[summary$content_type == "table cell"]
}

test_that("a region repeats its content once per dataset, in order, with the markers gone", {
  dta <- create_example_DTA()
  template <- .make_template(c(
    "BEFORE",
    "{#DATASETS}",
    "Dataset: {DATASET_ID} ({DATASET_TYPE})",
    "{/DATASETS}",
    "AFTER"
  ))
  on.exit(unlink(template, force = TRUE), add = TRUE)
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  expect_no_warning(export_with_template(dta, template, out, quiet = TRUE))

  expect_identical(
    .docx_paragraphs(out),
    c("BEFORE", "Dataset: demographics (tabular)", "Dataset: vitals (tabular)", "AFTER")
  )
})

test_that("a bare {COLUMN_SPECS} block inside a region binds to each dataset and renders without a heading", {
  # create_example_DTA() bundles "demographics" (has AGE) then "vitals" (has
  # AVAL instead) -- verified in R/DTA-class.R and R/DTADataSetTabular-class.R.
  dta <- create_example_DTA()
  template <- .make_template(c("{#DATASETS}", "{DATASET_ID}", "{COLUMN_SPECS}", "{/DATASETS}"))
  on.exit(unlink(template, force = TRUE), add = TRUE)
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  expect_no_warning(export_with_template(dta, template, out, quiet = TRUE))

  summary <- .region_docx_summary(out)
  demographics_idx <- summary$doc_index[summary$content_type == "paragraph" & summary$text == "demographics"]
  vitals_idx <- summary$doc_index[summary$content_type == "paragraph" & summary$text == "vitals"]
  age_idx <- summary$doc_index[summary$content_type == "table cell" & summary$text == "AGE"]
  aval_idx <- summary$doc_index[summary$content_type == "table cell" & summary$text == "AVAL"]
  expect_length(demographics_idx, 1)
  expect_length(vitals_idx, 1)
  expect_gt(length(age_idx), 0)
  expect_gt(length(aval_idx), 0)

  expect_true(all(demographics_idx < age_idx))
  expect_true(all(age_idx < vitals_idx))
  expect_true(all(vitals_idx < aval_idx))
  expect_false(any(age_idx > vitals_idx))

  para_text <- summary$text[summary$content_type == "paragraph"]
  expect_false(any(grepl("^Column Specifications", para_text)))

  txt <- .docx_text(out)
  expect_false(grepl("{COLUMN_SPECS}", txt, fixed = TRUE))
  expect_false(grepl("{DATASET_ID}", txt, fixed = TRUE))
})

test_that("a bare {COLUMN_SPECS} in a region renders nothing for a file dataset", {
  # The region binds the bare block to every dataset. A file dataset has no
  # columns, and the "No tabular datasets." note it used to get was false for
  # a document that has two.
  dta <- create_example_DTA()
  dta@datasets$delivery <- DTADataSetFile(
    id = "delivery", files = list(DTAFileAny(filename = "report.pdf"))
  )
  template <- .make_template(c("{#DATASETS}", "{DATASET_ID}", "{COLUMN_SPECS}", "{VALIDATION_RULES}", "{/DATASETS}"))
  on.exit(unlink(template, force = TRUE), add = TRUE)
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  expect_no_warning(export_with_template(dta, template, out, quiet = TRUE))

  summary <- .region_docx_summary(out)
  paras <- summary$text[summary$content_type == "paragraph"]
  expect_false(any(grepl("No tabular datasets", paras, fixed = TRUE)))
  # The file dataset's repetition is its id and nothing else: both block
  # paragraphs are gone, not left behind empty.
  delivery_at <- which(paras == "delivery")
  expect_length(delivery_at, 1)
  expect_identical(paras[delivery_at:length(paras)], "delivery")
  expect_gt(sum(.region_table_cells(summary) == "AGE"), 0)
})

test_that("a table inside a region is repeated once per dataset with its cells substituted", {
  dta <- create_example_DTA()
  template <- tempfile(fileext = ".docx")
  doc <- officer::read_docx()
  doc <- officer::body_add_par(doc, "{#DATASETS}")
  doc <- officer::body_add_table(doc, data.frame(x = "Cell {DATASET_ID}"), header = FALSE)
  doc <- officer::body_add_par(doc, "{/DATASETS}")
  print(doc, target = template)
  on.exit(unlink(template, force = TRUE), add = TRUE)
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  export_with_template(dta, template, out, quiet = TRUE)

  cell_text <- .region_table_cells(.region_docx_summary(out))
  expect_identical(cell_text, c("Cell demographics", "Cell vitals"))
})

test_that("the description, file, column and rule count placeholders resolve for one dataset", {
  dta <- read_dta_from_yaml(system.file("extdata", "clinical_dta.yaml", package = "DTAtools"))
  ds <- dta@datasets[[1]]
  # The fixture carries a long description of its own, so the placeholder has
  # something to resolve to.
  expect_match(ds@description, "^Subject-level clinical observations")

  template <- .make_template(c(
    "{#DATASETS}",
    "{DATASET_DESCRIPTION}|{DATASET_FILE_COUNT}|{DATASET_COLUMN_COUNT}|{DATASET_RULE_COUNT}",
    "{/DATASETS}"
  ))
  on.exit(unlink(template, force = TRUE), add = TRUE)
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  export_with_template(dta, template, out, quiet = TRUE)

  expected <- paste(
    ds@description, length(ds@files), length(ds@specs@columns), length(ds@specs@rules),
    sep = "|"
  )
  expect_identical(.docx_paragraphs(out), expected)
})

test_that("a caller-supplied variables entry for a dataset placeholder wins in every repetition", {
  dta <- create_example_DTA()
  template <- .make_template(c("{#DATASETS}", "{DATASET_NAME}", "{/DATASETS}"))
  on.exit(unlink(template, force = TRUE), add = TRUE)
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  export_with_template(dta, template, out, variables = list(DATASET_NAME = "X"), quiet = TRUE)

  expect_identical(.docx_paragraphs(out), c("X", "X"))
})

test_that("an explicit {COLUMN_SPECS:NAME} inside a region is not rebound to the current dataset", {
  dta <- create_example_DTA()
  template <- .make_template(c("{#DATASETS}", "{COLUMN_SPECS:vitals}", "{/DATASETS}"))
  on.exit(unlink(template, force = TRUE), add = TRUE)
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  export_with_template(dta, template, out, quiet = TRUE)

  summary <- .region_docx_summary(out)
  cell_text <- .region_table_cells(summary)
  expect_equal(sum(cell_text == "AVAL"), 2)
  expect_false("AGE" %in% cell_text)

  heading_text <- summary$text[summary$content_type == "paragraph"]
  expect_equal(sum(heading_text == "Column Specifications — Vital signs (vitals)"), 2)
})

test_that("a region and an ordinary block placeholder in the same template both render", {
  dta <- DTA(datasets = create_example_DTA()@datasets, metadata = create_example_DTAMetaData(2))
  template <- .make_template(c("{#DATASETS}", "{COLUMN_SPECS}", "{/DATASETS}", "{SIGNATURES_TABLE}"))
  on.exit(unlink(template, force = TRUE), add = TRUE)
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  export_with_template(dta, template, out, quiet = TRUE)

  cell_text <- .region_table_cells(.region_docx_summary(out))
  expect_true("AGE" %in% cell_text)
  expect_true("AVAL" %in% cell_text)

  txt <- .docx_text(out)
  expect_match(txt, "Emily Turner", fixed = TRUE)
  expect_false(grepl("{COLUMN_SPECS}", txt, fixed = TRUE))
  expect_false(grepl("{SIGNATURES_TABLE}", txt, fixed = TRUE))
  expect_false(grepl("{#DATASETS}", txt, fixed = TRUE))
  expect_false(grepl("{/DATASETS}", txt, fixed = TRUE))
})

test_that("two sequential regions each repeat independently", {
  dta <- create_example_DTA()
  template <- .make_template(c(
    "{#DATASETS}", "A {DATASET_ID}", "{/DATASETS}",
    "{#DATASETS}", "B {DATASET_ID}", "{/DATASETS}"
  ))
  on.exit(unlink(template, force = TRUE), add = TRUE)
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  export_with_template(dta, template, out, quiet = TRUE)

  expect_identical(
    .docx_paragraphs(out),
    c("A demographics", "A vitals", "B demographics", "B vitals")
  )
})

test_that("a nested {#DATASETS} marker is treated as region content, not a nested region", {
  dta <- create_example_DTA()
  template <- .make_template(c("{#DATASETS}", "{#DATASETS}", "{DATASET_ID}", "{/DATASETS}"))
  on.exit(unlink(template, force = TRUE), add = TRUE)
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  caught <- list()
  suppressMessages(
    withCallingHandlers(
      export_with_template(dta, template, out, quiet = FALSE),
      warning = function(w) {
        caught[[length(caught) + 1]] <<- conditionMessage(w)
        invokeRestart("muffleWarning")
      }
    )
  )

  expect_identical(
    .docx_paragraphs(out),
    c("{#DATASETS}", "demographics", "{#DATASETS}", "vitals")
  )
  expect_length(caught, 1)
  expect_match(caught[[1]], "{#DATASETS}", fixed = TRUE)
  expect_match(caught[[1]], "regions do not nest", fixed = TRUE)
})

test_that("an unclosed {#DATASETS} region is left in place and reported", {
  dta <- create_example_DTA()
  template <- .make_template(c("BEFORE", "{#DATASETS}", "{DATASET_NAME}"))
  on.exit(unlink(template, force = TRUE), add = TRUE)
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  caught <- list()
  suppressMessages(
    withCallingHandlers(
      export_with_template(dta, template, out, quiet = FALSE),
      warning = function(w) {
        caught[[length(caught) + 1]] <<- conditionMessage(w)
        invokeRestart("muffleWarning")
      }
    )
  )

  expect_identical(.docx_paragraphs(out), c("BEFORE", "{#DATASETS}", "{DATASET_NAME}"))
  msgs <- unlist(caught)
  expect_length(caught, 2)
  expect_true(any(grepl("{#DATASETS}", msgs, fixed = TRUE)))
  expect_true(any(grepl("{DATASET_NAME}", msgs, fixed = TRUE)))
})

test_that("a {#DATASETS} marker mid-sentence is left untouched and reported", {
  dta <- create_example_DTA()
  template <- .make_template("Start {#DATASETS}")
  on.exit(unlink(template, force = TRUE), add = TRUE)
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  caught <- list()
  suppressMessages(
    withCallingHandlers(
      export_with_template(dta, template, out, quiet = FALSE),
      warning = function(w) {
        caught[[length(caught) + 1]] <<- conditionMessage(w)
        invokeRestart("muffleWarning")
      }
    )
  )

  expect_identical(.docx_paragraphs(out), "Start {#DATASETS}")
  expect_true(any(grepl("{#DATASETS}", unlist(caught), fixed = TRUE)))
})

test_that("a lone {/DATASETS} marker with no opening marker is left untouched and reported", {
  dta <- create_example_DTA()
  template <- .make_template("{/DATASETS}")
  on.exit(unlink(template, force = TRUE), add = TRUE)
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  caught <- list()
  suppressMessages(
    withCallingHandlers(
      export_with_template(dta, template, out, quiet = FALSE),
      warning = function(w) {
        caught[[length(caught) + 1]] <<- conditionMessage(w)
        invokeRestart("muffleWarning")
      }
    )
  )

  expect_identical(.docx_paragraphs(out), "{/DATASETS}")
  expect_true(any(grepl("{/DATASETS}", unlist(caught), fixed = TRUE)))
})

test_that("a mistyped marker is named by the unresolved-placeholder warning rather than silently left", {
  # The marker prefix is part of the token grammar for every template, so
  # `{#DATASET}` -- a typo for {#DATASETS} -- is token-shaped: it is neither a
  # marker nor a value, and is reported like any unknown placeholder. The
  # alternative, text that is neither expanded nor reported, would survive
  # unnoticed into a signed document.
  dta <- create_example_DTA()
  template <- .make_template("See {#DATASET} here")
  on.exit(unlink(template, force = TRUE), add = TRUE)
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  caught <- list()
  suppressMessages(
    withCallingHandlers(
      export_with_template(dta, template, out, quiet = FALSE),
      warning = function(w) {
        caught[[length(caught) + 1]] <<- conditionMessage(w)
        invokeRestart("muffleWarning")
      }
    )
  )

  expect_identical(.docx_paragraphs(out), "See {#DATASET} here")
  expect_length(caught, 1)
  expect_match(caught[[1]], "no matching value", fixed = TRUE)
  expect_match(caught[[1]], "{#DATASET}", fixed = TRUE)
})

test_that("a region vanishes entirely when the DTA has zero datasets", {
  dta <- DTA(datasets = list(), metadata = create_example_DTAMetaData())
  template <- .make_template(c("BEFORE", "{#DATASETS}", "gone {DATASET_NAME}", "{/DATASETS}", "AFTER"))
  on.exit(unlink(template, force = TRUE), add = TRUE)
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  expect_no_warning(export_with_template(dta, template, out, quiet = TRUE))

  expect_identical(.docx_paragraphs(out), c("BEFORE", "AFTER"))
})

test_that("drawings inside a region get distinct docPr ids in each repetition", {
  img <- file.path(R.home("doc"), "html", "logo.jpg")
  skip_if_not(file.exists(img))

  dta <- create_example_DTA()
  template <- tempfile(fileext = ".docx")
  doc <- officer::read_docx()
  doc <- officer::body_add_par(doc, "{#DATASETS}")
  doc <- officer::body_add_img(doc, img, width = 1, height = 0.8)
  doc <- officer::body_add_par(doc, "{/DATASETS}")
  print(doc, target = template)
  on.exit(unlink(template, force = TRUE), add = TRUE)
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  export_with_template(dta, template, out, quiet = TRUE)

  xml <- xml2::read_xml(.read_docx_body_xml(out))
  drawings <- xml2::xml_find_all(xml, ".//*[local-name()='docPr']")
  expect_length(drawings, 2)
  ids <- xml2::xml_attr(drawings, "id")
  expect_equal(anyDuplicated(ids), 0)

  expect_no_error(officer::read_docx(out))
})

test_that("dta_template_placeholders() lists region markers and dataset placeholders with a kind, in sync with the implementation", {
  x <- dta_template_placeholders()
  kind <- attr(x, "kind")
  expect_identical(kind[["{#DATASETS}"]], "region")
  expect_identical(kind[["{/DATASETS}"]], "region")
  expect_identical(kind[["{DATASET_ID}"]], "dataset")
  expect_identical(kind[["{DATASET_NAME}"]], "dataset")

  dataset_names <- c(
    "{DATASET_ID}", "{DATASET_NAME}", "{DATASET_TYPE}", "{DATASET_DESCRIPTION}",
    "{DATASET_FILE_COUNT}", "{DATASET_COLUMN_COUNT}", "{DATASET_RULE_COUNT}"
  )
  expect_true(all(dataset_names %in% names(x)))
  # Exactly these seven, in this order: the catalogue is what the Word-template
  # help lists, so its order is part of what a reader sees.
  expect_identical(names(.tv_dataset_catalog()), dataset_names)

  dta <- create_example_DTA()
  with_dta <- dta_template_placeholders(dta)
  expect_identical(names(with_dta), names(x))
  expect_identical(with_dta[["{DATASET_ID}"]], x[["{DATASET_ID}"]])
  expect_identical(with_dta[["{DATASET_NAME}"]], x[["{DATASET_NAME}"]])

  # Resolving a dataset takes the dataset alone -- its id is its own property.
  expect_identical(
    names(.tv_dataset_variables(dta@datasets[[1]])),
    names(.tv_dataset_catalog())
  )
})

test_that("{DATASET_ID} renders the id and {DATASET_NAME} the name, falling back to the id", {
  named <- create_example_DTADataSetTabular(2) # id demographics, name Demographics
  unnamed <- create_example_DTADataSetTabular(1) # id example_container_specs_without_data
  blank <- create_example_DTADataSetTabular(3) # id vitals ...
  blank@name <- "" # ... whose name is set but empty
  dta <- DTA(datasets = list(named, unnamed, blank), metadata = create_example_DTAMetaData())

  template <- .make_template(c(
    "{#DATASETS}",
    "id={DATASET_ID}|name={DATASET_NAME}",
    "{/DATASETS}"
  ))
  on.exit(unlink(template, force = TRUE), add = TRUE)
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  expect_no_warning(export_with_template(dta, template, out, quiet = TRUE))

  expect_identical(
    .docx_paragraphs(out),
    c(
      "id=demographics|name=Demographics",
      "id=example_container_specs_without_data|name=example_container_specs_without_data",
      "id=vitals|name=vitals"
    )
  )
})

test_that("{DATASET_DESCRIPTION} renders the long description, never the name", {
  dta <- create_example_DTA()
  dta@datasets[["demographics"]]@description <- "One row per subject."
  template <- .make_template(c(
    "{#DATASETS}", "{DATASET_ID}: {DATASET_DESCRIPTION}", "{/DATASETS}"
  ))
  on.exit(unlink(template, force = TRUE), add = TRUE)
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  export_with_template(dta, template, out, quiet = TRUE)

  # "vitals" has a name but no description: the placeholder is empty, it does
  # not borrow the name.
  expect_identical(
    .docx_paragraphs(out),
    c("demographics: One row per subject.", "vitals: ")
  )
})

# A per-dataset value substituted into a region copy is document data, not
# markup. A dataset whose description happens to be spelled exactly like a
# block placeholder must still render as that text -- the same rule already
# applied to a `variables` value outside a region -- rather than being
# re-read as a placeholder and rendered as a table.

test_that("a dataset value that spells a block token renders as text inside a region", {
  dta <- create_example_DTA()
  dta@datasets[[1]]@description <- "{SIGNATURES_TABLE}"
  dta@datasets[[2]]@description <- "{SIGNATURES_TABLE}"
  template <- .make_template(c("{#DATASETS}", "{DATASET_DESCRIPTION}", "{/DATASETS}"))
  on.exit(unlink(template, force = TRUE), add = TRUE)
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  expect_warning(
    export_with_template(dta, template, out, quiet = TRUE),
    class = "dta_template_blocks_unrendered"
  )

  expect_identical(.docx_paragraphs(out), c("{SIGNATURES_TABLE}", "{SIGNATURES_TABLE}"))
  expect_length(.region_table_cells(.region_docx_summary(out)), 0)
})

test_that("a block token written by the template still renders inside a region", {
  # The regression half of the fix above: a block the TEMPLATE bound to a
  # dataset (as opposed to a value that merely spells one) must keep
  # rendering as a real table, even though an ordinary dataset value is
  # substituted into the same region repetition alongside it.
  dta <- create_example_DTA()
  dta@datasets[[1]]@description <- "An ordinary description."
  dta@datasets[[2]]@description <- "Another ordinary description."
  template <- .make_template(c(
    "{#DATASETS}", "{DATASET_NAME}", "{DATASET_DESCRIPTION}", "{COLUMN_SPECS}", "{/DATASETS}"
  ))
  on.exit(unlink(template, force = TRUE), add = TRUE)
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  expect_no_warning(export_with_template(dta, template, out, quiet = TRUE))

  summary <- .region_docx_summary(out)
  cell_text <- .region_table_cells(summary)
  expect_true("AGE" %in% cell_text)
  expect_true("AVAL" %in% cell_text)

  para_text <- summary$text[summary$content_type == "paragraph"]
  expect_true("An ordinary description." %in% para_text)
  expect_true("Another ordinary description." %in% para_text)

  txt <- .docx_text(out)
  expect_false(grepl("{COLUMN_SPECS}", txt, fixed = TRUE))
})

test_that("a block token outside a region still renders", {
  # Guards against the region pass's brace protection leaking into the
  # ordinary (non-region) path: with no region at all, an unrelated
  # {SIGNATURES_TABLE} block placeholder must render exactly as it always did.
  dta <- DTA(datasets = create_example_DTA()@datasets, metadata = create_example_DTAMetaData(2))
  template <- .make_template("{SIGNATURES_TABLE}")
  on.exit(unlink(template, force = TRUE), add = TRUE)
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  expect_no_warning(export_with_template(dta, template, out, quiet = TRUE))

  txt <- .docx_text(out)
  expect_match(txt, "Emily Turner", fixed = TRUE)
  expect_false(grepl("{SIGNATURES_TABLE}", txt, fixed = TRUE))
})

test_that("a dataset value that spells an INLINE placeholder renders as text inside a region", {
  # DEV-016, closed. The inline pass runs over every paragraph of the document,
  # region copies included, and used to resolve a placeholder a dataset VALUE
  # spelled. The region pass now writes a value's braces as protected
  # stand-ins, restored only after both later passes have run.
  dta <- create_example_DTA()
  dta@datasets[[1]]@description <- "Title is {DTA_TITLE}"
  dta@datasets[[2]]@description <- "{YAML_EMBEDDED}"
  template <- .make_template(c("{#DATASETS}", "{DATASET_DESCRIPTION}", "{/DATASETS}"))
  on.exit(unlink(template, force = TRUE), add = TRUE)
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  export_with_template(dta, template, out, quiet = TRUE)

  expect_identical(.docx_paragraphs(out), c("Title is {DTA_TITLE}", "{YAML_EMBEDDED}"))
  txt <- .docx_text(out)
  expect_false(grepl("Example DTA", txt, fixed = TRUE))
  # No protected stand-in survives into the document.
  expect_false((grepl(intToUtf8(0xE000), txt, fixed = TRUE) | grepl(intToUtf8(0xE001), txt, fixed = TRUE)))
})

test_that("a template block with the same spelling as a region value still renders", {
  # The spelling-based hand-off this replaced left a REAL {SIGNATURES_TABLE}
  # elsewhere in the template unrendered whenever a dataset value inside a
  # region happened to spell the same token. Protected braces do not touch the
  # template's own text, so both now come out right: the value as text, the
  # template's block as the table.
  dta <- DTA(datasets = create_example_DTA()@datasets, metadata = create_example_DTAMetaData(2))
  dta@datasets[[1]]@description <- "{SIGNATURES_TABLE}"
  template <- .make_template(c(
    "{#DATASETS}", "{DATASET_DESCRIPTION}", "{/DATASETS}", "{SIGNATURES_TABLE}"
  ))
  on.exit(unlink(template, force = TRUE), add = TRUE)
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  expect_warning(
    export_with_template(dta, template, out, quiet = TRUE),
    class = "dta_template_blocks_unrendered"
  )

  expect_true("{SIGNATURES_TABLE}" %in% .docx_paragraphs(out))
  expect_match(.docx_text(out), "Emily Turner", fixed = TRUE)
})

test_that("private-use characters of the template and of a value stay as they are, with a region or without", {
  glyph_open <- intToUtf8(0xE000)
  glyph_close <- intToUtf8(0xE001)
  dta <- create_example_DTA()
  dta@datasets[[1]]@description <- paste0("{one} ", glyph_open)
  dta@datasets[[2]]@description <- paste0("two ", glyph_close)
  own <- paste("glyph", glyph_close, "and", glyph_open, "end")
  plain <- .make_template(own)
  region <- .make_template(c(own, "{#DATASETS}", "{DATASET_DESCRIPTION}", "{/DATASETS}"))
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(c(plain, region, out), force = TRUE), add = TRUE)

  export_with_template(dta, plain, out, quiet = TRUE)
  expect_identical(.docx_paragraphs(out), own)

  export_with_template(dta, region, out, quiet = TRUE, overwrite = TRUE)
  expect_identical(
    .docx_paragraphs(out),
    c(own, paste0("{one} ", glyph_open), paste0("two ", glyph_close))
  )
})

test_that("brace protection round-trips and leaves non-text values alone", {
  # Private-use characters a value holds itself are not stand-ins.
  x <- c("{A}", "no braces", "}{", "", paste0("{", intToUtf8(c(0xE000, 0xE001)), "}"))
  protected <- .tv_protect_braces(x, "n1")
  expect_identical(.tv_restore_braces(protected, "n1"), x)
  expect_false(any(grepl("[{}]", protected)))
  # Another export's stand-ins are not this one's.
  expect_identical(.tv_restore_braces(protected, "n2"), protected)
  expect_identical(.tv_protect_braces(3L, "n1"), 3L)
  expect_null(.tv_protect_braces(NULL, "n1"))
})

test_that("the rule reading guide goes with the first rules table in the document, region or not", {
  # A region's blocks used to be rendered before the template's own blocks, so
  # with a top-level {VALIDATION_RULES} above a region the guide landed after
  # the first rules table. Blocks render in document order now.
  rule <- DTARuleColUnique(id = "unique_subject", columns = "SUBJID")
  dta <- create_example_DTA()
  sets <- dta@datasets
  for (nm in names(sets)) {
    sets[[nm]]@specs@rules <- list(rule)
  }
  dta@datasets <- sets
  guide <- .rule_reading_guide()
  for (lines in list(
    c("{VALIDATION_RULES}", "AFTER", "{#DATASETS}", "{VALIDATION_RULES}", "{/DATASETS}"),
    c("{#DATASETS}", "{VALIDATION_RULES}", "{/DATASETS}", "AFTER", "{VALIDATION_RULES}")
  )) {
    info <- paste(lines, collapse = " ")
    template <- .make_template(lines)
    out <- tempfile(fileext = ".docx")
    export_with_template(dta, template, out, quiet = TRUE)
    summary <- .region_docx_summary(out)
    unlink(c(template, out), force = TRUE)
    paras <- summary[summary$content_type == "paragraph", ]
    cells <- summary[summary$content_type == "table cell", ]
    rule_tables <- unique(cells$table_index[cells$text == "Rule ID"])
    expect_length(rule_tables, 4L)
    first_table_at <- min(cells$doc_index[cells$table_index %in% rule_tables])
    title_at <- paras$doc_index[paras$text == "How to read the rules"]
    expect_length(title_at, 1L)
    for (sentence in guide) {
      expect_identical(sum(paras$text == sentence), 1L, info = info)
    }
    guide_at <- paras$doc_index[paras$text == guide[[1]]]
    expect_lt(title_at, guide_at)
    expect_lt(guide_at, first_table_at)
    # Nothing but the guide between it and the first table.
    between <- paras$text[paras$doc_index > guide_at & paras$doc_index < first_table_at]
    expect_true(all(between %in% c(guide, "")), info = info)
  }
})

test_that("a bare {COLUMN_SPECS} in a region prints spaced ids exactly, even when an id spells a placeholder", {
  # {DATASET_ID} is both the region's own placeholder and, here, a column id:
  # the id in the generated table must stay text, the paragraph must resolve.
  ids <- c("Subject ID", "Dose mg/kg", "{DATASET_ID}")
  cols <- stats::setNames(
    lapply(ids, function(id) DTAColumnSpec(id = id, label = paste("Label", id), type = "SAS Char", nullable = TRUE)),
    ids
  )
  ds <- DTADataSetTabular(
    id = "spaced", specs = DTAColumnSpecCollection(columns = cols),
    files = list(DTAFileCSV(filename = "x.csv"))
  )
  dta <- DTA(datasets = list(ds), metadata = create_example_DTAMetaData())
  template <- .make_template(c("{#DATASETS}", "Dataset {DATASET_ID}", "{COLUMN_SPECS}", "{/DATASETS}"))
  on.exit(unlink(template, force = TRUE), add = TRUE)
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  expect_no_warning(export_with_template(dta, template, out, quiet = TRUE))

  summary <- .region_docx_summary(out)
  cells <- .region_table_cells(summary)
  expect_identical(cells[cells %in% ids], ids)
  paras <- summary$text[summary$content_type == "paragraph"]
  expect_identical(paras[nzchar(paras)], "Dataset spaced")
})

test_that("two datasets with spaced ids each repeat their own ids in a region", {
  make <- function(id, col_ids) {
    cols <- stats::setNames(
      lapply(col_ids, function(x) DTAColumnSpec(id = x, label = paste("Label", x), type = "SAS Char")),
      col_ids
    )
    DTADataSetTabular(
      id = id, specs = DTAColumnSpecCollection(columns = cols),
      files = list(DTAFileCSV(filename = paste0(id, ".csv")))
    )
  }
  dta <- DTA(
    datasets = list(
      make("first", c("Subject ID", "Visit Date (UTC)")),
      make("second", c("Dose mg/kg", "Wt. (kg)"))
    ),
    metadata = create_example_DTAMetaData()
  )
  template <- .make_template(c("{#DATASETS}", "{DATASET_ID}", "{COLUMN_SPECS}", "{/DATASETS}"))
  on.exit(unlink(template, force = TRUE), add = TRUE)
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  expect_no_warning(export_with_template(dta, template, out, quiet = TRUE))

  summary <- .region_docx_summary(out)
  idx_of <- function(type, text) summary$doc_index[summary$content_type == type & summary$text == text]
  first <- idx_of("paragraph", "first")
  second <- idx_of("paragraph", "second")
  # each id sits after its own dataset's heading and before the next one's
  for (id in c("Subject ID", "Visit Date (UTC)")) {
    at <- idx_of("table cell", id)
    expect_length(at, 1)
    expect_true(at > first && at < second, info = id)
  }
  for (id in c("Dose mg/kg", "Wt. (kg)")) {
    at <- idx_of("table cell", id)
    expect_length(at, 1)
    expect_true(at > second, info = id)
  }
})

test_that("a bookmark inside a region stays in the first repetition only, as a matched pair", {
  # Copied verbatim, a bookmark appeared once per repetition with the same id
  # and name, so a cross-reference or contents link could resolve to any copy.
  skip_if_not(exists("run_bookmark", envir = asNamespace("officer")))
  dta <- create_example_DTA()
  template <- tempfile(fileext = ".docx")
  doc <- officer::read_docx()
  doc <- officer::body_add_par(doc, "{#DATASETS}")
  doc <- officer::body_add_fpar(doc, officer::fpar(
    officer::run_bookmark("ds_head", officer::ftext("Dataset {DATASET_ID}"))
  ))
  doc <- officer::body_add_par(doc, "{/DATASETS}")
  print(doc, target = template)
  on.exit(unlink(template, force = TRUE), add = TRUE)
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  # the template really holds the pair
  before <- xml2::read_xml(.read_docx_body_xml(template))
  expect_length(xml2::xml_find_all(before, ".//*[local-name()='bookmarkStart']"), 1L)

  export_with_template(dta, template, out, quiet = TRUE)

  # two datasets, so two repetitions of the heading text ...
  expect_identical(.docx_paragraphs(out), c("Dataset demographics", "Dataset vitals"))
  # ... and the one bookmark that marks the first, its end matching its start
  xml <- xml2::read_xml(.read_docx_body_xml(out))
  starts <- xml2::xml_find_all(xml, ".//*[local-name()='bookmarkStart']")
  ends <- xml2::xml_find_all(xml, ".//*[local-name()='bookmarkEnd']")
  expect_length(starts, 1L)
  expect_length(ends, 1L)
  expect_identical(xml2::xml_attr(starts[[1]], "name"), "ds_head")
  expect_identical(xml2::xml_attr(starts[[1]], "id"), xml2::xml_attr(ends[[1]], "id"))
  # it sits in the paragraph of the first dataset
  owner <- xml2::xml_find_first(starts[[1]], "ancestor::*[local-name()='p']")
  expect_match(xml2::xml_text(owner), "demographics", fixed = TRUE)
})
