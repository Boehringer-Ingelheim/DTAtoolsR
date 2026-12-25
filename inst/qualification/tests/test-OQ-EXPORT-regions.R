# Repeating regions in a Word template: {#DATASETS} .. {/DATASETS}. REQ-EXPORT-031; DEV-016.
#
# A region is a body paragraph holding only {#DATASETS}, paired with a later
# body paragraph holding only {/DATASETS}. Everything between the two markers
# -- paragraphs and tables alike -- is emitted once per dataset the DTA
# declares, in the DTA's own dataset order, and the marker paragraphs
# themselves never appear in the output. Seven placeholders resolve inside a
# repetition to that one dataset's own values, and a dataset block
# placeholder written bare inside the region (no `:NAME` argument) contributes
# only its table, because the region's own paragraphs are what supply the
# heading. A marker that is not alone in a body paragraph, or that has no
# counterpart, is left as written and named in the existing block-placeholder
# warning.

# ---- fixtures ---------------------------------------------------------------

# Two tabular datasets, built here rather than borrowed from the shipped
# clinical_dta.yaml fixture, so that every expected id below ("ADSL",
# "ADAE", their column ids) is this test's own literal rather than something
# read out of a YAML file elsewhere. Neither dataset has a name, so
# {DATASET_NAME} falls back to the id here; OQ-EXPORT-047 gives them names.
er_dta <- function() {
  DTA(
    datasets = list(
      DTADataSetTabular(id = "ADSL", specs = create_example_DTAColumnSpecCollection(1)),
      DTADataSetTabular(id = "ADAE", specs = create_example_DTAColumnSpecCollection(2))
    ),
    metadata = create_example_DTAMetaData()
  )
}

# A minimal Word template with one paragraph per line. File-local copy of
# test-OQ-EXPORT-documents.R's et_write_template(), which is itself file-local
# to that file.
er_write_template <- function(lines, dir) {
  path <- file.path(dir, paste0("template-", as.integer(stats::runif(1, 1, 1e9)), ".docx"))
  doc <- officer::read_docx()
  for (ln in lines) {
    doc <- officer::body_add_par(doc, ln)
  }
  print(doc, target = path)
  path
}

# Shared shape of OQ-EXPORT-043's two malformed-marker cases: export without
# quiet (so the leftover-placeholder warning is not suppressed), collect every
# warning raised, confirm the marker is named in one of them, and confirm the
# template's own lines survive completely unchanged.
er_check_left_as_written <- function(dta, lines, dir) {
  template <- er_write_template(lines, dir)
  out <- file.path(dir, "out.docx")

  seen <- character(0)
  suppressMessages(withCallingHandlers(
    export_with_template(dta, template, out),
    warning = function(w) {
      seen <<- c(seen, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  ))
  qa_check("a warning names the marker", any(grepl("{#DATASETS}", seen, fixed = TRUE)))

  s <- qa_docx_summary(out)
  paras <- s$text[s$content_type == "paragraph"]
  qa_step("the document is left as written", lines, paras[nzchar(paras)])
}

# ---- tests --------------------------------------------------------------

test_that("OQ-EXPORT-042 | a {#DATASETS} region is emitted once per dataset with that dataset's own values | REQ-EXPORT-031", {
  dir <- qa_tempdir()
  dta <- er_dta()
  template <- er_write_template(
    c(
      "BEFORE", "{#DATASETS}", "Dataset {DATASET_NAME} ({DATASET_TYPE})",
      "{COLUMN_SPECS}", "{/DATASETS}", "AFTER"
    ),
    dir
  )
  out <- file.path(dir, "regions.docx")
  export_with_template(dta, template, out, quiet = TRUE)

  s <- qa_docx_summary(out)
  paras <- s$text[s$content_type == "paragraph"]

  # Block rendering leaves empty spacer paragraphs around a table, so the
  # comparison drops empty strings rather than pinning an exact paragraph
  # count that has nothing to do with what this requirement specifies.
  qa_step(
    "the region is repeated once per dataset, in order, and the markers are gone",
    c("BEFORE", "Dataset ADSL (tabular)", "Dataset ADAE (tabular)", "AFTER"),
    paras[nzchar(paras)]
  )
  qa_check(
    "no generated dataset heading is added inside the region",
    !any(startsWith(paras, "Column Specifications"))
  )

  tables <- qa_docx_tables(out)
  qa_step("one column table per dataset", 2L, length(tables))

  coll1 <- create_example_DTAColumnSpecCollection(1)
  coll2 <- create_example_DTAColumnSpecCollection(2)
  ids1 <- unname(vapply(coll1@columns, function(s) s@id, character(1)))
  ids2 <- unname(vapply(coll2@columns, function(s) s@id, character(1)))

  # The header row is the table's first row; dropped positionally, because the
  # header text is the column table's own formatting, not what this
  # requirement is about.
  qa_step("the first dataset's table lists its own column ids", ids1, tables[[1]]$col1[-1])
  qa_step("the second dataset's table lists its own column ids", ids2, tables[[2]]$col1[-1])
})

test_that("OQ-EXPORT-043 | a region marker that is not alone in a body paragraph, or has no partner, is left as written and named in a warning | REQ-EXPORT-031", {
  dta <- er_dta()

  # (a) The opening marker is mid-sentence, so there is no region at all:
  # {/DATASETS} and {DATASET_NAME} stay literal too, since no region means no
  # repetition. {DATASET_NAME} is separately named by the pre-existing
  # unresolved-placeholder warning here, since with no region it is just
  # another unknown token -- expected, and not asserted on above.
  dir_a <- qa_tempdir()
  er_check_left_as_written(dta, c("Start {#DATASETS}", "{DATASET_NAME}", "{/DATASETS}"), dir_a)

  # (b) The region is opened but never closed.
  dir_b <- qa_tempdir()
  er_check_left_as_written(dta, c("BEFORE", "{#DATASETS}", "middle"), dir_b)
})

test_that("OQ-EXPORT-047 | inside a region {DATASET_ID} is the dataset's id and {DATASET_NAME} its name, or its id when it has none | REQ-EXPORT-031", {
  dir <- qa_tempdir()
  spec1 <- create_example_DTAColumnSpecCollection(1)
  spec2 <- create_example_DTAColumnSpecCollection(2)
  dta <- DTA(
    datasets = list(
      DTADataSetTabular(
        id = "ADSL", name = "Subject-Level Analysis", description = "One record per subject.",
        specs = spec1
      ),
      DTADataSetTabular(id = "ADAE", description = "Adverse events, one record each.", specs = spec2)
    ),
    metadata = create_example_DTAMetaData()
  )
  template <- er_write_template(
    c(
      "{#DATASETS}", "ID={DATASET_ID}", "NAME={DATASET_NAME}", "DESCRIPTION={DATASET_DESCRIPTION}",
      "{/DATASETS}"
    ),
    dir
  )
  out <- file.path(dir, "ids.docx")
  export_with_template(dta, template, out, quiet = TRUE)

  s <- qa_docx_summary(out)
  paras <- s$text[s$content_type == "paragraph"]
  qa_step(
    "each repetition gives the id, then the name or the id standing in for it, then the description",
    c(
      "ID=ADSL", "NAME=Subject-Level Analysis", "DESCRIPTION=One record per subject.",
      "ID=ADAE", "NAME=ADAE", "DESCRIPTION=Adverse events, one record each."
    ),
    paras[nzchar(paras)]
  )
})

test_that("OQ-EXPORT-048 | a dataset value that spells a placeholder renders inside a region as the text it is | REQ-EXPORT-031", {
  dir <- qa_tempdir()
  dta <- er_dta()
  dta@datasets[[1]]@description <- "Title is {DTA_TITLE}"
  dta@datasets[[2]]@description <- "{SIGNATURES_TABLE}"
  template <- er_write_template(c("{#DATASETS}", "{DATASET_DESCRIPTION}", "{/DATASETS}"), dir)
  out <- file.path(dir, "out.docx")
  suppressWarnings(export_with_template(dta, template, out, quiet = TRUE))

  s <- qa_docx_summary(out)
  paras <- s$text[s$content_type == "paragraph"]
  qa_step(
    "each repetition reads the dataset's description verbatim, inline and block spellings alike",
    c("Title is {DTA_TITLE}", "{SIGNATURES_TABLE}"), paras[nzchar(paras)]
  )
  qa_check("no table was rendered for the value that spells a block", !any(s$content_type == "table cell"))

  # REQ-EXPORT-031: private-use characters, of the template and of a value.
  own <- paste("glyph", intToUtf8(0xE001), "end")
  dta@datasets[[1]]@description <- paste("{a}", intToUtf8(0xE000))
  dta@datasets[[2]]@description <- "plain"
  template <- er_write_template(c(own, "{#DATASETS}", "{DATASET_DESCRIPTION}", "{/DATASETS}"), dir)
  export_with_template(dta, template, out, quiet = TRUE, overwrite = TRUE)
  s <- qa_docx_summary(out)
  paras <- s$text[s$content_type == "paragraph"]
  qa_step(
    "a private-use character stays as it is",
    c(own, paste("{a}", intToUtf8(0xE000)), "plain"), paras[nzchar(paras)]
  )
})

test_that("OQ-EXPORT-086 | a bookmark inside a region stays in the first repetition only, as one start with its end | REQ-EXPORT-031", {
  skip_if_not(exists("run_bookmark", envir = asNamespace("officer")), "this officer has no run_bookmark()")
  dir <- qa_tempdir()
  template <- file.path(dir, "bookmark-template.docx")
  doc <- officer::read_docx()
  doc <- officer::body_add_par(doc, "{#DATASETS}")
  doc <- officer::body_add_fpar(doc, officer::fpar(
    officer::run_bookmark("ds_head", officer::ftext("Dataset {DATASET_ID}"))
  ))
  doc <- officer::body_add_par(doc, "{/DATASETS}")
  print(doc, target = template)
  out <- file.path(dir, "bookmark-out.docx")
  export_with_template(er_dta(), template, out, quiet = TRUE)

  unpacked <- utils::unzip(out, files = "word/document.xml", exdir = file.path(dir, "unpacked"))
  xml <- xml2::read_xml(unpacked)
  starts <- xml2::xml_find_all(xml, ".//*[local-name()='bookmarkStart']")
  ends <- xml2::xml_find_all(xml, ".//*[local-name()='bookmarkEnd']")
  qa_step("the two repetitions carry one bookmark start", 1L, length(starts))
  qa_step("and one bookmark end", 1L, length(ends))
  qa_step("the start keeps its name", "ds_head", xml2::xml_attr(starts[[1]], "name"))
  qa_step("the end carries the id of the start", xml2::xml_attr(starts[[1]], "id"), xml2::xml_attr(ends[[1]], "id"))
  owner <- xml2::xml_find_first(starts[[1]], "ancestor::*[local-name()='p']")
  qa_check("it marks the first dataset's heading", grepl("ADSL", xml2::xml_text(owner), fixed = TRUE))
})
