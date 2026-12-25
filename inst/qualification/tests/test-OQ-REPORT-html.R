# The standalone HTML validation report. REQ-REPORT-001 .. REQ-REPORT-014.
#
# This document is meant to be opened on a validated system with no internet
# access, by someone who was not in the room when check() ran. That means two
# things have to be true at once: nothing in it may be fetched at render time,
# and it has to say what check() actually found. A report that silently drops
# a finding is worse than no report, because it reads as a clean bill of
# health.

# ---- fixtures -----------------------------------------------------------------

qrpt_specs <- function() {
  DTAColumnSpecCollection(columns = list(
    ID  = DTAColumnSpec(id = "ID", type = "SAS Char", length = 4, nullable = FALSE),
    SEX = DTAColumnSpec(id = "SEX", type = "SAS Char", length = 1, nullable = FALSE, values = c("M", "F"))
  ))
}

# A checked dataset with exactly `n_bad` rows, each failing the same SEX
# check, so the number of identical repeated messages is chosen by the
# caller rather than discovered after the fact.
qrpt_dataset <- function(dir, name, n_bad) {
  df <- data.frame(ID = sprintf("A%03d", seq_len(n_bad)), SEX = rep("X", n_bad), stringsAsFactors = FALSE)
  path <- file.path(dir, paste0(name, ".csv"))
  utils::write.csv(df, path, row.names = FALSE, na = "")
  ds <- DTADataSetTabular(
    id = name, specs = qrpt_specs(), files = list(DTAFileCSV(filename = paste0(name, ".csv")))
  )
  ds <- load_file(ds, file = path, handler_index = 1, stream = "never")
  check(ds, persist = FALSE, quiet = TRUE)
}

qrpt_clean_dataset <- function(dir, name) {
  path <- file.path(dir, paste0(name, ".csv"))
  utils::write.csv(
    data.frame(ID = c("A001", "A002"), SEX = c("M", "F"), stringsAsFactors = FALSE),
    path,
    row.names = FALSE, na = ""
  )
  ds <- DTADataSetTabular(
    id = name, specs = qrpt_specs(), files = list(DTAFileCSV(filename = paste0(name, ".csv")))
  )
  ds <- load_file(ds, file = path, handler_index = 1, stream = "never")
  check(ds, persist = FALSE, quiet = TRUE)
}

qrpt_unchecked_dataset <- function(dir, name) {
  path <- file.path(dir, paste0(name, ".csv"))
  utils::write.csv(
    data.frame(ID = c("A001", "A002"), SEX = c("M", "F"), stringsAsFactors = FALSE),
    path,
    row.names = FALSE, na = ""
  )
  ds <- DTADataSetTabular(
    id = name, specs = qrpt_specs(), files = list(DTAFileCSV(filename = paste0(name, ".csv")))
  )
  load_file(ds, file = path, handler_index = 1, stream = "never") # deliberately never check()ed
}

# A checked dataset with two different findings in known cells: an ID longer
# than four characters in rows 1 and 2, a SEX outside M and F in rows 3 to 6.
qrpt_two_findings <- function(dir, name) {
  df <- data.frame(
    ID = c("TOOLONG1", "TOOLONG2", "A003", "A004", "A005", "A006"),
    SEX = c("M", "F", "X", "X", "X", "X"), stringsAsFactors = FALSE
  )
  path <- file.path(dir, paste0(name, ".csv"))
  utils::write.csv(df, path, row.names = FALSE, na = "")
  ds <- DTADataSetTabular(
    id = name, specs = qrpt_specs(), files = list(DTAFileCSV(filename = paste0(name, ".csv")))
  )
  check(load_file(ds, file = path, handler_index = 1, stream = "never"), persist = FALSE, quiet = TRUE)
}

qrpt_raw <- function(path) paste(readLines(path, warn = FALSE), collapse = "\n")

qrpt_tag_body <- function(html_text, tag) {
  pattern <- sprintf("(?s)<%s>(.*?)</%s>", tag, tag)
  m <- regmatches(html_text, regexpr(pattern, html_text, perl = TRUE))
  if (length(m) == 0) "" else sub(pattern, "\\1", m, perl = TRUE)
}

qrpt_doc_title <- function(path) {
  xml2::xml_text(xml2::xml_find_first(xml2::read_html(path), "//title"))
}

# The badge on one message's inspect panel: "columnspec"/"rule"/"import" for a
# properly resolved message, "unknown" for the generic degraded fallback.
qrpt_panel_badge <- function(html_text, id) {
  pat <- sprintf('id="inspect-panel-%d"', as.integer(id))
  start <- regexpr(pat, html_text, fixed = TRUE)
  if (start < 0) {
    return(NA_character_)
  }
  chunk <- substr(html_text, start, start + 3000)
  m <- regmatches(chunk, regexpr("inspect-badge-[a-z]+", chunk))
  if (length(m) == 0) NA_character_ else m
}

# ---- standalone ---------------------------------------------------------------

test_that("OQ-REPORT-001 | the report is fully self-contained, with no script, stylesheet or image fetched over the network | REQ-REPORT-001", {
  dir <- qa_tempdir()
  ds <- qrpt_clean_dataset(dir, "ok")
  dta <- DTA(datasets = list(ok = ds), metadata = create_example_DTAMetaData())
  out <- file.path(dir, "report.html")
  write_validation_report(dta, out, quiet = TRUE)

  info <- qa_html_report(out)
  qa_step("no script, link or image points at a URL", character(0), info$external_refs)

  raw <- qrpt_raw(out)
  qa_check("and nothing in the document reaches for http(s) at all", !grepl("https?://", raw))

  qa_check("the stylesheet is embedded inline, not linked", nchar(qrpt_tag_body(raw, "style")) > 100)
  qa_check("the script is embedded inline, not linked", nchar(qrpt_tag_body(raw, "script")) > 100)
})

# ---- the overview ---------------------------------------------------------------

test_that("OQ-REPORT-002 | the overview counts agree with results() | REQ-REPORT-002", {
  dir <- qa_tempdir()
  ds_ok <- qrpt_clean_dataset(dir, "ok")
  ds_bad <- qrpt_dataset(dir, "bad", n_bad = 1L)
  dta <- DTA(datasets = list(ok = ds_ok, bad = ds_bad), metadata = create_example_DTAMetaData())

  out <- file.path(dir, "report.html")
  write_validation_report(dta, out, quiet = TRUE)
  info <- qa_html_report(out)

  qa_step(
    "one dataset passed and one failed, exactly as the fixture was built",
    c(pass = 1L, fail = 1L, pending = 0L),
    info$counts[c("pass", "fail", "pending")]
  )

  res <- as.data.frame(results(dta))
  agree <- c(
    pass = sum(res$status == "validated"),
    fail = sum(res$status == "failed"),
    pending = sum(!res$status %in% c("validated", "failed"))
  )
  qa_step(
    "and those are exactly the counts results() itself reports",
    as.integer(agree),
    as.integer(info$counts[c("pass", "fail", "pending")])
  )
})

test_that("OQ-REPORT-003 | a metadata-only failure is visible in the overview, not just in the messages | REQ-REPORT-003", {
  dir <- qa_tempdir()
  ds <- qrpt_clean_dataset(dir, "clean")
  md <- DTAMetaData(title = "dirty meta", transmission = list(date_last_transfer = "2026-12-31 at the earliest"))
  dta <- DTA(datasets = list(clean = ds), metadata = md)

  qa_step("the fixture's metadata really does carry one import error", 1L, nrow(metadata_import_errors(metadata(dta))))
  qa_step("and its only dataset is clean", 0L, nrow(messages(datasets(dta)[["clean"]], as_tibble = FALSE)))

  out <- file.path(dir, "report.html")
  write_validation_report(dta, out, quiet = TRUE)
  info <- qa_html_report(out)

  # The overview is the first thing a reviewer reads and for many it is the
  # only thing. A headline of "everything passed" over a document whose
  # message table says otherwise invites exactly the wrong conclusion from a
  # report a quality unit signs. This was DEV-011 until the metadata axis was
  # given a row of its own.
  qa_step(
    "the dataset passed and the metadata failure is counted",
    c(pass = 1L, fail = 1L, pending = 0L),
    info$counts[c("pass", "fail", "pending")]
  )
  qa_step(
    "the per-target table names the metadata axis alongside the dataset",
    c("clean", "metadata"),
    sort(info$targets)
  )
  qa_step(
    "and the message row that reports it is still there",
    1L, info$n_messages
  )

  # A clean transfer must be untouched by this: the overview stays a statement
  # about its targets, with no metadata row invented to say nothing happened.
  clean_dta <- DTA(datasets = list(clean2 = qrpt_clean_dataset(dir, "clean2")), metadata = DTAMetaData(title = "clean meta"))
  clean_out <- file.path(dir, "clean.html")
  write_validation_report(clean_dta, clean_out, quiet = TRUE)
  clean_info <- qa_html_report(clean_out)
  qa_step(
    "a transfer with sound metadata reports only its targets",
    c(pass = 1L, fail = 0L, pending = 0L),
    clean_info$counts[c("pass", "fail", "pending")]
  )
  qa_step("with no metadata row in the table", "clean2", clean_info$targets)
})

# ---- messages and inspect panels -------------------------------------------------

test_that("OQ-REPORT-004 | every message row in the document agrees with messages(), including rows hidden by the repeat cap | REQ-REPORT-004", {
  dir <- qa_tempdir()
  ds <- qrpt_dataset(dir, "rep", n_bad = 7L)
  dta <- DTA(datasets = list(rep = ds), metadata = create_example_DTAMetaData())
  qa_step("the fixture produces exactly seven identical messages", 7L, nrow(messages(dta)))

  out <- file.path(dir, "report.html")
  write_validation_report(dta, out, quiet = TRUE) # default max_repeats = 5
  info <- qa_html_report(out)

  qa_step("the document carries exactly as many message rows as messages() does", nrow(messages(dta)), info$n_messages)

  doc <- xml2::read_html(out)
  extra <- xml2::xml_find_all(doc, "//tr[contains(@class,'msg-row-extra')]")
  qa_step("two of the seven are beyond the default cap of five, hidden rather than dropped", 2L, length(extra))
  qa_step(
    "each hidden row is genuinely hidden (display:none), not merely tagged as extra",
    rep("display:none;", 2), xml2::xml_attr(extra, "style")
  )

  # What a row says, cell by cell, on a table with two different findings.
  dta <- DTA(datasets = list(grp = qrpt_two_findings(dir, "grp")), metadata = create_example_DTAMetaData())
  msgs <- as.data.frame(messages(dta, as_tibble = FALSE))
  qa_step("the two findings carry two different messages", 2L, length(unique(msgs$message)))
  cells_out <- file.path(dir, "cells.html")
  write_validation_report(dta, cells_out, quiet = TRUE)
  shown <- qa_html_report(cells_out)$messages
  names(shown) <- c("id", "dataset", "target", "source", "row", "column", "rule", "message")
  shown <- shown[order(as.integer(shown$row)), , drop = FALSE]
  qa_step(
    "each row says which row and column failed",
    paste(1:6, c("ID", "ID", "SEX", "SEX", "SEX", "SEX")), paste(shown$row, shown$column)
  )
  qa_step("in which dataset and on which axis", rep("grp columnspec", 6), paste(shown$dataset, shown$source))
  qa_step(
    "and carries the message messages() gives that id",
    msgs$message[match(as.integer(shown$id), msgs$id)], shown$message
  )
})

test_that("OQ-REPORT-005 | one inspect panel exists per message, keyed by its id | REQ-REPORT-005", {
  dir <- qa_tempdir()
  ds <- qrpt_dataset(dir, "rep", n_bad = 7L)
  dta <- DTA(datasets = list(rep = ds), metadata = create_example_DTAMetaData())
  msgs <- as.data.frame(messages(dta, as_tibble = FALSE))

  out <- file.path(dir, "report.html")
  write_validation_report(dta, out, quiet = TRUE)
  info <- qa_html_report(out)

  qa_step("one inspect panel exists per message, cap or no cap", nrow(msgs), info$n_inspect_panels)

  doc <- xml2::read_html(out)
  qa_check(
    "and every message id in messages() has its own panel element in the document",
    all(vapply(msgs$id, function(id) {
      length(xml2::xml_find_all(doc, sprintf("//*[@id='inspect-panel-%d']", id))) == 1
    }, logical(1)))
  )
})

test_that("OQ-REPORT-006 | a metadata import error leaves every other inspect panel intact and has its own | REQ-REPORT-006", {
  # Two transfers, identical
  # except for their metadata: one clean, one carrying a single trailing-
  # residue date. Both carry exactly one columnspec message, wholly unrelated
  # to metadata.
  dir <- qa_tempdir()
  make_dta <- function(name, metadata) {
    ds <- qrpt_dataset(dir, name, n_bad = 1L)
    DTA(datasets = stats::setNames(list(ds), name), metadata = metadata)
  }

  dta_clean_meta <- make_dta("clean_meta", DTAMetaData(title = "clean"))
  dta_dirty_meta <- make_dta(
    "dirty_meta",
    DTAMetaData(title = "dirty", transmission = list(date_last_transfer = "2026-12-31 at the earliest"))
  )

  msgs_clean <- as.data.frame(messages(dta_clean_meta, as_tibble = FALSE))
  msgs_dirty <- as.data.frame(messages(dta_dirty_meta, as_tibble = FALSE))
  qa_step("the dirty transfer carries one extra message: the metadata one", 2L, nrow(msgs_dirty))

  id_clean <- msgs_clean$id[msgs_clean$source == "columnspec"][[1]]
  id_dirty <- msgs_dirty$id[msgs_dirty$source == "columnspec"][[1]]

  out_clean <- file.path(dir, "clean.html")
  write_validation_report(dta_clean_meta, out_clean, quiet = TRUE)
  out_dirty <- file.path(dir, "dirty.html")
  write_validation_report(dta_dirty_meta, out_dirty, quiet = TRUE)

  qa_step(
    "with clean metadata, the columnspec message gets its real badge",
    "inspect-badge-columnspec", qrpt_panel_badge(qrpt_raw(out_clean), id_clean)
  )
  qa_step(
    "the same kind of columnspec message keeps its real badge when metadata carries an import issue",
    "inspect-badge-columnspec", qrpt_panel_badge(qrpt_raw(out_dirty), id_dirty)
  )

  # The metadata message has detail of its own: an import panel that quotes
  # the offending text as written.
  id_meta <- msgs_dirty$id[msgs_dirty$target == "metadata"][[1]]
  dirty_html <- qrpt_raw(out_dirty)
  qa_step(
    "the metadata message gets an import panel rather than the generic fallback",
    "inspect-badge-import", qrpt_panel_badge(dirty_html, id_meta)
  )
  start <- regexpr(sprintf('id="inspect-panel-%d"', as.integer(id_meta)), dirty_html, fixed = TRUE)
  panel <- substr(dirty_html, start, start + 3000)
  actual_box <- regmatches(panel, regexpr('(?s)inspect-actual">.*?</div>\\s*</div>', panel, perl = TRUE))
  qa_step(
    "and that panel shows the value as written",
    TRUE, length(actual_box) == 1L && grepl("2026-12-31 at the earliest", actual_box, fixed = TRUE)
  )
})

# ---- max_repeats ------------------------------------------------------------------

test_that("OQ-REPORT-007 | repeats beyond max_repeats are hidden behind a show-more toggle | REQ-REPORT-007", {
  dir <- qa_tempdir()
  ds <- qrpt_dataset(dir, "rep", n_bad = 7L)
  dta <- DTA(datasets = list(rep = ds), metadata = create_example_DTAMetaData())

  out <- file.path(dir, "report.html")
  write_validation_report(dta, out, max_repeats = 3, quiet = TRUE)
  doc <- xml2::read_html(out)

  visible <- xml2::xml_find_all(doc, "//tr[contains(@class,'msg-row') and not(contains(@class,'msg-row-extra'))]")
  extra <- xml2::xml_find_all(doc, "//tr[contains(@class,'msg-row-extra')]")
  more_btn <- xml2::xml_find_all(doc, "//button[contains(@class,'show-more-btn')]")

  qa_step("three of the seven stay visible by default", 3L, length(visible))
  qa_step("the remaining four are hidden, not dropped from the document", 4L, length(extra))
  qa_step("one show-more toggle appears for the one repeated group", 1L, length(more_btn))
  qa_step("the toggle names exactly how many more there are", "Show 4 more like this", xml2::xml_text(more_btn[[1]]))

  # The cap counts identical messages, not rows of the table: two too long IDs
  # stay, and of the four SEX findings only the fourth is hidden.
  dta <- DTA(datasets = list(grp = qrpt_two_findings(dir, "grp")), metadata = create_example_DTAMetaData())
  grouped <- file.path(dir, "grouped.html")
  write_validation_report(dta, grouped, max_repeats = 3, quiet = TRUE)
  doc <- xml2::read_html(grouped)
  visible <- xml2::xml_find_all(doc, "//tr[contains(@class,'msg-row') and not(contains(@class,'msg-row-extra'))]")
  extra <- xml2::xml_find_all(doc, "//tr[contains(@class,'msg-row-extra')]")
  qa_step("five rows stay visible: two of one message, three of the other", 5L, length(visible))
  qa_step(
    "the one hidden row is the fourth SEX finding, in table row 6",
    list(c("6", "SEX")), lapply(extra, function(row) xml2::xml_text(xml2::xml_find_all(row, "./td"))[5:6])
  )
  qa_step(
    "and one toggle names that one",
    "Show 1 more like this", xml2::xml_text(xml2::xml_find_all(doc, "//button[contains(@class,'show-more-btn')]"))
  )
})

test_that("OQ-REPORT-008 | max_repeats = NULL or Inf disables capping | REQ-REPORT-007", {
  dir <- qa_tempdir()
  ds <- qrpt_dataset(dir, "rep", n_bad = 7L)
  dta <- DTA(datasets = list(rep = ds), metadata = create_example_DTAMetaData())

  out_inf <- file.path(dir, "report_inf.html")
  write_validation_report(dta, out_inf, max_repeats = Inf, quiet = TRUE)
  info_inf <- qa_html_report(out_inf)
  qa_step("max_repeats = Inf keeps all seven rows visible", 7L, info_inf$n_messages)
  qa_step(
    "none of them are marked as hidden extras",
    0L, length(xml2::xml_find_all(xml2::read_html(out_inf), "//tr[contains(@class,'msg-row-extra')]"))
  )

  out_null <- file.path(dir, "report_null.html")
  write_validation_report(dta, out_null, max_repeats = NULL, quiet = TRUE)
  info_null <- qa_html_report(out_null)
  qa_step("max_repeats = NULL behaves the same way", 7L, info_null$n_messages)
  qa_step(
    "and likewise hides nothing",
    0L, length(xml2::xml_find_all(xml2::read_html(out_null), "//tr[contains(@class,'msg-row-extra')]"))
  )
})

test_that("OQ-REPORT-009 | max_repeats rejects a non-positive or fractional value | REQ-REPORT-007", {
  dir <- qa_tempdir()
  ds <- qrpt_dataset(dir, "rep", n_bad = 2L)
  dta <- DTA(datasets = list(rep = ds), metadata = create_example_DTAMetaData())

  for (bad_cap in list(0, -1, 2.5)) {
    e <- tryCatch(
      write_validation_report(dta, file.path(dir, "x.html"), max_repeats = bad_cap, quiet = TRUE),
      error = function(e) e
    )
    qa_check(
      sprintf("max_repeats = %s is rejected", bad_cap),
      inherits(e, "error") && grepl("must be a positive whole number", conditionMessage(e), fixed = TRUE)
    )
  }
})

# ---- several datasets, unchecked datasets, clean transfers -----------------------

test_that("OQ-REPORT-010 | several datasets each contribute one overview row and their own messages | REQ-REPORT-008", {
  dir <- qa_tempdir()
  ds1 <- qrpt_dataset(dir, "ds1", n_bad = 2L)
  ds2 <- qrpt_dataset(dir, "ds2", n_bad = 3L)
  dta <- DTA(datasets = list(ds1 = ds1, ds2 = ds2), metadata = create_example_DTAMetaData())

  out <- file.path(dir, "report.html")
  write_validation_report(dta, out, quiet = TRUE)
  doc <- xml2::read_html(out)

  overview_rows <- xml2::xml_find_all(doc, "//table[contains(@class,'report-summary-table')]//tr[@data-dataset]")
  qa_step("one overview row per dataset", c("ds1", "ds2"), sort(xml2::xml_attr(overview_rows, "data-dataset")))

  info <- qa_html_report(out)
  qa_step("their messages are combined in one table: two plus three", 5L, info$n_messages)

  msg_rows <- xml2::xml_find_all(doc, "//tr[contains(@class,'msg-row')]")
  qa_step(
    "two of them carry the first dataset's name and three the second's",
    c(ds1 = 2L, ds2 = 3L),
    c(table(xml2::xml_attr(msg_rows, "data-dataset")))
  )
})

test_that("OQ-REPORT-011 | a dataset that was never checked, or has no columns to check, is reported pending, not omitted | REQ-REPORT-002 REQ-REPORT-009", {
  dir <- qa_tempdir()
  ds_ok <- qrpt_clean_dataset(dir, "checked")
  ds_never <- qrpt_unchecked_dataset(dir, "never")
  # No column specified: check() has nothing to judge ("unspecified").
  ds_none <- DTADataSetTabular(
    id = "nocols", specs = DTAColumnSpecCollection(columns = list()),
    files = list(DTAFileCSV(filename = "never.csv"))
  )
  ds_none <- load_file(ds_none, file = file.path(dir, "never.csv"), handler_index = 1, stream = "never")
  ds_none <- check(ds_none, persist = FALSE, quiet = TRUE)
  dta <- DTA(
    datasets = list(checked = ds_ok, never = ds_never, nocols = ds_none),
    metadata = create_example_DTAMetaData()
  )

  out <- file.path(dir, "report.html")
  write_validation_report(dta, out, quiet = TRUE)
  doc <- xml2::read_html(out)

  overview_rows <- xml2::xml_find_all(doc, "//table[contains(@class,'report-summary-table')]//tr[@data-dataset]")
  qa_step(
    "all three datasets appear in the overview - none is silently dropped",
    c("checked", "never", "nocols"), sort(xml2::xml_attr(overview_rows, "data-dataset"))
  )
  qa_step(
    "the dataset without columns is reported pending too",
    "pending", xml2::xml_attr(overview_rows[xml2::xml_attr(overview_rows, "data-dataset") == "nocols"], "data-status")
  )

  never_row <- overview_rows[xml2::xml_attr(overview_rows, "data-dataset") == "never"][[1]]
  qa_step(
    "the never-checked dataset is reported pending - not failed, and not silently passed",
    "pending", xml2::xml_attr(never_row, "data-status")
  )

  info <- qa_html_report(out)
  qa_step(
    "the overview counts one pass and two pending, no failures",
    c(pass = 1L, fail = 0L, pending = 2L),
    info$counts[c("pass", "fail", "pending")]
  )
})

test_that("OQ-REPORT-012 | a clean transfer shows zero failures and no message rows | REQ-REPORT-010", {
  dir <- qa_tempdir()
  ds <- qrpt_clean_dataset(dir, "clean")
  dta <- DTA(datasets = list(clean = ds), metadata = create_example_DTAMetaData())
  qa_step("the fixture is genuinely clean", 0L, nrow(messages(dta)))

  out <- file.path(dir, "report.html")
  write_validation_report(dta, out, quiet = TRUE)
  info <- qa_html_report(out)

  qa_step("zero failed, one passed, none pending", c(pass = 1L, fail = 0L, pending = 0L), info$counts[c("pass", "fail", "pending")])
  qa_step("no message rows", 0L, info$n_messages)
  qa_step("no inspect panels either - there is nothing to inspect", 0L, info$n_inspect_panels)
})

# ---- file handling and its arguments ----------------------------------------------

test_that("OQ-REPORT-013 | an existing file is only replaced with overwrite = TRUE, and quiet suppresses only the success message | REQ-REPORT-011", {
  dir <- qa_tempdir()
  ds <- qrpt_clean_dataset(dir, "ok")
  dta <- DTA(datasets = list(ok = ds), metadata = create_example_DTAMetaData())
  out <- file.path(dir, "report.html")

  # A different title on every write tells the files apart.
  write_validation_report(dta, out, title = "First", quiet = TRUE)
  qa_step("the first call writes the report", "First", qrpt_doc_title(out))
  first <- readBin(out, "raw", file.size(out))

  e <- tryCatch(write_validation_report(dta, out, title = "Second", quiet = TRUE), error = function(e) e)
  qa_check(
    "a second call without overwrite is rejected",
    inherits(e, "error") && grepl("already exists", conditionMessage(e), fixed = TRUE)
  )
  qa_check("and leaves the file byte for byte", identical(first, readBin(out, "raw", file.size(out))))

  write_validation_report(dta, out, title = "Second", overwrite = TRUE, quiet = TRUE)
  qa_step("overwrite = TRUE replaces it", "Second", qrpt_doc_title(out))

  out2 <- file.path(dir, "report2.html")
  loud <- testthat::capture_messages(write_validation_report(dta, out2, quiet = FALSE))
  qa_step("quiet = FALSE emits exactly one success message", 1L, length(loud))
  qa_check("naming the file it wrote", grepl("Report saved to", loud[[1]], fixed = TRUE))

  out3 <- file.path(dir, "report3.html")
  silent <- testthat::capture_messages(write_validation_report(dta, out3, title = "Quiet", quiet = TRUE))
  qa_step("quiet = TRUE emits no message at all", 0L, length(silent))
  qa_step("but writes the report all the same", "Quiet", qrpt_doc_title(out3))
  qa_step(
    "with its overview",
    c(pass = 1L, fail = 0L, pending = 0L), qa_html_report(out3)$counts[c("pass", "fail", "pending")]
  )
})

test_that("OQ-REPORT-014 | the title falls back from an explicit value to the metadata title to a fixed default | REQ-REPORT-012", {
  dir <- qa_tempdir()
  ds <- qrpt_clean_dataset(dir, "ok")
  dta_with_title <- DTA(datasets = list(ok = ds), metadata = DTAMetaData(title = "Metadata Title"))

  out1 <- file.path(dir, "r1.html")
  write_validation_report(dta_with_title, out1, title = "Explicit Title", quiet = TRUE)
  qa_step("an explicit title wins over the metadata title", "Explicit Title", qrpt_doc_title(out1))

  out2 <- file.path(dir, "r2.html")
  write_validation_report(dta_with_title, out2, quiet = TRUE)
  qa_step("with no explicit title, the metadata title is used", "Metadata Title", qrpt_doc_title(out2))

  out3 <- file.path(dir, "r3.html")
  write_validation_report(dta_with_title, out3, title = NA_character_, quiet = TRUE)
  qa_step("a title of NA is treated as not supplied, so the metadata title is used", "Metadata Title", qrpt_doc_title(out3))

  ds2 <- qrpt_clean_dataset(dir, "ok2")
  dta_no_title <- DTA(datasets = list(ok2 = ds2), metadata = DTAMetaData())
  out4 <- file.path(dir, "r4.html")
  write_validation_report(dta_no_title, out4, quiet = TRUE)
  qa_step(
    "with neither an explicit title nor a metadata title, the fixed default is used",
    "Validation Report", qrpt_doc_title(out4)
  )
})

test_that("OQ-REPORT-015 | the document header shows the generation timestamp | REQ-REPORT-013", {
  dir <- qa_tempdir()
  ds <- qrpt_clean_dataset(dir, "ok")
  dta <- DTA(datasets = list(ok = ds), metadata = create_example_DTAMetaData())
  out <- file.path(dir, "report.html")

  before <- as.numeric(Sys.time())
  write_validation_report(dta, out, quiet = TRUE)
  after <- as.numeric(Sys.time())

  meta_txt <- xml2::xml_text(xml2::xml_find_first(xml2::read_html(out), "//*[contains(@class,'report-meta')]"))
  stamp <- regmatches(meta_txt, regexpr("[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}:[0-9]{2}", meta_txt))
  qa_check("the header carries a timestamp in the documented format", length(stamp) == 1 && nzchar(stamp))

  # Parsed with the session's own default timezone, matching the Sys.time()
  # call the report itself made - never a formatted month name, so this holds
  # regardless of the system locale.
  parsed <- as.numeric(as.POSIXct(stamp, format = "%Y-%m-%d %H:%M:%S"))
  qa_check(
    "and it is genuinely the moment of generation, not a placeholder",
    !is.na(parsed) && parsed >= (before - 2) && parsed <= (after + 2)
  )
})

test_that("OQ-REPORT-016 | x must be a DTA object, and title must be a scalar string or NULL | REQ-REPORT-014", {
  dir <- qa_tempdir()
  ds <- qrpt_clean_dataset(dir, "ok")

  e_x <- tryCatch(write_validation_report(ds, file.path(dir, "x.html"), quiet = TRUE), error = function(e) e)
  qa_check(
    "a dataset, not a DTA, is rejected",
    inherits(e_x, "error") && grepl("'x' must be a DTA object", conditionMessage(e_x), fixed = TRUE)
  )

  dta <- DTA(datasets = list(ok = ds), metadata = create_example_DTAMetaData())
  e_title <- tryCatch(
    write_validation_report(dta, file.path(dir, "t.html"), title = c("a", "b"), quiet = TRUE),
    error = function(e) e
  )
  qa_check(
    "a title of length two is rejected",
    inherits(e_title, "error") &&
      grepl("'title' must be a single character string, or NULL", conditionMessage(e_title), fixed = TRUE)
  )
})

test_that("OQ-REPORT-017 | the document records the versions and the inputs its verdict rests on | REQ-REPORT-015", {
  dir <- qa_tempdir()
  # Dataset ids that differ from the table names, which come from the files.
  mem_path <- file.path(dir, "mem.csv")
  utils::write.csv(data.frame(ID = "A001", SEX = "M"), mem_path, row.names = FALSE, na = "")
  in_memory <- DTADataSetTabular(
    id = "memory_input", specs = qrpt_specs(), files = list(DTAFileCSV(filename = "mem.csv"))
  )
  in_memory <- check(
    load_file(in_memory, file = mem_path, handler_index = 1, stream = "never"),
    persist = FALSE, quiet = TRUE
  )

  # 300 rows, so that the size is a number of its own.
  streamed_path <- file.path(dir, "big.csv")
  utils::write.csv(
    data.frame(ID = sprintf("A%03d", 1:300), SEX = "F", stringsAsFactors = FALSE),
    streamed_path,
    row.names = FALSE, na = ""
  )
  streamed <- DTADataSetTabular(
    id = "scanned_input", specs = qrpt_specs(), files = list(DTAFileCSV(filename = "big.csv"))
  )
  streamed <- load_file(streamed, file = streamed_path, handler_index = 1, stream = "always")
  streamed <- check(streamed, persist = FALSE, quiet = TRUE)

  dta <- DTA(
    datasets = list(memory_input = in_memory, scanned_input = streamed),
    metadata = DTAMetaData(title = "Traceable", version = "3.0")
  )
  out <- file.path(dir, "report.html")
  write_validation_report(dta, out, quiet = TRUE)
  doc <- xml2::read_html(out)

  metas <- xml2::xml_text(xml2::xml_find_all(doc, "//*[contains(@class,'report-meta')]"))
  header <- paste(metas, collapse = " ")
  qa_check(
    "the timestamp carries its UTC offset",
    grepl("[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}:[0-9]{2} [+-][0-9]{4}", header)
  )
  qa_check("the DTAtools version is shown", grepl(as.character(utils::packageVersion("DTAtools")), header, fixed = TRUE))
  qa_check("the R version is shown", grepl(paste0("R ", getRversion()), header, fixed = TRUE))
  qa_check("the specification version is shown", grepl("Specification version 3.0", header, fixed = TRUE))

  table <- xml2::xml_find_first(doc, "//section[contains(@class,'report-inputs')]//table")
  heads <- xml2::xml_text(xml2::xml_find_all(table, ".//th"))
  inputs <- as.data.frame(do.call(rbind, lapply(
    xml2::xml_find_all(table, ".//tbody/tr"),
    function(row) stats::setNames(xml2::xml_text(xml2::xml_find_all(row, "./td")), heads)
  )), check.names = FALSE)
  qa_step(
    "every input is listed with its dataset and table",
    c("memory_input mem", "scanned_input big"), sort(paste(inputs$Dataset, inputs$Table), method = "radix")
  )
  big <- inputs[inputs$Dataset == "scanned_input", , drop = FALSE]
  qa_step("the streamed input names its delivered file", "big.csv", basename(big[["Source file"]]))
  qa_step("with that file's size in bytes", as.character(file.size(streamed_path)), big[["Size (bytes)"]])
  qa_step(
    "and its modification time in UTC",
    format(file.mtime(streamed_path), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), big[["Modified (UTC)"]]
  )
  # A content hash is a hexadecimal digest of at least 128 bits, 32 characters.
  mem <- inputs[inputs$Dataset == "memory_input", , drop = FALSE]
  qa_check("the in-memory table carries a content hash", grepl("[0-9a-f]{32}", mem[["Content hash"]]))
  # The hash of the same table from a report of its own. Dataset, table and
  # file name stay the same, so only the cells can tell two of them apart.
  hash_of <- function(folder, sex) {
    path <- file.path(dir, folder, "mem.csv")
    dir.create(dirname(path))
    utils::write.csv(data.frame(ID = "A001", SEX = sex), path, row.names = FALSE, na = "")
    ds <- DTADataSetTabular(
      id = "memory_input", specs = qrpt_specs(), files = list(DTAFileCSV(filename = "mem.csv"))
    )
    ds <- check(load_file(ds, file = path, handler_index = 1, stream = "never"), persist = FALSE, quiet = TRUE)
    one <- DTA(datasets = list(memory_input = ds), metadata = DTAMetaData(title = "Traceable", version = "3.0"))
    report <- file.path(dir, folder, "report.html")
    write_validation_report(one, report, quiet = TRUE)
    cells <- xml2::xml_text(xml2::xml_find_all(
      xml2::read_html(report), "//section[contains(@class,'report-inputs')]//tbody/tr/td"
    ))
    grep("[0-9a-f]{32}", cells, value = TRUE)
  }
  qa_step("the same cells read from another directory give the same hash", mem[["Content hash"]], hash_of("copy", "M"))
  qa_check(
    "and a table that differs in one cell has another one",
    !identical(mem[["Content hash"]], hash_of("changed", "F"))
  )
})

test_that("OQ-REPORT-018 | the document name is the main heading, with the title beneath and the organisation in the header | REQ-REPORT-016", {
  dir <- qa_tempdir()
  ds <- qrpt_clean_dataset(dir, "ok")
  dta <- DTA(datasets = list(ok = ds), metadata = DTAMetaData(title = "Metadata Title"))

  out <- file.path(dir, "named.html")
  write_validation_report(dta, out,
    quiet = TRUE,
    document_name = c("Data Transmission Specification", "Data Transfer Agreement"),
    organisation = "Example <Institute>", organisation_unit = "Data Management"
  )
  doc <- xml2::read_html(out)
  qa_step(
    "the heading is the joined document name",
    "Data Transmission Specification / Data Transfer Agreement",
    xml2::xml_text(xml2::xml_find_first(doc, "//h1"))
  )
  qa_step(
    "the report's title sits beneath it",
    "Metadata Title", xml2::xml_text(xml2::xml_find_first(doc, "//*[@class='report-subtitle']"))
  )
  qa_step(
    "the organisation is shown escaped, unit after it",
    "Example <Institute> · Data Management",
    xml2::xml_text(xml2::xml_find_first(doc, "//*[contains(@class,'report-org')]"))
  )
  qa_step("the page title is still the report's title (REQ-REPORT-012)", "Metadata Title", qrpt_doc_title(out))

  plain <- file.path(dir, "plain.html")
  write_validation_report(dta, plain, quiet = TRUE)
  pdoc <- xml2::read_html(plain)
  qa_step(
    "without arguments the heading is Data Transfer Agreement", "Data Transfer Agreement",
    xml2::xml_text(xml2::xml_find_first(pdoc, "//h1"))
  )
  qa_step(
    "and no organisation block is rendered", 0L,
    length(xml2::xml_find_all(pdoc, "//*[contains(@class,'report-org')]"))
  )

  bad_file <- file.path(dir, "bad.html")
  bad <- tryCatch(write_validation_report(dta, bad_file, organisation = c("a", "b")), error = function(e) e)
  qa_check(
    "a non-scalar organisation is rejected, naming the argument",
    inherits(bad, "error") && grepl("organisation", conditionMessage(bad), fixed = TRUE)
  )
  qa_check("and no file was written", !file.exists(bad_file))
})

test_that("OQ-REPORT-019 | a lazy query and a one-shot stream are named for what they are in the inputs, with no hash | REQ-REPORT-017", {
  dir <- qa_tempdir()
  csv <- file.path(dir, "lazy.csv")
  writeLines(c("ID,SEX", "A001,M", "A002,F"), csv)
  ds <- DTADataSetTabular(id = "lazy", specs = qrpt_specs())
  query <- dplyr::filter(arrow::open_dataset(csv, format = "csv"), SEX == "M")
  reader <- arrow::as_record_batch_reader(arrow::arrow_table(ID = "A001", SEX = "M"))
  ds@tables <- list(q = query, r = reader)
  # An in-memory table in the same document: the control that the hash cell
  # is the one that is looked at, and that it is filled where a stamp exists.
  mem <- qrpt_clean_dataset(dir, "mem")
  dta <- DTA(datasets = list(lazy = ds, mem = mem), metadata = DTAMetaData(title = "Lazy"))

  out <- file.path(dir, "lazy.html")
  suppressWarnings(write_validation_report(dta, out, quiet = TRUE))
  doc <- xml2::read_html(out)
  inputs <- xml2::xml_find_first(doc, "//section[contains(@class,'report-inputs')]")
  header <- xml2::xml_text(xml2::xml_find_all(inputs, ".//th"), trim = TRUE)
  rows <- xml2::xml_find_all(inputs, ".//tr[td]")
  cells <- lapply(rows, function(row) xml2::xml_text(xml2::xml_find_all(row, "./td"), trim = TRUE))
  table_col <- match("Table", header)
  hash_col <- match("Content hash", header)
  qa_check("the inputs table has a Table and a Content hash column", !anyNA(c(table_col, hash_col)))
  row_of <- function(table) Filter(function(cl) identical(cl[[table_col]], table), cells)[[1]]
  lazy_row <- row_of("q")
  stream_row <- row_of("r")
  qa_check("the query is of kind lazy query", "lazy query" %in% lazy_row)
  qa_check("and names the file it reads", any(grepl("lazy.csv", lazy_row, fixed = TRUE)))
  qa_check("the reader is of kind one-shot stream", "one-shot stream" %in% stream_row)
  qa_check("and names no file", !any(grepl("[.]csv", stream_row)))
  qa_step("the query's Content hash cell is empty", "", lazy_row[[hash_col]])
  qa_step("and so is the reader's", "", stream_row[[hash_col]])
  qa_check(
    "while the in-memory table's cell holds a content hash, a hexadecimal digest of at least 128 bits",
    grepl("^[0-9a-f]{32,}$", row_of("mem")[[hash_col]])
  )
  qa_check(
    "and no cell of the query's or the reader's row holds a run of 32 hexadecimal digits",
    !any(grepl("[0-9a-f]{32}", c(lazy_row, stream_row)))
  )
})

test_that("OQ-REPORT-020 | a present empty string is shown as an empty string in the detail, not as missing | REQ-REPORT-018", {
  ds <- DTADataSetTabular(
    id = "e", specs = qrpt_specs(),
    tables = list(t1 = data.frame(ID = c("A001", "A002"), SEX = c("", "X"), stringsAsFactors = FALSE))
  )
  ds <- check(ds, persist = FALSE, quiet = TRUE)
  dta <- DTA(datasets = list(e = ds), metadata = DTAMetaData(title = "Empty"))
  explained <- suppressMessages(explain_messages(dta, n = Inf))
  qa_step(
    "the two offending SEX values are named, the empty one as an empty string",
    c("(an empty string)", "X"), explained$actual[explained$column == "SEX"]
  )

  # The report says the same in the Actual box of each finding.
  out <- file.path(qa_tempdir(), "empty.html")
  write_validation_report(dta, out, quiet = TRUE)
  doc <- xml2::read_html(out)
  boxes <- xml2::xml_text(
    xml2::xml_find_all(doc, "//*[contains(@class,'inspect-actual')]//*[contains(@class,'inspect-box-body')]"),
    trim = TRUE
  )
  qa_step(
    "the report's Actual boxes name the two values, the empty one as an empty string",
    c("(an empty string)", "X"), sort(boxes[boxes %in% c("(an empty string)", "X", "(missing / not present)")])
  )
})

test_that("OQ-REPORT-021 | a report that lost the detail of a dataset warns, naming the dataset and the reason, whatever quiet says, and keeps the detail of the others | REQ-REPORT-019 | tags: white-box", {
  dir <- qa_tempdir()
  dta <- DTA(
    datasets = list(dm = qrpt_dataset(dir, "dm", 3L), ae = qrpt_dataset(dir, "ae", 2L)),
    metadata = DTAMetaData(title = "Detail")
  )
  msgs <- messages(dta, as_tibble = FALSE)
  lost_ids <- msgs$id[msgs$dataset == "dm"]
  kept_ids <- msgs$id[msgs$dataset == "ae"]
  qa_check("both datasets have findings", length(lost_ids) > 0L && length(kept_ids) > 0L)

  # inspect() fails whenever the request includes a finding of dm.
  real_inspect <- inspect
  testthat::local_mocked_bindings(
    inspect = function(x, id = NULL, ...) {
      if (any(id %in% lost_ids)) cli::cli_abort("simulated failure")
      real_inspect(x, id = id, ...)
    },
    .package = "DTAtools"
  )
  out <- file.path(dir, "detail.html")
  caught <- NULL
  withCallingHandlers(
    write_validation_report(dta, out, quiet = TRUE),
    warning = function(w) {
      if (inherits(w, "dta_report_detail_unavailable")) caught <<- w
      invokeRestart("muffleWarning")
    }
  )
  qa_check("the report warns with class dta_report_detail_unavailable", !is.null(caught))
  qa_check(
    "naming the dataset and the reason",
    !is.null(caught) && grepl("dm", conditionMessage(caught), fixed = TRUE) &&
      grepl("simulated failure", conditionMessage(caught), fixed = TRUE)
  )
  qa_check("and the report is still written", file.exists(out) && file.size(out) > 0)

  # Read back: the lost dataset's findings have no detail, the other's have.
  doc <- xml2::read_html(out)
  badge_of <- function(id) {
    xml2::xml_attr(
      xml2::xml_find_first(doc, sprintf("//*[@id='inspect-panel-%d']//*[contains(@class,'inspect-badge')]", id)),
      "class"
    )
  }
  qa_check(
    "every finding of the lost dataset has the panel of a finding without detail",
    all(grepl("inspect-badge-unknown", vapply(lost_ids, badge_of, "")))
  )
  qa_check(
    "every finding of the other dataset keeps the panel of its column-spec detail",
    all(grepl("inspect-badge-columnspec", vapply(kept_ids, badge_of, "")))
  )
})

test_that("OQ-REPORT-022 | a row number or a count past 99999 in the technical detail of a finding is written in plain digits, and a number (the value, the permitted values, the constant, a bound) is written as the first of its roundings to 15, 16 and 17 significant digits that reads back as exactly the same double, with an exponent where that has more than 25 plain characters | REQ-REPORT-020 | tags: white-box", {
  dir <- qa_tempdir()
  n <- 100000L
  sex <- rep("M", n)
  sex[n] <- "X" # row 100000 of the data
  path <- file.path(dir, "big.csv")
  writeLines(c("ID,SEX", paste0("A", seq_len(n), ",", sex)), path)
  # Only SEX is restricted, so that the one row with X is the one finding.
  specs <- DTAColumnSpecCollection(columns = list(
    ID = DTAColumnSpec(id = "ID", type = "SAS Char", nullable = FALSE),
    SEX = DTAColumnSpec(id = "SEX", type = "SAS Char", length = 1, nullable = FALSE, values = c("M", "F"))
  ))
  ds <- DTADataSetTabular(id = "big", specs = specs, files = list(DTAFileCSV(filename = "big.csv")))
  ds <- load_file(ds, file = path, handler_index = 1, stream = "always")
  ds <- check(ds, persist = FALSE, quiet = TRUE)
  dta <- DTA(datasets = list(big = ds), metadata = DTAMetaData(title = "Big"))
  found <- messages(dta, as_tibble = FALSE)
  qa_step("the one finding is in row 100000", "100000", format(found$row, scientific = FALSE))

  out <- file.path(dir, "big.html")
  write_validation_report(dta, out, quiet = TRUE)
  doc <- xml2::read_html(out)
  row_cells <- xml2::xml_text(xml2::xml_find_all(
    doc, "//tr[td[1][normalize-space(.)='context_.row']]/td[2]"
  ))
  qa_step("its technical detail writes the row as 100000", "100000", row_cells)

  # A count and a number with more digits than plain digits could tell: 100000
  # rows fail a range, the first of them holds 1e-300.
  n_fail <- 100000L
  specs_range <- DTAColumnSpecCollection(
    columns = list(
      ID = DTAColumnSpec(id = "ID", type = "SAS Char", nullable = TRUE),
      X = DTAColumnSpec(id = "X", type = "SAS Num", nullable = TRUE)
    ),
    rules = list(DTARuleFactory("r_range", "col_range", columns = "X", min = 1, max = 10))
  )
  ds_range <- DTADataSetTabular(
    id = "wide", specs = specs_range, files = list(DTAFileCSV(filename = "wide.csv")),
    tables = list(t1 = data.frame(
      ID = as.character(seq_len(n_fail)), X = c(qa_exact_double("1e-300"), rep(0, n_fail - 1L)), stringsAsFactors = FALSE
    ))
  )
  ds_range <- check(ds_range, persist = FALSE, quiet = TRUE)
  out_range <- file.path(dir, "range.html")
  write_validation_report(
    DTA(datasets = list(wide = ds_range), metadata = DTAMetaData(title = "Range")), out_range,
    quiet = TRUE
  )
  doc_range <- xml2::read_html(out_range)
  detail_of <- function(key) {
    xml2::xml_text(xml2::xml_find_all(doc_range, sprintf("//tr[td[1][normalize-space(.)='%s']]/td[2]", key)))
  }
  qa_step("the count of failing rows is written as 100000", "100000", detail_of("failing_row_count"))
  qa_step("a value whose plain digits would be 300 zeros keeps its exponent", "1e-300", detail_of("failing_X"))

  # A value of more than 15 significant digits is written with the digits that
  # read back as it: 2^70 is 1180591620717411303424, its 17 digits are
  # 1.1805916207174113e21 and the text is 1180591620717411300000.
  ds_digits <- DTADataSetTabular(
    id = "digits", specs = specs_range, files = list(DTAFileCSV(filename = "digits.csv")),
    tables = list(t1 = data.frame(ID = c("1", "2", "3"), X = c(2^70, 0, 0), stringsAsFactors = FALSE))
  )
  ds_digits <- check(ds_digits, persist = FALSE, quiet = TRUE)
  out_digits <- file.path(dir, "digits.html")
  write_validation_report(
    DTA(datasets = list(digits = ds_digits), metadata = DTAMetaData(title = "Digits")), out_digits,
    quiet = TRUE
  )
  doc_digits <- xml2::read_html(out_digits)
  digits_of <- function(key) {
    xml2::xml_text(xml2::xml_find_all(doc_digits, sprintf("//tr[td[1][normalize-space(.)='%s']]/td[2]", key)))
  }
  qa_step("a value of 22 significant digits is written with the 17 that read back as it", "1180591620717411300000", digits_of("failing_X"))

  # The offending value itself, in the Actual box and in the technical detail,
  # is written by the same rule, not as R prints it: 0.1 + 0.2 is the double
  # 0.3000000000000000444 and not the permitted 0.3 (R prints it 0.3), 100000
  # is not 1e+05 and 2^70 is 1180591620717411303424, whose 17 digits read back
  # as it. One column and one finding for each, so that each value is the one
  # the report shows.
  # LIM-039: a double is shown as the text of the double it holds. Column D
  # holds the double just below the correctly rounded 8.590808, which is what
  # R's parser reads for that text on Windows. It is built by arithmetic, not
  # by the machine's parser, so the step is the same on every platform and pins
  # the writer's half only (no step observes the parser; LIM-039 is closed by
  # hand when a correctly rounded reader of data files lands, and the step
  # stays): the finding shows 8.590807999999999 (the 15-digit rounding,
  # 8.59080800000000, reads back as the other double; CPython agrees), where the
  # correctly rounded double shows 8.590808 (the next step of OQ-EXPORT-088).
  specs_value <- DTAColumnSpecCollection(columns = list(
    A = DTAColumnSpec(id = "A", type = "SAS Num", nullable = FALSE, values = c(0.3, 1)),
    B = DTAColumnSpec(id = "B", type = "SAS Num", nullable = FALSE, values = c(1, 2)),
    C = DTAColumnSpec(id = "C", type = "SAS Num", nullable = FALSE, values = c(1, 2)),
    D = DTAColumnSpec(id = "D", type = "SAS Num", nullable = FALSE, values = c(1, 2))
  ))
  ds_value <- DTADataSetTabular(
    id = "value", specs = specs_value, files = list(DTAFileCSV(filename = "value.csv")),
    tables = list(t1 = data.frame(A = 0.1 + 0.2, B = 100000, C = 2^70, D = qa_exact_double("8.590808") - 2^-49))
  )
  ds_value <- check(ds_value, persist = FALSE, quiet = TRUE)
  out_value <- file.path(dir, "value.html")
  write_validation_report(
    DTA(datasets = list(value = ds_value), metadata = DTAMetaData(title = "Value")), out_value,
    quiet = TRUE
  )
  doc_value <- xml2::read_html(out_value)
  wanted <- c("0.30000000000000004", "100000", "1180591620717411300000", "8.590807999999999")
  boxes_value <- xml2::xml_text(
    xml2::xml_find_all(doc_value, "//*[contains(@class,'inspect-actual')]//*[contains(@class,'inspect-box-body')]"),
    trim = TRUE
  )
  qa_step(
    "the Actual boxes name the four offending numbers as the numbers they are, LIM-039 included",
    wanted, sort(boxes_value, method = "radix")
  )
  data_cells <- xml2::xml_text(xml2::xml_find_all(
    doc_value, "//tr[td[1][normalize-space(.)='columnspec_data']]/td[2]"
  ))
  qa_step(
    "and so does the columnspec_data row of the technical detail",
    wanted, sort(data_cells, method = "radix")
  )

  # The numbers of the specification itself, in the "Should be" box and in the
  # technical detail, by the same rule: R prints c(100000, 0.1 + 0.2) as
  # 1e+05, 0.3, and the bound 2^70 as 1.18059162071741e+21. 2^70 is
  # 1180591620717411303424, its 17 digits 1.1805916207174113e21 read back as it.
  # A bound is declared by a cell specification, which only a matrix has in
  # the public interface; a tabular dataset can carry one all the same. The
  # constant is the one permitted value of a column that may not be missing
  # (REQ-REPORT-020): K permits 100000 only, so its Should-be box reads
  # "Must be exactly: 100000." (R prints it 1e+05) and the data value 100001
  # is the finding.
  specs_spec <- DTAColumnSpecCollection(columns = list(
    A = DTAColumnSpec(id = "A", type = "SAS Num", nullable = FALSE, values = c(100000, 0.1 + 0.2)),
    B = DTAtools:::DTAColumnSpecCell(id = "B", type = "SAS Num", nullable = FALSE, maximum = 2^70),
    K = DTAColumnSpec(id = "K", type = "SAS Num", nullable = FALSE, values = 100000)
  ))
  ds_spec <- DTADataSetTabular(
    id = "spec", specs = specs_spec, files = list(DTAFileCSV(filename = "spec.csv")),
    tables = list(t1 = data.frame(A = 0.3, B = 2^75, K = 100001))
  )
  ds_spec <- check(ds_spec, persist = FALSE, quiet = TRUE)
  out_spec <- file.path(dir, "spec.html")
  write_validation_report(
    DTA(datasets = list(spec = ds_spec), metadata = DTAMetaData(title = "Spec")), out_spec,
    quiet = TRUE
  )
  doc_spec <- xml2::read_html(out_spec)
  should_spec <- xml2::xml_text(
    xml2::xml_find_all(doc_spec, "//*[contains(@class,'inspect-expected')]//*[contains(@class,'inspect-box-body')]"),
    trim = TRUE
  )
  qa_step(
    "the Should-be boxes name the permitted numbers, the constant and the bound as the numbers they are",
    sort(c(
      "Must be one of: 100000, 0.30000000000000004.",
      "Must be exactly: 100000.",
      "The value is above the declared maximum (1180591620717411300000)."
    ), method = "radix"),
    sort(should_spec, method = "radix")
  )
  spec_cells <- xml2::xml_text(xml2::xml_find_all(
    doc_spec, "//tr[td[1][normalize-space(.)='columnspec_columnspec']]/td[2]"
  ))
  qa_step(
    "and so does the columnspec_columnspec row of the technical detail",
    sort(c("100000; 0.30000000000000004", "100000", "1180591620717411300000"), method = "radix"),
    sort(spec_cells, method = "radix")
  )
})

test_that("OQ-REPORT-023 | the table of failing rows writes a number past 99999 in plain digits, and a time of day and a date as such where an earlier finding has no such column | REQ-REPORT-020", {
  specs <- DTAColumnSpecCollection(
    columns = list(
      X = DTAColumnSpec(id = "X", type = "SAS Num", nullable = TRUE),
      CLOCK = DTAColumnSpec(id = "CLOCK", type = "SAS Time", nullable = TRUE),
      DAY = DTAColumnSpec(id = "DAY", type = "SAS Date", nullable = TRUE)
    ),
    # The first finding is on X alone.
    rules = list(
      DTARuleFactory("r_x", "col_range", columns = "X", min = 1, max = 10),
      DTARuleFactory("r_clock", "col_unique", columns = "CLOCK"),
      DTARuleFactory("r_day", "col_unique", columns = "DAY")
    )
  )
  # 100000 seconds are 27 hours, 46 minutes and 40 seconds.
  frame <- data.frame(
    X = c(100000, 5),
    CLOCK = structure(c(100000, 100000), class = c("hms", "difftime"), units = "secs"),
    DAY = as.Date(c("2026-01-02", "2026-01-02"))
  )
  ds <- DTADataSetTabular(id = "rows", specs = specs, tables = list(t1 = frame))
  ds <- check(ds, persist = FALSE, quiet = TRUE)
  out <- file.path(qa_tempdir(), "rows.html")
  write_validation_report(
    DTA(datasets = list(rows = ds), metadata = DTAMetaData(title = "Rows")), out,
    quiet = TRUE
  )
  doc <- xml2::read_html(out)
  tables <- xml2::xml_find_all(doc, "//table[contains(@class,'inspect-rows-table')][thead/tr/th[1]='Row']")
  written <- function(column) {
    unlist(lapply(tables, function(t) {
      header <- xml2::xml_text(xml2::xml_find_all(t, "thead/tr/th"))
      cells <- xml2::xml_text(xml2::xml_find_all(t, sprintf("tbody/tr/td[%d]", match(column, header))))
      cells[nzchar(cells)]
    }))
  }
  qa_step("the number", "100000", written("X"))
  qa_step("the times of day, in both rows of the duplicate", c("27:46:40", "27:46:40"), written("CLOCK"))
  qa_step("the dates", c("2026-01-02", "2026-01-02"), written("DAY"))
})
