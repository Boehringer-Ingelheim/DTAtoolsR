# Document export. REQ-EXPORT-001 .. REQ-EXPORT-019, REQ-EXPORT-032 and REQ-EXPORT-036 .. REQ-EXPORT-046.
#
# write_dta(), write_dataset_metadata()/write_file_specification(),
# export_specs_table(), export_column_value_table(), export_with_template()
# and columns_specs_from_word(). Every case reads the produced file back and
# asserts its content against the shipped clinical_dta.yaml specification (or
# a small local fixture), never merely that a file exists.

# ---- fixtures ---------------------------------------------------------------

# The same shipped specification test-PQ-workflows.R validates against. Every
# expected value used below (title, version, supplier/receiver names, column
# ids, rule ids) is copied here from inst/extdata/clinical_dta.yaml itself,
# not captured from a run.
et_dta <- function() {
  read_dta_from_yaml(system.file("extdata", "clinical_dta.yaml", package = "DTAtools"))
}

# The same specification with the named metadata fields replaced.
et_with_meta <- function(...) {
  dta <- et_dta()
  md <- metadata(dta)
  vals <- list(...)
  for (nm in names(vals)) S7::prop(md, nm) <- vals[[nm]]
  dta@metadata <- md
  dta
}

# A DTA with no rules and no punctuation outside plain ASCII. The rule
# translations used elsewhere in this file render operators such as "->" and
# "!=" as single Unicode glyphs (see R/formattingHelpers.R), which the
# default pdflatex font encoding cannot typeset -- a LaTeX-backend concern
# entirely unrelated to what write_dta(format = "pdf") itself is being asked
# to do here, so the PDF case below is kept to a fixture that cannot trip it.
et_minimal_dta <- function() {
  DTA(
    datasets = list(DTADataSetTabular(
      id = "demo",
      specs = DTAColumnSpecCollection(columns = list(
        ID = DTAColumnSpec(id = "ID", type = "SAS Char", length = 4, nullable = FALSE)
      ))
    )),
    metadata = DTAMetaData(title = "Minimal PDF Fixture", version = "1.0")
  )
}

# The one table (if any) whose header row's first cell is `header1`.
et_docx_table <- function(path, header1) {
  tabs <- qa_docx_tables(path)
  hit <- Filter(function(tbl) nrow(tbl) > 0 && identical(tbl$col1[[1]], header1), tabs)
  if (length(hit) == 0) NULL else hit[[1]]
}

# A minimal Word template with one paragraph per line, built the same way the
# package's own roxygen examples build one.
et_write_template <- function(lines, dir) {
  path <- file.path(dir, paste0("template-", as.integer(stats::runif(1, 1, 1e9)), ".docx"))
  doc <- officer::read_docx()
  for (ln in lines) {
    doc <- officer::body_add_par(doc, ln)
  }
  print(doc, target = path)
  path
}

# Two small, self-contained column specifications, so tests that only need a
# collection (not the whole clinical fixture) do not depend on it.
et_two_cols <- function() {
  DTAColumnSpecCollection(columns = list(
    STUDYID = DTAColumnSpec(
      id = "STUDYID", label = "Study Identifier", type = "SAS Char",
      length = 10, nullable = FALSE, description = "Unique study ID"
    ),
    AGE = DTAColumnSpec(
      id = "AGE", label = "Age", type = "SAS Num",
      nullable = TRUE, description = "Age in years"
    )
  ))
}

# ---- reading a Markdown document back ---------------------------------------
#
# These helpers only take the file apart along the syntax GitHub-flavoured
# Markdown defines (ATX headings, pipe tables, list items, autolinks,
# backslash escapes and the three HTML entities); they know nothing of how the
# package builds the file. Every expected value is written in the tests
# themselves.

et_md_lines <- function(path) readLines(path, warn = FALSE, encoding = "UTF-8")

# A URL or e-mail autolink, "<scheme://...>" or "<local@domain>", as the
# CommonMark specification defines them (its content is taken literally).
et_md_autolink_rx <- "<((?:https?|ftp)://[^<> ]*|[A-Za-z0-9.!#$%&'*+/=?^_`{|}~-]+@[A-Za-z0-9.-]+)>"

# Escaped Markdown text as a reader sees it: a raw "<br>" is a line break, an
# autolink is the address it shows, a backslash escape is the character it
# escapes, the entities their character. An autolink's content is literal, so
# it is set aside before the escapes are resolved.
et_md_unescape <- function(x) {
  vapply(x, et_md_unescape_one, character(1), USE.NAMES = FALSE)
}

et_md_unescape_one <- function(x) {
  x <- gsub("<br>", "\n", x, fixed = TRUE)
  links <- regmatches(x, gregexpr(et_md_autolink_rx, x, perl = TRUE))[[1]]
  parts <- regmatches(x, gregexpr(et_md_autolink_rx, x, perl = TRUE), invert = TRUE)[[1]]
  parts <- vapply(parts, et_md_unescape_text, character(1), USE.NAMES = FALSE)
  links <- substr(links, 2L, nchar(links) - 1L)
  # In a table the cell boundary is read first, so a "|" inside an autolink
  # is written "\|" there too.
  links <- gsub("\\|", "|", links, fixed = TRUE)
  paste0(parts, c(links, ""), collapse = "")
}

et_md_unescape_text <- function(x) {
  x <- gsub("\\\\([[:punct:]])", "\\1", x)
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  gsub("&amp;", "&", x, fixed = TRUE)
}

# The ATX headings: level (number of #), chapter number ("" if none) and the
# unescaped title.
et_md_headings <- function(lines) {
  hits <- regmatches(lines, regexec("^(#{1,6}) (.*)$", lines))
  hits <- Filter(length, hits)
  level <- vapply(hits, function(m) nchar(m[[2]]), integer(1))
  text <- vapply(hits, function(m) m[[3]], character(1))
  numbered <- grepl("^[0-9]+(\\.[0-9]+)* ", text)
  number <- ifelse(numbered, sub(" .*$", "", text), "")
  title <- ifelse(numbered, sub("^[^ ]+ ", "", text), text)
  data.frame(level = level, number = number, title = et_md_unescape(title), stringsAsFactors = FALSE)
}

# Every pipe table: a list of tables, each a list of rows (header row first,
# the delimiter row dropped), each row the unescaped cells. An escaped pipe
# is written "\|", so a cell boundary is a pipe with a blank on both sides.
et_md_tables <- function(lines) {
  is_row <- grepl("^\\| .* \\|$", lines) | grepl("^\\|  ?\\|$", lines)
  runs <- rle(is_row)
  ends <- cumsum(runs$lengths)
  starts <- ends - runs$lengths + 1L
  out <- list()
  for (k in which(runs$values)) {
    rows <- lines[starts[[k]]:ends[[k]]]
    rows <- rows[!grepl("^\\|( :?-{3,}:? \\|)+$", rows)]
    out[[length(out) + 1L]] <- lapply(rows, function(r) {
      inner <- substr(r, 3L, nchar(r) - 2L)
      # A sentinel cell, dropped again: strsplit() discards a trailing empty
      # string, so a row whose last cell is empty would lose it.
      cells <- strsplit(paste0(inner, " | ."), " | ", fixed = TRUE)[[1]]
      et_md_unescape(cells[-length(cells)])
    })
  }
  out
}

# All two-cell rows of all tables, as "Item = Details" strings.
et_md_pairs <- function(lines) {
  rows <- unlist(et_md_tables(lines), recursive = FALSE)
  rows <- Filter(function(r) length(r) == 2L, rows)
  vapply(rows, function(r) paste(r[[1]], "=", r[[2]]), character(1))
}

# The table whose header row is exactly `header`, as a character matrix of its
# data rows (NULL when there is none).
et_md_table <- function(lines, header) {
  hit <- Filter(function(t) identical(t[[1]], header), et_md_tables(lines))
  if (length(hit) == 0) {
    return(NULL)
  }
  do.call(rbind, hit[[1]][-1])
}

# The entries of the "## Contents" list: indentation depth, link text and
# link target.
et_md_toc <- function(lines) {
  start <- match("## Contents", lines)
  if (is.na(start)) {
    return(NULL)
  }
  rest <- lines[-seq_len(start)]
  stop_at <- match(TRUE, grepl("^#", rest))
  block <- rest[seq_len(if (is.na(stop_at)) length(rest) else stop_at - 1L)]
  hits <- Filter(length, regmatches(block, regexec("^( *)- \\[(.*)\\]\\(#([^)]*)\\)$", block)))
  data.frame(
    depth = vapply(hits, function(m) nchar(m[[2]]) %/% 2L + 1L, integer(1)),
    text = et_md_unescape(vapply(hits, function(m) m[[3]], character(1))),
    target = vapply(hits, function(m) m[[4]], character(1)),
    stringsAsFactors = FALSE
  )
}

# The headings of a Word document: level (from the "heading N" style) and text.
et_word_headings <- function(path) {
  s <- qa_docx_summary(path)
  s <- s[!is.na(s$style_name) & grepl("^heading [0-9]$", s$style_name), , drop = FALSE]
  data.frame(
    level = as.integer(sub("heading ", "", s$style_name, fixed = TRUE)),
    title = s$text, stringsAsFactors = FALSE
  )
}

# The XML parts of a .docx that carry what a reader sees: the body and every
# running header and footer, by part name.
et_docx_parts <- function(path) {
  dir <- tempfile("docx-parts-", tmpdir = qa_tempdir())
  utils::unzip(path, exdir = dir)
  files <- list.files(file.path(dir, "word"), pattern = "^(document|header[0-9]*|footer[0-9]*)[.]xml$")
  stats::setNames(lapply(files, function(f) readBin(file.path(dir, "word", f), "raw", 1e7)), files)
}

et_raw <- function(path) readBin(path, "raw", file.size(path))

# ---- export_column_value_table() input validation ---------------------------

test_that("OQ-EXPORT-001 | export_column_value_table on a bad first argument raises a package error | REQ-EXPORT-001", {
  dir <- qa_tempdir()
  out <- file.path(dir, "bad.docx")

  cond <- tryCatch(
    export_column_value_table(list(values = "x"), file = out, id = "values", quiet = TRUE),
    error = function(e) e
  )
  qa_check("a condition was raised for the malformed argument", inherits(cond, "condition"))

  # The same classed cli condition export_specs_table() raises for the
  # equivalent mistake (see OQ-EXPORT-017).
  qa_check("the condition is a classed cli (rlang) error", inherits(cond, "rlang_error"))
  qa_check(
    "and names the class it expects",
    grepl("DTAColumnSpecCollection", conditionMessage(cond), fixed = TRUE)
  )
  qa_check("no file was written for the failed call", !file.exists(out))
})

# ---- write_dta() content -----------------------------------------------------

test_that("OQ-EXPORT-002 | write_dta docx names the transfer title, version, supplier and receiver | REQ-EXPORT-002", {
  dir <- qa_tempdir()
  out <- file.path(dir, "transfer.docx")
  write_dta(et_dta(), file = out, quiet = TRUE)

  content <- qa_docx_summary(out)
  # docx_summary() lists paragraphs and table cells apart; doc_index is the
  # order in the document.
  content <- content[order(content$doc_index), ]
  cells <- content$text
  qa_check("a paragraph is the declared title", "Clinical Data Specification" %in% cells)

  # The version is a labelled cell of the cover and Document Information
  # tables, and is repeated in the running footer.
  qa_step("the Version label is followed by the declared version", "0.1", cells[match("Version", cells) + 1L])

  # The organisation under each party's own heading: the first "Organization"
  # cell after it, and the cell beside that one.
  organisation <- function(party) {
    heading <- which(content$style_name %in% "heading 2" & cells %in% party)
    labels <- which(content$content_type %in% "table cell" & cells %in% "Organization")
    cells[labels[labels > heading[1]][1] + 1L]
  }
  qa_step(
    "the Parties chapter gives each party its own organisation",
    list(Supplier = "Test Company 2", Receiver = "Test Company"),
    list(Supplier = organisation("Supplier"), Receiver = organisation("Receiver"))
  )
})

test_that("OQ-EXPORT-003 | write_dta docx names every dataset and its declared columns | REQ-EXPORT-002 REQ-EXPORT-003", {
  dir <- qa_tempdir()
  out <- file.path(dir, "transfer.docx")
  write_dta(et_dta(), file = out, quiet = TRUE)

  content <- qa_docx_summary(out)
  qa_step(
    "a heading names the dataset by its label, with its id kept beside it",
    "Clinical data table (clinical_data)",
    content$text[content$style_name %in% "heading 2" & grepl("clinical_data", content$text, fixed = TRUE)]
  )

  declared_columns <- c(
    "STUDYID", "VISIT", "AGE", "GENDER", "INCLUDE", "HEIGHT", "WEIGHT",
    "BMI", "STATUS", "CONSENT", "CONSENT_DATE", "AE_TERM", "SAE_TERM", "SUBJECT_ID"
  )
  qa_step(
    "the column table lists exactly the declared columns, in order",
    declared_columns, et_docx_table(out, "Variable Name")$col1[-1]
  )
})

test_that("OQ-EXPORT-004 | write_dta docx column specification table matches the declared columns | REQ-EXPORT-003", {
  dir <- qa_tempdir()
  out <- file.path(dir, "transfer.docx")
  write_dta(et_dta(), file = out, quiet = TRUE)

  tbl <- et_docx_table(out, "Variable Name")
  qa_check("the column specification table is found", !is.null(tbl))

  qa_step("the table has one header row plus one row per declared column", 15L, nrow(tbl))
  qa_step(
    "the header names the six documented facets",
    c("Variable Name", "Label", "Type", "Nullable", "Allowed Values / Pattern", "Description"),
    as.character(tbl[1, ])
  )

  studyid <- tbl[tbl$col1 == "STUDYID", ]
  qa_step(
    "the STUDYID row carries its declared label, type, nullability and permitted value",
    c("Study Identifier", "SAS Char (10)", "No", "1234-5678"),
    c(studyid$col2, studyid$col3, studyid$col4, studyid$col5)
  )

  visit <- tbl[tbl$col1 == "VISIT", ]
  qa_step("the VISIT row lists its declared codelist", "V01, V02, V03, EOT", visit$col5)
})

test_that("OQ-EXPORT-005 | write_dta docx validation rules table names every declared rule | REQ-EXPORT-004", {
  dir <- qa_tempdir()
  out <- file.path(dir, "transfer.docx")
  write_dta(et_dta(), file = out, quiet = TRUE)

  tbl <- et_docx_table(out, "Rule ID")
  qa_check("the rules table is found", !is.null(tbl))
  qa_step("it lists a header row plus the eight declared rules", 9L, nrow(tbl))

  declared_rules <- c(
    "rule_equal_example", "rule_unequal_example", "rule_range_example",
    "rule_dependency_example", "rule_unique_example", "check_col_condition_example",
    "group_condition_pass_example", "group_condition_fail_example"
  )
  qa_step("every declared rule id is named, in declaration order", declared_rules, tbl$col1[-1])
})

test_that("OQ-EXPORT-006 | include_signatures adds an approval section naming the flagged signatories | REQ-EXPORT-005", {
  dir <- qa_tempdir()
  out <- file.path(dir, "signed.docx")
  write_dta(et_dta(), file = out, quiet = TRUE, include_signatures = TRUE)

  text <- qa_docx_text(out)
  qa_step("the approval heading is present", TRUE, grepl("Approval & Signatures", text, fixed = TRUE))

  # These three contacts (two receiver, one supplier) are the only ones the
  # fixture flags with `signature: yes`; the rest are reviewer- or backup-only.
  for (name in c("Alice Smith", "Bob Johnson", "Emily Turner")) {
    qa_step(sprintf("signatory '%s' is named", name), TRUE, grepl(name, text, fixed = TRUE))
  }
  qa_step("the approval chapter is the first chapter", "Approval & Signatures", et_word_headings(out)$title[[1]])

  md <- file.path(dir, "signed.md")
  write_dta(et_dta(), file = md, format = "md", quiet = TRUE, include_signatures = TRUE)
  lines <- et_md_lines(md)
  heads <- et_md_headings(lines)
  chapters <- heads[nzchar(heads$number), , drop = FALSE]
  # REQ-EXPORT-005: the Markdown heading spells the "&" out.
  qa_step(
    "Markdown: the first chapter is 1 Approval and Signatures",
    c("1", "Approval and Signatures"), c(chapters$number[[1]], chapters$title[[1]])
  )
  sig <- et_md_table(lines, c("Organization", "Name", "Role", "Signature", "Date"))
  qa_step(
    "Markdown: the approval table names exactly the three flagged signatories",
    c("Alice Smith", "Bob Johnson", "Emily Turner"), sort(sig[, 2])
  )
})

test_that("OQ-EXPORT-007 | include_signatures = FALSE omits the approval section | REQ-EXPORT-005", {
  dir <- qa_tempdir()
  out <- file.path(dir, "unsigned.docx")
  write_dta(et_dta(), file = out, quiet = TRUE, include_signatures = FALSE)

  qa_step(
    "no approval heading is present",
    FALSE, grepl("Approval & Signatures", qa_docx_text(out), fixed = TRUE)
  )

  md <- file.path(dir, "unsigned.md")
  write_dta(et_dta(), file = md, format = "md", quiet = TRUE, include_signatures = FALSE)
  lines <- et_md_lines(md)
  qa_step("Markdown: no approval text is present", FALSE, any(grepl("Approval", lines, fixed = TRUE)))
  qa_step("Markdown: chapter 1 is then Document Information", "1 Document Information", {
    heads <- et_md_headings(lines)
    paste(heads$number[nzchar(heads$number)][[1]], heads$title[nzchar(heads$number)][[1]])
  })
})

test_that("OQ-EXPORT-008 | include_yaml embeds the given specification text | REQ-EXPORT-006", {
  dir <- qa_tempdir()
  out <- file.path(dir, "with_yaml.docx")
  marker <- "metadata:\n  title: marker-for-embed-test\n"
  write_dta(et_dta(), file = out, quiet = TRUE, include_yaml = TRUE, yaml_text = marker)

  text <- qa_docx_text(out)
  qa_step(
    "the embedded-specification heading is present",
    TRUE, grepl("Embedded Specification (YAML)", text, fixed = TRUE)
  )
  # Indentation is written as non-breaking spaces, which Word does not collapse.
  lines <- gsub("\u00a0", " ", qa_docx_summary(out)$text, fixed = TRUE)
  qa_step(
    "every line of the given text is embedded as written",
    c(TRUE, TRUE), c("metadata:", "  title: marker-for-embed-test") %in% lines
  )
})

test_that("OQ-EXPORT-009 | include_yaml with no yaml_text warns and embeds nothing | REQ-EXPORT-006", {
  dir <- qa_tempdir()
  out <- file.path(dir, "no_yaml.docx")

  warned <- FALSE
  withCallingHandlers(
    write_dta(et_dta(), file = out, quiet = TRUE, include_yaml = TRUE, yaml_text = NULL),
    warning = function(w) {
      warned <<- TRUE
      invokeRestart("muffleWarning")
    }
  )
  qa_check("a warning was raised", warned)
  qa_step(
    "no embedded-specification heading was added",
    FALSE, grepl("Embedded Specification", qa_docx_text(out), fixed = TRUE)
  )

  empty <- file.path(dir, "empty_yaml.docx")
  warnings <- character(0)
  withCallingHandlers(
    write_dta(et_dta(), file = empty, quiet = TRUE, include_yaml = TRUE, yaml_text = ""),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  qa_check("an empty text warns too", any(grepl("yaml_text", warnings, fixed = TRUE)))
  qa_step(
    "and embeds no section either",
    FALSE, grepl("Embedded Specification", qa_docx_text(empty), fixed = TRUE)
  )
})

test_that("OQ-EXPORT-010 | format = \"md\" writes a numbered GFM file with the Word chapters, a linked contents list and the same facts | REQ-EXPORT-007", {
  dir <- qa_tempdir()
  out <- file.path(dir, "transfer.md")
  write_dta(et_dta(), file = out, format = "md", quiet = TRUE)
  docx <- file.path(dir, "transfer.docx")
  write_dta(et_dta(), file = docx, quiet = TRUE)

  # Encoding and line endings, on the bytes.
  bytes <- et_raw(out)
  n <- length(bytes)
  qa_check("the file is valid UTF-8", validUTF8(rawToChar(bytes)))
  qa_step("no carriage return anywhere (LF line endings)", 0L, sum(bytes == as.raw(13L)))
  qa_check(
    "the file ends with exactly one line ending",
    n >= 2L && bytes[[n]] == as.raw(10L) && bytes[[n - 1L]] != as.raw(10L)
  )

  lines <- et_md_lines(out)
  heads <- et_md_headings(lines)
  qa_step("the document name is the only level-1 heading", "Data Transfer Agreement", heads$title[heads$level == 1L])

  # The chapters the fixture gives content to, in the order and at the
  # levels REQ-EXPORT-007 lists: it has signatories (include_signatures
  # defaults to TRUE), a document header (so the Markdown Document
  # Information chapter keeps a row), a supplier and a receiver,
  # transmission details and one dataset, and no version history, study,
  # error handling, correction list or agreement clause.
  titles <- c(
    "Approval & Signatures", "Document Information", "Parties", "Supplier", "Receiver",
    "Process Information", "Transmission Details", "Datasets",
    "Clinical data table (clinical_data)", "Files", "Column Specifications", "Validation Rules"
  )
  md_titles <- replace(titles, 1L, "Approval and Signatures")
  levels <- c(1L, 1L, 1L, 2L, 2L, 1L, 2L, 1L, 2L, 3L, 3L, 3L)
  expected <- data.frame(
    level = levels + 1L,
    number = c("1", "2", "3", "3.1", "3.2", "4", "4.1", "5", "5.1", "5.1.1", "5.1.2", "5.1.3"),
    title = md_titles,
    stringsAsFactors = FALSE
  )
  chapters <- heads[nzchar(heads$number), , drop = FALSE]
  rownames(chapters) <- NULL
  qa_step("the numbered chapters, their numbers and levels", expected, chapters)
  qa_step(
    "and the Word document has the same chapters, in the same order, one level higher",
    data.frame(level = levels, title = titles, stringsAsFactors = FALSE),
    et_word_headings(docx)
  )

  # The contents list: chapters of the first two levels, each linked to the
  # anchor GitHub derives from the heading text (lower case, punctuation other
  # than "-" and "_" removed, each space a "-").
  toc <- et_md_toc(lines)
  qa_check("a Contents list comes before the first chapter", match("## Contents", lines) < match("## 1 Approval and Signatures", lines))
  qa_step(
    "the Contents list links the chapters of the first two levels",
    c(
      "1 Approval and Signatures", "2 Document Information", "3 Parties", "3.1 Supplier", "3.2 Receiver",
      "4 Process Information", "4.1 Transmission Details", "5 Datasets",
      "5.1 Clinical data table (clinical_data)"
    ),
    toc$text
  )
  qa_step("each at its own depth", c(1L, 1L, 1L, 2L, 2L, 1L, 2L, 1L, 2L), toc$depth)
  qa_step(
    "to the anchor GitHub computes for the heading",
    c(
      "1-approval-and-signatures", "2-document-information", "3-parties", "31-supplier", "32-receiver",
      "4-process-information", "41-transmission-details", "5-datasets", "51-clinical-data-table-clinical_data"
    ),
    toc$target
  )

  # Facts, each from inst/extdata/clinical_dta.yaml.
  qa_check("the transfer's title follows the document name in bold", "**Clinical Data Specification**" %in% lines)
  pairs <- et_md_pairs(lines)
  # The head shows version and date; Document Information keeps only what
  # the head does not show (REQ-EXPORT-007): here, the document header.
  chapter_2 <- lines[seq(match("## 2 Document Information", lines), match("## 3 Parties", lines) - 1L)]
  qa_step(
    "Document Information holds the document header and nothing the head shows",
    list(c("Item", "Details"), c("Document header", "Company")),
    et_md_tables(chapter_2)[[1]]
  )
  qa_step("and holds that one table only", 1L, length(et_md_tables(chapter_2)))
  for (pair in c("Version = 0.1", "Date = 2024-06-19", "Organization = Test Company 2", "Organization = Test Company")) {
    qa_check(paste0("the fact '", pair, "' is in a fact table"), pair %in% pairs)
  }

  # GFM pads a short row and truncates a long one, so every row has to carry
  # exactly the cells its header names, an empty one included.
  qa_step(
    "every table row has as many cells as its header",
    character(0),
    unlist(lapply(et_md_tables(lines), function(t) {
      vapply(t[lengths(t) != length(t[[1]])], function(r) paste(r, collapse = " / "), character(1))
    }))
  )

  contacts <- rbind(
    et_md_table(lines, c("Name", "Role", "Department", "Contact", "Responsibilities"))
  )
  all_contacts <- do.call(rbind, lapply(
    Filter(function(t) identical(t[[1]], c("Name", "Role", "Department", "Contact", "Responsibilities")), et_md_tables(lines)),
    function(t) do.call(rbind, t[-1])
  ))
  qa_step(
    "both contact tables together list all six contacts",
    sort(c("Alice Smith", "Bob Johnson", "Carol Lee", "David Kim", "Emily Turner", "Michael Brown")),
    sort(all_contacts[, 1])
  )
  # The specification gives Michael Brown no signature, reviewer or backup
  # flag, so that cell is empty.
  qa_step(
    "a contact without a responsibility has an empty cell, not another column's value",
    "", unname(all_contacts[all_contacts[, 1] == "Michael Brown", 5])
  )
  emily <- all_contacts[all_contacts[, 1] == "Emily Turner", ]
  qa_step(
    "a contact row carries role, department, e-mail address and phone number",
    c("Senior Data Manager", "Data Management", "emily.turner@testcompany2.com\n321-654-0987"),
    unname(emily[2:4])
  )
  qa_check("the supplier's contact table is the first one", identical(contacts[1, 1], "Emily Turner"))

  # The transmission details under the labels the Word document gives them;
  # the same pairs are checked in the Word document's cells.
  transmission <- c(
    "Transfer method" = "secure S3 bucket", "Frequency" = "one-time", "Notification" = "email",
    "Test upload" = "No", "Blinded transfer" = "No",
    "First transfer" = "2025-11-25", "Last transfer" = "2026-01-15"
  )
  cells <- qa_docx_summary(docx)
  cells <- cells$text[cells$content_type %in% "table cell"]
  for (label in names(transmission)) {
    qa_check(
      paste0("Markdown states '", label, "' as ", transmission[[label]]),
      paste(label, "=", transmission[[label]]) %in% pairs
    )
    qa_step(paste0("and so does the Word document"), transmission[[label]], cells[match(label, cells) + 1L])
  }

  # The fixture's file has no description, so the file table has no
  # Description column (REQ-EXPORT-007: a column no row fills is left out).
  files <- et_md_table(lines, c("File Name / Pattern", "Match Type", "Format", "Expected Count"))
  qa_step("the declared file pattern is listed", "clinical_data.*.csv$", files[1, 1])
  qa_check(
    "no table has a Description column that no row fills",
    !any(vapply(et_md_tables(lines), function(t) {
      col <- match("Description", t[[1]])
      !is.na(col) && length(t) > 1L && all(vapply(t[-1], function(r) !nzchar(r[[col]]), logical(1)))
    }, logical(1)))
  )

  cols <- et_md_table(lines, c("Variable Name", "Label", "Type", "Nullable", "Allowed Values / Pattern", "Description"))
  qa_step("the column table has one row per declared column", 14L, nrow(cols))
  qa_step(
    "the STUDYID row carries label, type, nullability, permitted value and description",
    c("STUDYID", "Study Identifier", "SAS Char (10)", "No", "1234-5678", "Unique study ID"),
    unname(cols[cols[, 1] == "STUDYID", ])
  )
  qa_step("the VISIT row lists its codelist", "V01, V02, V03, EOT", unname(cols[cols[, 1] == "VISIT", 5]))

  # A codelist far longer than a table cell comfortably holds is still listed
  # in full.
  codes <- sprintf("CODE%02d", 1:40)
  long <- DTA(
    datasets = list(DTADataSetTabular(
      id = "long_list",
      specs = DTAColumnSpecCollection(columns = list(
        CODE = DTAColumnSpec(id = "CODE", type = "SAS Char", length = 6, nullable = FALSE, values = codes)
      ))
    )),
    metadata = DTAMetaData(title = "Long list", version = "1.0")
  )
  long_md <- file.path(dir, "long.md")
  write_dta(long, file = long_md, format = "md", quiet = TRUE)
  # The column declares neither label nor description: those two columns of
  # the table are left out.
  long_cols <- et_md_table(et_md_lines(long_md), c("Variable Name", "Type", "Nullable", "Allowed Values / Pattern"))
  qa_step("the column table keeps the four filled columns", 4L, ncol(long_cols))
  qa_step("all 40 permitted values are listed, none cut off", paste(codes, collapse = ", "), unname(long_cols[1, 4]))
  # Dataset facts beneath the heading: the id is in the heading, the type is
  # the only fact left, so it is a sentence (REQ-EXPORT-007).
  qa_check("the dataset's only remaining fact is the sentence 'Type: Tabular.'", "Type: Tabular." %in% lines)
  qa_check("and no fact row repeats the dataset id", !any(grepl("^ID = ", pairs)))
  qa_check("the long-list dataset reads the same", "Type: Tabular." %in% et_md_lines(long_md))
})

test_that("OQ-EXPORT-011 | format = \"pdf\" produces a genuine PDF when a backend is available | REQ-EXPORT-008", {
  backend <- dta_pdf_backend()
  if (is.null(backend)) {
    testthat::skip("no PDF conversion backend available (dta_pdf_backend() is NULL)")
  }

  dir <- qa_tempdir()
  out <- file.path(dir, "transfer.pdf")
  write_dta(et_minimal_dta(), file = out, format = "pdf", quiet = TRUE)
  qa_check("the file was written", file.exists(out))

  con <- file(out, open = "rb")
  on.exit(close(con), add = TRUE)
  qa_step(
    "the file begins with the PDF signature",
    charToRaw("%PDF"), readBin(con, what = "raw", n = 4L)
  )
})

test_that("OQ-EXPORT-012 | write_dta refuses to overwrite an existing file and leaves it untouched, and every document writer refuses the extension of another format, or a Word document without its own | REQ-EXPORT-009", {
  dir <- qa_tempdir()
  out <- file.path(dir, "existing.docx")
  writeLines("not a real document, just a marker of the original content", out)
  original <- readLines(out)

  cond <- tryCatch(write_dta(et_dta(), file = out, quiet = TRUE), error = function(e) e)
  qa_check("a condition was raised", inherits(cond, "condition"))
  qa_step("the original file content is unchanged", original, readLines(out))

  write_dta(et_dta(), file = out, overwrite = TRUE, quiet = TRUE)
  qa_check(
    "overwrite = TRUE replaces it with the agreement",
    "Clinical Data Specification" %in% officer::docx_summary(officer::read_docx(out))$text
  )

  # REQ-EXPORT-009, last sentence: the extension of another format, and a Word
  # document without the extension docx.
  empty <- qa_tempdir()
  ds <- et_dta()[["clinical_data"]]
  template <- et_write_template("{DTA_TITLE}", dir)
  attempts <- list(
    "write_dta() md into .docx" = function() write_dta(et_dta(), file.path(empty, "a.docx"), format = "md", quiet = TRUE),
    "write_dta() docx into .PDF" = function() write_dta(et_dta(), file.path(empty, "a.PDF"), format = "docx", quiet = TRUE),
    "write_dataset_metadata() pdf into .md" = function() write_dataset_metadata(ds, file.path(empty, "a.md"), format = "pdf", quiet = TRUE),
    "export_with_template() into .md" = function() export_with_template(et_dta(), template, file.path(empty, "a.md"), quiet = TRUE),
    "write_dta() docx without an extension" = function() write_dta(et_dta(), file.path(empty, "a"), format = "docx", quiet = TRUE),
    "write_dataset_metadata() docx into .2" = function() write_dataset_metadata(ds, file.path(empty, "v1.2"), format = "docx", quiet = TRUE),
    "export_with_template() without an extension" = function() export_with_template(et_dta(), template, file.path(empty, "a"), quiet = TRUE)
  )
  for (nm in names(attempts)) {
    err <- tryCatch(attempts[[nm]](), error = function(e) e)
    qa_check(paste(nm, "is refused with class dta_export_extension_mismatch"), inherits(err, "dta_export_extension_mismatch"))
  }
  qa_step("and nothing was written", character(0), list.files(empty))
})

test_that("OQ-EXPORT-013 | write_dataset_metadata refuses to overwrite an existing file and leaves it untouched | REQ-EXPORT-009", {
  dir <- qa_tempdir()
  out <- file.path(dir, "existing.docx")
  writeLines("not a real document, just a marker of the original content", out)
  original <- readLines(out)

  ds <- et_dta()[["clinical_data"]]
  cond <- tryCatch(write_dataset_metadata(ds, file = out, quiet = TRUE), error = function(e) e)
  qa_check("a condition was raised", inherits(cond, "condition"))
  qa_step("the original file content is unchanged", original, readLines(out))

  write_dataset_metadata(ds, file = out, overwrite = TRUE, quiet = TRUE)
  qa_check(
    "overwrite = TRUE replaces it with the dataset specification",
    "Dataset Specification: Clinical data table (clinical_data)" %in%
      officer::docx_summary(officer::read_docx(out))$text
  )
})

# ---- write_dataset_metadata() / write_file_specification() ------------------

test_that("OQ-EXPORT-014 | write_dataset_metadata names the dataset, its files and its columns | REQ-EXPORT-010", {
  ds <- et_dta()[["clinical_data"]]
  dir <- qa_tempdir()
  out <- file.path(dir, "dataset.docx")
  write_dataset_metadata(ds, file = out, quiet = TRUE)

  # Expected values from inst/extdata/clinical_dta.yaml: id clinical_data,
  # name "Clinical data table", type tabular, the folded description below.
  description <- paste(
    "Subject-level clinical observations for the study, one row per subject and",
    "visit, exported from the EDC system as CSV. The transfer is checked",
    "against the column specification and validation rules below."
  )
  chapters <- c("Description", "Files", "Column Specifications", "Validation Rules")

  paras <- qa_docx_summary(out)$text
  qa_check(
    "the title names the dataset by its label with its id beside it",
    "Dataset Specification: Clinical data table (clinical_data)" %in% paras
  )
  # The title block's fact table has no header row: its first row is the
  # Dataset ID row.
  facts <- qa_docx_tables(out)[[1]]
  qa_step(
    "the fact table lists Dataset ID, Name and Type, in that order",
    c("Dataset ID", "Name", "Type"), facts$col1
  )
  qa_step(
    "with the id, the name and the type as the fixture declares them",
    c("clinical_data", "Clinical data table", "Tabular"), facts$col2
  )
  heads <- et_word_headings(out)
  qa_step("the chapters, in order (no signatories, so no approval chapter)", chapters, heads$title)
  qa_step("all of them top-level chapters", rep(1L, 4), heads$level)
  qa_check("the Description chapter gives the description in full", description %in% paras)
  file_tab <- et_docx_table(out, "File Name / Pattern")
  qa_step("the declared file pattern is listed", "clinical_data.*.csv$", file_tab$col1[[2]])
  col_tab <- et_docx_table(out, "Variable Name")
  qa_step("the column table has one row per declared column", 15L, nrow(col_tab))

  md <- file.path(dir, "dataset.md")
  write_dataset_metadata(ds, file = md, format = "md", quiet = TRUE)
  lines <- et_md_lines(md)
  qa_check(
    "Markdown: the title names the dataset by its label with its id beside it",
    "**Dataset Specification: Clinical data table (clinical\\_data)**" %in% lines
  )
  # REQ-EXPORT-010: the title names id and name, so the Markdown head leaves
  # them out; the type is then the only fact (the fixture records no
  # template), stated as a sentence. The head is everything before the
  # contents list.
  head_block <- lines[seq_len(match("## Contents", lines) - 1L)]
  qa_step(
    "Markdown: the head is the document name, the title and the type sentence",
    c(
      "# Data Transfer Agreement", "**Dataset Specification: Clinical data table (clinical\\_data)**",
      "Type: Tabular."
    ),
    head_block[nzchar(head_block)]
  )
  qa_step("Markdown: the head holds no fact table", 0L, length(et_md_tables(head_block)))

  # With a recorded template there is more than the type to state: a fact
  # table, still without Dataset ID and Name.
  tpl_ds <- DTADataSetTabular(
    id = "tpl_set", name = "Template set", template_source = "Example source", template_version = "2.0",
    specs = DTAColumnSpecCollection(columns = list(
      ID = DTAColumnSpec(id = "ID", type = "SAS Char", length = 4, nullable = FALSE)
    ))
  )
  tpl_md <- file.path(dir, "tpl.md")
  write_dataset_metadata(tpl_ds, file = tpl_md, format = "md", quiet = TRUE)
  tpl_lines <- et_md_lines(tpl_md)
  tpl_head <- tpl_lines[seq_len(match("## Contents", tpl_lines) - 1L)]
  tpl_tab <- et_md_tables(tpl_head)
  qa_step("Markdown with a template: the head holds one fact table", 1L, length(tpl_tab))
  tpl_docx <- file.path(dir, "tpl.docx")
  write_dataset_metadata(tpl_ds, file = tpl_docx, quiet = TRUE)
  word_facts <- qa_docx_tables(tpl_docx)[[1]]
  word_rows <- Map(c, word_facts$col1, word_facts$col2)
  word_rows <- unname(Filter(function(r) !r[[1]] %in% c("Dataset ID", "Name"), word_rows))
  qa_step(
    "and its rows are the Word fact table's rows without Dataset ID and Name",
    word_rows, if (length(tpl_tab) > 0) tpl_tab[[1]][-1] else NULL
  )
  qa_check(
    "which state the type, the template source and its version",
    all(c("Tabular", "Example source", "2.0") %in% vapply(word_rows, `[[`, "", 2L))
  )
  md_heads <- et_md_headings(lines)
  md_heads <- md_heads[nzchar(md_heads$number), , drop = FALSE]
  qa_step("Markdown: the same chapters, numbered 1 to 4", paste(1:4, chapters), paste(md_heads$number, md_heads$title))
  qa_check("Markdown: the Description chapter gives the description in full", description %in% lines)
  # No file has a description: the Description column is left out.
  md_files <- et_md_table(lines, c("File Name / Pattern", "Match Type", "Format", "Expected Count"))
  qa_step("Markdown: the declared file pattern is listed", "clinical_data.*.csv$", md_files[1, 1])
  md_cols <- et_md_table(lines, c("Variable Name", "Label", "Type", "Nullable", "Allowed Values / Pattern", "Description"))
  qa_step("Markdown: the column table has one row per declared column", 14L, nrow(md_cols))
})

test_that("OQ-EXPORT-015 | write_file_specification is the write_dataset_metadata alias | REQ-EXPORT-010 REQ-EXPORT-040", {
  ds <- et_dta()[["clinical_data"]]
  dir <- qa_tempdir()
  out_a <- file.path(dir, "a.docx")
  out_b <- file.path(dir, "b.docx")
  write_dataset_metadata(ds, file = out_a, quiet = TRUE)
  write_file_specification(ds, file = out_b, quiet = TRUE)

  # The parts a reader sees, not the archive's bytes: a DOCX is a zip archive
  # whose entries carry the time they were packed, so two calls made a second
  # apart differ in bytes while saying exactly the same thing. The document
  # itself carries no time (REQ-EXPORT-040), so the parts must be identical.
  parts_a <- et_docx_parts(out_a)
  parts_b <- et_docx_parts(out_b)
  qa_check("the document has a body, a running header and a running footer", all(c("document.xml") %in% names(parts_a)) &&
    any(startsWith(names(parts_a), "header")) && any(startsWith(names(parts_a), "footer")))
  qa_step("the alias writes the same parts", names(parts_a), names(parts_b))
  qa_check(
    "and every body, header and footer part is identical",
    identical(parts_a, parts_b)
  )

  md_a <- file.path(dir, "a.md")
  md_b <- file.path(dir, "b.md")
  write_dataset_metadata(ds, file = md_a, format = "md", quiet = TRUE)
  write_file_specification(ds, file = md_b, format = "md", quiet = TRUE)
  qa_check("the Markdown documents are byte-identical", identical(et_raw(md_a), et_raw(md_b)))
})

# ---- export_specs_table() ---------------------------------------------------

test_that("OQ-EXPORT-016 | export_specs_table writes one row per column in declaration order | REQ-EXPORT-011", {
  dir <- qa_tempdir()
  out <- file.path(dir, "specs.docx")
  export_specs_table(et_two_cols(), file = out, quiet = TRUE)

  tbl <- et_docx_table(out, "Variable Name")
  qa_check("the table is found", !is.null(tbl))
  qa_step(
    "the header names the seven default facets",
    c("Variable Name", "Variable Label", "Type", "Length", "Format", "Nullable", "Description"),
    as.character(tbl[1, ])
  )
  qa_step("the columns appear in declaration order", c("STUDYID", "AGE"), tbl$col1[-1])

  studyid <- tbl[tbl$col1 == "STUDYID", ]
  qa_step(
    "the STUDYID row carries its declared label, type, length, nullability and description",
    c("Study Identifier", "SAS Char", "10", "No", "Unique study ID"),
    c(studyid$col2, studyid$col3, studyid$col4, studyid$col6, studyid$col7)
  )
})

test_that("OQ-EXPORT-017 | export_specs_table rejects a non-collection argument and an empty collection | REQ-EXPORT-012", {
  dir <- qa_tempdir()

  cond1 <- tryCatch(
    export_specs_table(list(a = 1), file = file.path(dir, "bad.docx"), quiet = TRUE),
    error = function(e) e
  )
  qa_check("a bad first argument raises a cli condition", inherits(cond1, "rlang_error"))
  qa_check(
    "naming the class it requires",
    grepl("DTAColumnSpecCollection", conditionMessage(cond1), fixed = TRUE)
  )

  empty <- DTAColumnSpecCollection(columns = list())
  out_empty <- file.path(dir, "empty.docx")
  cond2 <- tryCatch(export_specs_table(empty, file = out_empty, quiet = TRUE), error = function(e) e)
  qa_check("an empty collection raises a cli condition", inherits(cond2, "rlang_error"))
  qa_check("saying there is no column", grepl("no columns", conditionMessage(cond2), fixed = TRUE))
  qa_check("no file was written for the empty collection", !file.exists(out_empty))
})

# ---- export_column_value_table() content ------------------------------------

test_that("OQ-EXPORT-018 | export_column_value_table lists every permitted value of the named column | REQ-EXPORT-013", {
  coll <- DTAColumnSpecCollection(columns = list(
    STUDYID = DTAColumnSpec(id = "STUDYID", type = "SAS Char", nullable = FALSE, values = c("1234-5678"))
  ))
  dir <- qa_tempdir()
  out <- file.path(dir, "values.docx")
  export_column_value_table(coll, file = out, id = "STUDYID", quiet = TRUE)

  tbl <- et_docx_table(out, "STUDYID")
  qa_check("the value table is found", !is.null(tbl))
  qa_step("the column header names the id, followed by its one permitted value", c("STUDYID", "1234-5678"), tbl$col1)
})

test_that("OQ-EXPORT-019 | export_column_value_table aborts for an unknown column or one without values | REQ-EXPORT-013", {
  coll <- DTAColumnSpecCollection(columns = list(
    AGE = DTAColumnSpec(id = "AGE", type = "SAS Num", nullable = TRUE)
  ))
  dir <- qa_tempdir()

  cond1 <- tryCatch(
    export_column_value_table(coll, file = file.path(dir, "a.docx"), id = "NOPE", quiet = TRUE),
    error = function(e) e
  )
  qa_check("an unknown column id raises a cli condition", inherits(cond1, "rlang_error"))
  qa_check("naming the column asked for", grepl("NOPE", conditionMessage(cond1), fixed = TRUE))

  cond2 <- tryCatch(
    export_column_value_table(coll, file = file.path(dir, "b.docx"), id = "AGE", quiet = TRUE),
    error = function(e) e
  )
  qa_check("a column with no permitted values raises a cli condition", inherits(cond2, "rlang_error"))
  qa_check("naming that column", grepl("AGE", conditionMessage(cond2), fixed = TRUE))
})

# ---- export_with_template() -------------------------------------------------

test_that("OQ-EXPORT-020 | export_with_template fills every placeholder present in the template | REQ-EXPORT-014", {
  dir <- qa_tempdir()
  template <- et_write_template(
    c("Title: {DTA_TITLE}", "Version: {DTA_VERSION}", "Supplier: {SUPPLIER_NAME}", "Receiver: {RECEIVER_NAME}"),
    dir
  )
  out <- file.path(dir, "filled.docx")
  export_with_template(et_dta(), template, out, quiet = TRUE)

  qa_step(
    "every placeholder is replaced with its extracted value",
    c(
      "Title: Clinical Data Specification", "Version: 0.1",
      "Supplier: Test Company 2", "Receiver: Test Company"
    ),
    strsplit(qa_docx_text(out), "\n", fixed = TRUE)[[1]]
  )

  # No date of its own, and the entry of the current version is not the last.
  undated <- et_with_meta(
    date = NULL, version = "2.0",
    version_history = list(
      list(version = "2.0", date = as.Date("2026-11-05"), changes = "Second"),
      list(version = "1.0", date = as.Date("2026-01-03"), changes = "First")
    )
  )
  dated <- file.path(dir, "dated.docx")
  export_with_template(undated, et_write_template("Date: {DTA_DATE}", dir), dated, quiet = TRUE)
  qa_step("{DTA_DATE} falls back to the history date of the current version", "Date: 2026-11-05", qa_docx_text(dated))
})

test_that("OQ-EXPORT-021 | export_with_template leaves an unmatched placeholder and warns about it | REQ-EXPORT-014", {
  dir <- qa_tempdir()
  template <- et_write_template(c("Known: {DTA_TITLE}", "Unknown: {NOT_A_REAL_PLACEHOLDER}"), dir)
  out <- file.path(dir, "partial.docx")

  warnings_seen <- character(0)
  withCallingHandlers(
    export_with_template(et_dta(), template, out, quiet = TRUE),
    warning = function(w) {
      warnings_seen <<- c(warnings_seen, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  qa_check(
    "a warning naming the unresolved placeholder was raised",
    any(grepl("NOT_A_REAL_PLACEHOLDER", warnings_seen, fixed = TRUE))
  )
  qa_step(
    "the known placeholder is replaced and the unknown one is left as written",
    c("Known: Clinical Data Specification", "Unknown: {NOT_A_REAL_PLACEHOLDER}"),
    strsplit(qa_docx_text(out), "\n", fixed = TRUE)[[1]]
  )
})

test_that("OQ-EXPORT-022 | export_with_template variables override the automatically extracted values | REQ-EXPORT-015", {
  dir <- qa_tempdir()
  template <- et_write_template(c("Title: {DTA_TITLE}"), dir)
  out <- file.path(dir, "overridden.docx")
  export_with_template(et_dta(), template, out, variables = list(DTA_TITLE = "OVERRIDDEN TITLE"), quiet = TRUE)

  qa_step("the caller-supplied value wins over the extracted one", "Title: OVERRIDDEN TITLE", qa_docx_text(out))
})

test_that("OQ-EXPORT-023 | write_dta(template =) routes through export_with_template | REQ-EXPORT-016", {
  dir <- qa_tempdir()
  template <- et_write_template(c("Title: {DTA_TITLE}"), dir)
  out <- file.path(dir, "via_write_dta.docx")
  write_dta(et_dta(), file = out, template = template, quiet = TRUE)

  qa_step(
    "the templated document is written at the requested path",
    "Title: Clinical Data Specification", qa_docx_text(out)
  )
})

test_that("OQ-EXPORT-024 | export_with_template falls back to the standard layout when processing fails | REQ-EXPORT-017", {
  dir <- qa_tempdir()
  bad_template <- file.path(dir, "not_really_a_docx.docx")
  writeLines("this file has a .docx extension but is not a zip archive", bad_template)
  out <- file.path(dir, "fallback.docx")

  # The warning is signalled whatever quiet says (REQ-EXPORT-017).
  # Every warning is collected, so that a later one cannot hide the class.
  classes_by_quiet <- list(`FALSE` = character(0), `TRUE` = character(0))
  for (quiet in c(FALSE, TRUE)) {
    withCallingHandlers(
      export_with_template(et_dta(), bad_template, out, quiet = quiet, overwrite = TRUE),
      warning = function(w) {
        classes_by_quiet[[as.character(quiet)]] <<- c(classes_by_quiet[[as.character(quiet)]], class(w))
        invokeRestart("muffleWarning")
      }
    )
  }
  qa_check(
    "a warning of class dta_template_fallback was raised for the unreadable template",
    "dta_template_fallback" %in% classes_by_quiet[["FALSE"]]
  )
  qa_check("and also when quiet = TRUE", "dta_template_fallback" %in% classes_by_quiet[["TRUE"]])
  standard <- file.path(dir, "standard.docx")
  write_dta(et_dta(), file = standard, quiet = TRUE)
  headings <- function(path) {
    content <- qa_docx_summary(path)
    content$text[grepl("^heading", content$style_name)]
  }
  qa_check("the standard layout has chapters to compare", "Parties" %in% headings(standard))
  qa_step(
    "the output falls back to the standard write_dta layout",
    headings(standard), headings(out)
  )

  cond <- tryCatch(
    export_with_template(et_dta(), bad_template, file.path(dir, "no_fallback.docx"), quiet = TRUE, fallback = FALSE),
    error = function(e) e
  )
  qa_check("fallback = FALSE raises the failure instead of substituting the layout", inherits(cond, "rlang_error"))
})

# ---- columns_specs_from_word() -----------------------------------------------

test_that("OQ-EXPORT-025 | columns_specs_from_word reconstructs id, type, length and nullable from a well-formed table | REQ-EXPORT-018", {
  dir <- qa_tempdir()

  # Built directly with officer/flextable, so the table is exactly the one
  # this reader documents; the round trip through export_specs_table() is
  # OQ-EXPORT-026.
  fixture <- data.frame(
    id = c("STUDYID", "AGE"),
    label = c("Study Identifier", "Age"),
    type = c("SAS Char", "SAS Num"),
    length = c("10", ""),
    format = c("SAS $10.", "SAS 8."),
    nullable = c("No", "Yes"),
    description = c("Unique study ID", "Age in years"),
    stringsAsFactors = FALSE, check.names = FALSE
  )
  path <- file.path(dir, "specs_table.docx")
  doc <- flextable::body_add_flextable(officer::read_docx(), flextable::flextable(fixture))
  print(doc, target = path)

  back <- columns_specs_from_word(
    path,
    colnames = c("id", "label", "type", "length", "format", "nullable", "description")
  )
  qa_step("the same column identifiers come back, in order", c("STUDYID", "AGE"), names(back@columns))
  qa_step(
    "STUDYID keeps its declared type, length and nullability",
    c(type = "Char", length = "10", nullable = "FALSE"),
    c(
      type = back@columns$STUDYID@structure@type,
      length = as.character(back@columns$STUDYID@structure@length),
      nullable = as.character(back@columns$STUDYID@nullable)
    )
  )
  qa_step(
    "AGE keeps its declared type and nullability",
    c(type = "Num", nullable = "TRUE"),
    c(type = back@columns$AGE@structure@type, nullable = as.character(back@columns$AGE@nullable))
  )

  # Values and a pattern travel in the Description cell, one tag per line. A
  # pattern containing the letter n is the case the original regex cut short:
  # its character class `[^\\n]` excluded "n", not the line break.
  tagged <- fixture
  tagged$description <- c(
    "Unique study ID\n#@values: \"S-01\"; \"S-02\"",
    "Age in years\n#@pattern: ^(Screening|Baseline)$\nnot part of the pattern"
  )
  tagged_path <- file.path(dir, "specs_table_tagged.docx")
  print(
    flextable::body_add_flextable(officer::read_docx(), flextable::flextable(tagged)),
    target = tagged_path
  )
  tagged_back <- columns_specs_from_word(tagged_path)
  qa_step(
    "#@values is split on the separator and unquoted",
    c("S-01", "S-02"), unlist(tagged_back@columns$STUDYID@values, use.names = FALSE)
  )
  qa_step(
    "#@pattern is read whole, up to the end of its own line",
    "^(Screening|Baseline)$", tagged_back@columns$AGE@pattern
  )
  qa_step(
    "the tag lines are removed from the description",
    c("Unique study ID", "Age in years\nnot part of the pattern"),
    c(tagged_back@columns$STUDYID@description, tagged_back@columns$AGE@description)
  )

  # REQ-EXPORT-018, last sentence: an id cell is read as typed. The two spaces
  # of "Subject  ID" are two spaces; the padding around the third id is
  # dropped; a line break inside the fourth is deleted, not read as a space.
  # A tab cannot be typed into a Word cell as text, so the fifth id is written
  # as a placeholder and the placeholder's text node is then given a tab.
  typed <- fixture[rep(1L, 5L), ]
  typed$id <- c("STUDY ID", "Subject  ID", "  Visit Date (UTC) ", "SUB\nJID", "CON@TAB@SENT")
  typed_doc <- flextable::body_add_flextable(officer::read_docx(), flextable::flextable(typed))
  text_nodes <- xml2::xml_find_all(typed_doc$doc_obj$get(), "//*[local-name()='t']")
  tab_node <- text_nodes[xml2::xml_text(text_nodes) == "CON@TAB@SENT"]
  qa_step("the fixture holds the tab placeholder exactly once", 1L, length(tab_node))
  xml2::xml_text(tab_node[[1L]]) <- "CON\tSENT"
  typed_path <- file.path(dir, "specs_table_typed_ids.docx")
  print(typed_doc, target = typed_path)
  typed_back <- columns_specs_from_word(
    typed_path,
    colnames = c("id", "label", "type", "length", "format", "nullable", "description")
  )
  qa_step(
    "each id is read as typed: spaces kept, padding dropped, a line break or tab deleted",
    c("STUDY ID", "Subject  ID", "Visit Date (UTC)", "SUBJID", "CONSENT"),
    names(typed_back@columns)
  )
  qa_step(
    "and each column carries that id",
    c("STUDY ID", "Subject  ID", "Visit Date (UTC)", "SUBJID", "CONSENT"),
    vapply(typed_back@columns, function(column) column@id, character(1), USE.NAMES = FALSE)
  )
})

test_that("OQ-EXPORT-026 | columns_specs_from_word reads back the table export_specs_table just wrote | REQ-EXPORT-019", {
  dir <- qa_tempdir()

  # The common case first: no column declares an explicit format, exactly as
  # in the shipped clinical_dta.yaml fixture. That blank Format cell used to
  # abort the read (DEV-014, closed). Alongside it, a column with a format --
  # which export_specs_table() writes with its "SAS " prefix -- and one
  # carrying permitted values and a pattern in its Description cell.
  coll <- DTAColumnSpecCollection(columns = list(
    STUDYID = DTAColumnSpec(id = "STUDYID", label = "Study Identifier", type = "SAS Char", length = 10, nullable = FALSE),
    VISIT = DTAColumnSpec(
      id = "VISIT", label = "Visit", type = "SAS Char", format = "SAS $20.", length = 20,
      nullable = TRUE, pattern = "^(Screening|Baseline|Week [0-9]+)$"
    ),
    ARM = DTAColumnSpec(id = "ARM", label = "Arm", type = "SAS Char", length = 8, values = c("Placebo", "Active")),
    VISITNUM = DTAColumnSpec(id = "VISITNUM", label = "Visit Number", type = "SAS Int", format = "SAS 8.", nullable = TRUE),
    AGE = DTAColumnSpec(id = "AGE", label = "Age", type = "SAS Num", nullable = TRUE),
    # SAS allows a character length up to 32767; "1,000" and "32,767" are not lengths
    COMMENT = DTAColumnSpec(id = "COMMENT", label = "Comment", type = "SAS Char", length = 1000, nullable = TRUE),
    NOTES = DTAColumnSpec(id = "NOTES", label = "Notes", type = "SAS Char", length = 32767, nullable = TRUE)
  ))
  path <- file.path(dir, "roundtrip.docx")
  export_specs_table(coll, file = path, quiet = TRUE)

  back <- tryCatch(columns_specs_from_word(path), error = function(e) e)
  qa_check("the table is read back without error", !inherits(back, "condition"))
  qa_step("the same column identifiers come back, in order", names(coll@columns), names(back@columns))
  facts <- function(x) {
    vapply(x@columns, function(s) {
      paste(
        s@structure@backend, s@structure@type, s@structure@format %||% "-",
        s@structure@length %||% "-", s@nullable %||% "-",
        paste(unlist(s@values), collapse = ";"), s@pattern %||% "-"
      )
    }, character(1))
  }
  qa_step(
    "every column's type, format, length, nullability, values and pattern survive the round trip",
    facts(coll), facts(back)
  )
  # REQ-EXPORT-019: a Length is written in plain digits, so 1000 is not "1,000";
  # the reader takes any text as.numeric() reads, so only the cells show it
  cells <- et_docx_table(path, "Variable Name")
  length_col <- which(unlist(cells[1, ], use.names = FALSE) == "Length")
  qa_step(
    "the Length cells of STUDYID, COMMENT and NOTES are 10, 1000 and 32767, in plain digits",
    c("10", "1000", "32767"),
    cells[[length_col]][match(c("STUDYID", "COMMENT", "NOTES"), cells[[1]])]
  )

  # REQ-EXPORT-019, last sentence: an id with spaces is written as it is and
  # read back as it was written (it used to come back with the spaces removed).
  spaced <- DTAColumnSpecCollection(columns = list(
    `Subject ID` = DTAColumnSpec(id = "Subject ID", label = "Subject", type = "SAS Char", length = 8, nullable = FALSE),
    `Visit Date (UTC)` = DTAColumnSpec(id = "Visit Date (UTC)", label = "Visit date", type = "SAS Char", length = 10, nullable = TRUE)
  ))
  spaced_path <- file.path(dir, "roundtrip_spaced.docx")
  export_specs_table(spaced, file = spaced_path, quiet = TRUE)
  spaced_back <- columns_specs_from_word(spaced_path)
  qa_step(
    "ids with spaces come back as they were written",
    c("Subject ID", "Visit Date (UTC)"), names(spaced_back@columns)
  )

  # The same round trip for a specification written in the R vocabulary: the
  # type cell carries the backend, and the format of a date, a datetime and a
  # time (the stored default of the second included) is written and read back.
  r_coll <- DTAColumnSpecCollection(columns = list(
    NAME = DTAColumnSpec(id = "NAME", label = "Name", type = "R character", length = 12, nullable = FALSE),
    AGE = DTAColumnSpec(id = "AGE", label = "Age", type = "R numeric", nullable = TRUE),
    COUNT = DTAColumnSpec(id = "COUNT", label = "Count", type = "R integer", nullable = FALSE),
    FLAG = DTAColumnSpec(id = "FLAG", label = "Flag", type = "R logical", nullable = TRUE, values = c("TRUE", "FALSE")),
    DAY = DTAColumnSpec(id = "DAY", label = "Day", type = "R Date", format = "R %d.%m.%Y", nullable = TRUE),
    STAMP = DTAColumnSpec(id = "STAMP", label = "Stamp", type = "R POSIXct", nullable = TRUE),
    TOD = DTAColumnSpec(id = "TOD", label = "Time", type = "R hms", format = "R %H:%M", nullable = TRUE)
  ))
  r_path <- file.path(dir, "roundtrip_r.docx")
  export_specs_table(r_coll, file = r_path, quiet = TRUE)
  r_back <- tryCatch(columns_specs_from_word(r_path), error = function(e) e)
  qa_check("a table of R columns is read back without error", !inherits(r_back, "condition"))
  qa_step(
    "every R column's backend, type, format, length, nullability and values survive the round trip",
    facts(r_coll), facts(r_back)
  )
})

# ---- document exports write atomically ---------------------------------------

test_that("OQ-EXPORT-044 | a document export that fails leaves an existing destination file byte-for-byte unchanged | REQ-EXPORT-032 | tags: white-box", {
  dta <- et_minimal_dta()
  dataset <- dta[["demo"]]
  template <- et_write_template("Title: {DTA_TITLE}", qa_tempdir())
  original <- charToRaw("PRE-EXISTING BYTES, NOT REGENERATED")

  # The bytes a mocked PDF backend writes. No PDF engine is involved.
  converted <- "%PDF-1.4 converted"
  testthat::local_mocked_bindings(
    .pdf_backends_available = function() "pandoc",
    .pdf_conversion_available = function() TRUE,
    .pandoc_docx_to_pdf = function(docx_file, pdf_file) {
      writeBin(charToRaw(converted), pdf_file)
      invisible(pdf_file)
    }
  )

  # Every writer of the three functions, and how to know its finished document.
  word <- function(f) any(grepl("Minimal PDF Fixture", officer::docx_summary(officer::read_docx(f))$text, fixed = TRUE))
  markdown <- function(f) any(grepl("**Minimal PDF Fixture**", et_md_lines(f), fixed = TRUE))
  word_ds <- function(f) any(grepl("Dataset Specification: demo", officer::docx_summary(officer::read_docx(f))$text, fixed = TRUE))
  markdown_ds <- function(f) "**Dataset Specification: demo**" %in% et_md_lines(f)
  pdf <- function(f) identical(readBin(f, "raw", 1e3), charToRaw(converted))
  writers <- list(
    "write_dta() as Word" = list(ext = "docx", done = word, run = function(f) {
      write_dta(dta, file = f, overwrite = TRUE, quiet = TRUE)
    }),
    "write_dta() as Markdown" = list(ext = "md", done = markdown, run = function(f) {
      write_dta(dta, file = f, overwrite = TRUE, quiet = TRUE)
    }),
    "write_dta() as PDF" = list(ext = "pdf", done = pdf, run = function(f) {
      write_dta(dta, file = f, overwrite = TRUE, quiet = TRUE)
    }),
    "write_dta() from a template, as Word" = list(ext = "docx", done = word, run = function(f) {
      write_dta(dta, file = f, template = template, overwrite = TRUE, quiet = TRUE)
    }),
    "write_dta() from a template, as PDF" = list(ext = "pdf", done = pdf, run = function(f) {
      write_dta(dta, file = f, template = template, overwrite = TRUE, quiet = TRUE)
    }),
    "write_dataset_metadata() as Word" = list(ext = "docx", done = word_ds, run = function(f) {
      write_dataset_metadata(dataset, file = f, overwrite = TRUE, quiet = TRUE)
    }),
    "write_dataset_metadata() as Markdown" = list(ext = "md", done = markdown_ds, run = function(f) {
      write_dataset_metadata(dataset, file = f, overwrite = TRUE, quiet = TRUE)
    }),
    "write_dataset_metadata() as PDF" = list(ext = "pdf", done = pdf, run = function(f) {
      write_dataset_metadata(dataset, file = f, overwrite = TRUE, quiet = TRUE)
    }),
    "export_with_template()" = list(ext = "docx", done = word, run = function(f) {
      export_with_template(dta, template, f, overwrite = TRUE, fallback = FALSE, quiet = TRUE)
    }),
    "export_with_template() falling back" = list(ext = "docx", done = word, run = function(f) {
      export_with_template(dta, template, f, overwrite = TRUE, quiet = TRUE)
    })
  )

  # What is at the destination and beside it after one writer has run.
  attempt <- function(writer, dir) {
    dest <- file.path(dir, paste0("existing.", writer$ext))
    writeBin(original, dest)
    # The fallback to the built-in layout warns; that warning is the expected
    # one and is asserted by OQ-EXPORT-024.
    cond <- tryCatch(
      withCallingHandlers(
        {
          writer$run(dest)
          NULL
        },
        dta_template_fallback = function(w) invokeRestart("muffleWarning")
      ),
      error = function(e) e
    )
    list(
      dest = dest,
      message = if (is.null(cond)) "no error" else conditionMessage(cond),
      unchanged = identical(readBin(dest, "raw", 1e6), original),
      listing = list.files(dir, all.files = TRUE, no.. = TRUE)
    )
  }

  # Without a failure every writer replaces the file. This is what makes the
  # "unchanged" below mean something.
  for (name in names(writers)) {
    ran <- attempt(writers[[name]], qa_tempdir())
    qa_step(
      paste0(name, ": an undisturbed export replaces the file with the finished document"),
      list(message = "no error", done = TRUE),
      list(message = ran$message, done = writers[[name]]$done(ran$dest))
    )
  }

  # A failure after the writer has produced its output and before that output
  # is moved into place. The real staging helper runs; only what it is handed
  # to write is made to fail afterwards. A writer that writes to the
  # destination itself, past the helper or inside it, changes the bytes.
  staged <- utils::getFromNamespace(".dta_write_staged", "DTAtools")
  testthat::local_mocked_bindings(
    .dta_write_staged = function(path, write, check = NULL) {
      staged(path, function(stage) {
        write(stage)
        stop("qaInjectedFailure")
      }, check)
    }
  )
  for (name in names(writers)) {
    ran <- attempt(writers[[name]], qa_tempdir())
    qa_check(
      paste0(name, ": the failed export raises the injected failure"),
      grepl("qaInjectedFailure", ran$message, fixed = TRUE),
      detail = ran$message
    )
    qa_step(
      paste0(name, ": the file already there is byte-for-byte unchanged, with nothing left beside it"),
      list(unchanged = TRUE, listing = basename(ran$dest)),
      ran[c("unchanged", "listing")]
    )
  }

  # A conversion that runs but yields no PDF is refused the same way.
  converted <- "not a pdf"
  testthat::local_mocked_bindings(.dta_write_staged = staged)
  for (name in grep("PDF", names(writers), value = TRUE)) {
    ran <- attempt(writers[[name]], qa_tempdir())
    qa_check(
      paste0(name, ": a conversion that produces no PDF is refused"),
      grepl("PDF conversion failed", ran$message, fixed = TRUE),
      detail = ran$message
    )
    qa_step(
      paste0(name, ": and leaves the file and its folder as they were"),
      list(unchanged = TRUE, listing = basename(ran$dest)),
      ran[c("unchanged", "listing")]
    )
  }
})

# ---- rules are described in plain English (REQ-EXPORT-036, REQ-EXPORT-039) ----
#
# Every expected sentence below is written by hand from the rule wording
# specification: the leading comment block of R/rulePhrasing.R, restated in
# the notes of REQ-EXPORT-036. None is read back from an export. The same
# expected wording is then compared against every output that describes a
# rule, which is what REQ-EXPORT-039 asks: the same rule reads the same
# everywhere.

# Typographic quotes and the list bullet, built from their code points so the
# source stays ASCII.
et_lq <- intToUtf8(0x201c)
et_rq <- intToUtf8(0x201d)
et_bullet <- intToUtf8(0x2022)
et_q <- function(x) paste0(et_lq, x, et_rq)

# One rule of each type, each exercising the parameters the requirement names:
# inclusive bounds; a column combination; a When/Then pair with a text value
# and a numeric test; grouping, named conditions, both constraint kinds, an
# explicit and a defaulted constraint id, both scopes, an explicit and an
# absent message. Three carry an author's description (Purpose), one not.
et_rule_list <- function() {
  list(
    DTARuleColRange(
      id = "r_range", description = "Adults of working age only",
      columns = "AGE", min = 18, max = 70
    ),
    DTARuleColUnique(id = "r_unique", columns = c("USUBJID", "VISIT")),
    DTARuleColCondition(
      id = "r_cond", description = "The active arm is dosed",
      condition = list(ARM = list(equals = "ACTIVE")),
      then = list(DOSE = list(greater = 0))
    ),
    DTARuleGroupCondition(
      id = "r_group", description = "Failed results are documented",
      group_by = "USUBJID",
      conditions = list(
        failed = list(GFSTAT = list(equals = "FAILED")),
        not_done = list(GFSTAT = list(equals = "NOT DONE")),
        reported = list(GFORRES = list(empty = FALSE))
      ),
      constraints = list(
        list(
          type = "requires", id = "needs_not_done", `if` = "failed",
          then = "not_done", if_scope = "all", message = "A failure needs NOT DONE"
        ),
        list(type = "mutually_exclusive", left = "failed", right = "reported")
      )
    )
  )
}

et_rule_dataset <- function(rules = et_rule_list(), files = list(), id = "rules_demo") {
  cols <- c("USUBJID", "VISIT", "AGE", "ARM", "DOSE", "GFSTAT", "GFORRES")
  DTADataSetTabular(
    id = id,
    specs = DTAColumnSpecCollection(
      # Rules may only name declared columns.
      columns = stats::setNames(lapply(cols, function(nm) {
        if (nm %in% c("AGE", "DOSE")) {
          DTAColumnSpec(id = nm, type = "SAS Num", nullable = TRUE)
        } else {
          DTAColumnSpec(id = nm, type = "SAS Char", length = 8, nullable = TRUE)
        }
      }), cols),
      rules = rules
    ),
    files = files
  )
}

et_rule_dta <- function(ds = et_rule_dataset()) {
  DTA(datasets = list(ds), metadata = DTAMetaData(title = "Rule wording", version = "1.0"))
}

# One line of a rule description: a labelled line ("Label: text", or "Label:"
# introducing a list), an unlabelled sentence, or a list item.
et_line <- function(text, label = "") list(label = label, text = text, bullet = FALSE)
et_item <- function(text) list(label = "", text = text, bullet = TRUE)

# The expected description of each rule of et_rule_list(), from the
# specification, with the rule type label it gives each kind of rule.
# `complete = FALSE` marks a description of which only the
# leading lines are specified word for word: the specification states the
# grouped condition's missing-value notes as a principle, not as sentences.
et_rule_wording <- list(
  r_range = list(complete = TRUE, kind = "Range", lines = list(
    et_line("Adults of working age only", "Purpose"),
    et_line("Every value in column AGE must be a number from 18 to 70, inclusive."),
    et_line("Not checked.", "Missing values"),
    # AGE is declared SAS Num, so the specification types it before any rule
    # reads it: a value it cannot represent is a missing one (REQ-EXPORT-036).
    et_line(
      "A value that cannot be read as the declared type is an import error and counts as missing.",
      "Non-numeric values"
    )
  )),
  r_unique = list(complete = TRUE, kind = "Unique", lines = list(
    et_line("No two rows may have the same combination of values in columns USUBJID and VISIT."),
    et_line(
      paste0(
        "Two missing values are equal; so are two ",
        et_q("not a number"), " (NaN) values, which are not missing."
      ),
      "Missing values"
    )
  )),
  r_cond = list(complete = TRUE, kind = "Conditional (IF/THEN)", lines = list(
    et_line("The active arm is dosed", "Purpose"),
    et_line(paste0("When ARM is equal to ", et_q("ACTIVE"), ", DOSE must be greater than 0.")),
    et_line("", "Missing values"),
    et_item("If ARM is missing, the condition is not met and the row is not checked."),
    et_item("If DOSE is missing in a row that meets the condition, the rule is violated."),
    et_line(
      "A value in DOSE that cannot be read as its declared type is an import error and counts as missing.",
      "Non-numeric values"
    )
  )),
  r_group = list(complete = FALSE, kind = "Grouped condition", lines = list(
    et_line("Failed results are documented", "Purpose"),
    et_line(paste(
      "Rows are grouped by the value in column USUBJID; within each group,",
      "the requirements below must hold."
    )),
    et_line("", "Conditions"),
    et_item(paste0("failed: a row in which GFSTAT is equal to ", et_q("FAILED"))),
    et_item(paste0("not_done: a row in which GFSTAT is equal to ", et_q("NOT DONE"))),
    et_item("reported: a row in which GFORRES is not empty"),
    et_line("", "Requirements"),
    et_item(paste0(
      "needs_not_done: If every row of a group meets condition failed, then at ",
      "least one row of that group must meet condition not_done. A violation is ",
      "reported with the message ", et_q("A failure needs NOT DONE"), "."
    )),
    et_item(paste0(
      "constraint_2: Within a group, it must not happen that at least one row ",
      "meets condition failed and also at least one row meets condition ",
      "reported. A violation is reported with a message naming the group and its rows."
    ))
  ))
)

# The lines as text: "Label: text", "Label:", the sentence, or "<mark> item".
et_render_lines <- function(lines, mark) {
  vapply(lines, function(l) {
    if (l$bullet) {
      paste0(mark, " ", l$text)
    } else if (nzchar(l$label)) {
      if (nzchar(l$text)) paste0(l$label, ": ", l$text) else paste0(l$label, ":")
    } else {
      l$text
    }
  }, character(1))
}

# Keys of a rule definition as YAML would write them: none may appear in a
# human-readable rule description.
et_yaml_key_rx <- "(^|\\s)(type|columns|condition|then|group_by|conditions|constraints|if_scope|then_scope|min|max):"

# The body XML of a Word document, for checks on run formatting.
et_docx_body_xml <- function(path) {
  dir <- tempfile("docx-xml-")
  on.exit(unlink(dir, recursive = TRUE, force = TRUE), add = TRUE)
  utils::unzip(path, files = "word/document.xml", exdir = dir)
  paste(readLines(file.path(dir, "word", "document.xml"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

# Every table of a Word document whose header row starts with "Rule ID".
et_docx_rule_tables <- function(path) {
  Filter(function(tbl) nrow(tbl) > 0 && identical(tbl$col1[[1]], "Rule ID"), qa_docx_tables(path))
}

# One Word rules table against the expected wording of every rule.
et_check_word_rule_table <- function(tbl, what, wording = et_rule_wording) {
  qa_step(
    paste0(what, ": the rules table has exactly the columns Rule ID and Description"),
    c("Rule ID", "Description"),
    unname(unlist(tbl[1, ]))
  )
  qa_step(
    paste0(what, ": the table lists the declared rules, in order"),
    names(wording), tbl$col1[-1]
  )
  for (id in names(wording)) {
    exp <- wording[[id]]
    want <- paste(et_render_lines(exp$lines, et_bullet), collapse = "\n")
    cell <- tbl$col2[match(id, tbl$col1)]
    got <- if (isTRUE(exp$complete) || is.na(cell)) cell else substr(cell, 1L, nchar(want))
    qa_step(paste0(what, ": rule ", id, " is described in the specified words"), want, got)
  }
  qa_check(
    paste0(what, ": no rule description holds a YAML key of the rule definition"),
    !any(grepl(et_yaml_key_rx, tbl$col2[-1]))
  )
}

et_check_word_no_monospace <- function(path, what) {
  xml <- et_docx_body_xml(path)
  qa_check(
    paste0(what, ": no text is set in a Consolas or Courier font"),
    !grepl("Consolas|Courier", xml)
  )
}

# Markdown reduced to its text: bold markers and backslash escapes removed,
# the three escaped HTML characters restored, blank lines dropped.
et_md_plain <- function(lines) {
  x <- gsub("**", "", lines, fixed = TRUE)
  x <- gsub("\\\\([[:punct:]])", "\\1", x)
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  x <- gsub("&amp;", "&", x, fixed = TRUE)
  x[nzchar(trimws(x))]
}

# REQ-EXPORT-042: each rule under a heading of `level` naming its id, the
# rule type in italics directly beneath it, then the description.
et_check_md_rules <- function(path, what, level, wording = et_rule_wording) {
  raw <- readLines(path, warn = FALSE, encoding = "UTF-8")
  qa_check(paste0(what, ": the file holds no fenced code block"), !any(grepl("^\\s*(```|~~~)", raw)))
  qa_check(paste0(what, ": the file holds no code span (no backtick at all)"), !any(grepl("`", raw, fixed = TRUE)))
  qa_check(paste0(what, ": no line holds a YAML key of a rule definition"), !any(grepl(et_yaml_key_rx, raw)))

  plain <- et_md_plain(raw)
  for (id in names(wording)) {
    exp <- wording[[id]]
    want <- et_render_lines(exp$lines, "-")
    start <- match(want[[1]], plain)
    qa_step(
      paste0(what, ": rule ", id, "'s description follows its heading and its type in italics"),
      c(paste(strrep("#", level), id), paste0("*", exp$kind, "*")),
      if (is.na(start) || start < 3L) NA_character_ else plain[start - 2:1]
    )
    got <- if (is.na(start)) NA_character_ else plain[start + seq_along(want) - 1L]
    qa_step(paste0(what, ": rule ", id, " is described in the specified words"), want, got)
    if (isTRUE(exp$complete) && !is.na(start)) {
      after <- plain[start + length(want)]
      qa_check(
        paste0(what, ": nothing further is added to rule ", id, "'s description"),
        is.na(after) || !grepl("^(- |Purpose:|Missing values:|Non-numeric values:|Problem:)", after)
      )
    }
  }
}

test_that("OQ-EXPORT-051 | each rule is described in plain English, naming its type and every parameter, in the Word and Markdown documents | REQ-EXPORT-036 REQ-EXPORT-039 REQ-EXPORT-042", {
  ds <- et_rule_dataset()
  dta <- et_rule_dta(ds)
  dir <- qa_tempdir()

  docx <- file.path(dir, "rules.docx")
  write_dta(dta, file = docx, quiet = TRUE)
  tabs <- et_docx_rule_tables(docx)
  qa_step("write_dta (docx) has one rules table for the one dataset", 1L, length(tabs))
  if (length(tabs) >= 1L) et_check_word_rule_table(tabs[[1]], "write_dta (docx)")
  et_check_word_no_monospace(docx, "write_dta (docx)")

  md <- file.path(dir, "rules.md")
  write_dta(dta, file = md, format = "md", quiet = TRUE)
  et_check_md_rules(md, "write_dta (md)", level = 5L)

  meta <- file.path(dir, "rules_meta.docx")
  write_dataset_metadata(ds, file = meta, quiet = TRUE)
  meta_tabs <- et_docx_rule_tables(meta)
  qa_step("write_dataset_metadata (docx) has one rules table", 1L, length(meta_tabs))
  if (length(meta_tabs) >= 1L) et_check_word_rule_table(meta_tabs[[1]], "write_dataset_metadata (docx)")
  et_check_word_no_monospace(meta, "write_dataset_metadata (docx)")

  meta_md <- file.path(dir, "rules_meta.md")
  write_dataset_metadata(ds, file = meta_md, format = "md", quiet = TRUE)
  et_check_md_rules(meta_md, "write_dataset_metadata (md)", level = 3L)
})

test_that("OQ-EXPORT-055 | equivalent spellings and integer or double bounds produce identical rule wording | REQ-EXPORT-036", {
  # Pairs the evaluator treats as the same test (R/evaluateRules.R,
  # dta_condition_operators()): min with max and range; equals and equal;
  # not_equals and not_equal; less_equal and max; greater_equal and min. Side
  # A stores bounds as integers, side B as doubles.
  side_a <- list(
    DTARuleColRange(id = "w_range", columns = "AGE", min = 18L, max = 70L),
    DTARuleColCondition(
      id = "w_band", condition = list(AGE = list(min = 18L, max = 70L)),
      then = list(ARM = list(equals = "ACTIVE"))
    ),
    DTARuleColCondition(
      id = "w_not", condition = list(ARM = list(not_equals = "ACTIVE")),
      then = list(DOSE = list(less_equal = 0L))
    ),
    DTARuleColCondition(
      id = "w_least", condition = list(ARM = list(equals = "ACTIVE")),
      then = list(DOSE = list(greater_equal = 5L))
    )
  )
  side_b <- list(
    DTARuleColRange(id = "w_range", columns = "AGE", min = 18, max = 70),
    DTARuleColCondition(
      id = "w_band", condition = list(AGE = list(range = c(18, 70))),
      then = list(ARM = list(equal = "ACTIVE"))
    ),
    DTARuleColCondition(
      id = "w_not", condition = list(ARM = list(not_equal = "ACTIVE")),
      then = list(DOSE = list(max = 0))
    ),
    DTARuleColCondition(
      id = "w_least", condition = list(ARM = list(equal = "ACTIVE")),
      then = list(DOSE = list(min = 5))
    )
  )
  # The statement of each, from the specification's range form and operator
  # table.
  statements <- c(
    w_range = "Every value in column AGE must be a number from 18 to 70, inclusive.",
    w_band = paste0("When AGE is from 18 to 70, inclusive, ARM must be equal to ", et_q("ACTIVE"), "."),
    w_not = paste0("When ARM is not equal to ", et_q("ACTIVE"), ", DOSE must be at most 0."),
    w_least = paste0("When ARM is equal to ", et_q("ACTIVE"), ", DOSE must be at least 5.")
  )

  dir <- qa_tempdir()
  cells <- lapply(list(a = side_a, b = side_b), function(rules) {
    out <- file.path(dir, paste0("equiv-", length(list.files(dir)), ".docx"))
    write_dataset_metadata(et_rule_dataset(rules), file = out, quiet = TRUE)
    tbl <- et_docx_rule_tables(out)[[1]]
    stats::setNames(tbl$col2[-1], tbl$col1[-1])
  })

  qa_step(
    "both spellings are described in exactly the same words, rule for rule",
    cells$a, cells$b
  )
  qa_step(
    "and each description opens with the statement the specification gives",
    statements,
    vapply(cells$a[names(statements)], function(x) strsplit(x, "\n", fixed = TRUE)[[1]][[1]], character(1))
  )

  # A date-time bound built in R, and the text of it that a file holds.
  described <- function(bound) {
    specs <- suppressWarnings(DTAColumnSpecCollection(
      columns = list(DTAColumnSpec(id = "A", type = "SAS DateTime"), DTAColumnSpec(id = "B", type = "SAS Char")),
      rules = list(DTARuleColCondition(
        id = "w_time", condition = list(B = list(equals = "y")), then = list(A = list(min = bound))
      ))
    ))
    out <- file.path(dir, paste0("time-", length(list.files(dir)), ".docx"))
    write_dataset_metadata(DTADataSetTabular(id = "d", specs = specs), file = out, quiet = TRUE)
    et_docx_rule_tables(out)[[1]]$col2[[2]]
  }
  built <- described(as.POSIXct("2025-01-01 10:00:00", tz = "Europe/Berlin"))
  qa_step(
    "a date-time bound built in R shows its clock time and offset from UTC",
    paste0("When B is equal to ", et_q("y"), ", A must be at least ", et_q("2025-01-01 10:00:00+01:00"), "."),
    strsplit(built, "\n", fixed = TRUE)[[1]][[1]]
  )
  qa_step("and is described as its text in a file is", described("2025-01-01 10:00:00+01:00"), built)
})

test_that("OQ-EXPORT-056 | the template rule blocks describe each rule in the same plain-English words as write_dta | REQ-EXPORT-036 REQ-EXPORT-039", {
  dir <- qa_tempdir()
  template <- et_write_template(c("{VALIDATION_RULES}", "{DATASETS}"), dir)
  out <- file.path(dir, "from-template.docx")
  export_with_template(et_rule_dta(), template = template, output = out, quiet = TRUE, fallback = FALSE)

  tabs <- et_docx_rule_tables(out)
  qa_step(
    "one rules table from {VALIDATION_RULES} and one from {DATASETS}",
    2L, length(tabs)
  )
  for (i in seq_along(tabs)) {
    et_check_word_rule_table(tabs[[i]], c("{VALIDATION_RULES}", "{DATASETS}")[[i]])
  }
  et_check_word_no_monospace(out, "the filled template")
})

# A delivery that violates r_range (AGE 10) and r_cond (ARM ACTIVE, DOSE 0) in
# its first row and nothing else: the second row is in range, not ACTIVE, and
# the two rows differ in USUBJID with no FAILED status.
et_rule_checked <- function(dir) {
  path <- file.path(dir, "rules.csv")
  utils::write.csv(
    data.frame(
      USUBJID = c("S1", "S2"), VISIT = c("V1", "V1"), AGE = c("10", "30"),
      ARM = c("ACTIVE", "PLACEBO"), DOSE = c("0", "5"),
      GFSTAT = c("DONE", "DONE"), GFORRES = c("x", "x"),
      stringsAsFactors = FALSE
    ),
    path,
    row.names = FALSE, na = ""
  )
  ds <- et_rule_dataset(files = list(DTAFileCSV(filename = "rules.csv")))
  ds <- load_file(ds, file = path, handler_index = 1, stream = "never")
  check(ds, persist = FALSE, quiet = TRUE)
}

test_that("OQ-EXPORT-057 | the HTML report explains a violated rule in the same plain-English words, without code | REQ-EXPORT-039", {
  dir <- qa_tempdir()
  ds <- et_rule_checked(dir)
  out <- file.path(dir, "report.html")
  write_validation_report(et_rule_dta(ds), out, quiet = TRUE)
  html <- xml2::read_html(out)

  boxes <- xml2::xml_find_all(
    html, "//div[contains(concat(' ', normalize-space(@class), ' '), ' inspect-explain ')]"
  )
  box_id <- vapply(boxes, function(b) {
    xml2::xml_text(xml2::xml_find_first(b, ".//dt[normalize-space(.)='Rule ID']/following-sibling::dd[1]"), trim = TRUE)
  }, character(1))
  qa_step("the violated rules r_range and r_cond are each explained", c("r_cond", "r_range"), sort(unique(box_id)))

  for (id in c("r_range", "r_cond")) {
    box <- boxes[[match(id, box_id)]]
    lines <- et_rule_wording[[id]]$lines
    texts <- vapply(lines, function(l) l$text, character(1))
    labels <- vapply(lines, function(l) l$label, character(1))
    qa_step(
      paste0("rule ", id, ": the explanation states every specified line, in order"),
      texts[nzchar(texts)],
      xml2::xml_text(xml2::xml_find_all(box, ".//dd/p | .//dd/ul/li"), trim = TRUE)
    )
    dts <- xml2::xml_text(xml2::xml_find_all(box, ".//dt"), trim = TRUE)
    qa_check(
      paste0("rule ", id, ": each labelled line keeps its label (Purpose, Missing values, ...)"),
      all(unique(labels[nzchar(labels)]) %in% dts)
    )
    qa_step(
      paste0("rule ", id, ": the explanation holds no code or pre element"),
      0L, length(xml2::xml_find_all(box, ".//code | .//pre"))
    )
    qa_check(
      paste0("rule ", id, ": the explanation holds no YAML key of the rule definition"),
      !grepl(et_yaml_key_rx, xml2::xml_text(box))
    )
  }
})

test_that("OQ-EXPORT-058 | explain_messages states a violated rule in the same plain-English words as the documents | REQ-EXPORT-039", {
  ds <- et_rule_checked(qa_tempdir())
  explained <- NULL
  printed <- withr::with_options(
    list(cli.width = 10000),
    testthat::capture_messages(explained <- explain_messages(ds, n = Inf))
  )
  printed <- paste(printed, collapse = "")
  msgs <- as.data.frame(messages(ds))
  rule_of <- msgs$rule_id[match(explained$id, msgs$id)]

  for (id in c("r_range", "r_cond")) {
    lines <- et_rule_wording[[id]]$lines
    statement <- lines[[2]]$text # each of the two opens with Purpose, then the statement
    qa_step(
      paste0("rule ", id, ": the expected value is the rule statement"),
      statement,
      unique(explained$should_be[rule_of %in% id])
    )
    others <- et_render_lines(lines[-2], et_bullet)
    qa_check(
      paste0("rule ", id, ": the purpose and the missing- and non-numeric-value lines are printed"),
      all(vapply(others, grepl, logical(1), x = printed, fixed = TRUE))
    )
  }
  qa_check(
    "no printed line holds a YAML key of a rule definition",
    !any(grepl(et_yaml_key_rx, strsplit(printed, "\n", fixed = TRUE)[[1]]))
  )
})

# ---- document name and organisation (REQ-EXPORT-037, REQ-EXPORT-038) ----------
#
# Expected values below are written from the requirement text: the document
# name is the first title, the transfer's own title follows it, and the
# organisation is "<name> · <unit>".

test_that("OQ-EXPORT-052 | the Markdown file leads with the document name, then the title and the organisation | REQ-EXPORT-037", {
  dir <- qa_tempdir()
  out <- file.path(dir, "named.md")
  write_dta(et_dta(),
    file = out, format = "md", quiet = TRUE,
    document_name = c("Data Transmission Specification", "Data Transfer Agreement"),
    organisation = "Example Institute", organisation_unit = "Data Management"
  )
  lines <- readLines(out, warn = FALSE)
  qa_step(
    "the first line is the joined document name as a top-level heading",
    "# Data Transmission Specification / Data Transfer Agreement", lines[[1]]
  )
  # The header block is everything before the "## Contents" list.
  head_block <- lines[seq_len(match("## Contents", lines) - 1L)]
  qa_step(
    "the transfer's own title follows directly, in bold",
    "**Clinical Data Specification**", head_block[nzchar(head_block)][[2]]
  )
  qa_check(
    "the organisation and unit are a line of the header block",
    paste0("Example Institute ", intToUtf8(0xb7), " Data Management") %in% head_block
  )

  plain <- file.path(dir, "plain.md")
  write_dta(et_dta(), file = plain, format = "md", quiet = TRUE)
  plain_lines <- readLines(plain, warn = FALSE)
  qa_step("without arguments the name is Data Transfer Agreement", "# Data Transfer Agreement", plain_lines[[1]])
  qa_check("and no organisation text appears", !any(grepl("Organisation", plain_lines, fixed = TRUE)))
})

test_that("OQ-EXPORT-053 | the Word cover and the later pages' running header carry the document name and organisation | REQ-EXPORT-037", {
  dir <- qa_tempdir()
  out <- file.path(dir, "named.docx")
  write_dta(et_dta(),
    file = out, quiet = TRUE,
    document_name = "Data Transmission Specification",
    organisation = "Example Institute", organisation_unit = "Data Management"
  )
  paras <- Filter(nzchar, qa_docx_summary(out)$text)
  qa_step(
    "the cover's first three paragraphs are document name, transfer title, organisation",
    c("Data Transmission Specification", "Clinical Data Specification", "Example Institute · Data Management"),
    paras[1:3]
  )

  tmp <- file.path(dir, "unzipped")
  utils::unzip(out, exdir = tmp)
  headers <- list.files(file.path(tmp, "word"), pattern = "^header.*[.]xml$", full.names = TRUE)
  texts <- vapply(headers, function(p) {
    paste(xml2::xml_text(xml2::xml_find_all(xml2::read_xml(p), ".//*[local-name()='t']")), collapse = "")
  }, character(1))
  qa_check("there are running headers", length(texts) > 0)
  qa_check(
    "every running header names the organisation and unit",
    all(grepl("Example Institute · Data Management", texts, fixed = TRUE))
  )

  ds_out <- file.path(dir, "dataset.docx")
  write_dataset_metadata(et_dta()[["clinical_data"]],
    file = ds_out, quiet = TRUE,
    document_name = "Data Transmission Specification", organisation = "Example Institute"
  )
  ds_paras <- Filter(nzchar, qa_docx_summary(ds_out)$text)
  qa_step("the dataset document leads with the document name", "Data Transmission Specification", ds_paras[[1]])
  qa_step("followed by the dataset specification title", TRUE, grepl("^Dataset Specification: ", ds_paras[[2]]))
  qa_step("and the organisation", "Example Institute", ds_paras[[3]])

  bad_file <- file.path(dir, "bad.md")
  bad <- tryCatch(
    write_dta(et_dta(), file = bad_file, format = "md", organisation = c("a", "b")),
    error = function(e) e
  )
  qa_check(
    "a non-scalar organisation is rejected, naming the argument",
    inherits(bad, "error") && grepl("organisation", conditionMessage(bad), fixed = TRUE)
  )
  qa_check("and nothing was written", !file.exists(bad_file))
})

test_that("OQ-EXPORT-054 | the document and organisation placeholders are filled from write_dta's arguments, defaulted otherwise, and overridable | REQ-EXPORT-038", {
  dir <- qa_tempdir()
  template <- et_write_template("{DOCUMENT_NAME}|{DOCUMENT_ABBREVIATION}|{ORGANISATION_NAME}|{ORGANISATION_UNIT}", dir)

  filled <- file.path(dir, "filled.docx")
  write_dta(et_dta(),
    file = filled, template = template, quiet = TRUE,
    document_name = "Data Transmission Specification", document_abbreviation = "DTS",
    organisation = "Example Institute", organisation_unit = "Data Management"
  )
  qa_step(
    "each placeholder takes its argument",
    "Data Transmission Specification|DTS|Example Institute|Data Management", qa_docx_text(filled)
  )

  defaulted <- file.path(dir, "defaulted.docx")
  write_dta(et_dta(), file = defaulted, template = template, quiet = TRUE)
  qa_step("without arguments the defaults apply", "Data Transfer Agreement|DTA||", qa_docx_text(defaulted))

  overridden <- file.path(dir, "overridden.docx")
  write_dta(et_dta(),
    file = overridden, template = template, quiet = TRUE, document_abbreviation = "DTS",
    template_variables = list(DOCUMENT_ABBREVIATION = "MINE")
  )
  qa_step("a template_variables entry wins", "Data Transfer Agreement|MINE||", qa_docx_text(overridden))

  described <- dta_template_placeholders()
  tokens <- c("{DOCUMENT_NAME}", "{DOCUMENT_ABBREVIATION}", "{ORGANISATION_NAME}", "{ORGANISATION_UNIT}")
  qa_check("all four are reported", all(tokens %in% names(described)))
  qa_step("as inline placeholders", rep("inline", 4), unname(attr(described, "kind")[tokens]))
})

# ---- deterministic documents, author text cannot change structure ------------
# (REQ-EXPORT-040), include_* in every format (REQ-EXPORT-041)

# The first locale besides "C" this machine can set LC_TIME to, one whose
# month names differ from the C locale's; NULL when none is installed.
et_other_time_locale <- function() {
  old <- Sys.getlocale("LC_TIME")
  on.exit(suppressWarnings(Sys.setlocale("LC_TIME", old)), add = TRUE)
  for (loc in c("de_DE.UTF-8", "de_DE.utf8", "fr_FR.UTF-8", "fr_FR.utf8", "German_Germany.1252", "de_DE")) {
    if (nzchar(suppressWarnings(Sys.setlocale("LC_TIME", loc)))) {
      return(loc)
    }
  }
  NULL
}

# Run `code` with LC_TIME set to `loc` (NULL leaves it as it is).
et_with_time_locale <- function(loc, code) {
  if (is.null(loc)) {
    return(force(code))
  }
  old <- Sys.getlocale("LC_TIME")
  on.exit(suppressWarnings(Sys.setlocale("LC_TIME", old)), add = TRUE)
  suppressWarnings(Sys.setlocale("LC_TIME", loc))
  force(code)
}

# Any rendering of today's date or of a clock time.
et_time_stamp_rx <- function() {
  today <- Sys.Date()
  forms <- unique(c(
    format(today, "%Y-%m-%d"), format(today, "%d.%m.%Y"), format(today, "%m/%d/%Y"),
    withr::with_locale(c(LC_TIME = "C"), c(format(today, "%d %B %Y"), format(today, "%B %d, %Y")))
  ))
  paste0("(", paste(gsub(".", "[.]", forms, fixed = TRUE), collapse = "|"), ")|[0-9]{1,2}:[0-9]{2}|Generated")
}

test_that("OQ-EXPORT-059 | Markdown and dataset Word documents carry no time stamp and are identical when written again, under another LC_TIME | REQ-EXPORT-040", {
  dir <- qa_tempdir()
  dta <- et_dta()
  ds <- dta[["clinical_data"]]
  other <- et_other_time_locale()
  # Evidence only: which locale the repeat runs under is a fact of the machine.
  qa_check(
    "the LC_TIME locale of the repeat is recorded",
    TRUE,
    detail = if (is.null(other)) "no second locale installed: the repeat is written under the current LC_TIME" else other
  )
  stamp <- et_time_stamp_rx()

  writers <- list(
    write_dta = function(file) write_dta(dta, file = file, format = "md", quiet = TRUE),
    write_dataset_metadata = function(file) write_dataset_metadata(ds, file = file, format = "md", quiet = TRUE)
  )
  for (what in names(writers)) {
    first <- file.path(dir, paste0(what, "-1.md"))
    second <- file.path(dir, paste0(what, "-2.md"))
    et_with_time_locale("C", writers[[what]](first))
    et_with_time_locale(other, writers[[what]](second))
    qa_check(paste0(what, " (md): the repeat is byte-identical"), identical(et_raw(first), et_raw(second)))
    lines <- et_md_lines(first)
    qa_step(paste0(what, " (md): no line holds today's date, a clock time or 'Generated'"), character(0), grep(stamp, lines, value = TRUE))
  }

  first <- file.path(dir, "dataset-1.docx")
  second <- file.path(dir, "dataset-2.docx")
  et_with_time_locale("C", write_dataset_metadata(ds, file = first, quiet = TRUE))
  et_with_time_locale(other, write_dataset_metadata(ds, file = second, quiet = TRUE))
  parts_1 <- et_docx_parts(first)
  parts_2 <- et_docx_parts(second)
  qa_step("write_dataset_metadata (docx): the repeat writes the same parts", names(parts_1), names(parts_2))
  qa_check("write_dataset_metadata (docx): body, header and footer parts are identical", identical(parts_1, parts_2))
  texts <- vapply(parts_1, function(p) {
    paste(xml2::xml_text(xml2::xml_find_all(xml2::read_xml(p), ".//*[local-name()='t']")), collapse = " ")
  }, character(1))
  qa_step(
    "write_dataset_metadata (docx): no part holds today's date, a clock time or 'Generated'",
    character(0), names(texts)[grepl(stamp, texts)]
  )
})

# ---- REQ-EXPORT-040: author text cannot change the structure ------------------
#
# Two transfers that differ only in their author text: one written with the
# characters that mean something in Markdown or HTML, one with plain words in
# the same places, with the same number of lines and paragraphs. The
# requirement says the first must have exactly the structure of the second,
# and must show its text as written.

et_hostile_text <- list(
  title = "Q*1* _x_ `c` | <b>t</b> $5 # no heading",
  header = "# Header line\n- not a list\n> not a quote",
  contact = "Ann *Bold* | Pipe",
  role = "<i>role</i> & `lead`",
  org = "Org_*name* <x>",
  label = "Label `code` | $x$",
  col_description = "*desc* _x_ <br> # h",
  pattern = "^[A-Z]{2}_[0-9]+$|^`x`[*]$",
  value = "A*1|`b`<c>$",
  purpose = "Purpose `x` | *y* # z",
  rule_value = "R*|`$<q>",
  ds_name = "Set *x* | `y` #1",
  ds_description = "1. not a list\n\n---\n\n```\nnot code\n```",
  clause_title = "Clause # <x> *y*",
  clause_text = "text with | pipe and $math$ and `tick` and <tag>",
  method = "SFTP <host> | `port` *22*"
)

et_plain_text <- list(
  title = "Q1 x c t 5 no heading",
  header = "Header line\nnot a list\nnot a quote",
  contact = "Ann Bold Pipe",
  role = "role lead",
  org = "Org name x",
  label = "Label code x",
  col_description = "desc x br h",
  pattern = "patternone",
  value = "Avalue",
  purpose = "Purpose x y z",
  rule_value = "Rvalue",
  ds_name = "Set x y 1",
  ds_description = "one not a list\n\ndash\n\nfence\nnot code\nfence",
  clause_title = "Clause x y",
  clause_text = "text with pipe and math and tick and tag",
  method = "SFTP host port 22"
)

et_text_dta <- function(t) {
  DTA(
    metadata = DTAMetaData(
      title = t$title, version = "1.0", header = t$header,
      study = list(id = "S-1", protocol_id = "P-1"),
      supplier = list(
        affiliation = list(name = t$org),
        contacts = list(list(
          name = t$contact, role = t$role, email = "ann@example.org",
          department = t$org, signature = TRUE
        ))
      ),
      transmission = list(type = t$method),
      sections = list(clause = list(title = t$clause_title, text = t$clause_text))
    ),
    datasets = list(DTADataSetTabular(
      id = "text_set", name = t$ds_name, description = t$ds_description,
      files = list(DTAFileCSV(filename = "text_set.csv")),
      specs = DTAColumnSpecCollection(
        columns = list(
          CODE = DTAColumnSpec(
            id = "CODE", label = t$label, type = "SAS Char", nullable = TRUE,
            description = t$col_description, values = c(t$value, "B")
          ),
          REF = DTAColumnSpec(id = "REF", label = t$label, type = "SAS Char", nullable = TRUE, pattern = t$pattern),
          NOTE = DTAColumnSpec(id = "NOTE", type = "SAS Char", nullable = TRUE)
        ),
        # The tested column declares neither values nor a pattern, so any
        # rule value is consistent with the specification.
        rules = list(DTARuleColCondition(
          id = "text_rule", description = t$purpose,
          condition = list(NOTE = list(equals = t$rule_value)),
          then = list(REF = list(empty = FALSE))
        ))
      )
    ))
  )
}

# pandoc's reading of a GFM file, as a parsed JSON tree.
et_pandoc_json <- function(path) {
  qa_requires("rmarkdown", "jsonlite")
  if (!isTRUE(tryCatch(rmarkdown::pandoc_available(), error = function(e) FALSE))) {
    testthat::skip("pandoc absent: the Markdown structure cannot be read independently")
  }
  # Through a file: stdout = TRUE re-encodes pandoc's UTF-8 in the native
  # encoding on Windows and breaks the JSON.
  json_file <- tempfile(fileext = ".json")
  on.exit(unlink(json_file, force = TRUE), add = TRUE)
  system2(rmarkdown::pandoc_exec(), c("-f", "gfm", "-t", "json", "-o", shQuote(json_file), shQuote(path)))
  jsonlite::fromJSON(json_file, simplifyVector = FALSE)
}

et_is_node <- function(x) is.list(x) && !is.null(names(x)) && "t" %in% names(x)

# The text of a list of inline nodes: a soft break or a space is a blank, a
# hard break or a raw "<br>" a line break; formatting is dropped.
et_inline_text <- function(inlines) {
  paste(vapply(inlines, function(n) {
    if (!et_is_node(n)) {
      return(et_inline_text(n))
    }
    switch(n$t,
      Str = n$c,
      Space = " ",
      SoftBreak = " ",
      LineBreak = "\n",
      RawInline = if (identical(n$c[[2]], "<br>")) "\n" else n$c[[2]],
      Code = n$c[[2]],
      Math = n$c[[2]],
      Link = et_inline_text(n$c[[2]]),
      Image = et_inline_text(n$c[[2]]),
      Quoted = et_inline_text(n$c[[2]]),
      Span = et_inline_text(n$c[[2]]),
      if (is.list(n$c)) et_inline_text(n$c) else ""
    )
  }, character(1)), collapse = "")
}

# The structure of the tree: every node type in document order except the
# text tokens (Str, Space, SoftBreak), a heading with its level, a table with
# its column count and its rows' cell counts, a raw node with its content.
et_structure <- function(x) {
  out <- character(0)
  walk <- function(n) {
    if (et_is_node(n)) {
      out <<- c(out, switch(n$t,
        Str = NULL,
        Space = NULL,
        SoftBreak = NULL,
        Header = paste0("Header", n$c[[1]]),
        RawInline = paste0("RawInline:", n$c[[2]]),
        RawBlock = paste0("RawBlock:", n$c[[2]]),
        Table = {
          head_rows <- n$c[[4]][[2]]
          body_rows <- unlist(lapply(n$c[[5]], function(b) b[[4]]), recursive = FALSE)
          cells <- vapply(c(head_rows, body_rows), function(r) length(r[[2]]), integer(1))
          paste0("Table:", length(n$c[[3]]), " cols:", paste(cells, collapse = ","))
        },
        n$t
      ))
      if (is.list(n$c)) walk(n$c)
    } else if (is.list(n)) {
      for (m in n) walk(m)
    }
  }
  walk(x$blocks)
  out
}

# The text of every paragraph, plain block (table cell, list item) and heading.
et_block_texts <- function(x) {
  out <- character(0)
  walk <- function(n) {
    if (et_is_node(n)) {
      if (n$t %in% c("Para", "Plain")) out <<- c(out, et_inline_text(n$c))
      if (n$t == "Header") out <<- c(out, et_inline_text(n$c[[3]]))
      if (is.list(n$c)) walk(n$c)
    } else if (is.list(n)) {
      for (m in n) walk(m)
    }
  }
  walk(x$blocks)
  out
}

test_that("OQ-EXPORT-060 | author text with Markdown and HTML characters is shown as written and cannot change the document's structure | REQ-EXPORT-040", {
  dir <- qa_tempdir()
  hostile <- file.path(dir, "hostile.md")
  plain <- file.path(dir, "plain.md")
  write_dta(et_text_dta(et_hostile_text), file = hostile, format = "md", quiet = TRUE)
  write_dta(et_text_dta(et_plain_text), file = plain, format = "md", quiet = TRUE)
  h <- et_pandoc_json(hostile)
  p <- et_pandoc_json(plain)
  hs <- et_structure(h)

  qa_step(
    "the document has the structure of the one with plain author text, node for node",
    et_structure(p), hs
  )
  # Headings, from REQ-EXPORT-007's chapter list and this fixture: the
  # document name; Contents and the chapters 1 Approval and Signatures,
  # 2 Document Information (the fixture has a document header), 3 Study,
  # 4 Parties, 5 Process Information, 6 Agreement Sections, 7 Datasets;
  # 4.1 Supplier, 5.1 Transmission Details, 6.1 the clause, 7.1 the dataset;
  # 7.1.1 Files, 7.1.2 Column Specifications, 7.1.3 Validation Rules; and
  # at level 5 (REQ-EXPORT-042) the "File format" heading of the one CSV
  # file and the heading of the one rule.
  levels <- sub("^Header", "", hs[startsWith(hs, "Header")])
  qa_step(
    "headings per level",
    c(`1` = 1L, `2` = 8L, `3` = 4L, `4` = 3L, `5` = 2L, `6` = 0L),
    vapply(c(`1` = "1", `2` = "2", `3` = "3", `4` = "4", `5` = "5", `6` = "6"), function(l) sum(levels == l), integer(1))
  )
  for (kind in c("CodeBlock", "Code", "Math", "BlockQuote", "OrderedList", "RawBlock")) {
    qa_step(paste0("no ", kind, " anywhere"), 0L, sum(hs == kind))
  }
  # The only italics are the type of the one rule (REQ-EXPORT-042); the
  # author's asterisks and underscores make none.
  qa_step("exactly one Emph, the rule type", 1L, sum(hs == "Emph"))
  qa_step(
    "no raw HTML other than the line breaks inside table cells",
    character(0), unique(setdiff(hs[startsWith(hs, "RawInline:")], "RawInline:<br>"))
  )
  qa_step("one horizontal rule, the footer's", 1L, sum(hs == "HorizontalRule"))
  qa_check(
    "every table row has as many cells as its table has columns",
    all(vapply(hs[startsWith(hs, "Table:")], function(s) {
      n <- as.integer(sub("^Table:([0-9]+) .*$", "\\1", s))
      all(as.integer(strsplit(sub("^.* cols:", "", s), ",", fixed = TRUE)[[1]]) == n)
    }, logical(1)))
  )

  texts <- et_block_texts(h)
  single <- et_hostile_text[c(
    "title", "contact", "role", "org", "label", "col_description", "clause_title",
    "clause_text", "method", "purpose", "ds_name"
  )]
  for (nm in names(single)) {
    qa_check(
      paste0("the ", nm, " text is shown as written"),
      any(grepl(single[[nm]], texts, fixed = TRUE)), single[[nm]]
    )
  }
  qa_check("the pattern is shown as written", any(grepl(et_hostile_text$pattern, texts, fixed = TRUE)))
  qa_check("the permitted value is shown as written", any(grepl(et_hostile_text$value, texts, fixed = TRUE)))
  qa_check(
    "the rule's text value is shown as written, in typographic quotes",
    any(grepl(et_q(et_hostile_text$rule_value), texts, fixed = TRUE))
  )
  qa_check("the header's lines are shown as written", "# Header line\n- not a list\n> not a quote" %in% texts)
  qa_check(
    "the dataset description's paragraphs are shown as written",
    all(c("1. not a list", "---", "```\nnot code\n```") %in% texts)
  )

  # The links of the Contents list reach the heading whose text they show.
  heads <- list()
  for (b in h$blocks) {
    if (identical(b$t, "Header")) heads[[b$c[[2]][[1]]]] <- et_inline_text(b$c[[3]])
  }
  contents <- match("Contents", vapply(h$blocks, function(b) if (identical(b$t, "Header")) et_inline_text(b$c[[3]]) else "", ""))
  links <- list()
  walk <- function(n) {
    if (et_is_node(n) && identical(n$t, "Link")) {
      links[[length(links) + 1L]] <<- list(text = et_inline_text(n$c[[2]]), target = n$c[[3]][[1]])
    } else if (is.list(n)) {
      for (m in n) walk(m)
    }
  }
  walk(h$blocks[[contents + 1L]])
  qa_step("the Contents list has a link per chapter of the first two levels", 11L, length(links))
  qa_step(
    "each link's target is the id pandoc gives the heading it names",
    vapply(links, function(l) l$text, ""),
    vapply(links, function(l) heads[[sub("^#", "", l$target)]] %||% NA_character_, "")
  )
  qa_check(
    "the dataset heading keeps its characters in the Contents list",
    any(vapply(links, function(l) grepl(et_hostile_text$ds_name, l$text, fixed = TRUE), logical(1)))
  )
})

test_that("OQ-EXPORT-061 | include_file_specs, include_rules and include_signatures act alike in Word and Markdown | REQ-EXPORT-041 REQ-EXPORT-010", {
  ds <- et_dta()[["clinical_data"]]
  dir <- qa_tempdir()
  signers <- list(list(name = "Ann Example", role = "Reviewer", organization = "Example Org"))

  # Expected chapter lists, from REQ-EXPORT-010 and REQ-EXPORT-041.
  cases <- list(
    all = list(
      args = list(include_signatures = TRUE, include_file_specs = TRUE, include_rules = TRUE, signature_list = signers),
      chapters = c("Approval & Signatures", "Description", "Files", "Column Specifications", "Validation Rules")
    ),
    none = list(
      args = list(include_signatures = FALSE, include_file_specs = FALSE, include_rules = FALSE, signature_list = signers),
      chapters = c("Description", "Column Specifications")
    ),
    no_files = list(
      args = list(include_file_specs = FALSE, signature_list = signers),
      chapters = c("Approval & Signatures", "Description", "Column Specifications", "Validation Rules")
    ),
    no_rules = list(
      args = list(include_rules = FALSE),
      chapters = c("Description", "Files", "Column Specifications")
    )
  )
  for (case in names(cases)) {
    cfg <- cases[[case]]
    docx <- file.path(dir, paste0(case, ".docx"))
    md <- file.path(dir, paste0(case, ".md"))
    do.call(write_dataset_metadata, c(list(ds, file = docx, quiet = TRUE), cfg$args))
    do.call(write_dataset_metadata, c(list(ds, file = md, format = "md", quiet = TRUE), cfg$args))

    qa_step(paste0(case, ": Word chapters"), cfg$chapters, et_word_headings(docx)$title)
    heads <- et_md_headings(et_md_lines(md))
    heads <- heads[nzchar(heads$number), , drop = FALSE]
    # The Markdown approval heading spells the "&" out (REQ-EXPORT-041).
    md_chapters <- sub("Approval & Signatures", "Approval and Signatures", cfg$chapters, fixed = TRUE)
    qa_step(
      paste0(case, ": Markdown chapters, numbered without gaps"),
      paste(seq_along(md_chapters), md_chapters), paste(heads$number, heads$title)
    )
    if ("Approval & Signatures" %in% cfg$chapters) {
      sig <- et_md_table(et_md_lines(md), c("Organization", "Name", "Role", "Signature", "Date"))
      qa_step(paste0(case, ": the Markdown approval table names the signature_list entry"), c("Example Org", "Ann Example", "Reviewer"), unname(sig[1, 1:3]))
      word_sig <- et_docx_table(docx, "Organization")
      qa_step(paste0(case, ": and so does the Word one"), c("Example Org", "Ann Example", "Reviewer"), unname(unlist(word_sig[2, 1:3])))
    }
  }
})

test_that("OQ-EXPORT-062 | a template export to a path relative to the working directory writes the same document as the absolute form | REQ-EXPORT-016 REQ-EXPORT-014", {
  dir <- normalizePath(qa_tempdir())
  template <- et_write_template("Title: {DTA_TITLE}", dir)

  # The absolute form of the path works, and is the behaviour the relative
  # form should match.
  absolute <- file.path(dir, "absolute.docx")
  export_with_template(et_dta(), template = template, output = absolute, quiet = TRUE, fallback = FALSE)
  qa_step("with an absolute path the filled document is written", "Title: Clinical Data Specification", qa_docx_text(absolute))

  # The same call with a path relative to the working directory names the
  # same file as its absolute form.
  withr::with_dir(dir, export_with_template(
    et_dta(),
    template = template, output = "relative.docx", quiet = TRUE, fallback = FALSE
  ))
  qa_step(
    "with a path relative to the working directory the filled document is written there",
    "Title: Clinical Data Specification", qa_docx_text(file.path(dir, "relative.docx"))
  )
})

# ---- Markdown: links, locale-independent anchors, footer, rule headings -------
# (REQ-EXPORT-040, REQ-EXPORT-042). pandoc reads each file independently of
# the package; every expected value is written from the requirement text and
# the fixture.

# Every link of a pandoc tree: its shown text and its target.
et_pandoc_links <- function(tree) {
  links <- list()
  walk <- function(n) {
    if (et_is_node(n) && identical(n$t, "Link")) {
      links[[length(links) + 1L]] <<- c(text = et_inline_text(n$c[[2]]), target = n$c[[3]][[1]])
    } else if (is.list(n)) {
      for (m in n) walk(m)
    }
  }
  walk(tree$blocks)
  if (length(links) == 0L) {
    return(data.frame(text = character(0), target = character(0), stringsAsFactors = FALSE))
  }
  as.data.frame(do.call(rbind, links), stringsAsFactors = FALSE)
}

# Every heading of a pandoc tree: level, id and text, in document order.
et_pandoc_headings <- function(tree) {
  heads <- Filter(function(b) identical(b$t, "Header"), tree$blocks)
  data.frame(
    level = vapply(heads, function(b) as.integer(b$c[[1]]), integer(1)),
    id = vapply(heads, function(b) b$c[[2]][[1]], character(1)),
    text = vapply(heads, function(b) et_inline_text(b$c[[3]]), character(1)),
    stringsAsFactors = FALSE
  )
}

test_that("OQ-EXPORT-063 | web and e-mail addresses in author text are links showing the address as written | REQ-EXPORT-040", {
  # Addresses with characters Markdown would otherwise escape ("_", "&"),
  # each in a sentence whose punctuation follows it directly.
  url <- "https://www.genenames.org/tools?q=a_b&x=1"
  mail <- "data_desk@example.com"
  ftp <- "ftp://files.example.org/data_v1/"
  contact_mail <- "john_doe@example.org"
  col_description <- paste0("See the HGNC database (", url, "). Mail ", mail, ", then stop.")
  clause <- paste0("Files are also mirrored at ", ftp, ".")
  dta <- DTA(
    metadata = DTAMetaData(
      title = "Link test", version = "1.0",
      supplier = list(
        affiliation = list(name = "Org"),
        contacts = list(list(name = "John Doe", role = "Lead", email = contact_mail))
      ),
      sections = list(mirror = list(title = "Mirror", text = clause))
    ),
    datasets = list(DTADataSetTabular(
      id = "links",
      specs = DTAColumnSpecCollection(columns = list(
        GENE = DTAColumnSpec(id = "GENE", type = "SAS Char", nullable = TRUE, description = col_description)
      ))
    ))
  )
  dir <- qa_tempdir()
  out <- file.path(dir, "links.md")
  write_dta(dta, file = out, format = "md", quiet = TRUE)
  tree <- et_pandoc_json(out)

  links <- et_pandoc_links(tree)
  external <- links[!startsWith(links$target, "#"), , drop = FALSE]
  expected <- data.frame(
    text = c(contact_mail, ftp, url, mail),
    target = c(paste0("mailto:", contact_mail), ftp, url, paste0("mailto:", mail)),
    stringsAsFactors = FALSE
  )
  ord <- order(external$text)
  got <- external[ord, , drop = FALSE]
  rownames(got) <- NULL
  want <- expected[order(expected$text), , drop = FALSE]
  rownames(want) <- NULL
  qa_step("every address is a link to itself, showing the address as written, and nothing else is", want, got)

  texts <- et_block_texts(tree)
  qa_check(
    "the column description reads as written, the closing parenthesis and full stop outside the link",
    any(grepl(col_description, texts, fixed = TRUE)), col_description
  )
  qa_check("the clause reads as written, the full stop outside the link", clause %in% texts, clause)
  raw <- et_md_lines(out)
  for (address in c(url, mail, ftp, contact_mail)) {
    qa_check(
      paste0("the file holds '", address, "' unescaped"),
      any(grepl(address, raw, fixed = TRUE))
    )
  }
})

test_that("OQ-EXPORT-064 | the Contents anchors do not depend on the session's LC_CTYPE, also for a heading with letters outside ASCII | REQ-EXPORT-040 REQ-EXPORT-007", {
  # "Ubersicht Daten" with U+00DC (U with diaeresis) for the U: an upper-case
  # letter outside ASCII, which every reader lower-cases to U+00FC whatever
  # its own locale.
  name <- paste0(intToUtf8(0xDC), "bersicht Daten")
  dta <- DTA(
    metadata = DTAMetaData(title = "Locale test", version = "1.0", header = "Org"),
    datasets = list(DTADataSetTabular(
      id = "ue_set", name = name,
      specs = DTAColumnSpecCollection(columns = list(
        ID = DTAColumnSpec(id = "ID", type = "SAS Char", length = 4, nullable = FALSE)
      ))
    ))
  )
  available <- function(loc) {
    old <- Sys.getlocale("LC_CTYPE")
    on.exit(suppressWarnings(Sys.setlocale("LC_CTYPE", old)), add = TRUE)
    nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", loc)))
  }
  utf8 <- Filter(available, c("C.UTF-8", "C.utf8", "en_US.UTF-8", "en_US.utf8", "English_United States.utf8"))
  if (length(utf8) == 0L) {
    testthat::skip("no UTF-8 LC_CTYPE locale installed to compare with the C locale")
  }
  qa_check("the two LC_CTYPE locales compared are recorded", TRUE, detail = c("C", utf8[[1]]))

  dir <- qa_tempdir()
  in_c <- file.path(dir, "ctype-c.md")
  in_utf8 <- file.path(dir, "ctype-utf8.md")
  withr::with_locale(c(LC_CTYPE = "C"), write_dta(dta, file = in_c, format = "md", quiet = TRUE))
  withr::with_locale(c(LC_CTYPE = utf8[[1]]), write_dta(dta, file = in_utf8, format = "md", quiet = TRUE))
  qa_check("the two files are byte-identical", identical(et_raw(in_c), et_raw(in_utf8)))

  # Chapters: 1 Document Information (the document header), 2 Datasets,
  # 2.1 the dataset. GitHub's anchor: lower case, "(" and ")" dropped, each
  # space a "-".
  toc <- et_md_toc(et_md_lines(in_c))
  entry <- paste0("2.1 ", name, " (ue_set)")
  qa_step(
    "written under LC_CTYPE=C, the dataset's Contents link has the anchor GitHub computes",
    paste0("21-", intToUtf8(0xFC), "bersicht-daten-ue_set"),
    toc$target[match(entry, toc$text)]
  )

  tree <- et_pandoc_json(in_c)
  heads <- et_pandoc_headings(tree)
  links <- et_pandoc_links(tree)
  internal <- links[startsWith(links$target, "#"), , drop = FALSE]
  qa_step("the Contents list links the three chapters", c("1 Document Information", "2 Datasets", entry), internal$text)
  qa_step(
    "and every link reaches the heading it names, as pandoc reads the file",
    internal$text,
    heads$text[match(sub("^#", "", internal$target), heads$id)]
  )
})

test_that("OQ-EXPORT-065 | the Markdown footer names title, version and date, the template only when there is one, and never the package | REQ-EXPORT-040", {
  dir <- qa_tempdir()
  version <- as.character(utils::packageVersion("DTAtools"))
  dot <- paste0(" ", intToUtf8(0xB7), " ")
  footer <- function(lines) {
    rule <- max(which(lines == "---"))
    rest <- lines[seq.int(rule + 1L, length(lines))]
    rest[nzchar(rest)]
  }
  no_package <- function(lines) !any(grepl("DTAtools", lines, fixed = TRUE)) && !any(grepl(version, lines, fixed = TRUE))

  # From inst/extdata/clinical_dta.yaml: title, version 0.1, date 2024-06-19;
  # no template.
  plain <- file.path(dir, "plain.md")
  write_dta(et_dta(), file = plain, format = "md", quiet = TRUE)
  lines <- et_md_lines(plain)
  qa_step(
    "write_dta: after the closing rule, one line: title, version and date",
    paste0("Clinical Data Specification", dot, "Version 0.1", dot, "2024-06-19"),
    et_md_unescape(footer(lines))
  )
  qa_check("write_dta: the file names neither the package nor its version", no_package(lines))
  qa_check("write_dta: and no built-in layout", !any(grepl("Built-in layout", lines, fixed = TRUE)))

  # The same transfer created from a template: a second footer line naming it.
  tpl <- et_dta()
  meta <- tpl@metadata
  meta@template <- list(id = "example_tpl", version = "2.1")
  tpl@metadata <- meta
  with_tpl <- file.path(dir, "template.md")
  write_dta(tpl, file = with_tpl, format = "md", quiet = TRUE)
  tpl_footer <- et_md_unescape(footer(et_md_lines(with_tpl)))
  qa_step("write_dta with a template: two footer lines", 2L, length(tpl_footer))
  qa_step(
    "the first still title, version and date",
    paste0("Clinical Data Specification", dot, "Version 0.1", dot, "2024-06-19"), tpl_footer[[1]]
  )
  qa_check(
    "the second names the template and its version",
    length(tpl_footer) == 2L && grepl("example_tpl", tpl_footer[[2]], fixed = TRUE) &&
      grepl("2.1", tpl_footer[[2]], fixed = TRUE),
    detail = tpl_footer
  )
  qa_check("and the file still names neither the package nor its version", no_package(et_md_lines(with_tpl)))

  # The dataset document: one line, its title; the fixture's dataset records
  # no template.
  ds_md <- file.path(dir, "dataset.md")
  write_dataset_metadata(et_dta()[["clinical_data"]], file = ds_md, format = "md", quiet = TRUE)
  ds_lines <- et_md_lines(ds_md)
  qa_step(
    "write_dataset_metadata: after the closing rule, one line: the document's title",
    "Dataset Specification: Clinical data table (clinical_data)",
    et_md_unescape(footer(ds_lines))
  )
  qa_check("write_dataset_metadata: the file names neither the package nor its version", no_package(ds_lines))
})

test_that("OQ-EXPORT-066 | every rule has its own heading with an anchor, its type in italics beneath; the reading guide appears once | REQ-EXPORT-042", {
  csv <- function(name) list(DTAFileCSV(filename = name))
  spec <- function(rules) {
    DTAColumnSpecCollection(
      columns = list(
        X = DTAColumnSpec(id = "X", type = "SAS Char", length = 4, nullable = TRUE),
        N = DTAColumnSpec(id = "N", type = "SAS Num", nullable = TRUE)
      ),
      rules = rules
    )
  }
  # The first rule's id is the text of the second dataset's chapter heading
  # ("2.2 b_set" reads "22-b_set" as an anchor), and it comes first in the
  # document: GitHub gives the rule heading the anchor and the chapter
  # "22-b_set-1", which the Contents list must use.
  a_set <- DTADataSetTabular(
    id = "a_set", files = csv("a.csv"),
    specs = spec(list(
      DTARuleColUnique(id = "22-b_set", columns = "X"),
      DTARuleColRange(id = "r_range", columns = "N", min = 1, max = 2)
    ))
  )
  b_set <- DTADataSetTabular(
    id = "b_set", files = csv("b.csv"),
    specs = spec(list(DTARuleColUnique(id = "b_unique", columns = "X")))
  )
  dta <- DTA(
    metadata = DTAMetaData(title = "Rule headings", version = "1.0", header = "Org"),
    datasets = list(a_set = a_set, b_set = b_set)
  )
  dir <- qa_tempdir()
  out <- file.path(dir, "rules.md")
  write_dta(dta, file = out, format = "md", quiet = TRUE)
  lines <- et_md_lines(out)
  heads <- et_md_headings(lines)

  # Level 5: per dataset the File format heading in its Files chapter, then
  # its rules, one heading each.
  qa_step(
    "the level-5 headings: File format, the rules of a_set, File format, the rule of b_set",
    c("File format", "22-b_set", "r_range", "File format", "b_unique"),
    heads$title[heads$level == 5L]
  )
  numbered <- heads[nzchar(heads$number), , drop = FALSE]
  qa_step(
    "each one under the chapter it belongs to",
    c("2.1.1 Files", "2.1.3 Validation Rules", "2.1.3 Validation Rules", "2.2.1 Files", "2.2.3 Validation Rules"),
    vapply(which(heads$level == 5L), function(i) {
      above <- which(nzchar(heads$number) & seq_len(nrow(heads)) < i)
      last <- above[[length(above)]]
      paste(heads$number[[last]], heads$title[[last]])
    }, character(1))
  )
  qa_check("no numbered heading is deeper than level 4", all(numbered$level <= 4L))

  # Beneath each rule heading, the type in italics (the specification's
  # labels): Unique, Range, Unique.
  after <- vapply(c("##### 22-b\\_set", "##### r\\_range", "##### b\\_unique"), function(h) {
    rest <- lines[-seq_len(match(h, lines))]
    rest[nzchar(rest)][[1]]
  }, character(1))
  qa_step("each rule heading is followed by its type in italics", c("*Unique*", "*Range*", "*Unique*"), unname(after))

  # The reading guide: once, before the first rule heading, inside the first
  # Validation Rules chapter.
  guide <- which(lines == "**How to read the rules**")
  qa_step("the reading guide's title appears once", 1L, length(guide))
  qa_check(
    "between the first Validation Rules heading and the first rule heading",
    length(guide) == 1L && guide > match("#### 2.1.3 Validation Rules", lines) && guide < match("##### 22-b\\_set", lines)
  )
  qa_check("and is followed by its points as a bullet list", length(guide) == 1L && startsWith(lines[guide + 2L], "- "))

  # Anchors, as pandoc reads the file.
  tree <- et_pandoc_json(out)
  p_heads <- et_pandoc_headings(tree)
  qa_step(
    "each rule heading has its own anchor",
    c("22-b_set", "r_range", "b_unique"),
    p_heads$id[match(c("22-b_set", "r_range", "b_unique"), p_heads$text)]
  )
  qa_step("no two headings share an anchor", 0L, sum(duplicated(p_heads$id)))
  links <- et_pandoc_links(tree)
  internal <- links[startsWith(links$target, "#"), , drop = FALSE]
  qa_step(
    "the Contents link to 2.2 b_set is the anchor the chapter gets after the rule took 22-b_set",
    "#22-b_set-1", internal$target[match("2.2 b_set", internal$text)]
  )
  qa_step(
    "and every Contents link reaches the heading it names",
    internal$text, p_heads$text[match(sub("^#", "", internal$target), p_heads$id)]
  )

  # The dataset document: the same layout one chapter level higher, so rule
  # headings at level 3; the guide once.
  ds_out <- file.path(dir, "a_set.md")
  write_dataset_metadata(a_set, file = ds_out, format = "md", quiet = TRUE)
  ds_lines <- et_md_lines(ds_out)
  ds_heads <- et_md_headings(ds_lines)
  qa_step(
    "dataset document: level-3 headings File format and the two rules",
    c("File format", "22-b_set", "r_range"), ds_heads$title[ds_heads$level == 3L]
  )
  qa_step("dataset document: the reading guide appears once", 1L, sum(ds_lines == "**How to read the rules**"))

  # A document without rules has no reading guide.
  bare <- file.path(dir, "bare.md")
  write_dta(et_minimal_dta(), file = bare, format = "md", quiet = TRUE)
  qa_step("a document without rules has no reading guide", 0L, sum(grepl("How to read the rules", et_md_lines(bare), fixed = TRUE)))
})


# ---- Markdown escaping and missing values (REQ-EXPORT-043, REQ-EXPORT-044) ----
#
# Expected strings are built from the requirement text: a backslash before each
# listed character, entities for < and >, escaped list markers, non-breaking
# spaces for indentation. Where a piece of text sits in the document (a bold
# title line, a table cell, a paragraph) is REQ-EXPORT-040's business, so
# these tests look for the escaped text anywhere in the written lines.

et_md_written <- function(dta, name, ...) {
  out <- file.path(qa_tempdir(), name)
  write_dta(dta, file = out, format = "md", quiet = TRUE, overwrite = TRUE, ...)
  readLines(out, warn = FALSE, encoding = "UTF-8")
}

test_that("OQ-EXPORT-067 | every Markdown-significant character in a title is written escaped | REQ-EXPORT-043", {
  bs <- "\\"
  specials <- c("\\", "`", "*", "_", "{", "}", "[", "]", "#", "!", "~", "$", "|")
  for (ch in specials) {
    lines <- et_md_written(et_with_meta(title = paste0("a", ch, "b")), "esc.md")
    qa_check(
      paste0("'", ch, "' is preceded by a backslash"),
      any(grepl(paste0("a", bs, ch, "b"), lines, fixed = TRUE))
    )
  }
  lines <- et_md_written(et_with_meta(title = "x <z>"), "ent.md")
  qa_check("< and > become entities", any(grepl("x &lt;z&gt;", lines, fixed = TRUE)))
})

test_that("OQ-EXPORT-068 | list markers and indentation in narrative text cannot start Markdown structures | REQ-EXPORT-043", {
  bs <- "\\"
  nbsp <- " "
  lines <- et_md_written(
    et_with_meta(error_handling = "- a\n+ b\n1. c\n2) d\n    e\nplain - dash"),
    "lists.md"
  )
  start <- grep("Error Handling$", lines)
  start <- start[length(start)]
  # A line break inside a paragraph is written as a trailing backslash
  # (REQ-EXPORT-040's structure); it is not part of what is compared here.
  body <- sub("\\\\$", "", lines[(start + 2L):(start + 7L)])
  qa_step(
    "markers escaped, indentation became four non-breaking spaces, mid-line dash untouched",
    c(
      paste0(bs, "- a"), paste0(bs, "+ b"), paste0("1", bs, ". c"), paste0("2", bs, ") d"),
      paste0(strrep(nbsp, 4), "e"), "plain - dash"
    ),
    body
  )
  qa_check("no unescaped bullet line was written", !any(lines %in% c("- a", "+ b", "1. c")))
})

test_that("OQ-EXPORT-069 | text without special characters is written unchanged | REQ-EXPORT-043", {
  txt <- "Plain study title 2024, with words (and parentheses)."
  lines <- et_md_written(et_with_meta(title = txt, header = "Header text"), "plain.md")
  qa_check("title unchanged", any(grepl(txt, lines, fixed = TRUE)))
  qa_check("header unchanged", any(grepl("| Header text |", lines, fixed = TRUE)))
})

test_that("OQ-EXPORT-070 | transmission details and dataset name and description are written escaped | REQ-EXPORT-043", {
  bs <- "\\"
  lines <- et_md_written(et_with_meta(transmission = list(type = "sftp *fast* <b>")), "trans.md")
  qa_check(
    "transmission value escaped",
    any(grepl(paste0("sftp ", bs, "*fast", bs, "* &lt;b&gt;"), lines, fixed = TRUE))
  )

  ds <- et_dta()@datasets[[1]]
  S7::prop(ds, "name") <- "Set [1]"
  S7::prop(ds, "description") <- "Uses *stars* and _bars_"
  out <- file.path(qa_tempdir(), "ds.md")
  write_dataset_metadata(ds, file = out, format = "md", quiet = TRUE, overwrite = TRUE)
  dlines <- readLines(out, warn = FALSE, encoding = "UTF-8")
  qa_check("name escaped", any(grepl(paste0("Set ", bs, "[1", bs, "]"), dlines, fixed = TRUE)))
  qa_check(
    "description escaped",
    paste0("Uses ", bs, "*stars", bs, "* and ", bs, "_bars", bs, "_") %in% dlines
  )
})

test_that("OQ-EXPORT-071 | a missing metadata field is shown as (not specified) in the Markdown file, and so is an empty clause in every document | REQ-EXPORT-044", {
  lines <- et_md_written(et_with_meta(transmission = list(notification = NA_character_, frequency = "weekly")), "na.md")
  qa_check("the NA field reads (not specified)", any(grepl("^\\| Notification \\| \\(not specified\\) \\|$", lines, ignore.case = TRUE)))
  qa_check("a present sibling is unaffected", any(grepl("^\\| Frequency \\| weekly \\|$", lines, ignore.case = TRUE)))
  qa_check("the text NA is never written as a value", !any(grepl("\\| NA \\|", lines)))

  dir <- qa_tempdir()
  dta <- et_with_meta(sections = list(draft = list(title = "Unfinished clause", text = "")))
  after_heading <- function(text) text[[grep("Unfinished clause$", text) + 1L]]
  # Markdown has a blank line between the heading and its text.
  lines <- et_md_written(dta, "clause.md")
  headed <- lines[nzchar(lines)]
  headed <- headed[grep("^#+ .*Unfinished clause$", headed) + 0:1]
  qa_step("Markdown: the text under the clause's heading", "(not specified)", headed[[2]])
  word <- file.path(dir, "clause.docx")
  write_dta(dta, word, quiet = TRUE)
  qa_step("Word: the text under the clause's heading", "(not specified)", after_heading(officer::docx_summary(officer::read_docx(word))$text))
  filled <- file.path(dir, "clause-template.docx")
  export_with_template(dta, et_write_template("{AGREEMENT_SECTIONS}", dir), filled, quiet = TRUE)
  qa_step("template: the text under the clause's heading", "(not specified)", after_heading(officer::docx_summary(officer::read_docx(filled))$text))
})

test_that("OQ-EXPORT-072 | export_with_template keeps an existing output unless overwrite = TRUE | REQ-EXPORT-045", {
  dir <- qa_tempdir()
  template <- et_write_template("Title: {DTA_TITLE}", dir)
  out <- file.path(dir, "existing.docx")
  writeLines("original", out)

  refused <- tryCatch(
    {
      export_with_template(et_dta(), template, out, quiet = TRUE)
      FALSE
    },
    error = function(e) grepl("already exists", conditionMessage(e), fixed = TRUE)
  )
  qa_check("a call without overwrite aborts naming the existing file", refused)
  qa_step("the existing file is untouched", "original", readLines(out, warn = FALSE))

  export_with_template(et_dta(), template, out, quiet = TRUE, overwrite = TRUE)
  qa_step("overwrite = TRUE replaces it", "Title: Clinical Data Specification", qa_docx_text(out))
})

test_that("OQ-EXPORT-073 | a group condition on a column declared as a number is worded by the declared type, and an in test of an empty entry is not called unevaluable | REQ-EXPORT-036", {
  # Expected sentences from the notes of REQ-EXPORT-036 (and the wording block of
  # R/rulePhrasing.R). Rule r_ifonly uses every IF condition only as an IF;
  # rule r_left uses adult as an IF and as the left side of a constraint, so it
  # keeps the plain group wording. Columns: AGE a number, the others text. AGE
  # is declared SAS Num and so typed before a rule reads it: a value it cannot
  # represent is a missing one, and no other column of a condition can hold a
  # value that is not a number, so the exception of the IF wording does not occur.
  # (A specification that passes validation cannot compare numbers in a text
  # column, so the wording for text is pinned in the developer suite, where a
  # rule is described without specifications.)
  cols <- c("USUBJID", "AGE", "ARM", "GFSTAT")
  adult <- list(AGE = list(greater = 17))
  rules <- list(
    DTARuleGroupCondition(
      id = "r_ifonly", group_by = "USUBJID",
      conditions = list(
        adult = adult, mixed = list(AGE = list(greater = 17), ARM = list(equals = "ACTIVE")),
        consented = list(GFSTAT = list(equals = "Y"))
      ),
      constraints = list(
        list(type = "requires", id = "a", `if` = "adult", then = "consented"),
        list(type = "requires", id = "b", `if` = "mixed", then = "consented")
      )
    ),
    DTARuleGroupCondition(
      id = "r_left", group_by = "USUBJID",
      conditions = list(adult = adult, consented = list(GFSTAT = list(equals = "Y"))),
      constraints = list(
        list(type = "requires", id = "a", `if` = "adult", then = "consented"),
        list(type = "mutually_exclusive", id = "x", left = "adult", right = "consented")
      )
    ),
    DTARuleColCondition(
      id = "r_in", condition = list(ARM = list(equals = "ACTIVE")), then = list(GFSTAT = list(`in` = list(NULL)))
    ),
    DTARuleColCondition(
      id = "r_notin", condition = list(ARM = list(equals = "ACTIVE")), then = list(GFSTAT = list(not_in = list(NULL)))
    )
  )
  specs <- DTAColumnSpecCollection(
    columns = stats::setNames(lapply(cols, function(nm) {
      if (nm == "AGE") {
        DTAColumnSpec(id = nm, type = "SAS Num", nullable = TRUE)
      } else {
        DTAColumnSpec(id = nm, type = "SAS Char", length = 8, nullable = TRUE)
      }
    }), cols),
    rules = rules
  )
  dta <- DTA(datasets = list(DTADataSetTabular(id = "d", specs = specs, files = list())), metadata = DTAMetaData(title = "Rule wording", version = "1.0"))
  md <- file.path(qa_tempdir(), "rules.md")
  write_dta(dta, file = md, format = "md", quiet = TRUE)
  plain <- et_md_plain(readLines(md, warn = FALSE, encoding = "UTF-8"))

  # The lines under a rule's heading, up to the next heading.
  section <- function(id) {
    start <- match(paste("#####", id), plain)
    if (is.na(start)) {
      return(character(0))
    }
    rest <- plain[-seq_len(start)]
    stop_at <- which(grepl("^#", rest) | rest == "---")[1]
    if (is.na(stop_at)) rest else rest[seq_len(stop_at - 1L)]
  }
  has <- function(lines, text) any(grepl(text, lines, fixed = TRUE))

  s <- section("r_ifonly")
  qa_check("rule r_ifonly is in the document", length(s) > 0)
  qa_check(
    "IF-only, one column: a missing value does not meet the condition",
    has(s, "A row in which AGE is missing does not meet condition adult.")
  )
  qa_check(
    "IF-only, a value that cannot be read as the declared type counts as missing",
    has(s, "A value in AGE that cannot be read as its declared type is an import error and counts as missing.")
  )
  qa_check(
    "IF-only, two columns: a missing ARM does not meet the condition, with no exception for the typed AGE",
    has(s, "A row in which ARM is missing does not meet condition mixed.") &&
      !has(s, "unless another column of the condition holds a value that is not a number")
  )
  qa_check(
    "the THEN-only condition keeps the plain group wording for a missing value",
    has(s, "A row in which GFSTAT is missing does not meet condition consented.")
  )
  qa_check("and nothing says that a row is not checked", !has(s, "not checked"))

  l <- section("r_left")
  qa_check("rule r_left is in the document", length(l) > 0)
  qa_check(
    "a condition that is also a left side: a value that cannot be read as the declared type counts as missing",
    has(l, "A value in AGE that cannot be read as its declared type is an import error and counts as missing.")
  )
  qa_check("and has no IF wording", !has(l, "by itself keep the row"))

  for (id in c("r_in", "r_notin")) {
    r <- section(id)
    qa_check(sprintf("rule %s is in the document", id), length(r) > 0)
    qa_check(sprintf("%s: an in/not_in test of an empty entry is not called unevaluable", id), !has(r, "cannot be evaluated") && !has(r, "Problem:"))
    qa_check(sprintf("%s: it is worded as a list that holds only a missing entry", id), has(r, "one of the entries of a list that holds only a missing entry"))
  }
})

# ---- a matrix dataset in the document ------------------------------------------

# A matrix with header: No on its first row label, an at-least column count, a
# minimum row count and a Num cell with an open-ended range, a second matrix
# with an empty header text and exact counts, and a tabular dataset.
ex_matrix_dta <- function() {
  matrix <- dta_dataset_from_list(list(
    id = "gene_counts", type = "matrix", files = list(filename = "g.tsv", type = "tsv"),
    row_labels = list(
      list(id = "GENE_ID", header = FALSE, type = "SAS Char", nullable = FALSE),
      list(id = "GENE_NAME", header = "gene_name", type = "SAS Char", nullable = TRUE)
    ),
    matrix = list(
      columns = list(count = list(min = 1)),
      rows = list(key = "GENE_ID", count = list(min = 50000)),
      cells = list(type = "SAS Num", nullable = FALSE, range = list(min = 0), infinite = FALSE)
    )
  ))
  exact <- dta_dataset_from_list(list(
    id = "geno", type = "matrix", files = list(filename = "geno.tsv", type = "tsv"),
    row_labels = list(list(id = "SNP", header = "", type = "SAS Char", nullable = FALSE)),
    matrix = list(
      columns = list(count = 3),
      rows = list(count = list(min = 0, max = 10)),
      cells = list(type = "SAS Int", nullable = TRUE)
    )
  ))
  DTA(datasets = list(matrix, exact, create_example_DTADataSetTabular(1)))
}

# The text of the md document with markdown escapes removed.
ex_md_text <- function(dta, dir) {
  md <- tempfile(tmpdir = dir, fileext = ".md")
  write_dta(dta, file = md, format = "md", quiet = TRUE)
  gsub("\\", "", paste(readLines(md, warn = FALSE), collapse = "\n"), fixed = TRUE)
}

# The lines of the layout block that start with `label`.
ex_layout_lines <- function(text, label) {
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  lines[startsWith(lines, paste0("| ", label, " |"))]
}

# A one-matrix document whose layout is varied by the arguments, to compare what
# the layout block says under different declarations.
ex_layout_dta <- function(first_header = "", columns_extra = list(),
                          rows = list(count = list(min = 1)), cells = list(type = "SAS Num", nullable = FALSE),
                          count = list(min = 1)) {
  dta_dataset_from_list(list(
    id = "lay", type = "matrix", files = list(filename = "l.tsv", type = "tsv"),
    row_labels = list(
      list(id = "GENE_ID", header = first_header, type = "SAS Char", nullable = FALSE),
      list(id = "GENE_NAME", header = "gene_name", type = "SAS Char", nullable = TRUE)
    ),
    matrix = list(
      columns = c(list(count = count), columns_extra),
      rows = c(list(key = "GENE_ID"), rows), cells = cells
    )
  ))
}

# The value text of the layout line `label` of a one-matrix document.
ex_layout_value <- function(dataset, label, dir = qa_tempdir()) {
  text <- ex_md_text(DTA(datasets = list(dataset)), dir)
  ex_layout_lines(text, label)
}

test_that("OQ-EXPORT-074 | write_dta md renders a matrix's row-label table and one layout block per matrix, with the contract stated | REQ-EXPORT-046 REQ-EXPORT-003", {
  dir <- qa_tempdir()
  text <- ex_md_text(ex_matrix_dta(), dir)

  qa_step("one row-label heading per matrix dataset", 2L, lengths(regmatches(text, gregexpr("Row label columns", text, fixed = TRUE))))
  qa_step("one layout heading per matrix dataset", 2L, lengths(regmatches(text, gregexpr("Matrix layout", text, fixed = TRUE))))
  qa_step(
    "the row-label columns are in the table, in the order written",
    TRUE, grepl("| GENE_ID | SAS Char | No |\n| GENE_NAME | SAS Char | Yes |", text, fixed = TRUE)
  )

  # First matrix: header: No then gene_name, key GENE_ID, rows at least 50000,
  # Num cell, not nullable, range min 0 with the upper side open, infinite no.
  first <- function(label) ex_layout_lines(text, label)[[1]]
  qa_step("the header line names the declared header text", TRUE, grepl("gene_name", first("Header line"), fixed = TRUE))
  qa_step("the layout states the file layout, with the row-label columns in file order", TRUE, grepl("GENE_ID, GENE_NAME", first("File layout"), fixed = TRUE))
  qa_step("the row count is worded as a lower bound", "| Data rows | at least 50000 |", first("Data rows"))
  qa_step("the row key is named", TRUE, grepl("GENE_ID", first("Row key"), fixed = TRUE))
  qa_step("the cell type is stated", TRUE, grepl("SAS Num", first("Cell type"), fixed = TRUE))
  qa_step("the range is worded as a lower bound", "| Cell range | at least 0 |", first("Cell range"))

  # Second matrix: no range and no infinite setting are declared.
  qa_step(
    "a range and an infinite setting that are not declared are not shown for it",
    c(1L, 1L), c(length(ex_layout_lines(text, "Cell range")), length(ex_layout_lines(text, "Infinite values")))
  )
  second_cols <- ex_layout_lines(text, "Data columns")[[2]]
  qa_step("an exact count is worded as exact", "| Data columns | exactly 3 |", second_cols)
  second_rows <- ex_layout_lines(text, "Data rows")[[2]]
  qa_step("an upper-bounded row count is worded as an upper bound", "| Data rows | at most 10 |", second_rows)
  qa_step("no row of the layout is named Header corner", 0L, length(ex_layout_lines(text, "Header corner")))

  plain <- ex_md_text(et_dta(), dir)
  qa_step(
    "a document with no matrix has neither heading",
    c(FALSE, FALSE),
    c(grepl("Row label columns", plain, fixed = TRUE), grepl("Matrix layout", plain, fixed = TRUE))
  )
})

test_that("OQ-EXPORT-076 | the layout distinguishes a header line with no field from an empty one, a two-sided bound from a one-sided one, and nullable from not | REQ-EXPORT-046", {
  value <- function(ds, label) ex_layout_value(ds, label)[[1]]

  none <- value(ex_layout_dta(first_header = FALSE), "Header line")
  blank <- value(ex_layout_dta(first_header = ""), "Header line")
  qa_step("both header lines state the declared text", c(TRUE, TRUE), c(grepl("gene_name", none, fixed = TRUE), grepl("gene_name", blank, fixed = TRUE)))
  qa_step("no field and an empty text are stated differently", TRUE, !identical(none, blank))

  two <- value(ex_layout_dta(count = list(min = 4, max = 9)), "Data columns")
  qa_step("a two-sided count is worded N to M", "| Data columns | 4 to 9 |", two)
  low <- value(ex_layout_dta(count = list(min = 4)), "Data columns")
  qa_step("a lower bound alone is worded at least", "| Data columns | at least 4 |", low)
  qa_step("and differs from the two-sided count", TRUE, !identical(low, two))

  yes <- value(ex_layout_dta(cells = list(type = "SAS Num", nullable = TRUE)), "Missing cells")
  no <- value(ex_layout_dta(cells = list(type = "SAS Num", nullable = FALSE)), "Missing cells")
  qa_step("missing cells allowed and not allowed are stated differently", TRUE, !identical(yes, no))

  upper <- value(ex_layout_dta(cells = list(type = "SAS Num", nullable = FALSE, range = list(max = 7))), "Cell range")
  qa_step("an open lower side is worded at most", "| Cell range | at most 7 |", upper)
  closed <- value(ex_layout_dta(cells = list(type = "SAS Num", nullable = FALSE, range = list(min = 2, max = 7))), "Cell range")
  qa_step("and differs from the closed range, which is worded N to M with both ends included", "| Cell range | 2 to 7 (both included) |", closed)

  inf_no <- value(ex_layout_dta(cells = list(type = "SAS Num", nullable = FALSE, infinite = FALSE)), "Infinite values")
  inf_yes <- value(ex_layout_dta(cells = list(type = "SAS Num", nullable = FALSE, infinite = TRUE)), "Infinite values")
  qa_step("infinite values allowed and not allowed are stated differently", TRUE, !identical(inf_no, inf_yes))

  described <- ex_layout_dta(
    columns_extra = list(description = "Sample identifiers as sequenced"),
    cells = list(type = "SAS Num", nullable = FALSE, description = "Normalised read count")
  )
  text <- ex_md_text(DTA(datasets = list(described)), qa_tempdir())
  qa_step(
    "the data-column label and cell descriptions appear verbatim",
    c(TRUE, TRUE),
    c(grepl("Sample identifiers as sequenced", text, fixed = TRUE), grepl("Normalised read count", text, fixed = TRUE))
  )
})

test_that("OQ-EXPORT-075 | write_dta docx carries the row-label heading, the layout heading and the layout table | REQ-EXPORT-046", {
  qa_requires("officer")
  dir <- qa_tempdir()
  out <- file.path(dir, "matrix.docx")
  write_dta(ex_matrix_dta(), file = out, format = "docx", quiet = TRUE)
  text <- qa_docx_text(out)
  qa_step("the row-label heading", TRUE, grepl("Row label columns", text, fixed = TRUE))
  qa_step("the layout heading", TRUE, grepl("Matrix layout", text, fixed = TRUE))

  tables <- qa_docx_tables(out)
  layout <- Filter(function(t) "Header line" %in% t$col1, tables)
  qa_step("one layout table per matrix dataset", 2L, length(layout))
  first <- layout[[1]]
  qa_step(
    "the first layout table states the header line and the row bound",
    c(TRUE, "at least 50000"),
    c(
      grepl("gene_name", first$col2[first$col1 == "Header line"], fixed = TRUE),
      first$col2[first$col1 == "Data rows"]
    )
  )
})

test_that("OQ-EXPORT-077 | a column id with spaces, dots or a placeholder-like spelling appears exactly in the column table, in a template block and in a rule's wording | REQ-EXPORT-003 REQ-EXPORT-014 REQ-EXPORT-036", {
  dir <- qa_tempdir()
  # "{DTA_TITLE}" is a column id that is spelled like a placeholder of the
  # template language: nothing the export inserts may be replaced again.
  ids <- c("Subject ID", "Wt. (kg)", "{DTA_TITLE}")
  dta <- DTA(
    datasets = list(DTADataSetTabular(
      id = "ADSL",
      specs = DTAColumnSpecCollection(
        columns = list(
          `Subject ID` = DTAColumnSpec(id = "Subject ID", type = "SAS Char", length = 10, nullable = FALSE),
          `Wt. (kg)` = DTAColumnSpec(id = "Wt. (kg)", type = "SAS Num", nullable = TRUE),
          `{DTA_TITLE}` = DTAColumnSpec(id = "{DTA_TITLE}", type = "SAS Char", length = 10, nullable = TRUE)
        ),
        rules = list(DTARuleColRange(id = "wt_range", columns = "Wt. (kg)", range = c(0, 300)))
      )
    )),
    metadata = DTAMetaData(title = "Id Fixture", version = "1.0")
  )

  # REQ-EXPORT-003: the column table, in declaration order, id by id.
  out <- file.path(dir, "ids.docx")
  write_dta(dta, file = out, quiet = TRUE)
  tbl <- et_docx_table(out, "Variable Name")
  qa_check("the column specification table is found", !is.null(tbl))
  qa_step("each declared id is the first cell of its row, in declaration order", ids, tbl$col1[-1])

  # REQ-EXPORT-036: the rule's wording names the column by its exact id.
  rules <- et_docx_table(out, "Rule ID")
  qa_check("the rules table is found", !is.null(rules))
  qa_check(
    "the description of wt_range names the column Wt. (kg) exactly",
    grepl("Wt. (kg)", rules$col2[rules$col1 == "wt_range"], fixed = TRUE)
  )

  # REQ-EXPORT-014: a {COLUMN_SPECS:ADSL} block inserts the same cells, and the
  # id spelled like a placeholder is neither replaced nor reported unresolved.
  template <- et_write_template(c("Columns:", "{COLUMN_SPECS:ADSL}"), dir)
  filled <- file.path(dir, "ids_template.docx")
  warnings_seen <- character(0)
  withCallingHandlers(
    export_with_template(dta, template, filled, quiet = TRUE),
    warning = function(w) {
      warnings_seen <<- c(warnings_seen, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  block <- Filter(function(t) nrow(t) > 0 && "Subject ID" %in% t$col1, qa_docx_tables(filled))
  qa_check("the block holds the column table", length(block) == 1L)
  qa_step(
    "its first column holds each id exactly, {DTA_TITLE} included",
    ids, if (length(block) == 1L) block[[1]]$col1[-1] else character(0)
  )
  qa_check(
    "and no warning names {DTA_TITLE} as a placeholder left unresolved",
    !any(grepl("DTA_TITLE", warnings_seen, fixed = TRUE))
  )
})

# ---- columns_specs_from_word(): fixed Nullable words, id-less rows, quoted values --

# A Word file holding one table of `frame`, written with officer and flextable.
et_word_table <- function(frame, path) {
  doc <- flextable::body_add_flextable(officer::read_docx(), flextable::flextable(frame))
  print(doc, target = path)
  path
}

et_word_frame <- function(ids, nullable, description = rep("", length(ids))) {
  data.frame(
    id = ids, type = rep("SAS Char", length(ids)), length = rep("10", length(ids)),
    nullable = nullable, description = description,
    stringsAsFactors = FALSE
  )
}

test_that("OQ-EXPORT-083 | a nullable cell is read from a fixed yes list and no list, and any other text or an id-less row aborts naming it | REQ-EXPORT-018", {
  dir <- qa_tempdir()
  cols <- c("id", "type", "length", "nullable", "description")

  words <- c("Yes", "y", "TRUE", "no", "N", "False", "No (default)")
  ids <- paste0("C", seq_along(words))
  back <- columns_specs_from_word(et_word_table(et_word_frame(ids, words), file.path(dir, "words.docx")), colnames = cols)
  qa_step(
    "yes, y and true read as nullable, no, n and false as not, whatever the letter case",
    c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE),
    unname(vapply(back@columns, function(col) col@nullable, logical(1)))
  )

  # The word, then a bracket, punctuation or a space and a remark: words and
  # plain punctuation that name no answer and leave nothing to fill in.
  qualified <- c(
    "Yes!", "Yes. If consented", "Yes.", "Yes[optional]", "Yes)", "Y, if consented", "True; always",
    "Yes: see note", "Yes- confirmed", "Yes \u2013 confirmed", "Yes\u2014 confirmed", "Yes\u00a0(default)",
    "Yes (see note)", "Yes (only if consented)", "Yes, N.A. allowed",
    "No!", "No. Not applicable", "No[none]", "N: none", "False, never", "No\u00a0(default)", "no \u2014 never",
    "No."
  )
  back_q <- columns_specs_from_word(
    et_word_table(et_word_frame(paste0("Q", seq_along(qualified)), qualified), file.path(dir, "qualified.docx")),
    colnames = cols
  )
  qa_step(
    "a qualified yes reads as nullable and a qualified no as not nullable",
    c(rep(TRUE, 15L), rep(FALSE, 8L)),
    unname(vapply(back_q@columns, function(col) col@nullable, logical(1)))
  )

  # A word that runs on into another word or a code is on neither list; nor is
  # a cell that lists both choices, as a template does that was never filled in.
  for (bad in c(
    "maybe", "Ja", "1", "Yesterday", "N/A", "N-A", "N.A.", "y-axis", "No-go", "Y/N", "Nothing",
    "Y / N", "Yes / No", "Y or N", "N / A", "Yes | No", "No OR Yes",
    "Y, N", "Yes No", "Yes and No", "Yes (Y) / No (N)", "Yes - No", "Yes (TBD)", "Yes (?)",
    "Yes (to be confirmed)", "Yes TBC", "No, Yes", "Y \uff0f N",
    "Yes __ No __", "Yes (TBA)", "Yes No please select one", "Yes (Y / N)",
    # boxes, dots and blanks still to be filled in
    "Yes \u2610 (No \u2610)", "Yes [ ] (No [ ])", "Yes ... (No ...)", "Yes \u2610", "Yes \uf0a8", "Yes ____",
    # a remark that names an answer
    "Yes (if DTHFL = N)", "Yes (no date if ongoing)", "No (values Y/N)",
    # white space alone sets off no remark; still open, or an unfilled field
    "Yes mandatory", "No order", "Yes Nein", "Yes (pending)", "Yes (tick one)", "Yes (to be completed)",
    "Yes, FORMCHECKBOX", "Yes (delete one)", "Yes (circle one)", "Yes (specify)", "Yes (to be defined)"
  )) {
    path <- et_word_table(et_word_frame("X1", bad), file.path(dir, paste0("bad_", gsub("[^A-Za-z0-9]", "_", bad), ".docx")))
    cond <- tryCatch(columns_specs_from_word(path, colnames = cols), error = function(e) e)
    qa_check(
      sprintf("the cell '%s' aborts with class dta_word_import_error", bad),
      inherits(cond, "dta_word_import_error")
    )
    qa_check(
      sprintf("and the message names the column and the cell '%s'", bad),
      grepl("X1", conditionMessage(cond), fixed = TRUE) && grepl(bad, conditionMessage(cond), fixed = TRUE)
    )
  }
  told <- gsub("\\s+", " ", conditionMessage(cond))
  qa_check(
    "the message says what to write instead",
    grepl("Write Yes, Y or True, or No, N or False", told, fixed = TRUE) &&
      grepl("must not name Yes, No, Y, N, True or False", told, fixed = TRUE)
  )

  # A check box inserted from a symbol font is part of its cell, not dropped.
  path <- et_word_table(et_word_frame("S1", "SYMBOL"), file.path(dir, "symbol.docx"))
  unpacked <- file.path(dir, "symbol")
  utils::unzip(path, exdir = unpacked)
  xml <- file.path(unpacked, "word", "document.xml")
  doc <- xml2::read_xml(xml)
  text <- xml2::xml_find_first(doc, "//*[local-name()='t'][text()='SYMBOL']")
  box <- xml2::xml_add_sibling(text, "w:sym", .where = "before")
  xml2::xml_set_attr(box, "w:font", "Wingdings")
  xml2::xml_set_attr(box, "w:char", "F06F")
  xml2::xml_text(text) <- "Yes"
  xml2::write_xml(doc, xml)
  boxed <- file.path(dir, "boxed.docx")
  zip::zip(boxed, list.files(unpacked, recursive = TRUE, all.files = TRUE), root = unpacked)
  cond <- tryCatch(columns_specs_from_word(boxed, colnames = cols), error = function(e) e)
  qa_check("a box from a symbol font before Yes aborts with class dta_word_import_error", inherits(cond, "dta_word_import_error"))

  # The same box after an id is no part of the id.
  path <- et_word_table(et_word_frame("S1", "Yes"), file.path(dir, "symbol_id.docx"))
  unpacked <- file.path(dir, "symbol_id")
  utils::unzip(path, exdir = unpacked)
  xml <- file.path(unpacked, "word", "document.xml")
  doc <- xml2::read_xml(xml)
  text <- xml2::xml_find_first(doc, "//*[local-name()='t'][text()='S1']")
  box <- xml2::xml_add_sibling(text, "w:sym", .where = "after")
  xml2::xml_set_attr(box, "w:font", "Wingdings")
  xml2::xml_set_attr(box, "w:char", "F06F")
  xml2::write_xml(doc, xml)
  marked <- file.path(dir, "marked.docx")
  zip::zip(marked, list.files(unpacked, recursive = TRUE, all.files = TRUE), root = unpacked)
  qa_step("the id beside a symbol is read as the id", "S1", names(columns_specs_from_word(marked, colnames = cols)@columns))

  # A row with other cells filled but no id is not dropped silently.
  idless <- et_word_frame(c("A1", "", "A3"), c("Yes", "Yes", "No"), c("", "an orphan row", ""))
  cond <- tryCatch(
    columns_specs_from_word(et_word_table(idless, file.path(dir, "idless.docx")), colnames = cols),
    error = function(e) e
  )
  qa_check("a row without an id but with other cells aborts with class dta_word_import_error", inherits(cond, "dta_word_import_error"))
  qa_check("and the message names row 2 below the header", grepl("Row 2 below the header of table", conditionMessage(cond), fixed = TRUE))
})

test_that("OQ-EXPORT-084 | permitted values with a separator, a quotation mark, an empty string, edge white space or a tab survive the Word table, and a line break or control character in a value is refused | REQ-EXPORT-019", {
  dir <- qa_tempdir()
  values <- c(
    "a; b", "say \"hi\"", "", " padded ", "plain", "\u2003em space",
    "c\td", "\tleading tab", "trailing tab\t", "\u00a0no-break"
  )
  specs <- DTAColumnSpecCollection(columns = list(
    V = DTAColumnSpec(id = "V", type = "SAS Char", length = 20, nullable = TRUE, values = values)
  ))
  path <- file.path(dir, "values.docx")
  export_specs_table(specs, file = path, quiet = TRUE)
  back <- columns_specs_from_word(path)
  qa_step(
    "the ten values, tabs among them, come back exactly as written, in order",
    values, unlist(back@columns$V@values, use.names = FALSE)
  )

  numbers <- DTAColumnSpecCollection(columns = list(
    N = DTAColumnSpec(id = "N", type = "SAS Num", nullable = TRUE, values = c(100000, 250000, 3.5, 1e15))
  ))
  path_n <- file.path(dir, "numbers.docx")
  export_specs_table(numbers, file = path_n, quiet = TRUE)
  qa_step(
    "numeric values are written in plain digits, never as 1e+05",
    c("100000", "250000", "3.5", "1000000000000000"),
    unlist(columns_specs_from_word(path_n)@columns$N@values, use.names = FALSE)
  )

  # A character no Word document can hold (a control character, U+FFFE, U+FFFF) is refused, as a line break is.
  for (control in c("\f", "\v", "\001", intToUtf8(0xFFFEL), intToUtf8(0xFFFFL))) {
    ctl <- DTAColumnSpecCollection(columns = list(
      V = DTAColumnSpec(id = "V", type = "SAS Char", length = 20, nullable = TRUE, values = c("one", paste0("x", control, "y")))
    ))
    cond_ctl <- tryCatch(
      export_specs_table(ctl, file = file.path(dir, "control.docx"), quiet = TRUE),
      error = function(e) e
    )
    qa_check(
      sprintf("a value holding U+%04X, which a Word document cannot hold, aborts with class dta_word_export_error", utf8ToInt(control)),
      inherits(cond_ctl, "dta_word_export_error")
    )
  }

  broken <- DTAColumnSpecCollection(columns = list(
    V = DTAColumnSpec(id = "V", type = "SAS Char", length = 20, nullable = TRUE, values = c("one", "two\nlines"))
  ))
  cond <- tryCatch(
    export_specs_table(broken, file = file.path(dir, "broken.docx"), quiet = TRUE),
    error = function(e) e
  )
  qa_check("a value holding a line break aborts with class dta_word_export_error", inherits(cond, "dta_word_export_error"))
})

test_that("OQ-EXPORT-088 | a number is written as the first of its roundings to 15, 16 and 17 significant digits that reads back as exactly the same double, in plain digits up to 25 characters, and a vector element by element | REQ-EXPORT-052 REQ-EXPORT-019 | tags: white-box", {
  qa_step("one hundred thousand", "100000", .format_scalar_value(1e5))
  qa_step("a number above 1e14", "1000000000000000", .format_scalar_value(1e15))
  qa_step("a fraction", "0.25", .format_scalar_value(0.25))
  qa_step("a numeric vector, joined by a comma and a space", "100000, 0.5", .format_scalar_value(c(1e5, 0.5)))
  qa_step("a logical vector, element by element", "Yes, No", .format_scalar_value(c(TRUE, FALSE)))
  qa_step(
    "a missing element, spelt as a missing metadata field",
    "Yes, (not specified)", .format_scalar_value(c(TRUE, NA))
  )
  table <- .column_specs_df(DTAColumnSpecCollection(columns = list(
    DOSE = DTAColumnSpec(id = "DOSE", type = "SAS Num", values = c(100000, 7)),
    AMT = DTAColumnSpec(id = "AMT", type = "SAS Num", examples = c(2500000))
  )))
  # A number whose plain digits would run past 25 characters keeps its exponent:
  # 1e-300 would otherwise end in "..." as 0.000...
  qa_step("a number of 302 plain digits keeps its exponent", "1e-300", .format_scalar_value(qa_exact_double("1e-300")))
  qa_step("a very large number keeps its exponent", "1e+40", .format_scalar_value(qa_exact_double("1e40")))
  # 12345678901234567890 is not a double; the double nearest to it is
  # 12345678901234567168, spaced 2048 from its neighbours. The first of the
  # 15-, 16- and 17-digit texts that reads back as that double is the 17-digit
  # one, 1.2345678901234567e19: 16
  # digits (1.234567890123457e19, 2832 away) lie closer to the neighbour.
  qa_step(
    "a whole number of 20 digits is written with the 17 digits that read back as its double",
    "12345678901234567000", .format_scalar_value(qa_exact_double("12345678901234567890"))
  )
  # 9999999999999998 is exactly a double (below 2^54 the doubles are 2 apart),
  # so its 16 digits are the text; 15 digits (1e16) would be another number.
  qa_step("a whole number of 16 digits stays", "9999999999999998", .format_scalar_value(qa_exact_double("9999999999999998")))
  # Whole numbers from 1e15 up are written by the same rule, not with every digit
  # the double holds. 2^60 is 1152921504606846976 (its neighbours are 128 below
  # and 256 above): 15 digits (1.15292150460685e18, 3024 away) do not read back as
  # it, 16 digits (1.152921504606847e18, 24 away) do. The double nearest to
  # 123456789012345678 is 123456789012345680 (spaced 16): 16 digits
  # (1.234567890123457e17, 20 away) are closer to its neighbour 123456789012345696,
  # 17 digits are the double itself.
  qa_step("a whole number of 19 digits is written with the 16 that read back as it, and zeros", "1152921504606847000", .format_scalar_value(2^60))
  qa_step(
    "a whole number of 18 digits is written with the 17 that read back as its double",
    "123456789012345680", .format_scalar_value(qa_exact_double("123456789012345678"))
  )
  # 0.1 + 0.2 is the double 0.3000000000000000444, not the double 0.3: 15 digits
  # (0.3) read back as the other one, 16 (0.3000000000000000) as well, 17 do not.
  qa_step("0.1 + 0.2 is not written as 0.3", "0.30000000000000004", .format_scalar_value(0.1 + 0.2))
  qa_step("a third", "0.3333333333333333", .format_scalar_value(1 / 3))
  qa_step("0.3 stays 0.3", "0.3", .format_scalar_value(0.3))
  # The limit is 25 characters, a sign counted: 1e23 is a 1 and 23 zeros (24
  # characters), 1e24 a 1 and 24 zeros (25), 1e25 would be 26 and keeps its
  # exponent, and so does -1e24, which is 26 with its sign.
  qa_step("a number of 24 plain characters is written plain", paste0("1", strrep("0", 23)), .format_scalar_value(qa_exact_double("1e23")))
  qa_step("a number of 25 plain characters is written plain", paste0("1", strrep("0", 24)), .format_scalar_value(qa_exact_double("1e24")))
  qa_step("a number of 26 plain characters keeps its exponent", "1e+25", .format_scalar_value(qa_exact_double("1e25")))
  qa_step("and the sign counts as a character", "-1e+24", .format_scalar_value(-qa_exact_double("1e24")))
  # The decimal point counts too: 1e-23 is "0." + 22 zeros + "1", 25 characters
  # (the 22 zeros and the 1 are the 23 places after the point), 1e-24 would be
  # 26 and keeps its exponent, and so does -1e-23, which is 26 with its sign.
  qa_step(
    "a fraction of 25 plain characters is written plain",
    paste0("0.", strrep("0", 22), "1"), .format_scalar_value(qa_exact_double("1e-23"))
  )
  qa_step("a fraction of 26 plain characters keeps its exponent", "1e-24", .format_scalar_value(qa_exact_double("1e-24")))
  qa_step("and the sign counts with the point", "-1e-23", .format_scalar_value(-qa_exact_double("1e-23")))
  qa_step("a numeric permitted value in the column table", "100000, 7", table[["Allowed Values / Pattern"]][1])
  qa_step("a numeric example in the column table", "Examples: 2500000", table[["Description"]][2])

  # The same rule in the documents themselves. 2^70 is 1180591620717411303424;
  # its 17 significant digits 1.1805916207174113e21 read back as it (the text
  # lies 3424 below it, and the doubles next to it are 131072 below and 262144
  # above), so it is written
  # 1180591620717411300000, 22 characters; 1e-300 and 1e+40 would take 302 and
  # 41 digits and keep their exponent.
  wide <- DTAColumnSpecCollection(columns = list(
    DOSE = DTAColumnSpec(id = "DOSE", type = "SAS Num", values = c(7, qa_exact_double("1e-300"), 2^70, 1e22)),
    LIM = DTAColumnSpec(id = "LIM", type = "SAS Num", values = c(qa_exact_double("1e-300"), qa_exact_double("1e40"), qa_exact_double("1e23"), 100000, 1)),
    AMT = DTAColumnSpec(id = "AMT", type = "SAS Num", examples = qa_exact_double("1e40")),
    BIG = DTAColumnSpec(
      id = "BIG", type = "SAS Num",
      values = c(qa_exact_double("12345678901234567890"), qa_exact_double("1234567890123456"), 7)
    ),
    LONG = DTAColumnSpec(id = "LONG", type = "SAS Char", length = 100000)
  ))
  dir <- qa_tempdir()
  ds <- DTADataSetTabular(id = "wide", specs = wide, files = list(DTAFileCSV(filename = "wide.csv")))
  out <- file.path(dir, "wide.docx")
  write_dataset_metadata(ds, file = out, quiet = TRUE)
  cells <- unlist(et_docx_table(out, "Variable Name"), use.names = FALSE)
  qa_step(
    "the column table of a real document writes the permitted values as the rule says",
    TRUE, "7, 1e-300, 1180591620717411300000, 10000000000000000000000" %in% cells
  )
  qa_step("and the example", TRUE, "Examples: 1e+40" %in% cells)
  # a length of a hundred thousand is the digits, not 1e+05, in the type cell
  # (the only SAS Char column of the table is LONG)
  qa_step(
    "the length of a column is written in plain digits in the real table",
    "SAS Char (100000)", grep("^SAS Char", cells, value = TRUE)
  )
  # 1e23 has one significant digit and 24 plain digits: written as a 1 and 23 zeros
  qa_step(
    "a column of 1e-300, 1e40, 1e23, 100000 and 1 reads so in the real table",
    TRUE, "1e-300, 1e+40, 100000000000000000000000, 100000, 1" %in% cells
  )
  # A whole number of 20 digits is written with the 17 digits that read back as
  # its double (not with the 12345678901234567168 the double holds), one of 16
  # digits with its 16.
  qa_step(
    "a column of a 20-digit and a 16-digit whole number reads so in the real table",
    TRUE, "12345678901234567000, 1234567890123456, 7" %in% cells
  )
  spec_file <- file.path(dir, "wide-specs.docx")
  export_specs_table(wide, file = spec_file, quiet = TRUE)
  qa_step(
    "the exported specifications table, read back, carries the same permitted values",
    c("7", "1e-300", "1180591620717411300000", "10000000000000000000000"),
    unlist(columns_specs_from_word(spec_file)@columns$DOSE@values, use.names = FALSE)
  )
  qa_step(
    "and so does the column of 1e-300, 1e40, 1e23, 100000 and 1",
    c("1e-300", "1e+40", "100000000000000000000000", "100000", "1"),
    unlist(columns_specs_from_word(spec_file)@columns$LIM@values, use.names = FALSE)
  )
  qa_step(
    "and so does the column of a 20-digit and a 16-digit whole number",
    c("12345678901234567000", "1234567890123456", "7"),
    unlist(columns_specs_from_word(spec_file)@columns$BIG@values, use.names = FALSE)
  )

  # The writer. Each of these numbers, the exotic ones too (1e23 is not exactly
  # representable, 1e25 and 1e-300 lie beyond what some parsers read), is written
  # as a text that a correctly rounded reader (arrow's) reads back as exactly the
  # number, whatever R's own parser would make of the text on the platform.
  exact <- c(
    qa_exact_double("9999999999999998"), 2^70, qa_exact_double("1e23"), 0.1 + 0.2, 1 / 3,
    qa_exact_double("12345678901234567890"), qa_exact_double("1e25"), qa_exact_double("1e-300")
  )
  exact_specs <- DTAColumnSpecCollection(columns = list(
    X = DTAColumnSpec(id = "X", label = "x", type = "SAS Num", length = 8, nullable = FALSE, values = exact)
  ))
  exact_file <- file.path(dir, "exact-specs.docx")
  export_specs_table(exact_specs, file = exact_file, quiet = TRUE)
  qa_step(
    "every number the table carries, read by a correctly rounded reader, is exactly the number written",
    exact, qa_exact_double(unlist(columns_specs_from_word(exact_file)@columns$X@values, use.names = FALSE))
  )
  # Values at and next to a power of two, built by arithmetic so that no parser
  # (R's, the C library's or a package's) stands between the number and the
  # expectation. The doubles just below a power of two lie half as far apart as
  # the doubles above it, so a 15- or 16-digit text can land on the power and
  # read back as it instead of as the double below. 2^594 is written with 17
  # digits: its 16-digit rounding, 6.483618076376551e+178 (the exact value is
  # 6.48361807637655149767e+178), is the double just below it, and the rule takes
  # the first rounding that reads back; the 16-digit text 6.483618076376552e+178
  # reads back as 2^594 too, but is not that rounding. The expected texts are
  # CPython's: the first of the %.14e, %.15e and %.16e of the exact value (fed as
  # its hexadecimal) that float() reads back as that value.
  edge <- c(
    (2 - 2^-52) * 2^651, (2 - 2^-52) * 2^-507, (2 - 2^-52) * 2^593, 2^594,
    (2 - 17 * 2^-52) * 2^-572
  )
  edge_name <- c(
    "the double just below 2^652", "the double just below 2^-506", "the double just below 2^594",
    "the power 2^594 itself", "the double 17 steps below 2^-571"
  )
  edge_text <- c(
    "1.868775676978051e+196", "4.773338067968132e-153", "6.483618076376551e+178",
    "6.4836180763765515e+178", "1.2938158758247e-172"
  )
  for (i in seq_along(edge)) {
    qa_step(sprintf("%s is written as the text that reads back as it", edge_name[i]), edge_text[i], .format_scalar_value(edge[i]))
  }
  # LIM-039: a double is written as the text of the double it holds. R's parser
  # reads the text 8.590808 on Windows as the double just below the correctly
  # rounded one (0x1.12e7e62dc6e2bp+3, arrow's reading; one step of 2^-49 in
  # [8, 16)), so a data cell 8.590808 holds the neighbour, and that neighbour is
  # written 8.590807999999999, where the correctly rounded double, from a binary
  # source or a YAML specification, is written 8.590808. Both doubles are built
  # without the machine's parser, so the steps are the same on every platform;
  # the texts are CPython's (the 15-digit rounding of the neighbour,
  # 8.59080800000000, reads back as the correctly rounded double, the 16-digit
  # one, 8.590807999999999, as the neighbour). The steps pin the writer's half:
  # no step observes the parser, so when a correctly rounded reader of data
  # files lands LIM-039 is closed by hand and these steps stay as writer steps.
  qa_step("LIM-039: the correctly rounded double of 8.590808 is written 8.590808", "8.590808", .format_scalar_value(qa_exact_double("8.590808")))
  qa_step(
    "LIM-039: the double just below it, which R's parser reads for 8.590808 on Windows, is written 8.590807999999999",
    "8.590807999999999", .format_scalar_value(qa_exact_double("8.590808") - 2^-49)
  )
  edge_specs <- DTAColumnSpecCollection(columns = list(
    X = DTAColumnSpec(id = "X", label = "x", type = "SAS Num", length = 8, nullable = FALSE, values = edge)
  ))
  edge_file <- file.path(dir, "edge-specs.docx")
  export_specs_table(edge_specs, file = edge_file, quiet = TRUE)
  edge_cells <- unlist(columns_specs_from_word(edge_file)@columns$X@values, use.names = FALSE)
  qa_step("the exported specifications table carries them as those texts", edge_text, edge_cells)
  qa_step(
    "and a correctly rounded reader reads those texts back as exactly those doubles",
    edge, qa_exact_double(edge_cells)
  )

  # The round trip through the Word table. A SAS Num column reads a permitted
  # value with R's as.numeric(), the reader of a data file, so only numbers
  # whose texts that parser reads exactly on Windows (run) go through it here,
  # and none of the decimals it misreads there (such as 8.590808; the steps on
  # "same text, same number" below use such texts, where both sides read with
  # as.numeric()). That is a limit of the parser, not of the table. Data
  # holding the very numbers a specification permits shows no finding against
  # the specification read back.
  safe <- c(
    qa_exact_double("9999999999999998"), 2^70, 0.1 + 0.2, 1 / 3,
    qa_exact_double("12345678901234567890"), 100000, qa_exact_double("0.00001")
  )
  safe_specs <- DTAColumnSpecCollection(columns = list(
    X = DTAColumnSpec(id = "X", label = "x", type = "SAS Num", length = 8, nullable = FALSE, values = safe)
  ))
  safe_file <- file.path(dir, "safe-specs.docx")
  export_specs_table(safe_specs, file = safe_file, quiet = TRUE)
  safe_ds <- DTADataSetTabular(
    id = "safe", specs = columns_specs_from_word(safe_file), files = list(DTAFileCSV(filename = "safe.csv")),
    tables = list(t1 = data.frame(X = safe))
  )
  safe_ds <- check(safe_ds, persist = FALSE, quiet = TRUE)
  qa_step(
    "data holding exactly the permitted numbers shows no finding against the table read back",
    0L, NROW(messages(safe_ds, as_tibble = FALSE))
  )
  # the control: a neighbour of one permitted number is a finding
  neighbour_ds <- DTADataSetTabular(
    id = "neighbour", specs = columns_specs_from_word(safe_file), files = list(DTAFileCSV(filename = "neighbour.csv")),
    tables = list(t1 = data.frame(X = c(safe[1:4], 0.3)))
  )
  neighbour_ds <- check(neighbour_ds, persist = FALSE, quiet = TRUE)
  neighbour_found <- messages(neighbour_ds, as_tibble = FALSE)
  qa_step(
    "a value that is 0.3 and not 0.1 + 0.2 is a finding, in the row that holds it",
    c("1", "5"), c(as.character(NROW(neighbour_found)), as.character(neighbour_found$row))
  )

  # Same text, same number (REQ-EXPORT-019): a permitted decimal typed into the
  # table and the same text in a data file are one number, because both are read
  # by as.numeric(). The decimals are the texts of the table; their doubles are
  # the correctly rounded readings (arrow's), which the writer writes back as
  # these very texts (8.590808 has 7 significant digits, 1.2938158758247e-172 is
  # 15 with the trailing zero left off, 1234.56789012345 is 15). A reader that
  # takes the table's texts by another parser than the data file's can differ
  # from it by one step on some texts, and then a delivery holding exactly the
  # permitted decimals gets a finding.
  decimals <- c("8.590808", "5.763849", "6.701349", "1.2938158758247e-172", "1234.56789012345")
  decimal_specs <- DTAColumnSpecCollection(columns = list(
    X = DTAColumnSpec(id = "X", label = "x", type = "SAS Num", length = 8, nullable = FALSE, values = qa_exact_double(decimals))
  ))
  decimal_file <- file.path(dir, "decimal-specs.docx")
  export_specs_table(decimal_specs, file = decimal_file, quiet = TRUE)
  qa_step(
    "the table carries the decimals as the texts they are",
    decimals, unlist(columns_specs_from_word(decimal_file)@columns$X@values, use.names = FALSE)
  )
  csv_findings <- function(texts, stream) {
    path <- file.path(dir, sprintf("decimals-%s-%d.csv", stream, length(texts)))
    writeLines(c("X", texts), path)
    delivered <- DTADataSetTabular(
      id = "decimals", specs = columns_specs_from_word(decimal_file), files = list(DTAFileCSV(filename = basename(path)))
    )
    delivered <- load_file(delivered, file = path, handler_index = 1, stream = stream)
    messages(check(delivered, persist = FALSE, quiet = TRUE), as_tibble = FALSE)
  }
  for (stream in c("never", "always")) {
    qa_step(
      sprintf("a CSV file (stream = \"%s\") holding the same texts shows no finding against the table: same text, same number", stream),
      0L, NROW(csv_findings(decimals, stream))
    )
  }
  # the control: the next decimal is a finding, in the row that holds it
  next_found <- csv_findings(c(decimals[1:3], "8.590809"), "never")
  qa_step(
    "and a decimal the table does not permit is a finding, in the row that holds it",
    c("1", "4"), c(as.character(NROW(next_found)), as.character(next_found$row))
  )
})

test_that("OQ-EXPORT-095 | a pattern comes back from the Word table unchanged or is refused, and rules are not in the table | REQ-EXPORT-056", {
  dir <- qa_tempdir()
  specs <- function(pattern, ...) {
    DTAColumnSpecCollection(columns = list(A = DTAColumnSpec(id = "A", type = "SAS Char", pattern = pattern, ...)))
  }
  path <- file.path(dir, "specs.docx")
  for (pattern in c("\"A\"", "'A'", "^a$|^b ", " ^A$", "^a;b$", "^[0-9]+$")) {
    export_specs_table(specs(pattern), path, overwrite = TRUE, quiet = TRUE)
    qa_step("the pattern is read back as written", pattern, columns_specs_from_word(path)@columns$A@pattern)
  }

  refused <- file.path(dir, "refused.docx")
  for (case in list(
    specs("^a\nb$"), specs("^a$", description = "not a #@values: line"), specs(NULL, description = "See #@values: A;B")
  )) {
    cond <- tryCatch(export_specs_table(case, refused, quiet = TRUE), error = function(e) e)
    qa_check("a text the cell cannot carry is refused by class", inherits(cond, "dta_word_export_error"))
    qa_check("and no file is written", !file.exists(refused))
  }

  ruled <- DTAColumnSpecCollection(
    columns = list(A = DTAColumnSpec(id = "A", type = "SAS Num")),
    rules = list(DTARuleColRange(id = "r", columns = "A", min = 0, max = 1))
  )
  export_specs_table(ruled, path, overwrite = TRUE, quiet = TRUE)
  qa_step("a collection with a rule comes back without one", 0L, length(columns_specs_from_word(path)@rules))
})
