qagreement_export_transmission <- function() {
  list(
    extent = paste0(
      "Deliver all cumulative records from the agreed collection period, including corrections ",
      "to previously delivered records and complete records for every scheduled and unscheduled visit. ",
      "The receiving team must receive the entire statement, including this final scope clause."
    ),
    scope = "All planned and unscheduled visits.",
    packaging = "One archive per delivery with a file inventory.",
    security = "Agreed secure channel",
    checksum = "Provide a SHA-256 digest for every payload.",
    test_requirements = "Use a synthetic sample before the first live delivery.",
    blinding_requirements = "Keep masked treatment assignments out of the transfer."
  )
}

qagreement_export_dta <- function() {
  DTA(
    metadata = DTAMetaData(
      title = "Agreement export probe",
      study = list(id = "DEMO-001", protocol_id = "P-02"),
      sections = list(
        z_scope = list(title = "Scope clause", text = "First paragraph.\n\nSecond paragraph."),
        a_review = list(title = "Review clause", text = "Keep {literal} text.")
      ),
      transmission = qagreement_export_transmission()
    ),
    datasets = list(DTADataSetTabular(
      id = "probe_data",
      specs = DTAColumnSpecCollection(columns = list(
        ROW = DTAColumnSpec(id = "ROW", type = "SAS Char")
      ))
    ))
  )
}

test_that("OQ-EXPORT-045 | default documents include study and ordered agreement clauses | REQ-EXPORT-033", {
  dta <- qagreement_export_dta()
  dir <- qa_tempdir()
  word <- file.path(dir, "agreement.docx")
  markdown <- file.path(dir, "agreement.md")
  write_dta(dta, file = word, format = "docx")
  write_dta(dta, file = markdown, format = "md")
  word_text <- qa_docx_text(word)
  markdown_text <- paste(readLines(markdown, warn = FALSE), collapse = "\n")
  for (format in c("docx", "md")) {
    text <- if (format == "docx") word_text else markdown_text
    for (value in c("DEMO-001", "P-02", "First paragraph.", "Second paragraph.", "Agreed secure channel")) {
      qa_check(paste(format, "retains", value), grepl(value, text, fixed = TRUE))
    }
    transmission <- qagreement_export_transmission()
    for (field in names(transmission)) {
      qa_check(
        paste(format, "retains the complete transmission statement", field),
        grepl(transmission[[field]], text, fixed = TRUE)
      )
    }
    # Both formats label the decisions for readers, with the same labels;
    # an absent decision is not shown under its label or its YAML key.
    for (flag in c("Test upload", "Blinded transfer", "test_upload", "blinded_transfer")) {
      qa_check(paste(format, "does not invent an absent decision", flag), !grepl(flag, text, fixed = TRUE))
    }
    # Markdown escapes the dataset id's `_`, Word shows it as written.
    dataset_id <- if (format == "md") "probe\\_data" else "probe_data"
    positions <- vapply(c("Scope clause", "Review clause", dataset_id), function(value) {
      regexpr(value, text, fixed = TRUE)[[1]]
    }, integer(1))
    qa_check(paste(format, "renders declared section order before datasets"), all(positions > 0L) && all(diff(positions) > 0L))
  }
  paragraphs <- qa_docx_summary(word)$text
  qa_check("Word retains separate narrative paragraphs", all(c("First paragraph.", "Second paragraph.") %in% paragraphs))
  qa_check("Markdown retains paragraph separation", grepl("First paragraph.\n\nSecond paragraph.", markdown_text, fixed = TRUE))

  dta@metadata@transmission <- c(
    qagreement_export_transmission(), list(test_upload = FALSE, blinded_transfer = FALSE)
  )
  false_word <- file.path(dir, "false-flags.docx")
  false_markdown <- file.path(dir, "false-flags.md")
  write_dta(dta, file = false_word, format = "docx")
  write_dta(dta, file = false_markdown, format = "md")
  summary <- qa_docx_summary(false_word)
  cells <- summary$text[summary$content_type == "table cell"]
  false_markdown_lines <- readLines(false_markdown, warn = FALSE, encoding = "UTF-8")
  word_labels <- c(test_upload = "Test upload", blinded_transfer = "Blinded transfer")
  for (flag in c("test_upload", "blinded_transfer")) {
    qa_step(paste("Word renders explicit FALSE as No for", flag), "No", cells[match(word_labels[[flag]], cells) + 1L])
    # A row of the Markdown "Item | Details" table, under the Word label (the
    # labels hold no character Markdown would escape).
    qa_check(
      paste("Markdown renders explicit FALSE as No for", flag),
      paste0("| ", word_labels[[flag]], " | No |") %in% false_markdown_lines
    )
  }
})

test_that("OQ-EXPORT-046 | custom layouts opt into study and agreement blocks | REQ-EXPORT-034", {
  dir <- qa_tempdir()
  template <- file.path(dir, "template.docx")
  output <- file.path(dir, "output.docx")
  doc <- officer::read_docx()
  for (token in c(
    "{STUDY_ID}", "{PROTOCOL_ID}", "{STUDY_TABLE}", "{AGREEMENT_SECTIONS}",
    "{PROCESS_INFORMATION}", "Test upload: [{TEST_UPLOAD}]", "Blinded transfer: [{BLINDED_TRANSFER}]"
  )) {
    doc <- officer::body_add_par(doc, token)
  }
  print(doc, target = template)
  dta <- qagreement_export_dta()
  export_with_template(dta, template = template, output = output, fallback = FALSE)
  text <- qa_docx_text(output)
  qa_check("study identifier resolves", grepl("DEMO-001", text, fixed = TRUE))
  qa_check("protocol identifier resolves", grepl("P-02", text, fixed = TRUE))
  qa_check("literal braces in a clause remain literal", grepl("Keep {literal} text.", text, fixed = TRUE))
  transmission <- qagreement_export_transmission()
  for (field in names(transmission)) {
    qa_check(
      paste("PROCESS_INFORMATION retains the complete transmission statement", field),
      grepl(transmission[[field]], text, fixed = TRUE)
    )
  }
  paragraphs <- qa_docx_summary(output)$text
  qa_step(
    "absent transfer decisions render blank rather than No",
    c("Test upload: []", "Blinded transfer: []"),
    paragraphs[grepl("^(Test upload|Blinded transfer): \\[", paragraphs)]
  )
  positions <- vapply(c("Scope clause", "First paragraph.", "Second paragraph.", "Review clause"), function(value) {
    regexpr(value, text, fixed = TRUE)[[1]]
  }, integer(1))
  qa_check("block clauses preserve order and paragraphs", all(positions > 0L) && all(diff(positions) > 0L))
  tokens <- names(dta_template_placeholders())
  qa_check("discovery lists all new tokens", all(c(
    "{STUDY_ID}", "{PROTOCOL_ID}", "{STUDY_TABLE}", "{AGREEMENT_SECTIONS}"
  ) %in% tokens))

  dta@metadata@transmission <- c(
    qagreement_export_transmission(), list(test_upload = FALSE, blinded_transfer = FALSE)
  )
  false_output <- file.path(dir, "false-output.docx")
  export_with_template(dta, template = template, output = false_output, fallback = FALSE)
  false_paragraphs <- qa_docx_summary(false_output)$text
  qa_step(
    "explicit FALSE transfer decisions render No",
    c("Test upload: [No]", "Blinded transfer: [No]"),
    false_paragraphs[grepl("^(Test upload|Blinded transfer): \\[", false_paragraphs)]
  )

  plain <- file.path(dir, "plain.docx")
  plain_output <- file.path(dir, "plain-output.docx")
  print(officer::body_add_par(officer::read_docx(), "Custom layout"), target = plain)
  export_with_template(dta, template = plain, output = plain_output, fallback = FALSE)
  qa_step("custom layouts are not implicitly extended", "Custom layout", qa_docx_text(plain_output))
})

# Visible text (runs and field codes) of every header or footer part of a docx.
qagreement_furniture_texts <- function(path, kind) {
  dir <- qa_tempdir()
  files <- utils::unzip(path, exdir = dir)
  parts <- files[grepl(paste0("^", kind, "[0-9]+[.]xml$"), basename(files))]
  vapply(parts, function(f) {
    xml <- xml2::read_xml(f)
    nodes <- xml2::xml_find_all(xml, ".//*[local-name()='t' or local-name()='instrText']")
    paste(trimws(xml2::xml_text(nodes)), collapse = " ")
  }, character(1), USE.NAMES = FALSE)
}

test_that("OQ-EXPORT-050 | default Word documents carry a running header and footer after the cover | REQ-EXPORT-035", {
  dta <- qagreement_export_dta()
  dta@metadata@version <- "2.4"
  dta@metadata@date <- as.Date("2025-03-07")
  dta@metadata@template <- list(id = "probe_template", label = "Probe Template", version = "3.1", date = "2024-12-24")
  dir <- qa_tempdir()
  word <- file.path(dir, "furniture.docx")
  write_dta(dta, file = word, format = "docx")

  headers <- qagreement_furniture_texts(word, "header")
  footers <- qagreement_furniture_texts(word, "footer")
  qa_check("the document has header parts", length(headers) > 0L)
  qa_check("the document has footer parts", length(footers) > 0L)
  for (h in headers) {
    qa_check("header names the DTA title", grepl("Agreement export probe", h, fixed = TRUE), h)
    qa_check("header names the study", grepl("Study DEMO-001", h, fixed = TRUE), h)
    qa_check("header holds page X of Y fields", grepl("Page PAGE of NUMPAGES", h, fixed = TRUE), h)
  }
  for (f in footers) {
    qa_check("footer names the document", grepl("Agreement export probe", f, fixed = TRUE), f)
    qa_check("footer names the version", grepl("Version 2.4", f, fixed = TRUE), f)
    qa_check("footer names the ISO version date", grepl("2025-03-07", f, fixed = TRUE), f)
    qa_check(
      "footer names the template, its version and date",
      grepl("Probe Template (probe_template) \u00b7 version 3.1 \u00b7 2024-12-24", f, fixed = TRUE), f
    )
  }

  body <- utils::unzip(word, files = "word/document.xml", exdir = qa_tempdir())
  sections <- xml2::xml_find_all(xml2::read_xml(body), ".//*[local-name()='sectPr']")
  refs <- vapply(sections, function(s) {
    length(xml2::xml_find_all(s, "./*[local-name()='headerReference' or local-name()='footerReference']"))
  }, integer(1))
  qa_step("the cover section has no header or footer", 0L, refs[[1]])
  qa_check("every later section has header and footer references", length(refs) > 1L && all(refs[-1] > 0L))

  dta@metadata@template <- list()
  dta@metadata@study <- list()
  bare <- file.path(dir, "furniture-bare.docx")
  write_dta(dta, file = bare, format = "docx")
  # all() and !any() are TRUE of nothing: the parts have to be there first.
  footers <- qagreement_furniture_texts(bare, "footer")
  headers <- qagreement_furniture_texts(bare, "header")
  qa_check("the bare document has a running header and footer", length(headers) > 0L && length(footers) > 0L)
  qa_check(
    "without a template the footer names the built-in layout and the package version",
    all(grepl(
      paste("Built-in layout \u00b7 DTAtools", utils::packageVersion("DTAtools")),
      footers,
      fixed = TRUE
    ))
  )
  qa_check(
    "without a study the header names none",
    !any(grepl("Study", headers, fixed = TRUE))
  )
})
