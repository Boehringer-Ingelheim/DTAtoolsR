# A specification taken through the application and back.
# REQ-APP-084 and REQ-APP-085.
#
# The specifications are written here in R. A number that must survive is built
# by dividing integers that are exactly representable, so that no text parser
# takes part in the expectation.

qst_document <- function(columns, rules = list()) {
  DTA(
    datasets = DTADataSetTabular(
      id = "d", specs = DTAColumnSpecCollection(columns = columns, rules = rules), files = DTAFileCSV(filename = "a.csv")
    ),
    metadata = DTAMetaData(title = "t", version = "1")
  )
}

qst_specs <- function(document) datasets(document, "d")@specs

test_that("OQ-APP-105 | the YAML of a document applied unchanged, and a dataset written out in a template, keep every number and a missing list member | REQ-APP-084 | tags: white-box", {
  qapp_skip_unless_app_installed()
  applied <- function(document) {
    text <- qapp_fn("dta_to_yaml_text")(document)$value
    qst_specs(qapp_fn("dta_read_yaml_text")(text)$value)
  }
  low <- 12345678 / 1e8
  high <- 123456789123 / 1000
  num <- DTAColumnSpec(id = "A", type = "SAS Num", values = c(low, 2147483648))
  back <- applied(qst_document(list(A = num), list(DTARuleColRange(id = "r", columns = "A", min = low, max = high))))
  qa_step("the lower bound is the same double", low, back@rules[[1]]@min)
  qa_step("so is the upper bound", high, back@rules[[1]]@max)
  qa_step("and the permitted values", c(low, 2147483648), as.numeric(unlist(back@columns$A@values)))

  text <- function(id) DTAColumnSpec(id = id, type = "SAS Char", nullable = TRUE)
  back <- applied(qst_document(list(A = text("A"), B = text("B")), list(DTARuleColCondition(
    id = "r", condition = list(A = list(`in` = list("x", NULL))), then = list(B = list(empty = FALSE))
  ))))
  dataset <- DTADataSetTabular(id = "d", specs = back, tables = list(t = data.frame(A = NA_character_, B = NA_character_)))
  qa_step(
    "a rule for x or a missing value still fails a row with both columns missing",
    FALSE, validation_status(check(dataset, quiet = TRUE, persist = FALSE))$ok
  )

  # The document itself, built as the application builds it (with an index of the
  # library) and as a caller without one does.
  template <- file.path(qa_tempdir(), "digits.dta-template.yaml")
  writeLines(c(
    "kind: dta_creation_template", "id: digits", "version: \"1.0\"",
    "base: {metadata: {title: T, version: \"1\"}}",
    "datasets:", "  - id: d", "    type: tabular", "    files: {filename: a.csv, type: csv}",
    "    columns:", "      - {id: A, type: SAS Num}",
    "    rules:", "      - {id: r, type: col_range, columns: A, min: 0.12345678, max: 123456789.123}"
  ), template)
  definition <- qapp_fn("read_dta_creation_template")(template)$value
  for (index in list(NULL, qapp_fn("build_template_index")())) {
    how <- if (is.null(index)) "without an index" else "with an index"
    built <- qapp_fn("create_dta_from_template")(definition, template, index = index)
    qa_check(paste("a document is built", how), isTRUE(built$ok))
    bounds <- qst_specs(built$value)@rules[[1]]
    qa_step(paste("its lower bound is the one of the template", how), low, bounds@min)
    qa_step(paste("and so is the upper bound", how), high, bounds@max)
  }
})

# What a browser hands back for the text of a box: line breaks as line feeds, and
# not the one that directly follows <textarea> (HTML standard, 13.1.2.5 and 4.10.11).
qst_browser <- function(text) sub("^\n", "", gsub("\r\n?", "\n", text))

test_that("OQ-APP-106 | the column form saved unchanged leaves values and pattern as they were, an added value leaves the others, and a list it cannot show is refused | REQ-APP-085 | tags: white-box", {
  qapp_skip_unless_app_installed()
  save <- function(column, add = NULL) {
    document <- qst_document(list(A = column))
    form <- qapp_fn("dta_column_fields")(document, "d", "A")
    qapp_fn("dta_set_column")(
      document, "d",
      id = "A", backend = form$backend, type = form$type, format = form$format, length = form$length,
      nullable = form$nullable, values = paste(c(qst_browser(form$values), add), collapse = "\n"),
      # The browser drops a line break from a one-line text box.
      pattern = gsub("\n", "", form$pattern), old_id = "A"
    )
  }
  values <- function(result) qst_specs(result$value)@columns$A@values
  char <- function(...) DTAColumnSpec(id = "A", type = "SAS Char", nullable = TRUE, ...)
  # 0.1 + 0.2: the double after the one nearest to 0.3.
  above <- 5404319552844596 / 2^54
  num <- DTAColumnSpec(id = "A", type = "SAS Num", values = c(above, 100000))

  qa_step("spaces at the ends of a value are kept", c(" a", "b "), values(save(char(values = c(" a", "b ")))))
  qa_step("so is a line break in a value", c("a\nb", "c"), values(save(char(values = c("a\nb", "c")))))
  qa_step("and an empty value", c("", "b"), values(save(char(values = c("", "b")))))
  qa_step("and every digit of a number", c(above, 100000), values(save(num)))
  qa_step(
    "and a line break in the pattern", "^a\nb$",
    qst_specs(save(char(pattern = "^a\nb$"))$value)@columns$A@pattern
  )
  qa_step("an added value is trimmed, the others kept", c(" a", "b", "c"), values(save(char(values = c(" a", "b")), "  c ")))
  qa_step("also for numbers", c(above, 100000, 2), values(save(num, "2")))
  refused <- save(char(values = c("a\nb", "c")), "d")
  qa_step("a list with a value of two lines cannot be extended", FALSE, refused$ok)
  qa_check("the message says why", grepl("line break", refused$error, fixed = TRUE))
  qa_check("and no document comes back", is.null(refused$value))

  # Through the running application: the page is rendered, the boxes hold what a
  # browser makes of it, and Save column is pressed.
  saved <- function(column, values = NULL) {
    qapp_clean_session_files()
    file <- file.path(qa_tempdir(), "form.yaml")
    writeLines(c(
      "metadata: {title: T, version: \"1\"}", "datasets:", "- id: d", "  type: tabular",
      "  files: {filename: a.csv, type: csv}", "  columns:", paste0("  - ", column)
    ), file)
    out <- NULL
    shiny::testServer(qapp_app_dir(), {
      session$setInputs(dta_client_id = strrep("q", 32))
      session$setInputs(dta_file = qapp_upload_value(file, "form.yaml"))
      qapp_enter_edit_mode(session)
      session$setInputs(edit_cols = 1)
      session$setInputs(col_edit_click = 1)
      html <- paste(as.character(output$col_modal_body$html), collapse = "")
      inputs <- qapp_browser_inputs(html)
      inputs <- inputs[startsWith(names(inputs), "col_")]
      box <- regmatches(html, regexec("(?s)<textarea id=\"col_values\"[^>]*>(.*?)</textarea>", html, perl = TRUE))[[1]][[2]]
      inputs$col_values <- if (is.null(values)) qst_browser(box) else values
      do.call(session$setInputs, c(inputs, list(col_nullable = FALSE, col_examples = "", col_desc = "")))
      session$setInputs(col_save = 1)
      out <<- list(column = qst_specs(rv$dta)@columns$A, refused = isFALSE(rv$col_msg$ok))
    })
    out
  }
  qa_step("saved in the application, spaces are kept", c(" a", "b "), saved("{id: A, type: SAS Char, values: [\" a\", \"b \"]}")$column@values)
  qa_step("an empty value that comes first", c("", "b"), saved("{id: A, type: SAS Char, values: [\"\", b]}")$column@values)
  qa_step("a carriage return", c("a\r\nb", "c"), saved("{id: A, type: SAS Char, values: [\"a\\r\\nb\", c]}")$column@values)
  untyped <- saved("{id: A, values: [100000, 1]}")$column
  qa_step("the numbers of a column without a type", c(100000, 1), as.numeric(untyped@values))
  qa_check("which are still numbers", is.numeric(untyped@values))
  qa_check("and the column has still no type", is.null(untyped@structure))
  blank <- saved("{id: A, type: SAS Char, values: [b, \"\"]}", values = "b")
  qa_check("removing the blank line of an empty value is refused", blank$refused)
  qa_step("and the values are as they were", c("b", ""), blank$column@values)
})
