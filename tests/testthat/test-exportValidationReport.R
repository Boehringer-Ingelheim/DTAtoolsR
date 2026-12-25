skip_if_not_installed("xml2")

test_that("write_validation_report validates input", {
  expect_error(
    write_validation_report(list(), file = tempfile(fileext = ".html")),
    "must be a DTA"
  )

  existing <- tempfile(fileext = ".html")
  file.create(existing)
  on.exit(unlink(existing, force = TRUE), add = TRUE)
  expect_error(
    write_validation_report(
      create_example_DTA(),
      file = existing,
      overwrite = FALSE
    ),
    "already exists"
  )
})

test_that("write_validation_report happy path with capping", {
  # Create a DTA with exactly 7 messages using the fixture from test-validationReporting.R:73-90
  ds <- create_example_DTADataSetTabular(2)
  ds <- check(ds, tab = "tab1", force = TRUE, persist = FALSE, quiet = TRUE)
  dta <- DTA(
    datasets = list(demographics = ds),
    metadata = DTAMetaData(title = "Test DTA")
  )

  out <- tempfile(fileext = ".html")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  write_validation_report(dta, out, max_repeats = 2, overwrite = TRUE, quiet = TRUE)

  expect_true(file.exists(out))

  doc <- xml2::read_html(out)

  # The document name is the main heading; the DTA title sits beneath it.
  h1 <- xml2::xml_find_first(doc, "//h1")
  expect_equal(xml2::xml_text(h1), "Data Transfer Agreement")
  sub_title <- xml2::xml_find_first(doc, "//*[@class='report-subtitle']")
  expect_equal(xml2::xml_text(sub_title), "Test DTA")

  # Assert 1 summary row with fail status
  summary_rows <- xml2::xml_find_all(doc, "//tr[@data-status]")
  expect_length(summary_rows, 1)
  expect_equal(xml2::xml_attr(summary_rows, "data-status"), "fail")

  # Assert 7 msg-row elements total
  msg_rows <- xml2::xml_find_all(
    doc,
    "//tr[contains(concat(' ', normalize-space(@class), ' '), ' msg-row ')]"
  )
  expect_length(msg_rows, 7)

  # Assert 2 msg-row-extra (capped rows from repeated message groups)
  msg_rows_extra <- xml2::xml_find_all(
    doc,
    "//tr[contains(concat(' ', normalize-space(@class), ' '), ' msg-row-extra ')]"
  )
  expect_length(msg_rows_extra, 2)

  # STUDYID (3 occurrences) and VISIT (3 occurrences) each exceed
  # max_repeats = 2, so each gets its own "show more" row; SUBJID (1
  # occurrence) does not.
  more_rows <- xml2::xml_find_all(doc, "//tr[@class='msg-more-row']")
  expect_length(more_rows, 2)
  buttons <- xml2::xml_find_all(more_rows, ".//button[@class='show-more-btn']")
  expect_equal(xml2::xml_text(buttons), c("Show 1 more like this", "Show 1 more like this"))

  # Assert 7 inspect panels (one per message)
  inspect_panels <- xml2::xml_find_all(doc, "//div[contains(@class,'inspect-panel')]")
  expect_length(inspect_panels, 7)
})

test_that("write_validation_report capping disabled with max_repeats = NULL", {
  ds <- create_example_DTADataSetTabular(2)
  ds <- check(ds, tab = "tab1", force = TRUE, persist = FALSE, quiet = TRUE)
  dta <- DTA(
    datasets = list(demographics = ds),
    metadata = DTAMetaData(title = "Test DTA")
  )

  out <- tempfile(fileext = ".html")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  write_validation_report(dta, out, max_repeats = NULL, overwrite = TRUE, quiet = TRUE)

  doc <- xml2::read_html(out)

  # No msg-row-extra elements
  msg_rows_extra <- xml2::xml_find_all(
    doc,
    "//tr[contains(concat(' ', normalize-space(@class), ' '), ' msg-row-extra ')]"
  )
  expect_length(msg_rows_extra, 0)

  # No msg-more-row elements
  more_rows <- xml2::xml_find_all(doc, "//tr[@class='msg-more-row']")
  expect_length(more_rows, 0)

  # Still 7 msg-row elements total
  msg_rows <- xml2::xml_find_all(
    doc,
    "//tr[contains(concat(' ', normalize-space(@class), ' '), ' msg-row ')]"
  )
  expect_length(msg_rows, 7)
})

test_that("write_validation_report capping disabled with max_repeats = Inf", {
  ds <- create_example_DTADataSetTabular(2)
  ds <- check(ds, tab = "tab1", force = TRUE, persist = FALSE, quiet = TRUE)
  dta <- DTA(
    datasets = list(demographics = ds),
    metadata = DTAMetaData(title = "Test DTA")
  )

  out <- tempfile(fileext = ".html")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  write_validation_report(dta, out, max_repeats = Inf, overwrite = TRUE, quiet = TRUE)

  doc <- xml2::read_html(out)

  # No msg-row-extra elements
  msg_rows_extra <- xml2::xml_find_all(
    doc,
    "//tr[contains(concat(' ', normalize-space(@class), ' '), ' msg-row-extra ')]"
  )
  expect_length(msg_rows_extra, 0)

  # No msg-more-row elements
  more_rows <- xml2::xml_find_all(doc, "//tr[@class='msg-more-row']")
  expect_length(more_rows, 0)

  # Still 7 msg-row elements total
  msg_rows <- xml2::xml_find_all(
    doc,
    "//tr[contains(concat(' ', normalize-space(@class), ' '), ' msg-row ')]"
  )
  expect_length(msg_rows, 7)
})

test_that(".report_html_escape escapes HTML special characters", {
  result <- .report_html_escape(c("<b>&\"'", NA))
  expect_equal(result, c("&lt;b&gt;&amp;&quot;&#39;", ""))
})

test_that("the HTML validation report escapes masked container findings", {
  glob <- "s1234_5678_<<yyyyMMddHHmm>>_???_pgx.zip"
  dta <- DTA(
    datasets = list(tab_ds("ae", list(DTAFileCSV("ae.csv", container = "pgx")))),
    metadata = DTAMetaData(title = "Masked container"),
    containers = list(DTAContainer("pgx", glob))
  )
  invalid <- cont_zip(
    list(ae.csv = CONT_AE_CSV),
    name = "s1234_5678_202513991200_alm_pgx.zip"
  )
  checked <- suppressMessages(suppressWarnings(
    check(ld(dta, invalid), quiet = TRUE, persist = FALSE)
  ))
  out <- withr::local_tempfile(fileext = ".html")
  write_validation_report(checked, out, quiet = TRUE)
  html <- paste(readLines(out, warn = FALSE, encoding = "UTF-8"), collapse = "\n")

  expect_true(grepl("&lt;&lt;yyyyMMddHHmm&gt;&gt;", html, fixed = TRUE))
  expect_false(grepl("<<yyyyMMddHHmm>>", html, fixed = TRUE))
})

test_that("write_validation_report escapes HTML in metadata title", {
  # Use a validated DTA with valid data to test escaping in title
  dta <- app_fixture_dta_with_data("clinical_data.csv", checked = TRUE)
  # Override the title with HTML-special characters
  dta@metadata@title <- "A & B <Co>"

  out <- tempfile(fileext = ".html")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  write_validation_report(dta, out, overwrite = TRUE, quiet = TRUE)

  doc <- xml2::read_html(out)

  # Parse HTML and verify the title round-trips correctly
  # xml2::xml_text() will un-escape the entities back to the original text
  sub_title <- xml2::xml_find_first(doc, "//*[@class='report-subtitle']")
  expect_equal(xml2::xml_text(sub_title), "A & B <Co>")
})

test_that("write_validation_report handles zero messages (all-pass)", {
  # Create a DTA with valid data that passes validation (0 error messages)
  dta <- app_fixture_dta_with_data("clinical_data.csv", checked = TRUE)

  out <- tempfile(fileext = ".html")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  write_validation_report(dta, out, overwrite = TRUE, quiet = TRUE)

  expect_true(file.exists(out))
  doc <- xml2::read_html(out)

  # Messages table tbody has 0 msg-row elements
  msg_rows <- xml2::xml_find_all(
    doc,
    "//tr[contains(concat(' ', normalize-space(@class), ' '), ' msg-row ')]"
  )
  expect_length(msg_rows, 0)

  # Summary section still present
  summary_sections <- xml2::xml_find_all(doc, "//section[@class='report-summary']")
  expect_length(summary_sections, 1)
})

test_that("write_validation_report overwrite = TRUE allows replacing existing file", {
  # Create a DTA with valid data that passes validation
  dta <- app_fixture_dta_with_data("clinical_data.csv", checked = TRUE)

  out <- tempfile(fileext = ".html")
  on.exit(unlink(out, force = TRUE), add = TRUE)

  # Write once
  write_validation_report(dta, out, overwrite = TRUE, quiet = TRUE)
  expect_true(file.exists(out))

  # Write again with overwrite = TRUE
  expect_no_error(
    write_validation_report(dta, out, overwrite = TRUE, quiet = TRUE)
  )
  expect_true(file.exists(out))

  # read_html() returns a document even for an empty or truncated file, so
  # !is.na(doc) passes regardless -- check that the second write actually
  # produced the same report content the "zero messages" test expects.
  doc <- xml2::read_html(out)
  summary_sections <- xml2::xml_find_all(doc, "//section[@class='report-summary']")
  expect_length(summary_sections, 1)
  msg_rows <- xml2::xml_find_all(
    doc,
    "//tr[contains(concat(' ', normalize-space(@class), ' '), ' msg-row ')]"
  )
  expect_length(msg_rows, 0)
})

test_that("write_validation_report validates title and falls back on NA", {
  dta <- create_example_DTA()

  expect_error(
    write_validation_report(dta, tempfile(fileext = ".html"), title = c("A", "B")),
    "single character string"
  )

  # nzchar(NA) is TRUE by default -- a title = NA_character_ caller must
  # still get the fallback, not an empty title. The title is in <title> and under
  # the heading; the <h1> holds the document name.
  out <- tempfile(fileext = ".html")
  on.exit(unlink(out, force = TRUE), add = TRUE)
  write_validation_report(dta, out, title = NA_character_, overwrite = TRUE, quiet = TRUE)
  doc <- xml2::read_html(out)
  text_of <- function(xpath) xml2::xml_text(xml2::xml_find_first(doc, xpath))
  expect_identical(text_of("//title"), "Example DTA")
  expect_identical(text_of("//div[@class='report-subtitle']"), "Example DTA")
})

test_that(".report_messages_table_html rejects a non-whole-number or non-positive max_repeats", {
  msgs <- data.frame(
    id = 1L, dataset = "d", target = "t", severity = "error", source = "columnspec",
    rule_id = NA_character_, row = 1, column = "X", keyword = "required",
    message = "must have required property 'X'", stringsAsFactors = FALSE
  )
  # A non-whole-number max_repeats would cap rows via `>` but never emit a
  # "show more" toggle (which fires on exact equality), permanently hiding
  # them -- regression test for the bug caught in review.
  expect_error(.report_messages_table_html(msgs, max_repeats = 2.5), "positive whole number")
  expect_error(.report_messages_table_html(msgs, max_repeats = 0), "positive whole number")
  expect_error(.report_messages_table_html(msgs, max_repeats = -1), "positive whole number")

  # Validation must fire even when there is no data to render -- it must not
  # depend on nrow(messages_df) > 0.
  expect_error(
    .report_messages_table_html(msgs[0, , drop = FALSE], max_repeats = 0),
    "positive whole number"
  )
})

test_that(".report_inspect_panel_html escapes a rule id containing HTML-special characters", {
  # DTARule@id only forbids whitespace (R/DTARule-class.R), not HTML-special
  # characters, so a spec author's id can legitimately contain them. The rule
  # id is shown in the "What this rule checks" explain box.
  rule_def <- DTARuleColRange(id = "a&b<c", columns = "AGE", min = 0, max = 100)
  inspect_rows <- data.frame(
    id = 1L, type = "rule", message = "range violated", headline = "range violated",
    rule_id = "a&b<c", stringsAsFactors = FALSE
  )

  html <- .report_inspect_panel_html(inspect_rows, rule_def = rule_def)

  expect_false(grepl("a&b<c", html, fixed = TRUE))
  expect_true(grepl("a&amp;b&lt;c", html, fixed = TRUE))
})

test_that(".report_inspect_panel_html escapes a failing-row column name containing HTML-special characters", {
  inspect_rows <- data.frame(
    id = 1L, type = "rule", message = "range violated", headline = "range violated",
    rule_id = NA_character_, stringsAsFactors = FALSE, check.names = FALSE
  )
  inspect_rows[["failing_A&B"]] <- "200"

  html <- .report_inspect_panel_html(inspect_rows, rule_def = NULL)

  # Failing-row columns are now rendered as a <th> table header, not "col: val".
  expect_false(grepl(">A&B<", html, fixed = TRUE))
  expect_true(grepl(">A&amp;B<", html, fixed = TRUE))
})

test_that(".report_columnspec_expected_text shows the actual allowed values for an enum violation", {
  row1 <- data.frame(
    id = 1L, type = "columnspec", message = "must be equal to one of the allowed values",
    columnspec_keyword = "enum", columnspec_column = "STATUS",
    columnspec_columnspec = "COMPLETED; DROPPED; SCREEN_FAIL",
    columnspec_data = "IN_PROGRESS",
    stringsAsFactors = FALSE
  )

  text <- .report_columnspec_expected_text(row1)

  expect_true(grepl("COMPLETED, DROPPED, SCREEN_FAIL", text, fixed = TRUE))
  expect_false(grepl("one of the allowed values", text, fixed = TRUE))
  expect_equal(.report_columnspec_actual_text(row1), "IN_PROGRESS")
})

test_that(".report_columnspec_expected_text words what each columnspec constraint requires", {
  # Ground truth: R/columnSpecChecks.R's dta_columnspec_error_rows() call sites.
  row_for <- function(keyword, columnspec) {
    data.frame(
      columnspec_keyword = keyword, columnspec_columnspec = columnspec,
      columnspec_message = "generic validator message", stringsAsFactors = FALSE
    )
  }

  expect_match(.report_columnspec_expected_text(row_for("required", NA_character_)), "must be present")
  expect_match(.report_columnspec_expected_text(row_for("type", "string,number")), "type: string, number")
  expect_match(.report_columnspec_expected_text(row_for("maxLength", "10")), "at most 10 character")
  expect_match(.report_columnspec_expected_text(row_for("const", "FIXED")), "exactly: FIXED")
  expect_match(.report_columnspec_expected_text(row_for("pattern", "^[A-Z]+$")), "pattern: \\^\\[A-Z\\]\\+\\$")
  # The matrix keywords about data columns and rows.
  expect_identical(
    .report_columnspec_expected_text(row_for("propertyNames", NA_character_)),
    "Every data-column label must satisfy the rule declared under matrix.columns."
  )
  expect_identical(
    .report_columnspec_expected_text(row_for("minProperties", "2")),
    "The matrix has fewer data columns than the declared minimum (2)."
  )
  expect_identical(
    .report_columnspec_expected_text(row_for("maxItems", "9")),
    "The matrix has more data rows than the declared maximum (9)."
  )
  # An unrecognized keyword falls back to the validator's own message rather
  # than erroring.
  expect_equal(
    .report_columnspec_expected_text(row_for("some_future_keyword", "x")),
    "generic validator message"
  )
})

test_that(".report_columnspec_expected_text calls an R date/time format by that name and keeps the SAS wording", {
  row_for <- function(columnspec) {
    data.frame(
      columnspec_keyword = "format", columnspec_columnspec = columnspec,
      columnspec_message = "generic validator message", stringsAsFactors = FALSE
    )
  }

  # A `%` is what tells the two apart: no SAS format has one.
  expect_identical(
    .report_columnspec_expected_text(row_for("%Y-%m-%d"), html = FALSE),
    "Must fit the R date/time format: %Y-%m-%d."
  )
  expect_identical(
    .report_columnspec_expected_text(row_for("%Y-%m-%dT%H:%M:%SZ")),
    "Must fit the R date/time format: %Y-%m-%dT%H:%M:%SZ."
  )
  expect_match(
    .report_columnspec_expected_text(row_for("DATE9."), html = FALSE),
    "Must fit the SAS format: DATE9.",
    fixed = TRUE
  )
  expect_identical(
    .report_columnspec_expected_text(row_for("8.2")),
    "Must fit the SAS format: 8.2."
  )
})

test_that("a failed R date format reaches the report as the R date/time wording", {
  details <- validate_table_detailed(
    DTAColumnSpecCollection(columns = list(
      D = DTAColumnSpec(id = "D", type = "R Date", format = "R %d/%m/%Y", nullable = FALSE)
    )),
    data.frame(D = "2024-01-05"),
    verbose = FALSE
  )
  row <- details$columnspec_errors$full_error
  row1 <- data.frame(
    columnspec_keyword = row$keyword[[1]],
    columnspec_columnspec = row$columnspec[[1]]
  )

  expect_identical(row1$columnspec_keyword, "format")
  expect_identical(
    .report_columnspec_expected_text(row1, html = FALSE),
    "Must fit the R date/time format: %d/%m/%Y."
  )
})

test_that(".report_import_expected_text/.report_import_actual_text show the declared type and raw value", {
  row1 <- data.frame(
    import_column = "BMI", import_raw = "unknown", import_declared_type = "number",
    import_reason = "cannot be coerced", stringsAsFactors = FALSE
  )

  expect_match(.report_import_expected_text(row1), "declared type: number")
  expect_equal(.report_import_actual_text(row1), "unknown")
})

# Expected wording below is written by hand from the specification at the top
# of R/rulePhrasing.R (quotes U+201C/U+201D are written as escapes).
test_that(".report_rule_should_be states each rule type in the shared plain wording", {
  expect_equal(
    .report_rule_should_be(DTARuleColRange(id = "r1", columns = "AGE", min = 18, max = 65)),
    "Every value in column AGE must be a number from 18 to 65, inclusive."
  )
  expect_equal(
    .report_rule_should_be(DTARuleColRange(id = "r1", columns = "AGE", min = 18, max = Inf)),
    "Every value in column AGE must be a number that is at least 18."
  )

  # Unique means the combination of the columns, not each column on its own.
  expect_equal(
    .report_rule_should_be(DTARuleColUnique(id = "r2", columns = c("SUBJECT_ID", "VISIT"))),
    "No two rows may have the same combination of values in columns SUBJECT_ID and VISIT."
  )
  expect_equal(
    .report_rule_should_be(DTARuleColUnique(id = "r2", columns = "SUBJECT_ID")),
    "No two rows may have the same value in column SUBJECT_ID."
  )

  # The "unequal" (not_equal) comparator specifically.
  expect_equal(
    .report_rule_should_be(DTARuleColCondition(
      id = "r3",
      condition = list(VISIT = list(equals = "V03")),
      then = list(STATUS = list(not_equal = "DROPPED"))
    )),
    "When VISIT is equal to \u201cV03\u201d, STATUS must not be equal to \u201cDROPPED\u201d."
  )

  expect_match(.report_rule_should_be(NULL), "not available", fixed = TRUE)
  expect_match(.report_rule_should_be(NULL, html = FALSE), "not available", fixed = TRUE)
})

test_that(".report_rule_should_be escapes data values for HTML and leaves plain text alone", {
  rule_def <- DTARuleColCondition(
    id = "esc",
    condition = list(A = list(equals = "x<y & \"z\"")),
    then = list(B = list(min = 1))
  )

  html <- .report_rule_should_be(rule_def)
  expect_true(grepl("x&lt;y &amp; &quot;z&quot;", html, fixed = TRUE))
  expect_false(grepl("<y", html, fixed = TRUE))

  plain <- .report_rule_should_be(rule_def, html = FALSE)
  expect_true(grepl("x<y & \"z\"", plain, fixed = TRUE))
  # No operator symbols and no entities: words only.
  expect_false(grepl("&#|&gt;|&lt;|>=|<=|!=", plain))
})

test_that("group_condition rules get an elaborate explanation of conditions and constraints", {
  rule_def <- DTARuleGroupCondition(
    id = "gc1",
    description = "Every visit needs a status.",
    group_by = "SUBJECT_ID",
    conditions = list(
      c_has_visit = list(VISIT = list(empty = FALSE)),
      c_has_status = list(STATUS = list(empty = FALSE))
    ),
    constraints = list(
      list(
        id = "visit_requires_status", type = "requires",
        `if` = "c_has_visit", `then` = "c_has_status",
        if_scope = "any", then_scope = "all"
      )
    )
  )

  explain <- .report_rule_explain_html(rule_def)

  expect_match(explain, "Rows are grouped by the value in column SUBJECT_ID", fixed = TRUE)
  expect_match(explain, "c_has_visit: a row in which VISIT is not empty", fixed = TRUE)
  expect_match(explain, "c_has_status: a row in which STATUS is not empty", fixed = TRUE)
  expect_match(
    explain,
    paste0(
      "visit_requires_status: If at least one row of a group meets condition c_has_visit, ",
      "then every row of that group must meet condition c_has_status."
    ),
    fixed = TRUE
  )
  # The author's text is the Purpose, shown once.
  expect_equal(lengths(regmatches(explain, gregexpr("Every visit needs a status.", explain, fixed = TRUE))), 1L)
  expect_match(explain, "<dt>Purpose</dt>", fixed = TRUE)
  expect_false(grepl("<dt>Description</dt>", explain, fixed = TRUE))

  # failing_* columns: dta_inspect_tabular_message()'s group_condition branch
  # (R/validationReporting.R) previews group_by + every condition's columns,
  # so the affected rows' actual VALUES must appear, not just row numbers.
  inspect_rows <- data.frame(
    id = 1L, type = "rule", message = "group condition violated", headline = "group condition violated",
    rule_id = "gc1",
    group_violation_group = "SUBJECT_ID=5", group_violation_constraint = "visit_requires_status",
    group_violation_message = "In group [SUBJECT_ID=5]: ...", group_violation_rows = "3, 4",
    `failing_.row` = c(3, 4), failing_SUBJECT_ID = c("5", "5"),
    failing_VISIT = c("V03", ""), failing_STATUS = c("", ""),
    stringsAsFactors = FALSE, check.names = FALSE
  )

  html <- .report_inspect_panel_html(inspect_rows, rule_def = rule_def)
  expect_match(html, "SUBJECT_ID=5")
  expect_match(html, "visit_requires_status")
  expect_match(html, "Affected rows")
  # The affected rows' actual column values, not merely the row numbers.
  expect_match(html, "V03")
  expect_false(grepl("see technical detail below", html, fixed = TRUE))
})

test_that("every operator on a column is stated, not just the first", {
  # evaluate_condition() (R/evaluateRules.R) ANDs every operator supplied for
  # one column -- e.g. a two-sided numeric band -- so the wording must too.
  # min + max read as one band, spelled out in words (no symbols).
  text <- .report_rule_should_be(DTARuleColCondition(
    id = "band",
    condition = list(SEX = list(equals = "F")),
    then = list(WEIGHT = list(min = 1, max = 2))
  ))
  expect_match(text, "WEIGHT must be from 1 to 2, inclusive", fixed = TRUE)
  expect_false(grepl("&gt;|&lt;|>=|<=", text))
})

test_that("group_condition constraint scopes are rendered, with the runtime's actual defaults", {
  # normalize_scope() (R/DTARuleGroupCondition-class.R) defaults EVERY scope
  # field to "any", not "all" -- constraint 2 omits then_scope/right_scope to
  # pin that the fallback text matches, not just the explicit case.
  rule_def <- DTARuleGroupCondition(
    id = "gc2",
    group_by = "SUBJECT_ID",
    conditions = list(
      c1 = list(A = list(empty = FALSE)),
      c2 = list(B = list(empty = FALSE))
    ),
    constraints = list(
      list(
        id = "me1", type = "mutually_exclusive",
        left = "c1", right = "c2", left_scope = "all", right_scope = "any"
      ),
      list(id = "req1", type = "requires", `if` = "c1", `then` = "c2")
    )
  )

  explain <- .report_rule_explain_html(rule_def)

  expect_match(
    explain,
    paste0(
      "me1: Within a group, it must not happen that every row meets condition c1 ",
      "and also at least one row meets condition c2."
    ),
    fixed = TRUE
  )
  # Unset scopes default to "any".
  expect_match(
    explain,
    paste0(
      "req1: If at least one row of a group meets condition c1, ",
      "then at least one row of that group must meet condition c2."
    ),
    fixed = TRUE
  )
})

test_that("the inspect panel drops the bracketed '[dataset/target]' headline from its summary", {
  # The raw `headline` field legitimately still appears in the "Full
  # technical detail" dump at the bottom (that table is deliberately
  # exhaustive) -- what must NOT happen is the bracketed text appearing in
  # the summary message shown at the top of the panel.
  inspect_rows <- data.frame(
    id = 1L, type = "columnspec", message = "must be equal to one of the allowed values",
    headline = "[clinical_data/clinical_data_error_all] must be equal to one of the allowed values",
    columnspec_keyword = "enum", columnspec_columnspec = "A; B", columnspec_data = "C",
    stringsAsFactors = FALSE
  )

  html <- .report_inspect_panel_html(inspect_rows, rule_def = NULL)

  # The <div class="inspect-msg"> ... </div> line is where the summary
  # message is shown; it's single-line in the template, so a plain (non
  # dotall) regex is enough to isolate it from the technical-detail dump
  # further down the panel.
  msg_line <- regmatches(html, regexpr('<div class="inspect-msg">.*?</div>', html, perl = TRUE))
  expect_length(msg_line, 1)
  expect_false(grepl("[clinical_data/clinical_data_error_all]", msg_line, fixed = TRUE))
  expect_match(msg_line, "must be equal to one of the allowed values", fixed = TRUE)

  # The full raw field is still available in the technical-detail table.
  expect_match(html, "clinical_data_error_all", fixed = TRUE)
})

test_that("no inspect panel branch ever falls back to the generic '(see technical detail below)' text", {
  # The rework's whole point: columnspec/import/rule should always compute a
  # real should-be/actual, never punt to the technical-detail fallback.
  columnspec_rows <- data.frame(
    id = 1L, type = "columnspec", message = "must be equal to one of the allowed values",
    columnspec_keyword = "enum", columnspec_columnspec = "A; B", columnspec_data = "C",
    stringsAsFactors = FALSE
  )
  import_rows <- data.frame(
    id = 2L, type = "import", message = "bad value",
    import_raw = "unknown", import_declared_type = "number", stringsAsFactors = FALSE
  )
  rule_rows <- data.frame(
    id = 3L, type = "rule", message = "range violated",
    failing_AGE = "200", `failing_.row` = 5, stringsAsFactors = FALSE, check.names = FALSE
  )
  rule_def <- DTARuleColRange(id = "r1", columns = "AGE", min = 0, max = 100)

  for (html in list(
    .report_inspect_panel_html(columnspec_rows, rule_def = NULL),
    .report_inspect_panel_html(import_rows, rule_def = NULL),
    .report_inspect_panel_html(rule_rows, rule_def = rule_def)
  )) {
    expect_false(grepl("see technical detail below", html, fixed = TRUE))
  }
})


# ---------------------------------------------------------------------------
# Rule wording in the report: one dataset, one failing rule of each type
# ---------------------------------------------------------------------------

four_rule_dta <- function() {
  specs <- DTAColumnSpecCollection(
    columns = list(
      SUBJECT_ID = DTAColumnSpec(id = "SUBJECT_ID", type = "SAS Char", length = 20, nullable = FALSE),
      VISIT = DTAColumnSpec(id = "VISIT", type = "SAS Char", length = 20, nullable = TRUE),
      SEX = DTAColumnSpec(id = "SEX", type = "SAS Char", length = 20, nullable = TRUE),
      AGE = DTAColumnSpec(id = "AGE", type = "SAS Num", nullable = TRUE)
    ),
    rules = list(
      DTARuleColRange(id = "age_range", columns = "AGE", range = c(18, 70), description = "Adults only"),
      DTARuleColUnique(id = "visit_unique", columns = c("SUBJECT_ID", "VISIT")),
      DTARuleColCondition(
        id = "f_not_12",
        condition = list(SEX = list(equals = "F")),
        then = list(AGE = list(not_equal = 12))
      ),
      DTARuleGroupCondition(
        id = "visit_needs_sex", group_by = "SUBJECT_ID",
        conditions = list(
          c_visit = list(VISIT = list(empty = FALSE)),
          c_sex = list(SEX = list(empty = FALSE))
        ),
        constraints = list(list(
          id = "visit_requires_sex", type = "requires",
          `if` = "c_visit", `then` = "c_sex", if_scope = "any", then_scope = "all"
        ))
      )
    )
  )
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = parent.frame())
  utils::write.csv(
    data.frame(
      SUBJECT_ID = c("S1", "S1", "S2"), VISIT = c("V1", "V1", "V2"),
      SEX = c("F", "", ""), AGE = c("12", "30", "40")
    ),
    path,
    row.names = FALSE, na = ""
  )
  ds <- DTADataSetTabular(id = "em", specs = specs, files = list(DTAFileCSV(filename = basename(path))))
  ds <- load_file(ds, file = path, handler_index = 1, stream = "never")
  ds <- check(ds, persist = FALSE, quiet = TRUE)
  list(
    dta = DTA(datasets = list(em = ds), metadata = DTAMetaData(title = "T")),
    ds = ds, rules = specs@rules
  )
}

panel_for_rule <- function(doc, ds, rule_id) {
  msgs <- messages(ds, as_tibble = FALSE)
  id <- msgs$id[msgs$rule_id %in% rule_id]
  expect_length(id, 1L)
  xml2::xml_find_first(doc, sprintf("//div[@id='inspect-panel-%d']", id))
}

test_that("the report's 'Should be' carries the shared rule wording for all four rule types", {
  fx <- four_rule_dta()
  out <- withr::local_tempfile(fileext = ".html")
  write_validation_report(fx$dta, out, quiet = TRUE)
  doc <- xml2::read_html(out)

  should_be <- function(rule_id) {
    panel <- panel_for_rule(doc, fx$ds, rule_id)
    xml2::xml_text(xml2::xml_find_first(panel, ".//div[contains(@class,'inspect-expected')]/div[@class='inspect-box-body']"))
  }

  expect_equal(should_be("age_range"), "Every value in column AGE must be a number from 18 to 70, inclusive.")
  expect_equal(
    should_be("visit_unique"),
    "No two rows may have the same combination of values in columns SUBJECT_ID and VISIT."
  )
  expect_equal(
    should_be("f_not_12"),
    "When SEX is equal to \u201cF\u201d, AGE must not be equal to 12."
  )
  group <- should_be("visit_needs_sex")
  expect_match(group, "Rows are grouped by the value in column SUBJECT_ID", fixed = TRUE)
  expect_match(
    group,
    paste0(
      "visit_requires_sex: If at least one row of a group meets condition c_visit, ",
      "then every row of that group must meet condition c_sex."
    ),
    fixed = TRUE
  )

  # Every rule's box is the one-line summary of the shared wording.
  for (rule in fx$rules) {
    expect_equal(should_be(rule@id), .rule_summary(rule))
  }
})

test_that("the 'What this rule checks' box shows id, kind and the shared wording, once", {
  fx <- four_rule_dta()
  out <- withr::local_tempfile(fileext = ".html")
  write_validation_report(fx$dta, out, quiet = TRUE)
  doc <- xml2::read_html(out)

  explain <- function(rule_id) {
    panel <- panel_for_rule(doc, fx$ds, rule_id)
    box <- xml2::xml_find_first(panel, ".//div[@class='inspect-explain']")
    dts <- xml2::xml_text(xml2::xml_find_all(box, ".//dt"))
    dds <- xml2::xml_text(xml2::xml_find_all(box, ".//dd"), trim = TRUE)
    list(dt = dts, dd = dds, text = xml2::xml_text(box))
  }

  range <- explain("age_range")
  expect_equal(range$dt[1:2], c("Rule ID", "Rule type"))
  expect_equal(range$dd[1:2], c("age_range", "Range"))
  # The author's description is the Purpose, shown once and not as "Description".
  expect_true("Purpose" %in% range$dt)
  expect_false("Description" %in% range$dt)
  expect_equal(sum(range$dd == "Adults only"), 1L)
  expect_match(range$text, "Every value in column AGE must be a number from 18 to 70, inclusive.", fixed = TRUE)
  expect_true("Missing values" %in% range$dt)

  expect_equal(explain("visit_unique")$dd[2], "Unique")
  expect_equal(explain("f_not_12")$dd[2], "Conditional (IF/THEN)")
  expect_equal(explain("visit_needs_sex")$dd[2], "Grouped condition")

  # No back-reference to a definition that is no longer shown.
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_false(grepl("rule definition below", html, fixed = TRUE))
})

test_that("rule panels never show a rule as code", {
  fx <- four_rule_dta()
  out <- withr::local_tempfile(fileext = ".html")
  write_validation_report(fx$dta, out, quiet = TRUE)
  doc <- xml2::read_html(out)

  for (rule in fx$rules) {
    panel <- panel_for_rule(doc, fx$ds, rule@id)
    expect_length(xml2::xml_find_all(panel, ".//code | .//pre"), 0L)
    expect_false(grepl("`", xml2::xml_text(panel), fixed = TRUE))
  }
})

test_that("Unique is worded as a combination of columns, not as each column on its own", {
  # Regression: the old text read "Values in A, B must be unique across all
  # rows", which says each column is unique by itself.
  text <- .report_rule_should_be(DTARuleColUnique(id = "u", columns = c("A", "B")))
  expect_match(text, "same combination of values in columns A and B", fixed = TRUE)
  expect_false(grepl("must be unique", text, fixed = TRUE))
  explain <- .report_rule_explain_html(DTARuleColUnique(id = "u", columns = c("A", "B")))
  expect_match(explain, "same combination of values in columns A and B", fixed = TRUE)
})

test_that("values in rule wording are HTML-escaped in the explain box and the panel", {
  rule_def <- DTARuleColCondition(
    id = "esc",
    description = "Purpose with <i> & more",
    condition = list(A = list(equals = "x<y & \"z\"")),
    then = list(B = list(min = 1))
  )
  inspect_rows <- data.frame(
    id = 1L, type = "rule", message = "violated", headline = "violated",
    rule_id = "esc", stringsAsFactors = FALSE
  )

  html <- .report_inspect_panel_html(inspect_rows, rule_def = rule_def)

  expect_true(grepl("x&lt;y &amp; &quot;z&quot;", html, fixed = TRUE))
  expect_true(grepl("Purpose with &lt;i&gt; &amp; more", html, fixed = TRUE))
  expect_false(grepl("x<y", html, fixed = TRUE))
  expect_false(grepl("<i>", html, fixed = TRUE))
  # and the markup it produces is well-formed: the panel parses to one box.
  doc <- xml2::read_html(paste0("<html><body>", html, "</body></html>"))
  expect_length(xml2::xml_find_all(doc, "//div[@class='inspect-explain']"), 1L)
  expect_length(xml2::xml_find_all(doc, "//i"), 0L)
})

# ---------------------------------------------------------------------------
# A metadata import issue must not strip inspect detail from the report
# ---------------------------------------------------------------------------

make_dta_with_metadata_issue <- function() {
  ds <- create_example_DTADataSetTabular(2)
  ds <- check(ds, tab = "tab1", force = TRUE, persist = FALSE, quiet = TRUE)
  DTA(
    datasets = list(demographics = ds),
    metadata = DTAMetaData(
      title = "dirty",
      transmission = list(date_last_transfer = "2026-12-31 at the earliest")
    )
  )
}

panel_badge <- function(doc, id) {
  node <- xml2::xml_find_first(doc, sprintf("//*[@id='inspect-panel-%d']//span[contains(@class,'inspect-badge')]", id))
  regmatches(cls <- xml2::xml_attr(node, "class"), regexpr("inspect-badge-[a-z]+", cls))
}

test_that("inspect() answers a metadata message instead of aborting, alone or mixed with dataset ids", {
  dta <- make_dta_with_metadata_issue()
  msgs <- messages(dta, as_tibble = FALSE)
  meta_id <- msgs$id[msgs$target == "metadata"]
  expect_length(meta_id, 1L)

  rec <- inspect(dta, id = meta_id, as_tibble = FALSE)
  expect_equal(nrow(rec), 1L)
  expect_equal(rec$type, "import")
  expect_equal(rec$import_raw, "2026-12-31 at the earliest")

  mixed <- inspect(dta, id = msgs$id, as_tibble = FALSE)
  expect_setequal(unique(mixed$id), msgs$id)
})

test_that("a metadata import issue leaves the other report panels typed and has detail of its own", {
  dta <- make_dta_with_metadata_issue()
  msgs <- messages(dta, as_tibble = FALSE)
  out <- tempfile(fileext = ".html")
  on.exit(unlink(out, force = TRUE), add = TRUE)
  write_validation_report(dta, out, quiet = TRUE)
  doc <- xml2::read_html(out)

  col_id <- msgs$id[msgs$source == "columnspec"][[1]]
  meta_id <- msgs$id[msgs$target == "metadata"]
  expect_equal(panel_badge(doc, col_id), "inspect-badge-columnspec")
  expect_equal(panel_badge(doc, meta_id), "inspect-badge-import")
  for (id in msgs$id) {
    expect_false(identical(panel_badge(doc, id), "inspect-badge-unknown"))
  }
})

test_that("a failing inspect() for one dataset's ids costs only that dataset its detail", {
  # No faithful real failure can be built for a single group, so inspect() is
  # mocked to abort whenever the requested ids include the dataset's.
  dta <- make_dta_with_metadata_issue()
  msgs <- messages(dta, as_tibble = FALSE)
  ds_ids <- msgs$id[!is.na(msgs$dataset)]
  real_inspect <- inspect

  testthat::local_mocked_bindings(
    inspect = function(x, id = NULL, ...) {
      if (any(id %in% ds_ids)) {
        cli::cli_abort("simulated inspect failure")
      }
      real_inspect(x, id = id, ...)
    },
    .package = "DTAtools"
  )

  out <- tempfile(fileext = ".html")
  on.exit(unlink(out, force = TRUE), add = TRUE)
  # The isolation is kept and the loss is said, with the dataset and the
  # reason, though quiet = TRUE.
  expect_warning(
    write_validation_report(dta, out, quiet = TRUE),
    regexp = "demographics.*simulated inspect failure",
    class = "dta_report_detail_unavailable"
  )
  doc <- xml2::read_html(out)

  meta_id <- msgs$id[msgs$target == "metadata"]
  expect_equal(panel_badge(doc, meta_id), "inspect-badge-import")
  failed <- ds_ids[[1]]
  expect_equal(panel_badge(doc, failed), "inspect-badge-unknown")
  expect_match(
    xml2::xml_text(xml2::xml_find_first(doc, sprintf("//*[@id='inspect-panel-%d']", failed))),
    "Detail could not be generated for this message",
    fixed = TRUE
  )
})
# ---- traceability: what the report was run over ------------------------------

test_that("the report header records the offset, both versions and the spec version", {
  ds <- check(create_example_DTADataSetTabular(2), persist = FALSE, quiet = TRUE)
  dta <- DTA(datasets = list(demographics = ds), metadata = DTAMetaData(title = "T", version = "2.1"))
  out <- withr::local_tempfile(fileext = ".html")
  write_validation_report(dta, out, quiet = TRUE)

  metas <- xml2::xml_text(xml2::xml_find_all(xml2::read_html(out), "//*[contains(@class,'report-meta')]"))
  expect_match(metas[[1]], "[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}:[0-9]{2} [+-][0-9]{4}")
  expect_match(metas[[1]], paste0("DTAtools ", utils::packageVersion("DTAtools")), fixed = TRUE)
  expect_match(metas[[1]], paste0("R ", getRversion()), fixed = TRUE)
  expect_match(metas[[2]], "Specification version 2.1", fixed = TRUE)

  dta_nov <- DTA(datasets = list(demographics = ds), metadata = DTAMetaData(title = "T"))
  out2 <- withr::local_tempfile(fileext = ".html")
  write_validation_report(dta_nov, out2, quiet = TRUE)
  metas2 <- xml2::xml_text(xml2::xml_find_all(xml2::read_html(out2), "//*[contains(@class,'report-meta')]"))
  expect_match(metas2[[2]], "Specification version not set", fixed = TRUE)
})

test_that("the Inputs section lists in-memory tables with their content hash", {
  ds <- DTADataSetTabular(
    id = "dm",
    specs = create_example_DTAColumnSpecCollection(1),
    tables = list(t1 = data.frame(STUDYID = "S1", SUBJID = "001", VISIT = "V1", AGE = 30, stringsAsFactors = FALSE))
  )
  dta <- DTA(datasets = list(dm = ds), metadata = DTAMetaData(title = "T"))
  inputs <- .report_inputs_df(dta)

  expect_identical(inputs$Dataset, "dm")
  expect_identical(inputs$Table, "t1")
  expect_identical(inputs$Kind, "in memory")
  expect_identical(inputs$`Content hash`, dta_table_hash_stamp(ds@tables[["t1"]]))
  expect_false(is.na(inputs$`Content hash`))
  expect_true(is.na(inputs$`Source file`))

  out <- withr::local_tempfile(fileext = ".html")
  write_validation_report(dta, out, quiet = TRUE)
  section <- xml2::xml_find_first(xml2::read_html(out), "//section[contains(@class,'report-inputs')]")
  expect_false(inherits(section, "xml_missing"))
  expect_match(xml2::xml_text(section), inputs$`Content hash`, fixed = TRUE)
})

test_that("the Inputs section lists streamed and file sources with size and UTC mtime", {
  dir <- withr::local_tempdir()
  csv <- file.path(dir, "dm.csv")
  writeLines(c("STUDYID,SUBJID", "S1,001", "S1,002"), csv)
  ds <- DTADataSetTabular(id = "dm", specs = create_example_DTAColumnSpecCollection(1))
  ds@tables <- list(dm = arrow::open_dataset(csv, format = "csv"))
  pdf_path <- file.path(dir, "protocol.pdf")
  writeBin(charToRaw("%PDF-1.4 tiny"), pdf_path)
  files_ds <- DTADataSetFile(id = "docs", paths = c(pdf_path, file.path(dir, "missing.pdf")))
  dta <- DTA(datasets = list(dm = ds, docs = files_ds), metadata = DTAMetaData(title = "T"))

  inputs <- .report_inputs_df(dta)
  streamed <- inputs[inputs$Kind == "streamed", , drop = FALSE]
  expect_identical(nrow(streamed), 1L)
  expect_identical(normalizePath(streamed$`Source file`, winslash = "/"), normalizePath(csv, winslash = "/"))
  expect_identical(streamed$`Size (bytes)`, as.character(file.size(csv)))
  expect_identical(
    streamed$`Modified (UTC)`,
    format(file.mtime(csv), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  )

  files <- inputs[inputs$Kind == "file", , drop = FALSE]
  expect_identical(files$Dataset, c("docs", "docs"))
  expect_identical(files$`Size (bytes)`, c(as.character(file.size(pdf_path)), "file not found"))
})

test_that("the Inputs section does not give a rewritten file's size and time as the validated one's", {
  dir <- withr::local_tempdir()
  csv <- file.path(dir, "dm.csv")
  writeLines(c("ID", "a", "b"), csv)
  specs <- DTAColumnSpecCollection(columns = list(ID = DTAColumnSpec(id = "ID", type = "SAS Char")))
  ds <- DTADataSetTabular(id = "dm", specs = specs, files = list(DTAFileCSV(filename = "dm.csv")))
  ds <- load_file(ds, file = csv, handler_index = 1, stream = "always")
  dta <- DTA(datasets = list(dm = ds), metadata = DTAMetaData(title = "T"))
  dta <- check(dta, persist = FALSE, quiet = TRUE)
  expect_identical(.report_inputs_df(dta)$`Size (bytes)`, as.character(file.size(csv)))

  writeLines(c("ID", "c", "d", "e"), csv)
  inputs <- .report_inputs_df(dta)
  expect_identical(inputs$`Size (bytes)`, "changed since validation")
  expect_true(is.na(inputs$`Modified (UTC)`))

  # Windows refuses to delete a file Arrow still holds open.
  invisible(gc())
  unlink(csv)
  expect_identical(.report_inputs_df(dta)$`Size (bytes)`, "file not found")
})

test_that("a transfer with no data attached says so instead of an empty table", {
  dta <- DTA(datasets = list(example_container_specs_without_data = create_example_DTADataSetTabular(1)), metadata = DTAMetaData(title = "T"))
  expect_identical(nrow(.report_inputs_df(dta)), 0L)
  out <- withr::local_tempfile(fileext = ".html")
  write_validation_report(dta, out, quiet = TRUE)
  expect_match(
    xml2::xml_text(xml2::xml_find_first(xml2::read_html(out), "//section[contains(@class,'report-inputs')]")),
    "No data was attached",
    fixed = TRUE
  )
})

test_that("input names are HTML-escaped in the report", {
  ds <- DTADataSetTabular(
    id = "dm",
    specs = create_example_DTAColumnSpecCollection(1),
    tables = list(`<b>x</b>` = data.frame(STUDYID = "S1", SUBJID = "001", VISIT = "V1", AGE = 30, stringsAsFactors = FALSE))
  )
  dta <- DTA(datasets = list(dm = ds), metadata = DTAMetaData(title = "T"))
  out <- withr::local_tempfile(fileext = ".html")
  write_validation_report(dta, out, quiet = TRUE)
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_false(grepl("<b>x</b>", html, fixed = TRUE))
  expect_true(grepl("&lt;b&gt;x&lt;/b&gt;", html, fixed = TRUE))
})

test_that("write_validation_report leads with document_name and shows the organisation in the header", {
  dta <- create_example_DTA()
  out <- tempfile(fileext = ".html")
  on.exit(unlink(out, force = TRUE), add = TRUE)
  write_validation_report(dta, out,
    quiet = TRUE, document_name = c("Data Transmission Specification", "Data Transfer Agreement"),
    organisation = "Acme Pharma", organisation_unit = "Biometrics"
  )
  doc <- xml2::read_html(out)
  expect_equal(
    xml2::xml_text(xml2::xml_find_first(doc, "//h1")),
    "Data Transmission Specification / Data Transfer Agreement"
  )
  expect_equal(
    xml2::xml_text(xml2::xml_find_first(doc, "//*[@class='report-subtitle']")),
    "Example DTA"
  )
  expect_equal(
    xml2::xml_text(xml2::xml_find_first(doc, "//*[contains(@class,'report-org')]")),
    "Acme Pharma · Biometrics"
  )
  # The page <title> is the report's title and is unchanged by the document name.
  expect_equal(xml2::xml_text(xml2::xml_find_first(doc, "//title")), "Example DTA")
})

test_that("write_validation_report shows no organisation block when none is given and escapes it when given", {
  dta <- create_example_DTA()
  plain <- tempfile(fileext = ".html")
  hostile <- tempfile(fileext = ".html")
  on.exit(unlink(c(plain, hostile), force = TRUE), add = TRUE)
  write_validation_report(dta, plain, quiet = TRUE)
  expect_length(xml2::xml_find_all(xml2::read_html(plain), "//*[contains(@class,'report-org')]"), 0)

  write_validation_report(dta, hostile, quiet = TRUE, organisation = "<script>x</script>")
  doc <- xml2::read_html(hostile)
  expect_equal(
    xml2::xml_text(xml2::xml_find_first(doc, "//*[contains(@class,'report-org')]")),
    "<script>x</script>"
  )
})

test_that("write_validation_report validates the document and organisation arguments", {
  dta <- create_example_DTA()
  out <- tempfile(fileext = ".html")
  expect_error(write_validation_report(dta, out, organisation = c("a", "b")), "organisation")
  expect_error(write_validation_report(dta, out, document_name = 1), "document_name")
  expect_false(file.exists(out))
})

test_that("write_validation_report leaves an existing file intact when writing fails", {
  out <- tempfile(fileext = ".html")
  on.exit(unlink(out, force = TRUE), add = TRUE)
  writeLines("precious", out)
  testthat::local_mocked_bindings(
    writeLines = function(text, con, ...) {
      cat("partial\n", file = con)
      stop("disk full")
    },
    .package = "base"
  )
  expect_error(
    write_validation_report(create_example_DTA(), file = out, overwrite = TRUE, quiet = TRUE),
    "disk full"
  )
  expect_identical(base::readLines(out, warn = FALSE), "precious")
})

test_that(".report_messages_table_html orders the dataset filter by bytes, whatever the locale", {
  # sort()'s default follows the locale (German: a, b, B), so the same report
  # differed between the dev machine and CI; byte order is the same everywhere.
  # Needs a locale that really orders a, b, B (not byte order) to tell the two apart.
  for (loc in c("de_DE.UTF-8", "de_DE", "German_Germany.utf8", "German")) {
    old <- Sys.getlocale("LC_COLLATE")
    if (!identical(Sys.setlocale("LC_COLLATE", loc), "") && identical(sort(c("b", "B", "a")), c("a", "b", "B"))) break
    Sys.setlocale("LC_COLLATE", old)
  }
  withr::defer(Sys.setlocale("LC_COLLATE", old))
  skip_if(!identical(sort(c("b", "B", "a")), c("a", "b", "B")), "no locale with non-byte collation")
  ds <- c("b", "B", "\u00e4", "a")
  msgs <- data.frame(
    id = seq_along(ds), dataset = ds, target = "t", severity = "error",
    source = "columnspec", rule_id = NA_character_, row = 1, column = "X",
    keyword = "required", message = "m", stringsAsFactors = FALSE
  )
  html <- .report_messages_table_html(msgs)
  sel <- regmatches(
    html,
    regexpr('(?s)data-filter-column="dataset".*?</select>', html, perl = TRUE)
  )
  opts <- regmatches(sel, gregexpr('(?<=<option value=")[^"]+', sel, perl = TRUE))[[1]]
  expect_identical(opts, enc2utf8(c("B", "a", "b", "\u00e4")))
})

test_that(".report_messages_table_html sorts native-encoded non-ASCII filter values", {
  # Names that come from list.files() or readLines() are non-ASCII strings with
  # no encoding mark; a radix sort refuses those unless they are made UTF-8.
  # The non-ASCII value comes first: that is the element the radix sort checks.
  ds <- c("\u00e4", "b", "a")
  tg <- c("\u00fc", "t2", "t1")
  src <- c("\u00f6", "s", "r")
  unmarked <- function(x) vapply(x, function(s) rawToChar(charToRaw(s)), "", USE.NAMES = FALSE)
  ds <- unmarked(ds)
  tg <- unmarked(tg)
  src <- unmarked(src)
  skip_if(any(Encoding(c(ds, tg, src)) == "UTF-8"), "cannot build unmarked strings")
  msgs <- data.frame(
    id = seq_along(ds), dataset = ds, target = tg, severity = "error",
    source = src, rule_id = NA_character_, row = 1, column = "X",
    keyword = "required", message = "m", stringsAsFactors = FALSE
  )
  html <- expect_no_error(.report_messages_table_html(msgs))
  opts_for <- function(col) {
    sel <- regmatches(
      html,
      regexpr(paste0('(?s)data-filter-column="', col, '".*?</select>'), html, perl = TRUE)
    )
    enc2utf8(regmatches(sel, gregexpr('(?<=<option value=")[^"]+', sel, perl = TRUE))[[1]])
  }
  expect_identical(opts_for("dataset"), enc2utf8(c("a", "b", "\u00e4")))
  expect_identical(opts_for("target"), enc2utf8(c("t1", "t2", "\u00fc")))
  expect_identical(opts_for("source"), enc2utf8(c("r", "s", "\u00f6")))
})

# ---- N3: report text and inputs --------------------------------------------------

test_that(".report_columnspec_actual_text calls a present empty string an empty string, not missing", {
  row_for <- function(keyword, data) {
    data.frame(columnspec_keyword = keyword, columnspec_data = data, stringsAsFactors = FALSE)
  }
  for (html in c(TRUE, FALSE)) {
    # enum and pattern checks meet a present "" in an in-memory table
    expect_identical(.report_columnspec_actual_text(row_for("enum", ""), html = html), "(an empty string)")
    expect_identical(.report_columnspec_actual_text(row_for("pattern", ""), html = html), "(an empty string)")
    # an absent value is still absent, and `required` is always about absence
    expect_identical(.report_columnspec_actual_text(row_for("enum", NA_character_), html = html), "(missing / not present)")
    expect_identical(.report_columnspec_actual_text(row_for("required", ""), html = html), "(missing / not present)")
  }
})

test_that("the summary and the messages table write counts and rows in plain digits", {
  results_df <- data.frame(
    dataset = "d", target = "t", target_type = "table", status = "fail",
    n_columnspec_errors = 3e9, n_rule_errors = 1e5, n_import_errors = 0,
    stringsAsFactors = FALSE
  )
  html <- .report_summary_html(results_df)
  expect_match(html, "<td>3000000000</td>", fixed = TRUE)
  expect_match(html, "<td>100000</td>", fixed = TRUE)
  expect_false(grepl("e+", html, fixed = TRUE))

  msgs <- data.frame(
    id = 1L, dataset = "d", target = "t", severity = "error", source = "columnspec",
    rule_id = NA_character_, row = 3e9, column = "X", keyword = "required",
    message = "must have required property 'X'", stringsAsFactors = FALSE
  )
  table_html <- .report_messages_table_html(msgs)
  expect_match(table_html, ">3000000000<", fixed = TRUE)
  expect_false(grepl("3e+09", table_html, fixed = TRUE))
})

test_that("the technical detail of a finding at row 100000 of a streamed file writes the row in plain digits", {
  # A row number past 99999 reaches the report as a double from a streamed
  # file, and as.character() writes it as 1e+05.
  dir <- withr::local_tempdir()
  path <- file.path(dir, "big.csv")
  n <- 100000L
  status <- rep("OK", n)
  status[c(n, n - 1L)] <- "WRONG" # rows 100000 and 99999 of the data
  writeLines(c("ID,STATUS", paste0("s", seq_len(n), ",", status)), path)
  specs <- DTAColumnSpecCollection(columns = list(
    ID = DTAColumnSpec(id = "ID", type = "SAS Char", nullable = FALSE),
    STATUS = DTAColumnSpec(id = "STATUS", type = "SAS Char", nullable = FALSE, values = c("OK", "BAD"))
  ))
  ds <- DTADataSetTabular(id = "big", specs = specs, files = list(DTAFileCSV(filename = "big.csv")))
  ds <- load_file(ds, file = path, handler_index = 1, stream = "always")
  ds <- check(ds, persist = FALSE, quiet = TRUE)
  expect_true(dta_table_is_lazy(tables(ds)[["big"]]))
  msgs <- messages(ds, as_tibble = FALSE)
  expect_setequal(msgs$row, c(99999, 100000))

  out <- withr::local_tempfile(fileext = ".html")
  dta <- DTA(datasets = list(big = ds), metadata = DTAMetaData(title = "T", version = "1"))
  write_validation_report(dta, out, quiet = TRUE)
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_match(html, "<td>context_.row</td><td>100000</td>", fixed = TRUE)
  expect_match(html, "<td>context_.row</td><td>99999</td>", fixed = TRUE)
  expect_false(grepl("1e+05", html, fixed = TRUE))
  expect_false(grepl("[0-9]e[+][0-9]", html))
})

test_that("the technical detail of a finding writes a count in plain digits and a number with too many digits with its exponent", {
  # 100000 rows fail the range rule: the count of failing rows is 100000, and
  # the first of them holds a value that plain digits would write as 300 zeros.
  n <- 100000L
  x <- c(exact_double("1e-300"), rep(0, n - 1L))
  specs <- DTAColumnSpecCollection(
    columns = list(
      ID = DTAColumnSpec(id = "ID", type = "SAS Char", nullable = TRUE),
      X = DTAColumnSpec(id = "X", type = "SAS Num", nullable = TRUE)
    ),
    rules = list(DTARuleFactory("r_range", "col_range", columns = "X", min = 1, max = 10))
  )
  ds <- DTADataSetTabular(
    id = "wide", specs = specs, files = list(DTAFileCSV(filename = "wide.csv")),
    tables = list(t1 = data.frame(ID = as.character(seq_len(n)), X = x, stringsAsFactors = FALSE))
  )
  ds <- check(ds, persist = FALSE, quiet = TRUE)
  out <- withr::local_tempfile(fileext = ".html")
  dta <- DTA(datasets = list(wide = ds), metadata = DTAMetaData(title = "T", version = "1"))
  write_validation_report(dta, out, quiet = TRUE)
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_match(html, "<td>failing_row_count</td><td>100000</td>", fixed = TRUE)
  expect_match(html, "<td>failing_X</td><td>1e-300</td>", fixed = TRUE)
  expect_false(grepl("0{20}", html))
})

test_that("the Inputs section names a lazy query and a one-shot stream for what they are", {
  dir <- withr::local_tempdir()
  csv <- file.path(dir, "dm.csv")
  writeLines(c("STUDYID,SUBJID", "S1,001", "S2,002"), csv)
  ds <- DTADataSetTabular(id = "dm", specs = create_example_DTAColumnSpecCollection(1))
  query <- dplyr::filter(arrow::open_dataset(csv, format = "csv"), STUDYID == "S1")
  reader <- arrow::as_record_batch_reader(arrow::arrow_table(STUDYID = "S1", SUBJID = "001"))
  ds@tables <- list(q = query, r = reader)
  dta <- DTA(datasets = list(dm = ds), metadata = DTAMetaData(title = "T"))

  inputs <- .report_inputs_df(dta)
  expect_identical(inputs$Table, c("q", "r"))
  expect_identical(inputs$Kind, c("lazy query", "one-shot stream"))
  # the query's source file is named and sized as a streamed one is; a reader has none
  expect_identical(normalizePath(inputs$`Source file`[[1]], winslash = "/"), normalizePath(csv, winslash = "/"))
  expect_identical(inputs$`Size (bytes)`[[1]], as.character(file.size(csv)))
  expect_true(is.na(inputs$`Source file`[[2]]))
  expect_true(all(is.na(inputs$`Content hash`)))
})

test_that("the table of failing rows writes large round numbers and durations in plain digits", {
  rows <- data.frame(
    Row = c(100000, 2),
    N = c(100000, 0.00001),
    WAIT = as.difftime(c(100000, 1.5), units = "secs"),
    CLOCK = structure(c(100000, 61), class = c("hms", "difftime"), units = "secs")
  )
  html <- .report_kv_table_html(rows)
  cells <- xml2::xml_text(xml2::xml_find_all(xml2::read_html(html), ".//td"))
  # An hms is a time and stays one.
  expect_identical(cells, c("100000", "100000", "100000", "27:46:40", "2", "0.00001", "1.5", "00:01:01"))
  panel <- .report_inspect_panel_html(data.frame(
    id = 1, type = "rule", message = "m",
    failing_wait = as.difftime(100000, units = "secs")
  ))
  technical <- xml2::xml_find_all(xml2::read_html(panel), ".//table[contains(@class, 'inspect-kv-table')]//tr")
  cells <- lapply(technical, function(tr) xml2::xml_text(xml2::xml_find_all(tr, ".//td")))
  expect_identical(Filter(function(x) x[[1]] == "failing_wait", cells), list(c("failing_wait", "100000")))
})

test_that("a date or a time of day stays one in inspect() when an earlier finding has no such column", {
  # The first finding is on A alone, so it has no value in D or CLOCK.
  specs <- DTAColumnSpecCollection(
    columns = list(
      A = DTAColumnSpec(id = "A", type = "SAS Num", nullable = TRUE),
      D = DTAColumnSpec(id = "D", type = "SAS Date", nullable = TRUE),
      CLOCK = DTAColumnSpec(id = "CLOCK", type = "SAS Time", nullable = TRUE)
    ),
    rules = list(
      DTARuleFactory("r_a", "col_range", columns = "A", min = 1, max = 10),
      DTARuleFactory("r_d", "col_unique", columns = "D"),
      DTARuleFactory("r_clock", "col_unique", columns = "CLOCK")
    )
  )
  frame <- data.frame(
    A = c(99, 5), D = as.Date(c("2026-01-02", "2026-01-02")), CLOCK = structure(c(100000, 100000), class = c("hms", "difftime"), units = "secs")
  )
  ds <- DTADataSetTabular(id = "d", specs = specs, tables = list(t1 = frame))
  ds <- check(ds, persist = FALSE, quiet = TRUE)
  found <- inspect(ds)
  expect_identical(format(found$failing_D[!is.na(found$failing_D)]), c("2026-01-02", "2026-01-02"))
  expect_identical(format(found$failing_CLOCK[!is.na(found$failing_CLOCK)]), c("27:46:40", "27:46:40"))
})

test_that("a column that is a date in one dataset and text in another is shown as text by inspect()", {
  dataset <- function(id, type, value) {
    specs <- DTAColumnSpecCollection(
      columns = list(D = DTAColumnSpec(id = "D", type = type, nullable = TRUE)),
      rules = list(DTARuleFactory("r_d", "col_unique", columns = "D"))
    )
    ds <- DTADataSetTabular(id = id, specs = specs, tables = list(t1 = data.frame(D = c(value, value))))
    check(ds, persist = FALSE, quiet = TRUE)
  }
  other <- DTAColumnSpecCollection(
    columns = list(A = DTAColumnSpec(id = "A", type = "SAS Num", nullable = TRUE)),
    rules = list(DTARuleFactory("r_a", "col_range", columns = "A", min = 1, max = 10))
  )
  without <- check(
    DTADataSetTabular(id = "n", specs = other, tables = list(t1 = data.frame(A = 99))),
    persist = FALSE, quiet = TRUE
  )
  dta <- DTA(
    datasets = list(
      n = without,
      a = dataset("a", "SAS Date", as.Date("2026-01-02")),
      b = dataset("b", "SAS Char", "unknown"),
      c = dataset("c", "SAS Num", 100000)
    ),
    metadata = DTAMetaData(title = "T")
  )
  found <- inspect(dta)
  expect_identical(
    found$failing_D[!is.na(found$failing_D)],
    c("2026-01-02", "2026-01-02", "unknown", "unknown", "100000", "100000")
  )
})

test_that("a number in a column that is text in another dataset reads in plain digits in inspect()", {
  dataset <- function(id, type, values) {
    specs <- DTAColumnSpecCollection(
      columns = list(D = DTAColumnSpec(id = "D", type = type, nullable = TRUE)),
      rules = list(DTARuleFactory("r_d", "col_unique", columns = "D"))
    )
    check(DTADataSetTabular(id = id, specs = specs, tables = list(t1 = data.frame(D = values))), persist = FALSE, quiet = TRUE)
  }
  dta <- DTA(
    datasets = list(
      a = dataset("a", "SAS Num", c(100000, 100000, 0.1 + 0.2, 0.1 + 0.2)),
      b = dataset("b", "SAS Char", c("unknown", "unknown"))
    ),
    metadata = DTAMetaData(title = "T")
  )
  found <- inspect(dta)
  expect_identical(
    found$failing_D[!is.na(found$failing_D)],
    c("100000", "100000", "0.30000000000000004", "0.30000000000000004", "unknown", "unknown")
  )
})
