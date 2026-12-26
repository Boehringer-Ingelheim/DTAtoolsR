# columns_specs_from_word(): reading a specification table back out of Word.

# Write `fixture` (a data frame, one row per column spec) as the only table of a
# fresh .docx and return its path. Column names become the header row.
wd_docx <- function(fixture) {
  path <- withr::local_tempfile(fileext = ".docx", .local_envir = parent.frame())
  doc <- flextable::body_add_flextable(officer::read_docx(), flextable::flextable(fixture))
  print(doc, target = path)
  path
}

wd_fixture <- function(...) {
  base <- data.frame(
    id = "ARM", label = "Arm", type = "SAS Char", length = "8",
    format = "SAS $8.", nullable = "No", description = "Treatment arm",
    stringsAsFactors = FALSE
  )
  over <- list(...)
  for (nm in names(over)) base[[nm]] <- over[[nm]]
  base
}

# One row per id, every other cell the same.
wd_id_rows <- function(ids) {
  rows <- wd_fixture()[rep(1L, length(ids)), , drop = FALSE]
  rows$id <- ids
  rownames(rows) <- NULL
  rows
}

# The facts a spec carries, in a form expect_identical() can compare.
wd_facts <- function(spec) {
  s <- spec@structure
  list(
    id = spec@id,
    label = spec@label,
    backend = if (is.null(s)) NULL else s@backend,
    type = if (is.null(s)) NULL else s@type,
    format = if (is.null(s)) NULL else s@format,
    length = if (is.null(s)) NULL else s@length,
    nullable = spec@nullable,
    values = spec@values,
    pattern = spec@pattern,
    description = spec@description
  )
}

test_that("a pattern containing the letter n is read whole", {
  # `[^\\n]` excluded the letter n, so this came back as "^(Scree".
  path <- wd_docx(wd_fixture(
    id = "VISIT",
    description = "Visit name\n#@pattern: ^(Screening|Baseline|Week [0-9]+)$"
  ))
  back <- columns_specs_from_word(path)
  expect_identical(back@columns$VISIT@pattern, "^(Screening|Baseline|Week [0-9]+)$")
  expect_identical(back@columns$VISIT@description, "Visit name")
})

test_that("a pattern stops at the end of its line, not at the end of the cell", {
  path <- wd_docx(wd_fixture(
    description = "Arm\n#@pattern: ^[A-Z]+$\nsecond line of text"
  ))
  back <- columns_specs_from_word(path)
  expect_identical(back@columns$ARM@pattern, "^[A-Z]+$")
})

test_that("#@values is split on the separator and unquoted", {
  path <- wd_docx(wd_fixture(description = "Arm\n#@values: \"Placebo\"; 'Active'; Open lab"))
  back <- columns_specs_from_word(path)
  expect_identical(
    unlist(back@columns$ARM@values, use.names = FALSE),
    c("Placebo", "Active", "Open lab")
  )
  expect_null(back@columns$ARM@pattern)

  path2 <- wd_docx(wd_fixture(description = "#@values: A|B"))
  back2 <- columns_specs_from_word(path2, value_sep = "|")
  expect_identical(unlist(back2@columns$ARM@values, use.names = FALSE), c("A", "B"))
  expect_null(back2@columns$ARM@description)
})

test_that("nullable accepts yes, y and true in any case, and leaves a blank cell unset", {
  path <- wd_docx(data.frame(
    id = c("A", "B", "C", "D", "E"),
    label = "x", type = "SAS Char", length = "1", format = "SAS $1.",
    nullable = c("YES", "y", "Yes (if consented)", "No", ""),
    description = "d",
    stringsAsFactors = FALSE
  ))
  back <- columns_specs_from_word(path)
  expect_identical(
    lapply(back@columns[c("A", "B", "C", "D")], function(s) s@nullable),
    list(A = TRUE, B = TRUE, C = TRUE, D = FALSE)
  )
  expect_null(back@columns$E@nullable)
})

test_that("blank rows are dropped and the spaces of an id are kept as typed", {
  path <- wd_docx(data.frame(
    id = c("SUB JID", "", "AGE"),
    label = c("Subject", "", "Age"), type = c("SAS Char", "", "SAS Num"),
    length = c("10", "", "8"), format = c("SAS $10.", "", "SAS 8."),
    nullable = c("No", "", "Yes"), description = c("a", "", "b"),
    stringsAsFactors = FALSE
  ))
  back <- columns_specs_from_word(path)
  expect_identical(names(back@columns), c("SUB JID", "AGE"))
  expect_identical(back@columns[["SUB JID"]]@id, "SUB JID")
})

test_that("a Word id keeps interior spaces, including a double space, and punctuation", {
  ids <- c("Subject  ID", "Visit Date (UTC)", "Dose mg/kg", "Wt. (kg)")
  path <- wd_docx(wd_id_rows(ids))
  back <- columns_specs_from_word(path)
  expect_identical(names(back@columns), ids)
  expect_identical(unname(vapply(back@columns, function(s) s@id, "")), ids)
})

test_that("the ends of a Word id are trimmed", {
  path <- wd_docx(wd_id_rows(c("  Padded ID  ", "Tail ID ")))
  back <- columns_specs_from_word(path)
  expect_identical(names(back@columns), c("Padded ID", "Tail ID"))
})

test_that("a line break or tab inside an id cell is deleted, not turned into a space", {
  path <- wd_docx(wd_id_rows(c("SUB\nJID", "CONSENT_\nDATE", "TAB\tID")))
  back <- columns_specs_from_word(path)
  expect_identical(names(back@columns), c("SUBJID", "CONSENT_DATE", "TABID"))
})

test_that("Unicode whitespace inside or at the edge of a Word id is removed, and the import does not abort", {
  # Written as code points so the file stays ASCII: thin space, ideographic
  # space, em space at the front.
  thin <- intToUtf8(0x2009)
  ideographic <- intToUtf8(0x3000)
  em <- intToUtf8(0x2003)
  path <- wd_docx(wd_id_rows(c(
    paste0("STUDY", thin, "ID"),
    paste0("SUBJ", ideographic, "ID"),
    paste0(em, "VISITID"),
    paste0("ARM", thin, "CODE", em)
  )))

  back <- NULL
  expect_no_error(back <- columns_specs_from_word(path))

  expect_identical(names(back@columns), c("STUDYID", "SUBJID", "VISITID", "ARMCODE"))
  expect_identical(unname(vapply(back@columns, function(s) s@id, "")), names(back@columns))
})

test_that("a plain space is kept while the other whitespace in the same id is removed", {
  thin <- intToUtf8(0x2009)
  path <- wd_docx(wd_id_rows(c(
    "STUDY ID",
    paste0("STUDY ID", thin, "CODE"),
    paste0(" ", intToUtf8(0x2003), "Padded ID  ")
  )))

  back <- columns_specs_from_word(path)

  expect_identical(names(back@columns), c("STUDY ID", "STUDY IDCODE", "Padded ID"))
})

test_that("a vertical tab or form feed inside an id is removed, not kept and not an abort", {
  # Word's XML cannot hold these two characters, so no .docx can carry them; an
  # extractor can still hand them back, so the id cleaning is exercised with the
  # table the reader would return.
  table <- wd_id_rows(c("STUDY\vID", "SUBJ\fID", "VISIT \vID"))
  path <- wd_docx(wd_id_rows(c("A", "B", "C")))
  testthat::local_mocked_bindings(
    docx_extract_all_tbls = function(...) list(table),
    .package = "docxtractr"
  )

  back <- NULL
  expect_no_error(back <- columns_specs_from_word(path))

  expect_identical(names(back@columns), c("STUDYID", "SUBJID", "VISIT ID"))
})

test_that("a table narrower or wider than colnames is an error, not a misaligned read", {
  path <- wd_docx(wd_fixture()[, c("id", "label", "type", "nullable", "description")])
  expect_error(columns_specs_from_word(path), class = "dta_word_import_error")
  back <- columns_specs_from_word(
    path,
    colnames = c("id", "label", "type", "nullable", "description")
  )
  expect_identical(back@columns$ARM@structure@type, "Char")
  expect_null(back@columns$ARM@structure@length)
})

test_that("a Length cell that is not a number is an error, not a silent NA", {
  path <- wd_docx(wd_fixture(length = "eight"))
  expect_error(columns_specs_from_word(path), class = "dta_word_import_error")
  expect_error(columns_specs_from_word(path), "eight", fixed = TRUE)
})

test_that("colnames must name the id column", {
  path <- wd_docx(wd_fixture())
  expect_error(
    columns_specs_from_word(
      path,
      colnames = c("x", "label", "type", "length", "format", "nullable", "description")
    ),
    class = "dta_word_import_error"
  )
})

test_that("a table_position that is not a table in the document is an error", {
  path <- wd_docx(wd_fixture())
  for (bad in list(0, 2, 1.5, NA_real_, c(1, 2), "1")) {
    expect_error(
      columns_specs_from_word(path, table_position = bad),
      class = "dta_word_import_error",
      info = deparse(bad)
    )
  }
})

test_that("the table export_specs_table() writes reads back to the same specification", {
  specs <- DTAColumnSpecCollection(columns = list(
    STUDYID = DTAColumnSpec(
      id = "STUDYID", label = "Study Identifier", type = "SAS Char",
      length = 10, nullable = FALSE
    ),
    ARM = DTAColumnSpec(
      id = "ARM", label = "Arm", type = "SAS Char", length = 8,
      nullable = TRUE, values = c("Placebo", "Active")
    ),
    VISIT = DTAColumnSpec(
      id = "VISIT", label = "Visit", type = "SAS Char", format = "SAS $20.",
      length = 20, nullable = TRUE, pattern = "^(Screening|Baseline|Week [0-9]+)$",
      description = "Planned visit"
    ),
    AGE = DTAColumnSpec(id = "AGE", label = "Age", type = "SAS Num", nullable = TRUE)
  ))

  for (layout in list(
    c("Variable Name", "Variable Label", "Type", "Length", "Format", "Nullable", "Description"),
    c("Variable Name", "Variable Label", "Type", "Format", "Nullable", "Description")
  )) {
    docx <- withr::local_tempfile(fileext = ".docx")
    export_specs_table(specs, file = docx, colnames = layout, quiet = TRUE)
    back <- columns_specs_from_word(docx)

    expect_identical(names(back@columns), names(specs@columns))
    for (id in names(specs@columns)) {
      want <- wd_facts(specs@columns[[id]])
      got <- wd_facts(back@columns[[id]])
      if (!"Length" %in% layout) {
        want$length <- NULL
        got$length <- NULL
      }
      expect_identical(got, want, info = paste(id, length(layout), "columns"))
    }
  }
})


word_round_trip_collection <- function() {
  DTAColumnSpecCollection(columns = list(
    TXT = DTAColumnSpec(id = "TXT", label = "Text", type = "SAS Char", length = 10, nullable = FALSE),
    CNT = DTAColumnSpec(id = "CNT", label = "Count", type = "SAS Int", format = "SAS 8.", nullable = TRUE),
    AMT = DTAColumnSpec(id = "AMT", label = "Amount", type = "SAS Num", format = "SAS BEST12.", nullable = TRUE)
  ))
}

test_that("columns_specs_from_word() reads back what export_specs_table() wrote", {
  original <- word_round_trip_collection()
  f <- tempfile(fileext = ".docx")
  on.exit(unlink(f, force = TRUE), add = TRUE)
  export_specs_table(original, file = f, quiet = TRUE)

  back <- columns_specs_from_word(f)

  expect_identical(names(back@columns), c("TXT", "CNT", "AMT"))
  expect_identical(
    vapply(back@columns, function(x) x@structure@type, character(1)),
    c(TXT = "Char", CNT = "Int", AMT = "Num")
  )
  expect_null(back@columns$TXT@structure@format)
  expect_identical(back@columns$CNT@structure@format, "8.")
  expect_identical(back@columns$AMT@structure@format, "BEST12.")
  expect_equal(back@columns$TXT@structure@length, 10)
  expect_null(back@columns$CNT@structure@length)
  expect_identical(back@columns$TXT@nullable, FALSE)
  expect_identical(back@columns$CNT@nullable, TRUE)
})

test_that("columns_specs_from_word() takes the backend of an unprefixed Format from the Type cell", {
  fixture <- data.frame(
    id = c("A", "B"),
    label = c("a", "b"),
    type = c("SAS Char", "SAS Num"),
    length = c("10", ""),
    format = c("$10.", ""),
    nullable = c("No", "Yes"),
    description = c("d1", "d2"),
    stringsAsFactors = FALSE
  )
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path, force = TRUE), add = TRUE)
  doc <- flextable::body_add_flextable(officer::read_docx(), flextable::flextable(fixture))
  print(doc, target = path)

  back <- columns_specs_from_word(path)

  expect_identical(back@columns$A@structure@format, "$10.")
  expect_identical(back@columns$A@structure@backend, "SAS")
  expect_null(back@columns$B@structure@format)
})

test_that("a spaced column id survives export_specs_table() and columns_specs_from_word()", {
  ids <- c("Subject ID", "Visit Date (UTC)", "Dose mg/kg")
  original <- DTAColumnSpecCollection(columns = stats::setNames(
    lapply(ids, function(id) DTAColumnSpec(id = id, label = "x", type = "SAS Char", length = 10, nullable = FALSE)),
    ids
  ))
  f <- tempfile(fileext = ".docx")
  on.exit(unlink(f, force = TRUE), add = TRUE)
  export_specs_table(original, file = f, quiet = TRUE)

  back <- columns_specs_from_word(f)

  expect_identical(names(back@columns), ids)
  expect_identical(unname(vapply(back@columns, function(s) s@id, "")), ids)
})

# ---- the R vocabulary ------------------------------------------------------------

test_that("an R table is read: the type cell carries the backend, a prefixed format is kept", {
  path <- wd_docx(data.frame(
    id = c("NAME", "AGE", "COUNT", "DAY", "STAMP", "TOD"),
    label = c("n", "a", "c", "d", "s", "t"),
    type = c("R character", "R numeric", "R integer", "R Date", "R POSIXct", "R hms"),
    length = c("12", "", "", "", "", ""),
    format = c("", "", "", "R %Y-%m-%d", "R %Y-%m-%dT%H:%M:%SZ", "R %H:%M"),
    nullable = c("No", "Yes", "No", "Yes", "Yes", "Yes"),
    description = "d",
    stringsAsFactors = FALSE
  ))
  back <- columns_specs_from_word(path)
  facts <- function(id) wd_facts(back@columns[[id]])
  expect_identical(facts("NAME")[c("backend", "type", "format", "length")], list(
    backend = "R", type = "character", format = NULL, length = 12
  ))
  expect_identical(facts("AGE")[c("backend", "type", "format")], list(
    backend = "R", type = "numeric", format = NULL
  ))
  expect_identical(facts("COUNT")$type, "integer")
  expect_identical(facts("DAY")[c("backend", "type", "format")], list(
    backend = "R", type = "Date", format = "%Y-%m-%d"
  ))
  expect_identical(facts("STAMP")$format, "%Y-%m-%dT%H:%M:%SZ")
  expect_identical(facts("TOD")[c("type", "format")], list(type = "hms", format = "%H:%M"))
})

test_that("an R format cell without its prefix takes the backend of the Type cell", {
  path <- wd_docx(data.frame(
    id = c("DAY", "STAMP", "OLD"),
    label = c("d", "s", "o"),
    type = c("R Date", "R POSIXct", "SAS Char"),
    length = c("", "", "6"),
    format = c("%d.%m.%Y", "%Y-%m-%d %H:%M", "$6."),
    nullable = "Yes", description = "x",
    stringsAsFactors = FALSE
  ))
  back <- columns_specs_from_word(path)
  expect_identical(wd_facts(back@columns$DAY)[c("backend", "type", "format")], list(
    backend = "R", type = "Date", format = "%d.%m.%Y"
  ))
  expect_identical(wd_facts(back@columns$STAMP)[c("backend", "type", "format")], list(
    backend = "R", type = "POSIXct", format = "%Y-%m-%d %H:%M"
  ))
  # the SAS row beside them is restored as before
  expect_identical(wd_facts(back@columns$OLD)[c("backend", "type", "format")], list(
    backend = "SAS", type = "Char", format = "$6."
  ))
})

test_that("a blank format cell on an R date, time or timestamp stores the default format", {
  path <- wd_docx(data.frame(
    id = c("DAY", "STAMP", "TOD"),
    label = "x",
    type = c("R Date", "R POSIXct", "R hms"),
    length = "", format = "", nullable = "Yes", description = "x",
    stringsAsFactors = FALSE
  ))
  back <- columns_specs_from_word(path)
  expect_identical(back@columns$DAY@structure@format, "%Y-%m-%d")
  expect_identical(back@columns$STAMP@structure@format, "%Y-%m-%d %H:%M:%S")
  expect_identical(back@columns$TOD@structure@format, "%H:%M:%S")
})

test_that("an R type is read case-insensitively and a type that is not an R type is refused", {
  path <- wd_docx(data.frame(
    id = c("A", "B"), label = "x", type = c("R DOUBLE", "R INTEGER"),
    length = "", format = "", nullable = "Yes", description = "x",
    stringsAsFactors = FALSE
  ))
  back <- columns_specs_from_word(path)
  expect_identical(back@columns$A@structure@type, "numeric")
  expect_identical(back@columns$B@structure@type, "integer")

  bad <- wd_docx(wd_fixture(type = "R complex", format = "", length = ""))
  expect_error(columns_specs_from_word(bad), regexp = "must\\s+be\\s+one\\s+of")
})

test_that("a Word table written by export_specs_table() reads back as the same R specs", {
  columns <- list(
    NAME = DTAColumnSpec(id = "NAME", label = "Name", type = "R character", length = 12, nullable = FALSE),
    AGE = DTAColumnSpec(id = "AGE", label = "Age", type = "R numeric", nullable = TRUE),
    COUNT = DTAColumnSpec(id = "COUNT", label = "Count", type = "R integer", nullable = FALSE),
    FLAG = DTAColumnSpec(id = "FLAG", label = "Flag", type = "R logical", nullable = TRUE, values = c("TRUE", "FALSE")),
    DAY = DTAColumnSpec(id = "DAY", label = "Day", type = "R Date", format = "R %d.%m.%Y", nullable = TRUE),
    STAMP = DTAColumnSpec(id = "STAMP", label = "Stamp", type = "R POSIXct", nullable = TRUE),
    TOD = DTAColumnSpec(id = "TOD", label = "Time", type = "R hms", format = "R %H:%M", nullable = TRUE)
  )
  original <- DTAColumnSpecCollection(columns = columns)
  f <- tempfile(fileext = ".docx")
  on.exit(unlink(f, force = TRUE), add = TRUE)
  export_specs_table(original, file = f, quiet = TRUE)

  back <- columns_specs_from_word(f)

  expect_identical(names(back@columns), names(columns))
  for (id in names(columns)) {
    expect_identical(wd_facts(back@columns[[id]]), wd_facts(columns[[id]]), info = id)
  }
  # the default format an R timestamp was given is written, so it is read back
  expect_identical(back@columns$STAMP@structure@format, "%Y-%m-%d %H:%M:%S")
})

test_that("permitted values on an R character column are warned about when YAML read them as numbers", {
  expect_warning(
    specs_from_list(list(list(id = "A", type = "R character", values = c(1.1, 2))), NULL),
    regexp = "read\\s+as\\s+numbers"
  )
  # an R numeric, integer or logical column holds no text: nothing to warn about
  expect_no_warning(specs_from_list(list(list(id = "A", type = "R numeric", values = c(1.1, 2))), NULL))
  expect_no_warning(specs_from_list(list(list(id = "A", type = "R integer", values = c(1, 2))), NULL))
  expect_no_warning(specs_from_list(list(list(id = "A", type = "R logical", values = c("TRUE", "FALSE"))), NULL))
})

# ---- Nullable words, id-less rows, values with separators (N3) ----------------

test_that("nullable reads a fixed list of yes words and of no words, qualified or not", {
  path <- wd_docx(data.frame(
    id = c("A", "B", "C", "D", "E", "F", "G", "H"),
    label = "x", type = "SAS Char", length = "1", format = "SAS $1.",
    nullable = c("yes", "Y", "True", "no", "N", "FALSE", "No (not allowed)", "Yes (if consented)"),
    description = "d",
    stringsAsFactors = FALSE
  ))
  back <- columns_specs_from_word(path)
  expect_identical(
    unname(vapply(back@columns, function(s) s@nullable, NA)),
    c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, TRUE)
  )
})

test_that("a qualifier after the nullable word may follow a bracket, a punctuation mark, a no-break space or a spaced dash", {
  cells <- c(
    # yes
    "Yes!", "Yes. If consented", "Yes.", "Yes[optional]", "Yes)", "Y, if consented", "True; always",
    "Yes: see note", "YES- confirmed", "Yes \u2013 confirmed", "Yes\u2014 confirmed", "Yes\u00a0(default)",
    "Yes (see note)", "Yes, N.A. allowed", "Yes (if AGE \u2265 18)",
    # no
    "No!", "No. Not applicable", "No[none]", "N: none", "False, never", "No\u00a0(default)", "no \u2014 never",
    "No.", "No (order)"
  )
  path <- wd_docx(data.frame(
    id = paste0("C", seq_along(cells)),
    label = "x", type = "SAS Char", length = "1", format = "SAS $1.",
    nullable = cells, description = "d", stringsAsFactors = FALSE
  ))
  back <- columns_specs_from_word(path)
  expect_identical(
    unname(vapply(back@columns, function(s) s@nullable, NA)),
    c(rep(TRUE, 15L), rep(FALSE, 9L)),
    info = paste(cells, collapse = " | ")
  )
})

test_that("a nullable cell that is neither a yes word nor a no word aborts naming the column and the cell", {
  for (word in c(
    "T", "Ja", "Nein", "1", "0", "maybe", "Yesterday", "Nothing", "N/A", "n.a.", "N.A.", "Y/N",
    "N-A", "y-axis", "No-go", "Yes-", "Yes\u2013no", "Y.N", "T/F", "Yes?", "No|Yes",
    # an unfilled template cell that lists both choices is no answer
    "Y / N", "Yes / No", "Y or N", "N / A", "Ja / Nein", "Ja oder Nein", "Yes | No", "True or False",
    "Y /N", "YES OR NO", "No or",
    # so does one that names both answers without a slash, or is not decided
    "Y, N", "Yes No", "Yes and No", "Yes (Y) / No (N)", "Yes - No", "Yes [No]", "Yes; no", "Yes vs no",
    "True False", "Yes & No", "Y \uff0f N", "N \uff0f A", "Y \u2215 N", "No, Yes",
    "Yes \u2610 No \u2610", "Yes (TBD)", "Yes TBC", "Yes (?)", "Yes (to be confirmed)",
    # an unfilled form: blanks, an instruction to the reader, not yet known
    "Yes __ No __", "Yes__ No__", "Yes No please select one", "Yes, no please choose",
    "Yes No delete as appropriate", "Yes (TBA)", "Yes (T.B.C.)", "Yes (or No)",
    "Yes (Y) No (N)",
    # the choice in brackets
    "Yes (Y / N)", "Yes (Yes or No)", "Yes (OR No)", "Y (Y / N)", "Yes (__ No)",
    # boxes, blanks and dots that are still to be filled in, whatever stands for them
    "Yes \u2610 (No \u2610)", "Yes [ ] (No [ ])", "Yes ... (No ...)", "No \u2610 (Yes \u2610)", "No [ ] (Yes [ ])",
    "No ... (Yes ...)", "Yes \u2610", "No \u2612", "Yes [ ]", "Yes [x]", "Yes ...", "Yes...", "Yes \u2026", "Yes ____",
    "Yes \uf0a8", "Yes \uf06f mandatory", "Yes o", "Yes x", "Yes ()", "Yes .. mandatory", "Yes [] mandatory", "N - A",
    # a remark that names an answer, however it is meant
    "Yes (if DTHFL = N)", "Yes, if DTHFL = N", "Yes (max. n = 5)", "Yes, no further action", "Yes (no date if ongoing)",
    "Yes (N/A if not done)", "No (values Y/N)", "No (always true)", "No (required if consent = Yes)",
    # white space alone sets off no remark
    "Yes mandatory", "Yes o mandatory", "Yes Nein", "Yes Not", "Yes FORMCHECKBOX", "Yes Choose an item.",
    "No order", "No decision yet", "No information", "Yes, 'No'",
    # still open, or an unfilled form field
    "Yes (tick one)", "Yes (select one)", "Yes (delete if not applicable)", "Yes (undecided)",
    "Yes (not yet decided)", "Yes (pending)", "Yes (to be completed)", "Yes (bitte ankreuzen)",
    "Yes (delete one)", "Yes (circle one)", "Yes (specify)", "Yes (to be defined)",
    "Yes ( - ) Nein ( - )", "Yes, FORMCHECKBOX", "Yes, click or tap here to enter text."
  )) {
    path <- wd_docx(wd_fixture(id = "CONSENT", nullable = word))
    err <- tryCatch(columns_specs_from_word(path), error = function(e) e)
    expect_s3_class(err, "dta_word_import_error")
    expect_match(conditionMessage(err), "CONSENT", fixed = TRUE, info = word)
    expect_match(conditionMessage(err), word, fixed = TRUE, info = word)
  }
})

test_that("a placeholder with a backslash between the choices aborts", {
  path <- wd_docx(wd_fixture(id = "CONSENT", nullable = "Y \\ N"))
  expect_error(columns_specs_from_word(path), class = "dta_word_import_error")
})

test_that("a placeholder that lists both choices aborts also when no-break spaces set the slash off", {
  path <- wd_docx(wd_fixture(id = "CONSENT", nullable = "Yes\u00a0/\u00a0No"))
  expect_error(columns_specs_from_word(path), class = "dta_word_import_error")
})

test_that("a row with content but no id aborts instead of vanishing; a wholly blank row is still dropped", {
  path <- wd_docx(data.frame(
    id = c("A", "", "", "C"),
    label = c("a", "orphan label", "", "c"), type = c("SAS Char", "SAS Char", "", "SAS Char"),
    length = c("1", "1", "", "1"), format = c("SAS $1.", "SAS $1.", "", "SAS $1."),
    nullable = c("No", "No", "", "No"), description = c("d", "d", "", "d"),
    stringsAsFactors = FALSE
  ))
  err <- tryCatch(columns_specs_from_word(path), error = function(e) e)
  expect_s3_class(err, "dta_word_import_error")
  # the row is named by its position below the header row: the second
  expect_match(conditionMessage(err), "Row 2 below the header of table", fixed = TRUE)

  # without the orphan row the blank one between is dropped as before
  ok <- wd_docx(data.frame(
    id = c("A", "", "C"), label = c("a", "", "c"), type = c("SAS Char", "", "SAS Char"),
    length = c("1", "", "1"), format = c("SAS $1.", "", "SAS $1."),
    nullable = c("No", "", "No"), description = c("d", "", "d"),
    stringsAsFactors = FALSE
  ))
  expect_identical(names(columns_specs_from_word(ok)@columns), c("A", "C"))
})

test_that("permitted values that contain the separator, quotes or edge spaces survive the Word round trip", {
  values <- c("Yes; confirmed", "No", " 'q' ", "say \"hi\"", "plain", "a;b;c", "'single'", "")
  original <- DTAColumnSpecCollection(columns = list(
    ANS = DTAColumnSpec(
      id = "ANS", label = "Answer", type = "SAS Char", length = 20,
      nullable = FALSE, values = values, description = "An answer"
    )
  ))
  f <- withr::local_tempfile(fileext = ".docx")
  export_specs_table(original, file = f, quiet = TRUE)
  back <- columns_specs_from_word(f)
  expect_identical(unlist(back@columns$ANS@values, use.names = FALSE), values)
  expect_identical(back@columns$ANS@description, "An answer")
})

test_that("a quoted token is read as typed, an unquoted one is trimmed and stripped of one pair of quotes", {
  path <- wd_docx(wd_fixture(description = "#@values: \"a; b\" ; \"c\"\"d\" ;  x  ; 'y'"))
  back <- columns_specs_from_word(path)
  expect_identical(unlist(back@columns$ARM@values, use.names = FALSE), c("a; b", "c\"d", "x", "y"))
})

test_that("a permitted value with a line break is refused on export rather than written unreadably", {
  spec <- DTAColumnSpecCollection(columns = list(
    ANS = DTAColumnSpec(
      id = "ANS", label = "Answer", type = "SAS Char", length = 20,
      nullable = FALSE, values = c("one\ntwo", "three")
    )
  ))
  f <- withr::local_tempfile(fileext = ".docx")
  err <- tryCatch(export_specs_table(spec, file = f, quiet = TRUE), error = function(e) e)
  expect_s3_class(err, "dta_word_export_error")
  expect_match(conditionMessage(err), "ANS", fixed = TRUE)
  expect_false(file.exists(f))
})

# One column holding `values`, exported to a Word table and read back.
word_values_round_trip <- function(values, id = "ANS", length = 20) {
  spec <- DTAColumnSpecCollection(columns = list(
    ANS = DTAColumnSpec(
      id = id, label = "Answer", type = "SAS Char", length = length,
      nullable = FALSE, values = values
    )
  ))
  f <- withr::local_tempfile(fileext = ".docx", .local_envir = parent.frame())
  export_specs_table(spec, file = f, quiet = TRUE)
  unlist(columns_specs_from_word(f)@columns[[id]]@values, use.names = FALSE)
}

test_that("a permitted value with white space at its start or end, or a tab inside it, comes back from a real Word file as it was", {
  values <- c(
    "\u2003em space", "\u3000ideographic", " plain space", "x\u2003", "\u00a0no-break",
    "c\td", "\tleading tab", "trailing tab\t", "two\t\ttabs", "a;b", ""
  )
  expect_identical(word_values_round_trip(values), values)
})

test_that("a permitted value holding a character a Word file cannot hold is refused on export, whichever it is", {
  for (bad in c("\f", "\v", "\001", "\b", "\037", "\016", intToUtf8(0xFFFEL), intToUtf8(0xFFFFL))) {
    spec <- DTAColumnSpecCollection(columns = list(
      ANS = DTAColumnSpec(
        id = "ANS", label = "Answer", type = "SAS Char", length = 20,
        nullable = FALSE, values = c("fine", paste0("x", bad, "y"))
      )
    ))
    f <- withr::local_tempfile(fileext = ".docx")
    err <- tryCatch(export_specs_table(spec, file = f, quiet = TRUE), error = function(e) e)
    expect_s3_class(err, "dta_word_export_error")
    expect_match(conditionMessage(err), "ANS", fixed = TRUE)
    expect_match(conditionMessage(err), "cannot hold", fixed = TRUE)
    expect_false(file.exists(f))
  }
})

test_that("numeric permitted values are written in plain digits, as in the document table", {
  expect_identical(word_values_round_trip(c(1e5, 250000, 3.5, 1e15, 1e-5)), c("100000", "250000", "3.5", "1000000000000000", "0.00001"))
  expect_identical(word_values_round_trip(c(1L, 20L)), c("1", "20"))
  # the rule of the column table: the first of the roundings to 15, 16 and 17
  # digits that reads back as the same double, plain up to 25 characters (2^70 is
  # 1180591620717411303424, whose 17 digits are 1.1805916207174113e21; 1e40 and
  # 1e-300 would take more than 25)
  expect_identical(
    word_values_round_trip(c(exact_double("1e-300"), 2^70, exact_double("1e40"), exact_double("12345678901234567890")), length = 30),
    c("1e-300", "1180591620717411300000", "1e+40", "12345678901234567000")
  )
})

test_that("splitting a long value tag line takes no longer than reading it", {
  # 20 000 plain values: the line is read once, not once per value.
  values <- sprintf("code%05d", seq_len(20000L))
  line <- paste(values, collapse = "; ")
  elapsed <- system.time(got <- dta_word_split_values(line, ";"))[["elapsed"]]
  expect_identical(got, values)
  expect_lt(elapsed, 10)
})

test_that("one quoted value among thousands does not make the split slow", {
  # The quoted token used to send the whole line down a path that copied the
  # rest of it for every token: 10 000 values took 17 s.
  values <- c(sprintf("code%05d", 1:5000), "a;b \"c\"", sprintf("more%05d", 1:5000), " lead")
  line <- paste(dta_word_quote_values(values, "ID"), collapse = "; ")
  elapsed <- system.time(got <- dta_word_split_values(line, ";"))[["elapsed"]]
  expect_identical(got, values)
  expect_lt(elapsed, 3)
})

test_that("the value splitter keeps reading around a quote that does not close or does not end its token", {
  split <- function(line) dta_word_split_values(line, ";")
  # a quote that never closes: the piece stays plain, the next token is read on
  expect_identical(split("\"open; b; c"), c("open", "b", "c"))
  # a closing quote followed by more text is not a close
  expect_identical(split("\"a\" b; c"), c("a\" b", "c"))
  # two quoted tokens in a row, the first holding the separator
  expect_identical(split("\"a;b\"; \"c;d\""), c("a;b", "c;d"))
  # a doubled quote inside, and a quoted empty value
  expect_identical(split("\"say \"\"hi\"\"\"; \"\""), c("say \"hi\"", ""))
})

# One column of `values` through the Word table and back, then the data holding
# exactly those values checked against what came back.
word_round_trip_findings <- function(values) {
  spec <- DTAColumnSpecCollection(columns = list(
    X = DTAColumnSpec(id = "X", label = "x", type = "SAS Num", length = 8, nullable = FALSE, values = values)
  ))
  f <- withr::local_tempfile(fileext = ".docx")
  export_specs_table(spec, file = f, quiet = TRUE)
  back <- columns_specs_from_word(f)
  ds <- DTADataSetTabular(
    id = "d", specs = back, files = list(DTAFileCSV(filename = "d.csv")),
    tables = list(t1 = data.frame(X = values))
  )
  ds <- check(ds, persist = FALSE, quiet = TRUE)
  list(back = unlist(back@columns$X@values, use.names = FALSE), findings = NROW(messages(ds, as_tibble = FALSE)))
}

test_that("a number is written into the specifications table as the text that reads back as exactly that number", {
  # 9999999999999998 has 16 digits, 2^70 22, 1e23 is not exactly representable
  # (its double is 99999999999999991611392), 0.1 + 0.2 is not 0.3, and 1/3 takes
  # 16 digits: each is written as a text that a correctly rounded reader (arrow's)
  # reads back as that very double, whatever R's own parser makes of the text
  values <- c(
    exact_double("9999999999999998"), 2^70, exact_double("1e23"), 0.1 + 0.2, 1 / 3,
    exact_double("12345678901234567890"), exact_double("1e25"), exact_double("1e-300"), 100000, 1e-5
  )
  texts <- word_values_round_trip(values, length = 30)
  expect_identical(
    texts,
    c(
      "9999999999999998", "1180591620717411300000", "100000000000000000000000",
      "0.30000000000000004", "0.3333333333333333", "12345678901234567000", "1e+25",
      "1e-300", "100000", "0.00001"
    )
  )
  expect_identical(exact_double(texts), values)
})

test_that("data holding the permitted numbers passes against the table read back, and a neighbour is a finding", {
  # Only numbers R's own parser reads exactly on Windows go through the round
  # trip (none of the decimals it misreads there): a SAS Num column reads a
  # permitted value with as.numeric(), the reader of a data file
  values <- c(
    exact_double("9999999999999998"), 2^70, 0.1 + 0.2, 1 / 3,
    exact_double("12345678901234567890"), 100000, exact_double("0.00001")
  )
  got <- word_round_trip_findings(values)
  expect_identical(
    got$back,
    c(
      "9999999999999998", "1180591620717411300000", "0.30000000000000004",
      "0.3333333333333333", "12345678901234567000", "100000", "0.00001"
    )
  )
  expect_identical(got$findings, 0L)
  # the control: 0.3 is not the permitted 0.1 + 0.2, in the row that holds it
  spec <- DTAColumnSpecCollection(columns = list(
    X = DTAColumnSpec(id = "X", label = "x", type = "SAS Num", length = 8, nullable = FALSE, values = values)
  ))
  f <- withr::local_tempfile(fileext = ".docx")
  export_specs_table(spec, file = f, quiet = TRUE)
  ds <- DTADataSetTabular(
    id = "d", specs = columns_specs_from_word(f), files = list(DTAFileCSV(filename = "d.csv")),
    tables = list(t1 = data.frame(X = c(values[1:2], 0.3, values[4])))
  )
  found <- messages(check(ds, persist = FALSE, quiet = TRUE), as_tibble = FALSE)
  expect_identical(as.integer(found$row), 3L)
})

test_that("a number next to a power of two is written as the text that a correctly rounded reader reads back as it", {
  # Built by arithmetic, not by a parser: the doubles just below 2^652, 2^-506
  # and 2^594 (whose 15-digit and 16-digit texts read as the power on some
  # readers), the power 2^594 and the doubles of the hand list. R's own parser
  # misreads some texts next to a power of two on Windows, so they are not sent
  # through the data check here: the writer is the subject, and the reader is
  # arrow's
  values <- c(
    (2 - 2^-52) * 2^651, (2 - 2^-52) * 2^-507, (2 - 2^-52) * 2^593, 2^594,
    (2 - 17 * 2^-52) * 2^-572, 2^-594
  )
  texts <- word_values_round_trip(values, length = 30)
  expect_identical(
    texts,
    c(
      "1.868775676978051e+196", "4.773338067968132e-153", "6.483618076376551e+178",
      "6.4836180763765515e+178", "1.2938158758247e-172", "1.542348713665846e-179"
    )
  )
  expect_identical(exact_double(texts), values)
})

test_that("a decimal permitted in the table and the same text in a data file are the same number", {
  # R's parser rounds twice and misreads about one seven-digit decimal in four
  # to five thousand on Windows (8.590808, 5.763849 and 6.701349 are three), so a
  # schema that read the table's texts by another parser than the data file's
  # would call a delivery holding exactly the permitted decimals a finding.
  # Both sides read by as.numeric(): the same text is the same number, whichever
  # way R's parser reads it. The decimals are the texts of the table: their
  # doubles are the correctly rounded readings, which are written back as these
  # very texts (1.2938158758247e-172 is 15 digits with the zero left off).
  decimals <- c("8.590808", "5.763849", "6.701349", "1.2938158758247e-172", "1234.56789012345")
  spec <- DTAColumnSpecCollection(columns = list(
    X = DTAColumnSpec(id = "X", label = "x", type = "SAS Num", length = 8, nullable = FALSE, values = exact_double(decimals))
  ))
  f <- withr::local_tempfile(fileext = ".docx")
  export_specs_table(spec, file = f, quiet = TRUE)
  back <- columns_specs_from_word(f)
  expect_identical(unlist(back@columns$X@values, use.names = FALSE), decimals)
  delivered <- function(texts, stream) {
    path <- withr::local_tempfile(fileext = ".csv", .local_envir = parent.frame())
    writeLines(c("X", texts), path)
    ds <- DTADataSetTabular(id = "d", specs = back, files = list(DTAFileCSV(filename = basename(path))))
    ds <- load_file(ds, file = path, handler_index = 1, stream = stream)
    messages(check(ds, persist = FALSE, quiet = TRUE), as_tibble = FALSE)
  }
  for (stream in c("never", "always")) {
    expect_identical(NROW(delivered(decimals, stream)), 0L, info = stream)
  }
  # the control: the next decimal is not permitted, in the row that holds it
  found <- delivered(c(decimals[1:3], "8.590809"), "never")
  expect_identical(as.integer(found$row), 4L)
})

test_that("a length of a thousand or more is written without a big mark and read back as it was", {
  # flextable writes the number 1000 as "1,000" and 32767 as "32,767", which the
  # reader refused: SAS allows a character length up to 32767
  lengths <- c(A = 8, B = 999, C = 1000, D = 32767)
  spec <- DTAColumnSpecCollection(columns = stats::setNames(
    lapply(names(lengths), function(id) {
      DTAColumnSpec(id = id, label = id, type = "SAS Char", length = lengths[[id]], nullable = FALSE)
    }),
    names(lengths)
  ))
  f <- withr::local_tempfile(fileext = ".docx")
  export_specs_table(spec, file = f, quiet = TRUE)
  cells <- docxtractr::docx_extract_all_tbls(docxtractr::read_docx(f))[[1]]
  expect_identical(cells[["Length"]], c("8", "999", "1000", "32767"))
  back <- columns_specs_from_word(f)
  expect_identical(
    vapply(back@columns, function(s) as.numeric(s@structure@length), numeric(1)),
    lengths
  )
})

test_that("an undecided answer is refused however it is spaced", {
  path <- wd_docx(wd_fixture(id = "CONSENT", nullable = "Yes (to  be confirmed)"))
  expect_error(columns_specs_from_word(path), class = "dta_word_import_error")
})

test_that("a refused Nullable cell says what to write instead", {
  path <- wd_docx(wd_fixture(id = "CONSENT", nullable = "Yes (if DTHFL = N)"))
  err <- tryCatch(columns_specs_from_word(path), error = function(e) e)
  told <- gsub("\\s+", " ", conditionMessage(err))
  expect_match(told, "Write Yes, Y or True, or No, N or False", fixed = TRUE)
  expect_match(told, "must not name Yes, No, Y, N, True or False", fixed = TRUE)
})

test_that("a check box from a symbol font is not lost from a Nullable cell", {
  # flextable writes no <w:sym/>: put a Wingdings box into the cell's run.
  with_box <- function(where, cell = "SYMBOL") {
    path <- wd_docx(wd_fixture(id = "CONSENT", nullable = if (cell == "SYMBOL") "SYMBOL" else "Yes"))
    dir <- withr::local_tempdir()
    utils::unzip(path, exdir = dir)
    xml <- file.path(dir, "word", "document.xml")
    doc <- xml2::read_xml(xml)
    text <- xml2::xml_find_first(doc, sprintf("//*[local-name()='t'][text()='%s']", cell))
    box <- xml2::xml_add_sibling(text, "w:sym", .where = where)
    xml2::xml_set_attr(box, "w:font", "Wingdings")
    xml2::xml_set_attr(box, "w:char", "F06F")
    if (cell == "SYMBOL") xml2::xml_text(text) <- "Yes"
    xml2::write_xml(doc, xml)
    out <- withr::local_tempfile(fileext = ".docx", .local_envir = parent.frame())
    zip::zip(out, list.files(dir, recursive = TRUE, all.files = TRUE), root = dir)
    out
  }
  for (where in c("before", "after")) {
    expect_error(columns_specs_from_word(with_box(where)), class = "dta_word_import_error", info = where)
  }
  # In another cell the symbol is left out: the id stays the id.
  back <- columns_specs_from_word(with_box("after", cell = "CONSENT"))
  expect_identical(names(back@columns), "CONSENT")
  expect_true(back@columns$CONSENT@nullable)
})
