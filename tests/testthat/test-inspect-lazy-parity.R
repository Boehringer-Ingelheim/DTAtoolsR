# inspect() and explain_messages() on a delivery held lazily (streamed) must say
# what they say for the same delivery held in memory. check() types every batch
# by the column specs before a rule sees it; inspect() used to recompute a
# rule's failing rows from the raw text of the file, so on a declared-numeric
# column the two disagreed (REVIEW c3-stream-02).
#
# The oracle is the in-memory path of the same file AND a literal worked out by
# hand for each fixture -- never the output of inspect() itself. Where the two
# paths are meant to disagree is not a case here: there is none. A value that
# cannot be read as the declared type is NA on both.
#
# Row numbers below are the file's data rows, counted from 1.

pl_dataset <- function(specs, lines, stream) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  path <- file.path(dir, "pl.csv")
  writeLines(lines, path)
  ds <- DTADataSetTabular(
    id = "d", specs = specs,
    files = list(DTAFileCSV(filename = basename(path)))
  )
  ds <- load_file(ds, file = path, handler_index = 1, stream = stream)
  check(ds, persist = FALSE, quiet = TRUE)
}

# The rows `inspect()` lists as failing for the one rule message of a dataset.
pl_failing_rows <- function(ds) {
  msgs <- messages(ds, as_tibble = FALSE)
  rule_id <- msgs$id[msgs$source == "rule"]
  stopifnot(length(rule_id) == 1L)
  info <- inspect(ds, id = rule_id, as_tibble = FALSE)
  list(
    count = info$failing_row_count[[1]],
    rows = if (".row" %in% sub("^failing_", "", names(info))) {
      sort(unique(as.integer(info[[grep("^failing_\\.row$", names(info), value = TRUE)]])))
    } else {
      integer(0)
    }
  )
}

pl_fixtures <- function() {
  num <- function(id, nullable = TRUE) DTAColumnSpec(id = id, type = "SAS Num", nullable = nullable)
  chr <- function(id, nullable = TRUE) DTAColumnSpec(id = id, type = "SAS Char", nullable = nullable)

  list(
    # AGE "abc" is an import error and NA in the typed column. NA is not
    # outside 18..65, so only 70 (row 3) breaks the rule.
    range_declared_numeric = list(
      specs = DTAColumnSpecCollection(
        columns = list(ID = chr("ID"), AGE = num("AGE")),
        rules = list(DTARuleFactory("age_range", "col_range", columns = "AGE", min = 18, max = 65))
      ),
      lines = c("ID,AGE", "a,30", "b,abc", "c,70"),
      failing = 3L
    ),
    # "1.50" and "1.5" are one number: rows 1 and 2 are a duplicate set, row 3
    # (2) is alone.
    unique_declared_numeric = list(
      specs = DTAColumnSpecCollection(
        columns = list(AMOUNT = num("AMOUNT")),
        rules = list(DTARuleFactory("amount_unique", "col_unique", columns = "AMOUNT"))
      ),
      lines = c("AMOUNT", "1.50", "1.5", "2"),
      failing = c(1L, 2L)
    ),
    # IF AGE >= 18 THEN CONSENT is not empty. Row 1: 25 and consented. Row 2:
    # AGE "abc" is NA, so the IF is not met and the row is not checked. Row 3:
    # 40 and no consent.
    condition_declared_numeric_if = list(
      specs = DTAColumnSpecCollection(
        columns = list(AGE = num("AGE"), CONSENT = chr("CONSENT")),
        rules = list(DTARuleFactory(
          "adult_consent", "col_condition",
          condition = list(AGE = list(min = 18)),
          then = list(CONSENT = list(empty = FALSE))
        ))
      ),
      lines = c("AGE,CONSENT", "25,Y", "abc,", "40,"),
      failing = 3L
    ),
    # Within a subject, a score of at least 10 requires a FLAG of Y. s1 (12, Y)
    # is fine. s2 holds only "abc", NA once typed, so nothing is required of it.
    # s3 (15, N) is the one violation, in row 3.
    group_requires_declared_numeric_if = list(
      specs = DTAColumnSpecCollection(
        columns = list(SUBJ = chr("SUBJ"), SCORE = num("SCORE"), FLAG = chr("FLAG")),
        rules = list(DTARuleFactory(
          "high_needs_flag", "group_condition",
          group_by = "SUBJ",
          conditions = list(
            high = list(SCORE = list(min = 10)),
            flagged = list(FLAG = list(equals = "Y"))
          ),
          constraints = list(list(
            id = "k1", type = "requires", `if` = "high", then = "flagged"
          ))
        ))
      ),
      lines = c("SUBJ,SCORE,FLAG", "s1,12,Y", "s2,abc,N", "s3,15,N"),
      failing = 3L
    ),
    # Negative control: typing must stay with the columns that are declared
    # numeric. CODE is declared as text, so "007" is the text "007" and is not
    # equal to "7". Row 1 meets the IF and is not flagged. Row 2 does not meet
    # the IF -- it would, were every column typed as a number -- and row 3
    # does not either.
    condition_declared_text = list(
      specs = DTAColumnSpecCollection(
        columns = list(CODE = chr("CODE"), FLAG = chr("FLAG")),
        rules = list(DTARuleFactory(
          "code_needs_flag", "col_condition",
          condition = list(CODE = list(equals = "7")),
          then = list(FLAG = list(equals = "Y"))
        ))
      ),
      lines = c("CODE,FLAG", "7,N", "007,N", "x,N"),
      failing = 1L
    )
  )
}

test_that("inspect() lists the rows check() counted, for a table held in memory and a streamed one alike", {
  for (name in names(pl_fixtures())) {
    fx <- pl_fixtures()[[name]]
    for (stream in c("never", "always")) {
      ds <- pl_dataset(fx$specs, fx$lines, stream)
      expect_identical(
        dta_table_is_lazy(tables(ds)[[1]]), identical(stream, "always"),
        info = paste(name, stream, "holding")
      )
      got <- pl_failing_rows(ds)
      expect_identical(got$rows, fx$failing, info = paste(name, "- failing rows, stream =", stream))
      expect_identical(got$count, length(fx$failing), info = paste(name, "- failing_row_count, stream =", stream))
    }
  }
})

test_that("the row context of an import message shows the typed value on a streamed table, as it does in memory", {
  fx <- pl_fixtures()$range_declared_numeric
  eager <- pl_dataset(fx$specs, fx$lines, "never")
  lazy <- pl_dataset(fx$specs, fx$lines, "always")

  context_of <- function(ds) {
    msgs <- messages(ds, as_tibble = FALSE)
    info <- inspect(ds, id = msgs$id[msgs$source == "import"], as_tibble = FALSE)
    as.data.frame(lapply(info[, grep("^context_", names(info)), drop = FALSE], as.character))
  }
  eager_context <- context_of(eager)
  lazy_context <- context_of(lazy)

  # The import message is about row 2 of the file, where AGE is "abc", which
  # the declared type turns into NA.
  expect_identical(eager_context$`context_.row`, "2")
  expect_true(is.na(eager_context$context_AGE))
  expect_identical(lazy_context, eager_context)
})

test_that("explain_messages() gives the same offending rows for a streamed table as for one in memory", {
  fx <- pl_fixtures()$unique_declared_numeric
  explained <- function(stream) {
    ds <- pl_dataset(fx$specs, fx$lines, stream)
    suppressMessages(explain_messages(ds, n = Inf))
  }
  eager <- explained("never")
  lazy <- explained("always")

  # The rule message: rows 1 and 2 are listed, and the explanation does not
  # claim that nothing offended.
  expect_identical(lazy$actual, eager$actual)
  expect_false(any(grepl("No offending rows were captured", lazy$actual, fixed = TRUE)))
  expect_true(all(grepl("1.5", lazy$actual, fixed = TRUE)))
})

test_that("dta_inspect_table_frame() types a lazily read frame by the column specs when given them", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "frame.csv")
  writeLines(c("ID,AGE", "a,30", "b,abc", "c,70"), path)
  ds <- dta_open_normalized_dataset(path, delim = ",", quote = '"', has_header = TRUE)
  specs <- DTAColumnSpecCollection(columns = list(
    ID = DTAColumnSpec(id = "ID", type = "SAS Char", nullable = TRUE),
    AGE = DTAColumnSpec(id = "AGE", type = "SAS Num", nullable = TRUE)
  ))

  typed <- dta_inspect_table_frame(ds, columns = c("ID", "AGE"), specs = specs)
  expect_true(is.numeric(typed$AGE))
  expect_equal(typed$AGE, c(30, NA, 70))
  expect_identical(typed$ID, c("a", "b", "c"))

  # A row bound and a column subset keep working, and a column no spec types
  # stays as read.
  bounded <- dta_inspect_table_frame(ds, columns = "AGE", max_row = 2, specs = specs)
  expect_equal(bounded$AGE, c(30, NA))

  untyped <- dta_inspect_table_frame(ds, columns = "AGE")
  expect_identical(as.character(untyped$AGE), c("30", "abc", "70"))
})

# ---------------------------------------------------------------------------
# One read for all the row contexts. inspect() used to open a scanner per
# message and read rows 1..k of the table for the context of row k, so a report
# of N messages over R rows cost O(N * R) (REVIEW c3-stream-13; measured in the
# pull request that closed it).
# ---------------------------------------------------------------------------

test_that("inspect() reads a streamed table once for the row contexts of all its messages", {
  # Forty rows break maxLength 8 in ID, every tenth row of 400: forty column
  # spec messages, each about a different row, and no rule.
  rows <- 400L
  id <- sprintf("A%07d", seq_len(rows))
  bad <- seq(10L, rows, by = 10L)
  id[bad] <- paste0(id[bad], "TOOLONG")
  lines <- c("ID,AGE", paste0(id, ",", seq_len(rows) %% 90L))
  specs <- DTAColumnSpecCollection(columns = list(
    ID = DTAColumnSpec(id = "ID", type = "SAS Char", length = 8, nullable = FALSE),
    AGE = DTAColumnSpec(id = "AGE", type = "SAS Num", nullable = TRUE)
  ))

  eager <- pl_dataset(specs, lines, "never")
  lazy <- pl_dataset(specs, lines, "always")
  expect_equal(nrow(messages(lazy, as_tibble = FALSE)), length(bad))

  reads <- 0L
  original <- dta_read_lazy_frame_unguarded
  testthat::local_mocked_bindings(
    dta_read_lazy_frame_unguarded = function(...) {
      reads <<- reads + 1L
      original(...)
    }
  )
  lazy_info <- inspect(lazy, as_tibble = FALSE)
  expect_lte(reads, 1L)

  # And what it shows is what the table in memory shows: the row each message
  # is about, 10, 20, ..., 400, with that row's ID.
  eager_info <- inspect(eager, as_tibble = FALSE)
  as_text <- function(info) {
    out <- info[order(info$id), grep("^context_", names(info)), drop = FALSE]
    as.data.frame(lapply(out, as.character), stringsAsFactors = FALSE)
  }
  expect_identical(as.integer(as_text(lazy_info)$`context_.row`), bad)
  expect_identical(as_text(lazy_info), as_text(eager_info))
  expect_identical(as_text(lazy_info)$context_ID, id[bad])

  # The report goes through the document's method, with the same single read.
  reads <- 0L
  dta <- DTA(datasets = list(lazy), metadata = DTAMetaData(title = "one read"))
  dta_info <- inspect(dta, as_tibble = FALSE)
  expect_lte(reads, 1L)
  expect_identical(as_text(dta_info), as_text(eager_info))
})

test_that("a message whose own columns the table lacks shows the table's first columns on a streamed table, as in memory", {
  # VISITDT is declared and not delivered: its required-column messages have no
  # column of their own to show, and neither SUBJECT_ID nor VISIT exists, so the
  # context is the first columns of the TABLE (ID, AGE, NOTE) -- not those that
  # happen to be read for the maxLength message of ID, which is about row 2.
  specs <- DTAColumnSpecCollection(columns = list(
    ID = DTAColumnSpec(id = "ID", type = "SAS Char", length = 3, nullable = FALSE),
    AGE = DTAColumnSpec(id = "AGE", type = "SAS Num", nullable = TRUE),
    NOTE = DTAColumnSpec(id = "NOTE", type = "SAS Char", nullable = TRUE),
    VISITDT = DTAColumnSpec(id = "VISITDT", type = "SAS Char", nullable = TRUE)
  ))
  lines <- c("ID,AGE,NOTE", "a,1,x", "TOOLONG,2,y")

  contexts <- function(stream) {
    ds <- pl_dataset(specs, lines, stream)
    msgs <- messages(ds, as_tibble = FALSE)
    info <- inspect(ds, as_tibble = FALSE)
    out <- lapply(msgs$id, function(i) {
      rec <- info[info$id == i, grep("^context_", names(info)), drop = FALSE]
      rec <- as.data.frame(lapply(rec, as.character), stringsAsFactors = FALSE)
      paste(paste(names(rec), unlist(rec[1, ]), sep = "="), collapse = "|")
    })
    stats::setNames(unlist(out), paste(msgs$keyword, msgs$row, sep = "@"))
  }
  eager <- contexts("never")
  lazy <- contexts("always")

  # By hand: the required message for row 2 shows row 2 of ID, AGE and NOTE.
  expect_identical(
    eager[["required@2"]],
    "context_.row=2|context_ID=TOOLONG|context_AGE=2|context_NOTE=y"
  )
  expect_identical(lazy, eager)
})

test_that("inspect() reads a streamed table once for the required messages of a column that was not delivered", {
  # One `required` message per row for the undelivered VISITDT: the usual way a
  # delivery produces thousands of messages. Neither SUBJECT_ID nor VISIT is in
  # the table, so each of them shows its first columns -- from the one read.
  rows <- 60L
  specs <- DTAColumnSpecCollection(columns = list(
    ID = DTAColumnSpec(id = "ID", type = "SAS Char", length = 3, nullable = FALSE),
    AGE = DTAColumnSpec(id = "AGE", type = "SAS Num", nullable = TRUE),
    VISITDT = DTAColumnSpec(id = "VISITDT", type = "SAS Char", nullable = TRUE)
  ))
  id <- sprintf("a%02d", seq_len(rows))
  id[7] <- "TOOLONG"
  lines <- c("ID,AGE", paste0(id, ",", seq_len(rows)))

  eager <- pl_dataset(specs, lines, "never")
  lazy <- pl_dataset(specs, lines, "always")
  # Sixty required messages and one maxLength message.
  expect_equal(nrow(messages(lazy, as_tibble = FALSE)), rows + 1L)

  reads <- 0L
  original <- dta_read_lazy_frame_unguarded
  testthat::local_mocked_bindings(
    dta_read_lazy_frame_unguarded = function(...) {
      reads <<- reads + 1L
      original(...)
    }
  )
  lazy_info <- inspect(lazy, as_tibble = FALSE)
  expect_lte(reads, 1L)

  as_text <- function(info) {
    out <- info[order(info$id), grep("^context_", names(info)), drop = FALSE]
    as.data.frame(lapply(out, as.character), stringsAsFactors = FALSE)
  }
  lazy_text <- as_text(lazy_info)
  expect_identical(lazy_text, as_text(inspect(eager, as_tibble = FALSE)))
  # By hand: the sixty required messages show ID and AGE of their own row, the
  # first columns of the table; the maxLength message shows its ID.
  required <- lazy_text[!is.na(lazy_text$context_AGE), ]
  expect_identical(as.integer(required$`context_.row`), seq_len(rows))
  expect_identical(required$context_ID, id)
  expect_identical(required$context_AGE, as.character(seq_len(rows)))
})

test_that("the shared read shows each message its own columns, whatever order the messages are asked in", {
  # Seven columns; VISITDT is declared and absent, and G breaks maxLength in
  # row 2. A required message shows the first six columns of the table, A to F
  # -- also when the message about G is inspected first, so that G is the first
  # column the shared read was asked for.
  chr <- function(id, ...) DTAColumnSpec(id = id, type = "SAS Char", nullable = TRUE, ...)
  columns <- stats::setNames(lapply(c("A", "B", "C", "D", "E", "F"), chr), c("A", "B", "C", "D", "E", "F"))
  columns$G <- chr("G", length = 3)
  columns$VISITDT <- chr("VISITDT")
  specs <- DTAColumnSpecCollection(columns = columns)
  lines <- c("A,B,C,D,E,F,G", "a1,b1,c1,d1,e1,f1,ok", "a2,b2,c2,d2,e2,f2,TOOLONG")

  for (stream in c("never", "always")) {
    ds <- pl_dataset(specs, lines, stream)
    msgs <- messages(ds, as_tibble = FALSE)
    g_first <- c(msgs$id[msgs$keyword == "maxLength"], msgs$id[msgs$keyword == "required" & msgs$row == 2])
    info <- inspect(ds, id = g_first, as_tibble = FALSE)
    required <- info[info$id == g_first[[2]], grep("^context_", names(info)), drop = FALSE]
    shown <- required[, !vapply(required, function(v) all(is.na(v)), logical(1)), drop = FALSE]
    expect_identical(
      names(shown), paste0("context_", c(".row", "A", "B", "C", "D", "E", "F")),
      info = stream
    )
    expect_identical(unname(unlist(lapply(shown, as.character))), c("2", "a2", "b2", "c2", "d2", "e2", "f2"), info = stream)
  }
})

test_that("inspect() refuses the rows of a streamed table once its file is rewritten or removed", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "pl.csv")
  delivered <- c("ID,AGE,SEX", "a,30,M", "b,70,M", "c,40,X")
  writeLines(delivered, path)
  specs <- DTAColumnSpecCollection(
    columns = list(
      ID = DTAColumnSpec(id = "ID", type = "SAS Char"),
      AGE = DTAColumnSpec(id = "AGE", type = "SAS Num"),
      SEX = DTAColumnSpec(id = "SEX", type = "SAS Char", values = c("M", "F"))
    ),
    rules = list(DTARuleFactory("age_range", "col_range", columns = "AGE", min = 18, max = 65))
  )
  ds <- DTADataSetTabular(id = "d", specs = specs, files = list(DTAFileCSV(filename = "pl.csv")))
  ds <- load_file(ds, file = path, handler_index = 1, stream = "always")
  ds <- check(ds, persist = FALSE, quiet = TRUE)
  msgs <- messages(ds, as_tibble = FALSE)
  cell <- msgs$id[msgs$source == "columnspec"]
  rule <- msgs$id[msgs$source == "rule"]

  # Row 3 holds SEX "X"; row 2 holds AGE 70.
  expect_identical(inspect(ds, id = cell, as_tibble = FALSE)$context_SEX, "X")
  expect_identical(inspect(ds, id = rule, as_tibble = FALSE)$failing_AGE, 70)
  explained <- suppressMessages(explain_messages(ds))
  expect_identical(explained$should_be[explained$source == "columnspec"], "Must be one of: M, F.")

  changes <- list(
    rewritten = function() writeLines(c(delivered[[1]], "z,1,F", "y,2,F", "x,3,F", "w,4,F"), path),
    removed = function() unlink(path)
  )
  for (change in changes) {
    change()
    expect_error(inspect(ds, id = cell), "pl.csv", fixed = TRUE, class = "dta_delivery_changed")
    expect_error(inspect(ds, id = rule), class = "dta_delivery_changed")
    # All messages at once take the shared read.
    expect_error(inspect(ds), class = "dta_delivery_changed")
    # What was to be there is still told; what is there now is not.
    now <- suppressMessages(explain_messages(ds))
    expect_identical(now$should_be, explained$should_be)
    expect_match(
      now$actual[now$source == "columnspec"],
      "^The offending value could not be read: .*pl[.]csv"
    )
    expect_match(
      now$actual[now$source == "rule"],
      "^The offending rows could not be read: .*pl[.]csv"
    )
  }

  # Checking again makes the findings and the rows one again.
  writeLines(c(delivered[[1]], "a,30,M", "d,80,M"), path)
  ds <- check(ds, persist = FALSE, quiet = TRUE)
  again <- messages(ds, as_tibble = FALSE)
  expect_identical(inspect(ds, id = again$id, as_tibble = FALSE)$failing_AGE, 80)
})

age_specs <- function() {
  DTAColumnSpecCollection(
    columns = list(
      ID = DTAColumnSpec(id = "ID", type = "SAS Char"),
      AGE = DTAColumnSpec(id = "AGE", type = "SAS Num")
    ),
    rules = list(DTARuleFactory("age_range", "col_range", columns = "AGE", min = 18, max = 65))
  )
}

test_that("a query over a streamed file is refused once the file changes, as the file itself is", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "pl.csv")
  writeLines(c("ID,AGE", "a,30", "b,70"), path)
  specs <- age_specs()
  query <- dplyr::select(arrow::open_dataset(path, format = "csv"), ID, AGE)
  ds <- DTADataSetTabular(id = "d", specs = specs, tables = list(t = query))
  export <- file.path(dir, "out.tsv")
  write <- function(x) write_table_to_file(x, table = "t", filename = export, quiet = TRUE, get_md5sum = FALSE)

  # Not yet checked: there is no verdict a new file could belie.
  write(ds)
  expect_identical(readLines(export), c("ID\tAGE", "a\t30", "b\t70"))
  unlink(export)

  ds <- check(ds, persist = FALSE, quiet = TRUE)
  rule <- messages(ds, as_tibble = FALSE)$id
  expect_identical(as.numeric(inspect(ds, id = rule, as_tibble = FALSE)$failing_AGE), 70)

  writeLines(c("ID,AGE", "y,19", "z,99", "w,20"), path)
  expect_error(inspect(ds, id = rule), "pl.csv", fixed = TRUE, class = "dta_delivery_changed")
  expect_error(write(ds), "pl.csv", fixed = TRUE, class = "dta_delivery_changed")
  expect_false(file.exists(export))
  inputs <- DTAtools:::.report_inputs_df(DTA(datasets = list(d = ds), metadata = create_example_DTAMetaData()))
  expect_identical(inputs$`Size (bytes)`, "changed since validation")

  ds <- check(ds, persist = FALSE, quiet = TRUE)
  write(ds)
  expect_identical(readLines(export), c("ID\tAGE", "w\t20", "y\t19", "z\t99"))
})

test_that("rows already held or loaded again are exported, whatever became of the file", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "pl.csv")
  writeLines(c("ID", "a"), path)
  specs <- DTAColumnSpecCollection(columns = list(ID = DTAColumnSpec(id = "ID", type = "SAS Char")))
  ds <- DTADataSetTabular(id = "d", specs = specs, files = list(DTAFileCSV(filename = "pl.csv")))
  ds <- check(load_file(ds, file = path, handler_index = 1, stream = "always"), persist = FALSE, quiet = TRUE)
  collected <- ds
  collected@tables[[1]] <- dplyr::compute(collected@tables[[1]])

  writeLines(c("ID", "b", "c"), path)
  export <- file.path(dir, "out.tsv")
  write <- function(x) {
    write_table_to_file(x, table = names(tables(x))[[1]], filename = export, quiet = TRUE, get_md5sum = FALSE)
  }
  expect_error(write(ds), class = "dta_delivery_changed")
  write(collected)
  expect_identical(readLines(export), c("ID", "a"))
  unlink(export)
  write(load_file(ds, file = path, handler_index = 1, stream = "always"))
  expect_identical(readLines(export), c("ID", "b", "c"))
})

test_that("of a joined query's files the changed one is named, and a removed one fails the check", {
  dir <- withr::local_tempdir()
  writeLines(c("ID,AGE", "a,30", "b,70"), file.path(dir, "a.csv"))
  writeLines(c("ID,ARM", "a,x", "b,y"), file.path(dir, "b.csv"))
  specs <- DTAColumnSpecCollection(columns = list(
    ID = DTAColumnSpec(id = "ID", type = "SAS Char"),
    AGE = DTAColumnSpec(id = "AGE", type = "SAS Num"),
    ARM = DTAColumnSpec(id = "ARM", type = "SAS Char")
  ))
  open <- function(name) arrow::open_dataset(file.path(dir, name), format = "csv")
  joined <- dplyr::left_join(open("a.csv"), open("b.csv"), by = "ID")
  ds <- check(DTADataSetTabular(id = "d", specs = specs, tables = list(t = joined)), persist = FALSE, quiet = TRUE)

  writeLines(c("ID,ARM", "a,z", "b,z", "c,z"), file.path(dir, "b.csv"))
  export <- file.path(dir, "out.tsv")
  refused <- expect_error(
    write_table_to_file(ds, table = "t", filename = export, quiet = TRUE, get_md5sum = FALSE),
    class = "dta_delivery_changed"
  )
  expect_match(conditionMessage(refused), "b.csv", fixed = TRUE)
  expect_no_match(conditionMessage(refused), "a.csv", fixed = TRUE)
  inputs <- DTAtools:::.report_inputs_df(DTA(datasets = list(d = ds), metadata = create_example_DTAMetaData()))
  expect_identical(inputs$`Size (bytes)` == "changed since validation", c(FALSE, TRUE))

  invisible(gc())
  unlink(file.path(dir, "b.csv"))
  ds <- check(ds, persist = FALSE, quiet = TRUE)
  expect_match(paste(unlist(messages(ds, as_tibble = FALSE)), collapse = " "), "b[.]csv' not found")
})

test_that("a query over a converted delivery is not judged on the copy of an old file", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "latin.csv")
  writeLines(c("ID,AGE", "a,30", "b,70"), path)
  specs <- DTAColumnSpecCollection(columns = list(
    ID = DTAColumnSpec(id = "ID", type = "SAS Char"),
    AGE = DTAColumnSpec(id = "AGE", type = "SAS Num")
  ))
  ds <- DTADataSetTabular(id = "d", specs = specs, files = list(DTAFileCSV(filename = "latin.csv", encoding = "latin1")))
  ds <- load_file(ds, file = path, handler_index = 1, stream = "always")
  ds@tables[[1]] <- dplyr::select(ds@tables[[1]], ID, AGE)
  ds <- check(ds, persist = FALSE, quiet = TRUE)
  expect_length(messages(ds, as_tibble = FALSE)$id, 0)

  writeLines(c("ID,AGE", "z,99", "y,98", "w,97"), path)
  ds <- check(ds, persist = FALSE, quiet = TRUE)
  expect_match(paste(unlist(messages(ds, as_tibble = FALSE)), collapse = " "), "changed after it was loaded")
  expect_error(
    write_table_to_file(ds, table = names(tables(ds))[[1]], filename = file.path(dir, "out.tsv"), quiet = TRUE),
    class = "dta_delivery_changed"
  )
})

test_that("a table on a file system that is not the local one is judged, not taken for missing", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "sub"))
  writeLines(c("ID,AGE", "a,30", "b,70"), file.path(dir, "sub", "a.csv"))
  specs <- age_specs()
  data <- arrow::open_dataset(arrow::SubTreeFileSystem$create(dir)$path("sub"), format = "csv")
  for (table in list(data, dplyr::select(data, ID, AGE))) {
    ds <- check(DTADataSetTabular(id = "d", specs = specs, tables = list(t = table)), persist = FALSE, quiet = TRUE)
    found <- messages(ds, as_tibble = FALSE)
    expect_identical(found$rule_id, "age_range")
    expect_identical(as.numeric(inspect(ds, id = found$id, as_tibble = FALSE)$failing_AGE), 70)
    inputs <- DTAtools:::.report_inputs_df(DTA(datasets = list(d = ds), metadata = create_example_DTAMetaData()))
    expect_identical(inputs$`Size (bytes)`, "not available")
  }

  # Nothing there can be dated, so a table is judged anew every time.
  ds <- check(DTADataSetTabular(id = "d", specs = specs, tables = list(t = data)), persist = FALSE, quiet = TRUE)
  invisible(gc())
  writeLines(c("ID,AGE", "a,30", "b,40"), file.path(dir, "sub", "a.csv"))
  ds <- check(ds, persist = FALSE, quiet = TRUE)
  expect_identical(NROW(messages(ds, as_tibble = FALSE)), 0L)
})

# A Latin-1 delivery loaded in a stream, which scans a UTF-8 copy.
converted_delivery <- function(path, lines = c("ID,AGE", "a,30", "b,70")) {
  writeLines(lines, path)
  specs <- age_specs()
  ds <- DTADataSetTabular(id = "d", specs = specs, files = list(DTAFileCSV(filename = basename(path), encoding = "latin1")))
  load_file(ds, file = path, handler_index = 1, stream = "always")
}
export_of <- function(ds) {
  out <- withr::local_tempfile()
  write_table_to_file(ds, table = names(tables(ds))[[1]], filename = out, quiet = TRUE, get_md5sum = FALSE)
  readLines(out)
}
said_by <- function(ds) paste(unlist(messages(ds, as_tibble = FALSE)), collapse = " ")

test_that("a union of converted deliveries is not judged on the copy of an old file", {
  dir <- withr::local_tempdir()
  a <- converted_delivery(file.path(dir, "a.csv"))
  b <- converted_delivery(file.path(dir, "b.csv"))
  union <- arrow::open_dataset(list(tables(a)[[1]], tables(b)[[1]]))
  ds <- check(DTADataSetTabular(id = "d", specs = a@specs, tables = list(t = union)), persist = FALSE, quiet = TRUE)
  inputs <- function(x) DTAtools:::.report_inputs_df(DTA(datasets = list(d = x), metadata = create_example_DTAMetaData()))
  expect_identical(basename(inputs(ds)$`Source file`), c("a.csv", "b.csv"))

  writeLines(c("ID,AGE", "z,99", "y,20", "w,41"), file.path(dir, "b.csv"))
  expect_error(export_of(ds), "b.csv", fixed = TRUE, class = "dta_delivery_changed")
  expect_identical(inputs(ds)$`Size (bytes)` == "changed since validation", c(FALSE, TRUE))
  ds <- check(ds, persist = FALSE, quiet = TRUE)
  expect_match(said_by(ds), "b[.]csv' changed after it was loaded")
  expect_error(export_of(ds), class = "dta_delivery_changed")
})

test_that("the copy of a delivery that is gone is not written out, though it was checked as gone", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "a.csv")
  ds <- check(converted_delivery(path), persist = FALSE, quiet = TRUE)

  invisible(gc())
  unlink(path)
  ds <- check(ds, persist = FALSE, quiet = TRUE)
  expect_match(said_by(ds), "a[.]csv' not found")
  expect_error(export_of(ds), "a.csv", fixed = TRUE, class = "dta_delivery_changed")
})

test_that("a converted copy that was cleaned up is made again", {
  dir <- withr::local_tempdir()
  ds <- check(converted_delivery(file.path(dir, "a.csv")), persist = FALSE, quiet = TRUE)

  invisible(gc())
  copy <- tables(ds)[[1]]$files
  unlink(copy)
  expect_false(file.exists(copy))
  rule <- messages(ds, as_tibble = FALSE)$id
  expect_identical(as.numeric(inspect(ds, id = rule, as_tibble = FALSE)$failing_AGE), 70)
  expect_identical(export_of(ds), c("ID\tAGE", "a\t30", "b\t70"))
})

test_that("a union is traced to a delivery loaded again, whether or not its old copy could be deleted", {
  dir <- withr::local_tempdir()
  a <- converted_delivery(file.path(dir, "a.csv"))
  b <- converted_delivery(file.path(dir, "b.csv"))
  union <- arrow::open_dataset(list(tables(a)[[1]], tables(b)[[1]]))
  ds <- check(DTADataSetTabular(id = "d", specs = a@specs, tables = list(t = union)), persist = FALSE, quiet = TRUE)
  # An open reader: Windows then refuses to delete the copy.
  held <- file(tables(b)[[1]]$files, "r")
  withr::defer(close(held))

  converted_delivery(file.path(dir, "b.csv"), c("ID,AGE", "z,99", "y,20"))
  ds <- check(ds, persist = FALSE, quiet = TRUE)
  expect_match(said_by(ds), "cannot be read")
  expect_error(export_of(ds), class = "dta_delivery_changed")
})

test_that("a union or a query whose converted copy was cleaned up fails its own table", {
  dir <- withr::local_tempdir()
  a <- converted_delivery(file.path(dir, "a.csv"))
  b <- converted_delivery(file.path(dir, "b.csv"))
  held <- list(
    union = arrow::open_dataset(list(tables(a)[[1]], tables(b)[[1]])),
    query = dplyr::select(tables(b)[[1]], ID, AGE),
    there = tables(a)[[1]]
  )
  ds <- check(DTADataSetTabular(id = "d", specs = a@specs, tables = held), persist = FALSE, quiet = TRUE)
  invisible(gc())
  unlink(tables(b)[[1]]$files)

  ds <- check(ds, persist = FALSE, quiet = TRUE)
  found <- messages(ds, as_tibble = FALSE)
  expect_identical(sum(grepl("the converted copy of file '.*/b[.]csv' it was built over is gone", found$message)), 2L)
  expect_identical(sum(found$rule_id == "age_range"), 1L)
  expect_error(export_of(ds), class = "dta_delivery_changed")
})

test_that("a file gone from another file system fails its own table only", {
  dir <- withr::local_tempdir()
  for (name in c("a", "b")) {
    dir.create(file.path(dir, name))
    writeLines(c("ID,AGE", "a,70"), file.path(dir, name, "x.csv"))
  }
  open <- function(name) arrow::open_dataset(arrow::SubTreeFileSystem$create(dir)$path(name), format = "csv")
  held <- list(gone = open("a"), there = open("b"))
  invisible(gc())
  unlink(file.path(dir, "a", "x.csv"))

  ds <- check(DTADataSetTabular(id = "d", specs = age_specs(), tables = held), persist = FALSE, quiet = TRUE)
  expect_match(said_by(ds), "a/x[.]csv' not found")
  expect_identical(sum(messages(ds, as_tibble = FALSE)$rule_id == "age_range"), 1L)
})

test_that("the files behind a query are found through joins, unions and nesting", {
  dir <- withr::local_tempdir()
  for (name in c("a.csv", "b.csv")) writeLines(c("ID,AGE", "x,1"), file.path(dir, name))
  a <- arrow::open_dataset(file.path(dir, "a.csv"), format = "csv")
  b <- arrow::open_dataset(file.path(dir, "b.csv"), format = "csv")
  behind <- function(x) basename(DTAtools:::dta_lazy_source_files(x))

  grouped <- dplyr::summarise(dplyr::group_by(a, ID), n = dplyr::n())
  expect_identical(behind(dplyr::filter(grouped, n > 0)), "a.csv")
  expect_identical(behind(dplyr::left_join(a, b, by = "ID")), c("a.csv", "b.csv"))
  expect_identical(behind(dplyr::union_all(a, b)), c("a.csv", "b.csv"))
  expect_identical(behind(arrow::open_dataset(list(a, b))), c("a.csv", "b.csv"))
  expect_identical(behind(dplyr::select(arrow::arrow_table(x = 1), x)), character(0))
})
