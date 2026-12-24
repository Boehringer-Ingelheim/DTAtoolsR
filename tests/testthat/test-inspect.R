load_clinical_fixture_for_inspect <- function(filename) {
  spec_path <- system.file("extdata", "clinical_dta.yaml", package = "DTAtools")
  fixture_path <- system.file("extdata", filename, package = "DTAtools")
  # These are guaranteed package assets, not optional dependencies. A bare
  # skip_if_not() here meant a broken install reported "skipped" and left CI
  # green with zero coverage of validation, inspection and reporting.
  expect_true(nzchar(spec_path), info = "clinical_dta.yaml missing from extdata")
  expect_true(nzchar(fixture_path), info = paste(filename, "missing from extdata"))

  dta <- read_dta_from_yaml(spec_path)
  dta <- load_file(dta, 1, file = fixture_path)
  check(dta, persist = FALSE, quiet = TRUE)
}

test_that("messages() provides sequential numeric ids", {
  dta <- load_clinical_fixture_for_inspect("clinical_data_error_all.csv")

  msgs <- messages(dta, as_tibble = FALSE)
  expect_true(is.data.frame(msgs))
  expect_gt(nrow(msgs), 0)
  expect_true(is.numeric(msgs$id))
  expect_equal(msgs$id, seq_len(nrow(msgs)))
})

test_that("inspect() gives detailed schema context", {
  dta <- load_clinical_fixture_for_inspect("clinical_data_error_columnspec.csv")

  msgs <- messages(dta, as_tibble = FALSE)
  columnspec_id <- msgs$id[msgs$source == "columnspec"][1]
  expect_false(is.na(columnspec_id))

  info <- inspect(dta, id = columnspec_id, as_tibble = FALSE)

  expect_true(is.data.frame(info))
  expect_gt(nrow(info), 0)
  expect_true(all(info$id == columnspec_id))
  expect_true(all(info$type == "columnspec"))
  expect_true(is.character(info$headline[[1]]) && nzchar(info$headline[[1]]))
  expect_true(is.character(info$why[[1]]) && nzchar(info$why[[1]]))
  expect_true("columnspec_keyword" %in% names(info))
  expect_true("columnspec_message" %in% names(info))
  expect_true(any(grepl("required|type|length|range|pattern", info$columnspec_keyword, ignore.case = TRUE), na.rm = TRUE))
})

test_that("inspect() schema matches stay specific to required HEIGHT message", {
  dta <- load_clinical_fixture_for_inspect("clinical_data_error_columnspec.csv")

  msgs <- messages(dta, as_tibble = FALSE)
  target <- msgs[
    msgs$source == "columnspec" &
      msgs$keyword == "required" &
      grepl("required property 'HEIGHT'", msgs$message, fixed = TRUE), ,
    drop = FALSE
  ]
  expect_gt(nrow(target), 0)

  info <- inspect(dta, id = target$id[[1]], as_tibble = FALSE)

  expect_true(is.data.frame(info))
  expect_gt(nrow(info), 0)
  expect_true(all(info$columnspec_keyword == "required"))
  expect_true(all(grepl("required property 'HEIGHT'", info$columnspec_message, fixed = TRUE)))
  expect_false(any(info$columnspec_column %in% c("BMI", "GENDER"), na.rm = TRUE))
})

test_that("inspect() gives detailed rule context with failing rows", {
  dta <- load_clinical_fixture_for_inspect("clinical_data_error_rules.csv")

  msgs <- messages(dta, as_tibble = FALSE)
  rule_id <- msgs$id[msgs$source == "rule"][1]
  expect_false(is.na(rule_id))

  info <- inspect(dta, id = rule_id, as_tibble = FALSE)

  expect_true(is.data.frame(info))
  expect_gt(nrow(info), 0)
  expect_true(all(info$id == rule_id))
  expect_true(all(info$type == "rule"))
  expect_true(is.character(info$rule_id[[1]]) && nzchar(info$rule_id[[1]]))
  expect_true(is.numeric(info$failing_row_count[[1]]))
  expect_gte(info$failing_row_count[[1]], 0)
  expect_true(any(grepl("^failing_", names(info))))
})

test_that("inspect() supports DTADataSetFile messages", {
  path <- tempfile(fileext = ".txt")
  if (file.exists(path)) {
    unlink(path)
  }

  ds <- DTADataSetFile(id = "missing_file", paths = path)
  ds <- check(ds, quiet = TRUE)

  msgs <- messages(ds, as_tibble = FALSE)
  expect_equal(nrow(msgs), 1)

  info <- inspect(ds, id = msgs$id[[1]], as_tibble = FALSE)

  expect_true(is.data.frame(info))
  expect_gt(nrow(info), 0)
  expect_equal(info$type[[1]], "rule")
  expect_equal(info$rule_id[[1]], "file_presence")
  expect_true(grepl("not found|readable|empty", info$message[[1]], ignore.case = TRUE))
})

test_that("inspect() supports multiple ids and tibble/data.frame output", {
  dta <- load_clinical_fixture_for_inspect("clinical_data_error_all.csv")
  msgs <- messages(dta, as_tibble = FALSE)
  ids <- c(1, 2)

  info_df <- inspect(dta, id = ids, as_tibble = FALSE)
  expect_true(is.data.frame(info_df))
  expect_false(inherits(info_df, "tbl_df"))
  expect_equal(sort(unique(info_df$id)), ids)

  info_tbl <- inspect(dta, id = ids, as_tibble = TRUE)
  if (requireNamespace("tibble", quietly = TRUE)) {
    expect_true(inherits(info_tbl, "tbl_df"))
  } else {
    expect_true(is.data.frame(info_tbl))
  }
  expect_equal(sort(unique(info_tbl$id)), ids)
})

test_that("inspect() without id returns all messages", {
  dta <- load_clinical_fixture_for_inspect("clinical_data_error_all.csv")
  msgs <- messages(dta, as_tibble = FALSE)

  info_df <- inspect(dta, as_tibble = FALSE)
  expect_true(is.data.frame(info_df))
  expect_equal(sort(unique(info_df$id)), msgs$id)

  info_tbl <- inspect(dta)
  if (requireNamespace("tibble", quietly = TRUE)) {
    expect_true(inherits(info_tbl, "tbl_df"))
  } else {
    expect_true(is.data.frame(info_tbl))
  }
  expect_equal(sort(unique(info_tbl$id)), msgs$id)
})

test_that("inspect() errors on unknown id", {
  dta <- load_clinical_fixture_for_inspect("clinical_data_error_all.csv")
  msgs <- messages(dta, as_tibble = FALSE)

  expect_error(inspect(dta, id = max(msgs$id) + 1), "not found")
  expect_error(inspect(dta, id = 0), "positive")
})

# ---------------------------------------------------------------------------
# Lazy tables in inspect(): a streamed table must not be pulled fully into
# memory just to show one message's context (dta_inspect_table_frame()), and
# a table that cannot be safely re-read (a one-shot RecordBatchReader) must
# say so rather than silently claiming a clean row or zero failing rows.
# ---------------------------------------------------------------------------

# A lazily-opened table has every column pinned to utf8 (see
# dta_delim_reader_plan() in R/DTAFileTabular-class.R), so inspect() types
# what it reads back by the column specs, as the scan does: a cell that fails
# import is the coerced NA that replaced it on both paths (see
# test-inspect-lazy-parity.R, which pins the rows a rule lists to hand-worked
# literals).
inspect_stream_specs <- function() {
  DTAColumnSpecCollection(
    columns = list(
      SUBJECT_ID = DTAColumnSpec(id = "SUBJECT_ID", type = "SAS Char", length = 4, nullable = FALSE),
      VISIT = DTAColumnSpec(id = "VISIT", type = "SAS Char", nullable = TRUE),
      AGE = DTAColumnSpec(id = "AGE", type = "SAS Num", nullable = TRUE),
      SCORE = DTAColumnSpec(id = "SCORE", type = "SAS Num", nullable = TRUE),
      STATUS = DTAColumnSpec(
        id = "STATUS", type = "SAS Char", nullable = FALSE, values = c("OK", "BAD")
      )
    ),
    rules = list(
      DTARuleFactory("score_range", "col_range", columns = "SCORE", min = 0, max = 99)
    )
  )
}

inspect_stream_csv <- function(path) {
  writeLines(c(
    "SUBJECT_ID,VISIT,AGE,SCORE,STATUS",
    "S001,V1,25,50,OK", # clean
    "S002,V1,abc,60,OK", # import error: AGE unconvertible
    "S003,V1,30,150,OK", # rule error: SCORE out of range
    "S004,V1,35,70,WRONG", # columnspec error: STATUS not in {OK, BAD}
    "S005,V1,40,80,OK" # clean
  ), path)
}

# Every stored value compared as text: a lazily-held table's columns are
# always character (see the note above), while the in-memory path's are typed
# per spec, so "150" and 150 must compare equal here without that pinning
# difference registering as a mismatch.
inspect_stream_as_char <- function(df) {
  as.data.frame(lapply(df, as.character), stringsAsFactors = FALSE)
}

inspect_stream_dataset <- function(path, stream, id = "d") {
  ds <- DTADataSetTabular(
    id = id,
    specs = inspect_stream_specs(),
    files = list(DTAFileCSV(filename = basename(path)))
  )
  ds <- load_file(ds, file = path, handler_index = 1, stream = stream)
  check(ds, persist = FALSE, quiet = TRUE)
}

# Identifies the same underlying defect across two loads of the same file,
# independent of whatever id numbering or row order each load assigns.
inspect_stream_message_key <- function(msgs) {
  paste(msgs$source, msgs$row, msgs$column, msgs$rule_id, sep = "|")
}

test_that("inspect() agrees between an in-memory table and a streamed one", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "inspect_stream.csv")
  inspect_stream_csv(path)

  eager <- inspect_stream_dataset(path, stream = "never")
  lazy <- inspect_stream_dataset(path, stream = "always")

  expect_false(dta_table_is_lazy(tables(eager)[["inspect_stream"]]))
  expect_true(dta_table_is_lazy(tables(lazy)[["inspect_stream"]]))

  eager_msgs <- messages(eager, as_tibble = FALSE)
  lazy_msgs <- messages(lazy, as_tibble = FALSE)

  # The fixture is built to exercise all three axes; a fixture that tripped
  # only one would leave the other two branches of the fix unexercised.
  expect_setequal(unique(eager_msgs$source), c("columnspec", "import", "rule"))
  eager_key <- inspect_stream_message_key(eager_msgs)
  lazy_key <- inspect_stream_message_key(lazy_msgs)
  expect_setequal(eager_key, lazy_key)

  for (key in unique(eager_key)) {
    eager_id <- eager_msgs$id[eager_key == key][[1]]
    lazy_id <- lazy_msgs$id[lazy_key == key][[1]]
    source <- eager_msgs$source[eager_key == key][[1]]

    eager_info <- inspect(eager, id = eager_id, as_tibble = FALSE)
    lazy_info <- inspect(lazy, id = lazy_id, as_tibble = FALSE)

    context_cols <- intersect(
      grep("^context_", names(eager_info), value = TRUE),
      grep("^context_", names(lazy_info), value = TRUE)
    )
    if (length(context_cols) > 0) {
      expect_equal(
        inspect_stream_as_char(eager_info[, context_cols, drop = FALSE]),
        inspect_stream_as_char(lazy_info[, context_cols, drop = FALSE]),
        info = paste("row_context differs for", key)
      )
    }

    preview_cols <- intersect(
      grep("^failing_", names(eager_info), value = TRUE),
      grep("^failing_", names(lazy_info), value = TRUE)
    )
    if (length(preview_cols) > 0) {
      expect_equal(
        inspect_stream_as_char(eager_info[, preview_cols, drop = FALSE]),
        inspect_stream_as_char(lazy_info[, preview_cols, drop = FALSE]),
        info = paste("failing-row preview differs for", key)
      )
    }
  }
})

test_that("dta_inspect_table_frame reads only the requested columns and row bound from a Dataset", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "frame.csv")
  writeLines(c("A,B,C", "1,x,10", "2,y,20", "3,z,30", "4,w,40"), path)

  ds <- dta_open_normalized_dataset(path, delim = ",", quote = '"', has_header = TRUE)
  expect_true(dta_table_is_lazy(ds))

  bounded <- dta_inspect_table_frame(ds, columns = c("A", "C"), max_row = 2)
  expect_identical(names(bounded), c("A", "C"))
  expect_equal(nrow(bounded), 2L)
  expect_identical(as.character(bounded$A), c("1", "2"))

  unbounded <- dta_inspect_table_frame(ds, columns = c("A", "C"))
  expect_equal(nrow(unbounded), 4L)

  # No columns and no row bound must match reading the whole table directly.
  # (`as.data.frame(ds)` itself comes back as a tibble; only the class differs.)
  expected <- as.data.frame(ds)
  class(expected) <- "data.frame"
  expect_equal(dta_inspect_table_frame(ds), expected)
})

test_that("dta_inspect_table_frame keeps row k as row k across several read batches", {
  # A 1 MiB read block over a ~4 MiB file gives several record batches; the
  # row context must still be the row the scan numbered, i.e. the file's own.
  withr::local_options(DTAtools.stream_block_size = 1024L^2)
  dir <- withr::local_tempdir()
  path <- file.path(dir, "batches.csv")
  n <- 200000L
  utils::write.csv(
    data.frame(ID = seq_len(n), PAD = strrep("x", 12)),
    path,
    row.names = FALSE
  )

  ds <- dta_open_normalized_dataset(path, delim = ",", quote = '"', has_header = TRUE)
  batches <- 0L
  reader <- arrow::Scanner$create(ds)$ToRecordBatchReader()
  while (!is.null(reader$read_next_batch())) batches <- batches + 1L
  expect_gt(batches, 1L)

  for (k in c(1L, 150000L, n)) {
    frame <- dta_inspect_table_frame(ds, columns = "ID", max_row = k)
    expect_equal(nrow(frame), k)
    expect_identical(as.character(frame$ID[[k]]), as.character(k))
  }
  expect_identical(as.character(dta_inspect_table_frame(ds, columns = "ID")$ID), as.character(seq_len(n)))
})

test_that("dta_inspect_table_frame refuses to re-read a RecordBatchReader", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "reader.csv")
  writeLines(c("A,B", "1,x", "2,y"), path)

  ds <- dta_open_normalized_dataset(path, delim = ",", quote = '"', has_header = TRUE)
  reader <- ds$NewScan()$Finish()$ToRecordBatchReader()
  expect_true(inherits(reader, "RecordBatchReader"))

  # One-shot and possibly already spent by the scan that just ran: there is no
  # safe way to read it again, so this must say so (NULL) rather than guess.
  expect_null(dta_inspect_table_frame(reader, columns = "A", max_row = 1))
})

test_that("inspect() reports unreadable failing rows rather than claiming zero", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "inspect_reader.csv")
  inspect_stream_csv(path)

  lazy <- inspect_stream_dataset(path, stream = "always")
  table_name <- "inspect_reader"
  reader <- tables(lazy)[["inspect_reader"]]$NewScan()$Finish()$ToRecordBatchReader()
  lazy@tables[[table_name]] <- reader

  msgs <- messages(lazy, as_tibble = FALSE)
  rule_id <- msgs$id[msgs$source == "rule"][[1]]

  info <- inspect(lazy, id = rule_id, as_tibble = FALSE)
  expect_true(is.na(info$failing_row_count[[1]]))
  expect_true(grepl("unavailable", info$why[[1]], fixed = TRUE))
  expect_false(any(grepl("^failing_", names(info)) & names(info) != "failing_row_count"))
})

# ---------------------------------------------------------------------------
# A rule the table cannot answer. check() reports it as a failure -- "Rule 'r'
# could not be evaluated: ..." -- and says so for every kind of rule. inspect()
# aborted on an IF/THEN rule, and showed "0 failing rows" for a range or a
# uniqueness rule, which reads as "the rule passed" (REVIEW c3-stream-12).
# ---------------------------------------------------------------------------

unanswerable_dataset <- function(stream) {
  chr <- function(id, nullable = TRUE) DTAColumnSpec(id = id, type = "SAS Char", nullable = nullable)
  specs <- DTAColumnSpecCollection(
    columns = list(
      ID = chr("ID", nullable = FALSE), VISITDT = chr("VISITDT"),
      AGE = DTAColumnSpec(id = "AGE", type = "SAS Num", nullable = TRUE), KEY = chr("KEY")
    ),
    rules = list(
      DTARuleFactory("r_cond", "col_condition",
        condition = list(VISITDT = list(equals = "x")), then = list(ID = list(equals = "y"))
      ),
      DTARuleFactory("r_range", "col_range", columns = "AGE", min = 0, max = 1),
      DTARuleFactory("r_unique", "col_unique", columns = "KEY"),
      DTARuleFactory("r_group", "group_condition",
        group_by = "ID",
        conditions = list(c1 = list(VISITDT = list(equals = "x")), c2 = list(VISITDT = list(equals = "y"))),
        constraints = list(list(id = "k1", type = "mutually_exclusive", left = "c1", right = "c2"))
      )
    )
  )
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  path <- file.path(dir, "unanswerable.csv")
  # Only ID is delivered; VISITDT, AGE and KEY are declared and absent.
  writeLines(c("ID", "a", "b"), path)
  ds <- DTADataSetTabular(id = "d", specs = specs, files = list(DTAFileCSV(filename = basename(path))))
  ds <- load_file(ds, file = path, handler_index = 1, stream = stream)
  check(ds, persist = FALSE, quiet = TRUE)
}

test_that("inspect() returns a finding for a rule the table cannot answer, whatever kind of rule it is", {
  for (stream in c("never", "always")) {
    ds <- unanswerable_dataset(stream)
    msgs <- messages(ds, as_tibble = FALSE)
    rule_msgs <- msgs[msgs$source == "rule", , drop = FALSE]

    # check() said it could not evaluate each of the four.
    expect_setequal(rule_msgs$rule_id, c("r_cond", "r_range", "r_unique", "r_group"))
    expect_true(all(grepl("could not be evaluated", rule_msgs$message, fixed = TRUE)), info = stream)

    info <- expect_no_error(inspect(ds, as_tibble = FALSE))
    for (rule_id in rule_msgs$rule_id) {
      rec <- info[info$id == rule_msgs$id[rule_msgs$rule_id == rule_id], , drop = FALSE]
      expect_identical(as.character(rec$type[[1]]), "rule", info = paste(rule_id, stream))
      expect_identical(as.character(rec$rule_id[[1]]), rule_id, info = paste(rule_id, stream))
      # "No count" -- not zero: zero would read as "no row failed the rule".
      expect_true(is.na(rec$failing_row_count[[1]]), info = paste(rule_id, stream))
      expect_true(grepl("could not be evaluated", rec$why[[1]], fixed = TRUE), info = paste(rule_id, stream))
    }
    # The column-spec findings of the same delivery are still described.
    expect_true(any(info$type == "columnspec"), info = stream)
  }
})

test_that("explain_messages() says a rule could not be evaluated rather than that nothing offended", {
  ds <- unanswerable_dataset("never")
  explained <- suppressMessages(explain_messages(ds, n = Inf))
  rules <- explained[explained$source == "rule", , drop = FALSE]
  expect_setequal(rules$id, messages(ds, as_tibble = FALSE)$id[messages(ds, as_tibble = FALSE)$source == "rule"])
  expect_true(all(grepl("could not be evaluated", rules$actual, fixed = TRUE)))
  expect_false(any(grepl("No offending rows were captured", rules$actual, fixed = TRUE)))
})

test_that("explain_messages() says why a rule's rows could not be read instead of that none offended", {
  dta <- load_clinical_fixture_for_inspect("clinical_data_error_all.csv")
  expect_true(any(messages(dta, as_tibble = FALSE)$source == "rule"))

  # Not a read refusal (which is re-raised): any other reason inspect() fails.
  testthat::local_mocked_bindings(
    inspect = function(x, id = NULL, ...) cli::cli_abort("simulated failure {{not interpolated}}"),
    .package = "DTAtools"
  )
  explained <- suppressMessages(explain_messages(dta, n = Inf))
  rules <- explained[explained$source == "rule", , drop = FALSE]
  expect_gt(nrow(rules), 0L)
  expect_true(all(grepl("could not be read", rules$actual, fixed = TRUE)))
  # the reason is shown as it was said, braces and all, never formatted again
  expect_true(all(grepl("simulated failure {not interpolated}", rules$actual, fixed = TRUE)))
  expect_false(any(grepl("No offending rows were captured", rules$actual, fixed = TRUE)))
})

test_that("explain_messages() does not call a value missing when the detail of a column-spec finding could not be read", {
  dta <- load_clinical_fixture_for_inspect("clinical_data_error_all.csv")

  testthat::local_mocked_bindings(
    inspect = function(x, id = NULL, ...) cli::cli_abort("simulated failure {{not interpolated}}"),
    .package = "DTAtools"
  )
  explained <- suppressMessages(explain_messages(dta, n = Inf))
  cols <- explained[explained$source == "columnspec", , drop = FALSE]
  expect_gt(nrow(cols), 0L)
  # The values are there; it is the reading of them that failed.
  expect_false(any(grepl("missing / not present", cols$actual, fixed = TRUE)))
  keyword <- messages(dta, as_tibble = FALSE)$keyword[match(cols$id, messages(dta, as_tibble = FALSE)$id)]
  shows_value <- !keyword %in% c("required", "additionalProperties", "dta_check_not_run")
  expect_true(any(shows_value))
  expect_true(all(
    cols$actual[shows_value] == "The offending value could not be read: simulated failure {not interpolated}"
  ))
  # without the constraint, the finding's own message stands for it
  expect_identical(cols$should_be[shows_value], cols$problem[shows_value])
})

test_that("explain_messages() does not call the value of an import finding missing when it could not be read", {
  # inspect_stream_csv() holds one import error: AGE "abc" in a SAS Num column.
  dir <- withr::local_tempdir()
  path <- file.path(dir, "inspect_stream.csv")
  inspect_stream_csv(path)
  for (stream in c("never", "always")) {
    ds <- inspect_stream_dataset(path, stream = stream)
    imports <- messages(ds, as_tibble = FALSE)
    expect_true(any(imports$source == "import"), info = stream)

    # With a working inspect() the finding shows the value that failed.
    fine <- suppressMessages(explain_messages(ds, n = Inf))
    expect_identical(fine$actual[fine$source == "import"], "abc", info = stream)

    broken <- testthat::with_mocked_bindings(
      suppressMessages(explain_messages(ds, n = Inf)),
      inspect = function(x, id = NULL, ...) cli::cli_abort("simulated failure {{not interpolated}}"),
      .package = "DTAtools"
    )
    expect_identical(
      broken$actual[broken$source == "import"],
      "The offending value could not be read: simulated failure {not interpolated}",
      info = stream
    )
  }
})

test_that("a finding that shows no value says what it is when inspect() failed, not that its value could not be read", {
  finding <- function(keyword, column = "COL") {
    data.frame(
      id = 1L, dataset = "d", target = "COL", source = "columnspec", row = NA_real_, column = column,
      message = "m", keyword = keyword, rule_id = NA_character_, stringsAsFactors = FALSE
    )
  }
  actual_of <- function(keyword) {
    msg <- finding(keyword)
    suppressMessages(dta_explain_one(msg, msg, NULL, unreadable = "boom"))$actual
  }
  # What each says when nothing went wrong with the reading: no value is read.
  expect_identical(actual_of("required"), "(missing / not present)")
  expect_identical(actual_of("additionalProperties"), "(an undeclared column)")
  expect_identical(actual_of("dta_check_not_run"), "(no check was run on this column)")
  # while a keyword that shows the offending value cannot say it; a matrix
  # header finding is one of them, for its field may hold a wrong text
  for (keyword in c("enum", "pattern", "maxLength", "type", "nullable", "rowLabelHeader")) {
    expect_identical(actual_of(keyword), "The offending value could not be read: boom", info = keyword)
  }
})

test_that("a column that is absent reads absent in explain_messages() whether or not inspect() works", {
  ds <- unanswerable_dataset("never")
  fine <- suppressMessages(explain_messages(ds, n = Inf))
  missing_cols <- fine[fine$source == "columnspec", , drop = FALSE]
  expect_gt(nrow(missing_cols), 0L)

  testthat::local_mocked_bindings(
    inspect = function(x, id = NULL, ...) cli::cli_abort("simulated failure"),
    .package = "DTAtools"
  )
  broken <- suppressMessages(explain_messages(ds, n = Inf))
  expect_identical(broken$actual[broken$source == "columnspec"], missing_cols$actual)
  expect_identical(unique(missing_cols$actual), "(missing / not present)")
})

test_that("explain_messages() tells a dataset it could not read only what is wrong with its own file", {
  dir <- withr::local_tempdir()
  good_path <- file.path(dir, "good.csv")
  bad_path <- file.path(dir, "bad.csv")
  inspect_stream_csv(good_path)
  inspect_stream_csv(bad_path)
  dta <- DTA(
    datasets = list(
      good = inspect_stream_dataset(good_path, stream = "always", id = "good"),
      bad = inspect_stream_dataset(bad_path, stream = "always", id = "bad")
    ),
    metadata = DTAMetaData(title = "T", version = "1")
  )
  dta <- check(dta, persist = FALSE, quiet = TRUE)
  # The delivery of one dataset disappears after it was checked.
  unlink(bad_path)

  explained <- suppressWarnings(suppressMessages(explain_messages(dta, n = Inf)))
  good <- explained[explained$dataset == "good", , drop = FALSE]
  bad <- explained[explained$dataset == "bad", , drop = FALSE]
  expect_gt(nrow(good), 0L)
  expect_gt(nrow(bad), 0L)
  # The healthy dataset still shows what offended (the import finding's value,
  # and its rule's rows), whatever happened to the other one.
  expect_false(any(grepl("could not be read", good$actual, fixed = TRUE)))
  expect_identical(good$actual[good$source == "import"], "abc")
  # The other says it could not read its rows, and why, without the trailing
  # line break of the reader's message.
  unreadable <- bad$actual[grepl("could not be read", bad$actual, fixed = TRUE)]
  expect_gt(length(unreadable), 0L)
  expect_false(any(grepl("[[:space:]]$", unreadable)))
})
