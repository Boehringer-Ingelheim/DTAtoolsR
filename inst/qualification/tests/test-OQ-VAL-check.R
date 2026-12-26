# check() and its arguments. REQ-VAL-014 .. REQ-VAL-021; DEV-002 under REQ-VAL-015.
#
# Every argument of check() changes what a validation run does or what it
# records, and each is tested against a stated expected outcome rather than
# against whatever the run produced. The arguments that decide whether work is
# repeated matter most: a stale verdict presented as a current one is worse
# than no verdict at all.

vc_specs <- function(cols, rules = list()) {
  DTAColumnSpecCollection(
    columns = stats::setNames(cols, vapply(cols, function(x) x@id, character(1))),
    rules = rules
  )
}

vc_id_specs <- function() {
  vc_specs(list(
    DTAColumnSpec(id = "ID", type = "SAS Char", length = 8, nullable = FALSE)
  ))
}

# A loaded, unchecked dataset backed by a file on disk, which is the shape a
# real delivery arrives in.
vc_dataset <- function(frame, specs, dir, id = "qual", stream = "never") {
  path <- file.path(dir, paste0("c", as.integer(stats::runif(1, 1, 1e9)), ".csv"))
  utils::write.csv(frame, path, row.names = FALSE, na = "")
  ds <- DTADataSetTabular(
    id = id, specs = specs,
    files = list(DTAFileCSV(filename = basename(path)))
  )
  load_file(ds, file = path, handler_index = 1, stream = stream)
}

# What THIS call did, as opposed to what is on record for the table.
vc_call_status <- function(ds) {
  attr(ds, "last_validation_summary")$status[[1]]
}

test_that("OQ-VAL-020 | only the named tables are validated | REQ-VAL-014", {
  dir <- qa_tempdir()
  specs <- vc_id_specs()

  # Two deliveries in one dataset, which is what a transfer with several files
  # looks like. The table names come from the file names.
  one <- file.path(dir, "one.csv")
  two <- file.path(dir, "two.csv")
  utils::write.csv(data.frame(ID = c("A001", "A002"), stringsAsFactors = FALSE), one, row.names = FALSE)
  utils::write.csv(data.frame(ID = c("B001", "B002"), stringsAsFactors = FALSE), two, row.names = FALSE)

  ds <- DTADataSetTabular(
    id = "qual", specs = specs,
    files = list(DTAFileCSV(filename = "one.csv"), DTAFileCSV(filename = "two.csv"))
  )
  ds <- load_file(ds, file = one, handler_index = 1)
  ds <- load_file(ds, file = two, handler_index = 2)
  qa_step("both deliveries are loaded before the check", c("one", "two"), sort(names(tables(ds))))

  of_each <- function(checked) {
    status <- validation_status(checked)
    c(one = status$status[status$table == "one"], two = status$status[status$table == "two"])
  }
  qa_step(
    "naming one table through tables validates that one and leaves the other untouched",
    c(one = "validated", two = "not_validated"),
    of_each(check(ds, tables = "one", persist = FALSE, quiet = TRUE))
  )
  qa_step(
    "and so does naming it through tab",
    c(one = "not_validated", two = "validated"),
    of_each(check(ds, tab = "two", persist = FALSE, quiet = TRUE))
  )
})

test_that("OQ-VAL-021 | an unchanged table is not revalidated, and says so | REQ-VAL-015", {
  dir <- qa_tempdir()
  ds <- vc_dataset(
    data.frame(ID = c("A001", "A002"), stringsAsFactors = FALSE),
    vc_id_specs(), dir
  )

  first <- check(ds, persist = FALSE, quiet = TRUE)
  qa_step("the first call does the work", "validated", vc_call_status(first))

  second <- check(first, persist = FALSE, quiet = TRUE)
  qa_step("the second call reuses the verdict", "skipped", vc_call_status(second))

  # The two are different questions and a reviewer has to be able to tell them
  # apart: the call was skipped, the table is still validated.
  qa_step(
    "the recorded verdict is unchanged by a skipped call",
    "validated", validation_status(second)$status
  )
  qa_step(
    "and the verdict itself survives",
    TRUE, validation_status(second)$ok
  )
})

test_that("OQ-VAL-022 | force revalidates, and so does a change to either input | REQ-VAL-016", {
  dir <- qa_tempdir()
  ds <- check(
    vc_dataset(data.frame(ID = c("A001", "A002"), stringsAsFactors = FALSE), vc_id_specs(), dir),
    persist = FALSE, quiet = TRUE
  )

  qa_step(
    "force revalidates a table nothing has changed",
    "validated", vc_call_status(check(ds, persist = FALSE, quiet = TRUE, force = TRUE))
  )

  # A changed specification must not reuse a verdict reached under the old one.
  # This is the case that would silently pass a delivery against rules that no
  # longer apply.
  widened <- ds
  widened@specs <- vc_specs(list(
    DTAColumnSpec(id = "ID", type = "SAS Char", length = 8, nullable = FALSE),
    DTAColumnSpec(id = "EXTRA", type = "SAS Char", length = 4, nullable = TRUE)
  ))
  qa_step(
    "a changed specification forces revalidation on its own",
    "validated", vc_call_status(check(widened, persist = FALSE, quiet = TRUE))
  )
  qa_step(
    "and the new specification is the one applied",
    FALSE, validation_status(check(widened, persist = FALSE, quiet = TRUE))$ok
  )

  # A changed table must not reuse the verdict of the table it replaced. The
  # replacement is made by writing the property, so that the record of the old
  # verdict is still there for check() to judge: load_file() discards it.
  changed <- ds
  changed@tables[[names(tables(ds))[[1]]]] <- arrow::as_arrow_table(
    data.frame(ID = c("A001", "TOOLONG99"), stringsAsFactors = FALSE)
  )
  rechecked <- check(changed, persist = FALSE, quiet = TRUE)
  qa_step("a changed table forces revalidation on its own", "validated", vc_call_status(rechecked))
  qa_step(
    "and the new contents are the ones judged: nine characters in a column of eight",
    list(ok = FALSE, errors = 1L),
    list(
      ok = validation_status(rechecked)$ok,
      errors = as.integer(validation_status(rechecked)$n_columnspec_errors)
    )
  )

  # The same for a delivery read from disk as it is scanned: its file rewritten
  # in place, under the same name.
  streamed <- check(
    vc_dataset(
      data.frame(ID = c("A001", "A002"), stringsAsFactors = FALSE), vc_id_specs(), dir,
      stream = "always"
    ),
    persist = FALSE, quiet = TRUE
  )
  qa_step(
    "an untouched streamed delivery reuses its verdict",
    "skipped", vc_call_status(check(streamed, persist = FALSE, quiet = TRUE))
  )
  delivery <- file.path(dir, streamed@files[[1]]@filename)
  utils::write.csv(data.frame(ID = c("A001", "TOOLONG99")), delivery, row.names = FALSE, quote = FALSE)
  again <- check(streamed, persist = FALSE, quiet = TRUE)
  qa_step("a rewritten file forces revalidation on its own", "validated", vc_call_status(again))
  qa_step("and it is now judged invalid", FALSE, validation_status(again)$ok)
})

test_that("OQ-VAL-023 | a persisted verdict is readable back from its artifact | REQ-VAL-017", {
  dir <- qa_tempdir()
  artifacts <- file.path(dir, "artifacts")
  specs <- vc_specs(list(
    DTAColumnSpec(
      id = "SEX", type = "SAS Char", length = 1, nullable = FALSE,
      values = c("M", "F")
    )
  ))
  ds <- check(
    vc_dataset(data.frame(SEX = c("M", "X"), stringsAsFactors = FALSE), specs, dir),
    persist = TRUE, quiet = TRUE, artifact_dir = artifacts
  )
  table_name <- names(tables(ds))[[1]]

  verdict <- function(details) list(ok = details$ok, n = as.integer(details$n_columnspec_errors))
  # One value, X, is neither M nor F.
  expected <- list(ok = FALSE, n = 1L)
  qa_step(
    "the run that wrote the artifact finds one error",
    expected, verdict(validation_errors(ds, table_name, source = "memory"))
  )
  qa_step(
    "the artifact reports the same verdict",
    expected, verdict(validation_errors(ds, table_name, source = "artifact"))
  )
  # The artifact is what is read, not the result still held in memory.
  tampered <- ds
  tampered@validation_store[[table_name]]$ok <- TRUE
  qa_step(
    "a change to the result held in memory does not reach the artifact read",
    FALSE, validation_errors(tampered, table_name, source = "artifact")$ok
  )
  qa_step("one artifact file was written", 1L, length(list.files(artifacts, recursive = TRUE)))

  # An artifact that has been moved or deleted must be an error, never an
  # empty result that would read as a clean table.
  unlink(list.files(artifacts, recursive = TRUE, full.names = TRUE), force = TRUE)
  err <- tryCatch(
    validation_errors(ds, table_name, source = "artifact"),
    error = function(e) e
  )
  qa_check("a missing artifact raises a condition", inherits(err, "condition"))
})

test_that("OQ-VAL-024 | max_errors caps what is kept, never what is counted | REQ-VAL-018", {
  dir <- qa_tempdir()
  specs <- vc_specs(list(
    DTAColumnSpec(
      id = "S", type = "SAS Char", length = 1, nullable = FALSE,
      values = c("M", "F")
    )
  ))
  frame <- data.frame(S = rep("X", 50L), stringsAsFactors = FALSE)
  ds <- check(vc_dataset(frame, specs, dir), persist = FALSE, quiet = TRUE, max_errors = 5L)

  # Fifty rows are wrong. A cap that also truncated the count would report a
  # delivery as five errors bad when it is fifty, which understates it exactly
  # when it is worst.
  qa_step(
    "every violation is counted",
    50L, as.integer(validation_status(ds)$n_columnspec_errors)
  )
  qa_step(
    "while only the capped number of details is retained",
    5L, nrow(as.data.frame(messages(ds)))
  )
})

test_that("OQ-VAL-025 | thread use changes scheduling, not the answer | REQ-VAL-019", {
  dir <- qa_tempdir()
  specs <- vc_specs(
    list(
      DTAColumnSpec(
        id = "ID", type = "SAS Char", length = 4, nullable = FALSE,
        pattern = "^[A-Z][0-9]{3}$"
      ),
      DTAColumnSpec(id = "AGE", type = "SAS Num", nullable = TRUE)
    ),
    list(DTARuleColRange(id = "age_range", columns = "AGE", range = c(18, 70)))
  )
  # Sixty rows with one defect per place. use_threads only matters to a scan of
  # several read blocks, so the delivery is streamed with blocks of 128 bytes.
  frame <- data.frame(ID = sprintf("A%03d", 1:60), AGE = rep("30", 60), stringsAsFactors = FALSE)
  frame$ID[2] <- "bad"
  frame$AGE[17] <- "99"
  frame$AGE[33] <- "abc"
  frame$ID[50] <- "TOOLONG"
  path <- file.path(dir, "threads.csv")
  utils::write.csv(frame, path, row.names = FALSE, quote = FALSE)

  withr::local_options(list(DTAtools.stream_block_size = 128))
  # The same file both times. Two files would differ in name, and the target
  # column would then differ for a reason that has nothing to do with threads.
  load_once <- function() {
    ds <- DTADataSetTabular(
      id = "qual", specs = specs,
      files = list(DTAFileCSV(filename = "threads.csv"))
    )
    load_file(ds, file = path, handler_index = 1, stream = "always")
  }

  held <- tables(load_once())[[1]]
  qa_check("the delivery is scanned, not held in memory", inherits(held, "Dataset"))
  reader <- arrow::Scanner$create(held)$ToRecordBatchReader()
  blocks <- 0L
  while (!is.null(reader$read_next_batch())) blocks <- blocks + 1L
  qa_check("and it is scanned in several blocks", blocks > 1L, detail = blocks)

  threaded <- check(load_once(), persist = FALSE, quiet = TRUE, use_threads = TRUE)
  serial <- check(load_once(), persist = FALSE, quiet = TRUE, use_threads = FALSE)

  # Row 2 breaks the pattern and row 50 both the length and the pattern. Row 33
  # holds no number, and row 17 a number outside the range.
  expected <- qa_sort_locations(data.frame(
    source = c("columnspec", "columnspec", "columnspec", "import"),
    column = c("ID", "ID", "ID", "AGE"),
    keyword = c("pattern", "maxLength", "pattern", "not_convertible"),
    row = c(2L, 50L, 50L, 33L)
  ))
  runs <- list("with threads" = threaded, "without threads" = serial)
  for (label in names(runs)) {
    qa_step(paste("the findings are on the planted rows", label), expected, qa_locations(runs[[label]]))
    qa_step(
      paste("and the range rule is broken by one row", label),
      c(age_range = 1L), qa_rule_rows(qa_messages_norm(runs[[label]]))
    )
  }
  qa_step(
    "the same file reports the same messages with and without threads",
    qa_messages_norm(serial), qa_messages_norm(threaded)
  )
})

test_that("OQ-VAL-026 | a specification with no columns is unspecified, not clean | REQ-VAL-020", {
  dir <- qa_tempdir()
  ds <- suppressWarnings(check(
    vc_dataset(data.frame(A = c("1", "2"), stringsAsFactors = FALSE), vc_specs(list()), dir),
    persist = FALSE, quiet = TRUE
  ))
  status <- validation_status(ds)

  # Reporting an unchecked table as valid would be the worst failure this
  # package could have, so the distinct status carries real weight.
  qa_step("the status says the table was not specified", "unspecified", status$status)
  qa_step("and the verdict is unknown rather than true", NA, status$ok)

  # A table with nothing to check has nothing to report: zero rows in the
  # documented ten-column frame (REQ-VAL-023), not an abort.
  msgs <- messages(ds, as_tibble = FALSE)
  qa_step("messages() reports no rows for a table that had nothing to check", 0L, nrow(msgs))
  qa_step(
    "and still has the ten documented columns",
    c("id", "dataset", "target", "severity", "source", "rule_id", "row", "column", "keyword", "message"),
    names(msgs)
  )
})

test_that("OQ-VAL-027 | clearing a validation returns the dataset to unvalidated | REQ-VAL-021", {
  dir <- qa_tempdir()
  ds <- check(
    vc_dataset(data.frame(ID = c("A001", "A002"), stringsAsFactors = FALSE), vc_id_specs(), dir),
    persist = FALSE, quiet = TRUE
  )
  qa_step("the dataset starts out validated", "validated", validation_status(ds)$status)

  cleared <- clear_validation(ds)
  qa_step(
    "clearing it discards the verdict rather than keeping a stale one",
    "not_validated", validation_status(cleared)$status
  )
  qa_step(
    "and the counts go with it",
    TRUE, is.na(validation_status(cleared)$ok)
  )
})

test_that("OQ-VAL-028 | validate_table reaches the same verdict without a dataset | REQ-VAL-027", {
  specs <- vc_specs(list(
    DTAColumnSpec(
      id = "SEX", type = "SAS Char", length = 1, nullable = FALSE,
      values = c("M", "F")
    )
  ))

  # The return is polymorphic: the table itself when it satisfies the
  # specification, and the error detail when it does not. Pinned as observed,
  # because a caller has to branch on the type rather than on a verdict flag.
  clean <- validate_table(
    specs = specs,
    table = data.frame(SEX = c("M", "F"), stringsAsFactors = FALSE),
    verbose = FALSE
  )
  qa_step(
    "a table satisfying the specification comes back as itself",
    c("data.frame", "2", "1"),
    c(class(clean)[[1]], as.character(nrow(clean)), as.character(ncol(clean)))
  )

  dirty <- validate_table(
    specs = specs,
    table = data.frame(SEX = c("M", "X"), stringsAsFactors = FALSE),
    verbose = FALSE
  )
  qa_step(
    "a violating table comes back as the error detail instead",
    "list", class(dirty)[[1]]
  )
  qa_step(
    "which names the one violation and its keyword",
    list(rows = 1L, keyword = "enum"),
    list(
      rows = nrow(dirty$full_error),
      keyword = as.character(dirty$full_error$keyword[[1]])
    )
  )
  qa_step(
    "and reports the other two axes as clean",
    c(rules = TRUE, import = TRUE),
    c(rules = dirty$rules_valid, import = dirty$import_valid)
  )
})

test_that("OQ-VAL-029 | a repeated column name is refused, not validated | REQ-VAL-028", {
  specs <- vc_specs(list(
    DTAColumnSpec(id = "ID", type = "SAS Char", length = 8, nullable = FALSE),
    DTAColumnSpec(id = "VAL", type = "SAS Num", nullable = FALSE)
  ))

  # The second VAL holds values outside anything the specification permits for
  # a declared numeric column, so a verdict of "clean" could only mean the
  # column was never looked at. Expected from how the frame is built, not from
  # what the engine says about it.
  repeated <- data.frame(
    ID = c("A001", "A002"),
    VAL = c(50, 60),
    VAL = c(999, -999),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  qa_step(
    "the frame really does carry one name twice",
    c(n_columns = 3L, n_distinct_names = 2L),
    c(
      n_columns = ncol(repeated),
      n_distinct_names = length(unique(names(repeated)))
    )
  )

  outcome <- tryCatch(
    {
      validate_table(specs = specs, table = repeated, verbose = FALSE)
      "returned a verdict"
    },
    error = function(e) "refused"
  )
  qa_step(
    "validating it is refused rather than answered",
    "refused", outcome
  )

  condition <- tryCatch(
    validate_table(specs = specs, table = repeated, verbose = FALSE),
    error = function(e) e
  )
  qa_check(
    "the refusal names the repeated column",
    grepl("VAL", conditionMessage(condition), fixed = TRUE),
    conditionMessage(condition)
  )

  # Repetition alone is what is refused: the same specification and the same
  # values, carried under distinct names, still reach a verdict.
  distinct <- data.frame(
    ID = c("A001", "A002"),
    VAL = c(50, 60),
    stringsAsFactors = FALSE
  )
  qa_step(
    "a table with distinct names is validated as before",
    "data.frame",
    class(validate_table(specs = specs, table = distinct, verbose = FALSE))[[1]]
  )
})

test_that("OQ-VAL-038 | an unchanged table rebuilt from its own contents is not revalidated | REQ-VAL-015", {
  # REQ-VAL-015 is about contents, not about which R object holds them: a
  # table rebuilt from the table on record carries the same contents, so the
  # next check() must reuse the verdict. Rebuilt the way a caller would --
  # read the stored table out and put an Arrow copy of it back.
  specs <- vc_specs(list(
    DTAColumnSpec(id = "ID", type = "SAS Char", length = 4, nullable = FALSE),
    DTAColumnSpec(id = "VAL", type = "SAS Num", nullable = TRUE)
  ))
  frame <- function(tz) {
    data.frame(
      ID = c("a", "b"), VAL = c("1", "2"),
      W = as.POSIXct(c("2026-01-01 10:00:00", "2026-01-02 11:00:00"), tz = tz),
      stringsAsFactors = FALSE
    )
  }
  rebuild_and_check <- function(tz) {
    ds <- DTADataSetTabular(id = "d", specs = specs, tables = list(t = frame(tz)))
    ds <- check(ds, persist = FALSE, quiet = TRUE)
    before <- validation_status(ds)
    ds@tables <- list(t = arrow::arrow_table(as.data.frame(ds@tables[["t"]])))
    ds <- check(ds, persist = FALSE, quiet = TRUE)
    list(call = vc_call_status(ds), before = before, after = validation_status(ds))
  }

  # A timestamp with a named timezone: the requirement holds.
  named <- rebuild_and_check("UTC")
  qa_step("a rebuilt table with a named timezone is skipped", "skipped", named$call)

  # A timestamp with no named timezone is the one type that is not stable
  # under repeated Arrow round trips, so the rebuild hashes differently and
  # the same contents are scanned again.
  unnamed <- rebuild_and_check("")
  qa_known_deviation("DEV-002", identical(unnamed$call, "validated"))

  # The deviation's impact statement: cost only, never a different answer.
  counts <- c("ok", "n_columnspec_errors", "n_rule_errors", "n_import_errors")
  qa_step(
    "the rescan reaches the same verdict and the same counts",
    unnamed$before[, counts],
    unnamed$after[, counts]
  )
})

test_that("OQ-VAL-045 | a DTA check fails a tabular dataset whose file count is out of bounds | REQ-VAL-032", {
  specs <- vc_id_specs()
  frame <- function(tag) data.frame(ID = paste0(tag, c("1", "2")), stringsAsFactors = FALSE)
  handler <- function(...) DTAFileCSV(filename = "x_.*[.]csv$", pattern = TRUE, ...)

  # Declared bounds are 2..2 for `bad` (three tables supplied) and `good`
  # (two supplied); `bare` declares no handler, `empty` holds no table.
  bad <- DTADataSetTabular(
    id = "bad", specs = specs, files = list(handler(number_of_files = 2)),
    tables = list(a = frame("A"), b = frame("B"), c = frame("C"))
  )
  good <- DTADataSetTabular(
    id = "good", specs = specs, files = list(handler(number_of_files = 2)),
    tables = list(a = frame("A"), b = frame("B"))
  )
  bare <- DTADataSetTabular(
    id = "bare", specs = specs,
    tables = list(a = frame("A"), b = frame("B"), c = frame("C"))
  )
  empty <- DTADataSetTabular(id = "empty", specs = specs, files = list(handler(number_of_files = 2)))
  meta <- DTAMetaData(title = "File count", version = "1.0")

  collect <- function(dta) {
    classes <- character(0)
    res <- withCallingHandlers(
      check(dta, persist = FALSE, quiet = TRUE),
      warning = function(w) {
        classes <<- c(classes, class(w))
        invokeRestart("muffleWarning")
      }
    )
    list(res = res, flagged = "dta_file_count_mismatch" %in% classes)
  }

  # Three tables against a bound of two: flagged, reported, failed.
  out <- collect(DTA(datasets = list(bad = bad, good = good), metadata = meta))
  qa_check("the out-of-bounds dataset raises dta_file_count_mismatch", out$flagged)
  qa_check("and the run is not valid", isFALSE(attr(out$res, "last_validation_ok")))
  summ <- attr(out$res, "last_validation_summary")
  qa_step(
    "the summary counts one count error for `bad` and none for `good`",
    c(1L, 0L),
    c(summ$n_file_count_errors[summ$dataset == "bad"], summ$n_file_count_errors[summ$dataset == "good"])
  )
  found <- attr(out$res, "last_file_count_findings")
  qa_step("exactly one dataset is listed in the findings", "bad", found$dataset)
  qa_step("with the supplied count and the declared bounds", c(3, 2, 2), c(found$n_supplied, found$min, found$max))

  # The same dataset in bounds, then the three exemptions.
  ok <- collect(DTA(datasets = list(good = good), metadata = meta))
  qa_check("two tables against a bound of two raise nothing", !ok$flagged)
  qa_step("and leave the findings empty", 0L, nrow(attr(ok$res, "last_file_count_findings")))

  qa_check("a dataset with no declared handler is not judged", !collect(DTA(datasets = list(bare = bare), metadata = meta))$flagged)
  qa_check("a dataset with no tables is not judged", !collect(DTA(datasets = list(empty = empty), metadata = meta))$flagged)

  solo <- character(0)
  withCallingHandlers(
    check(bad, persist = FALSE, quiet = TRUE),
    warning = function(w) {
      solo <<- c(solo, class(w))
      invokeRestart("muffleWarning")
    }
  )
  qa_check("a dataset checked on its own is not judged", !("dta_file_count_mismatch" %in% solo))
})

test_that("OQ-VAL-069 | validate_table() refuses a lazy table instead of passing it | REQ-VAL-046", {
  dir <- qa_tempdir()
  path <- file.path(dir, "a.csv")
  writeBin(charToRaw("ID\nA1\ntoo long\n"), path)
  specs <- DTAColumnSpecCollection(
    columns = list(ID = DTAColumnSpec(id = "ID", type = "SAS Char", length = 2, nullable = FALSE))
  )
  lazy <- open_file(DTAFileCSV(filename = "a.csv"), path)

  class_of <- function(table) {
    tryCatch(
      {
        validate_table(specs, table, verbose = FALSE)
        "returned as valid or with errors"
      },
      error = function(e) class(e)[[1L]]
    )
  }
  tables <- list(
    "the dataset open_file() returns" = lazy,
    "a query over it" = dplyr::filter(lazy, ID == "A1"),
    "a record batch reader over it" = arrow::as_record_batch_reader(lazy)
  )
  for (case in names(tables)) {
    qa_step(case, "dta_lazy_table_refused", class_of(tables[[case]]))
  }

  # The rule functions read a table too, and would pass one they cannot read.
  unique_id <- DTARuleFactory("u", "col_unique", columns = "ID")
  with_rule <- DTAColumnSpecCollection(columns = list(ID = specs@columns$ID), rules = list(unique_id))
  refused <- function(expr) {
    tryCatch(
      {
        force(expr)
        "passed or failed"
      },
      error = function(e) class(e)[[1L]]
    )
  }
  other_rules <- list(
    range = DTARuleFactory("r", "col_range", columns = "V", min = 1, max = 2),
    condition = DTARuleFactory(
      "c", "col_condition",
      condition = list(ID = list(equals = "A1")), then = list(V = list(empty = FALSE))
    ),
    group = DTARuleGroupCondition(
      id = "g", group_by = "ID",
      conditions = list(a = list(V = list(equals = "x")), b = list(V = list(equals = "y"))),
      constraints = list(list(type = "mutually_exclusive", left = "a", right = "b"))
    )
  )
  for (case in names(tables)[1:2]) {
    table <- tables[[case]]
    qa_step(paste("rule_check_range():", case), "dta_lazy_table_refused", refused(rule_check_range(other_rules$range, table)))
    qa_step(paste("rule_check_col_condition():", case), "dta_lazy_table_refused", refused(rule_check_col_condition(other_rules$condition, table)))
    qa_step(paste("rule_check_group_condition():", case), "dta_lazy_table_refused", refused(rule_check_group_condition(other_rules$group, table)))
    qa_step(paste("apply_rules():", case), "dta_lazy_table_refused", refused(apply_rules(list(unique_id), table, verbose = FALSE)))
    qa_step(paste("validate_rules():", case), "dta_lazy_table_refused", refused(validate_rules(with_rule, table)))
    qa_step(paste("rule_check_unique():", case), "dta_lazy_table_refused", refused(rule_check_unique(unique_id, table)))
  }
})
