# What inspect() and the summary of a scan say about a streamed table.
# REQ-STREAM-026 .. REQ-STREAM-028.
#
# A table held lazily is untouched text; check() types it batch by batch. The
# cases below put the same file through both engines and compare what inspect()
# and the scan report with literals worked out by hand from the rule and the
# file, never with what either engine printed.

ip2_chr <- function(id, nullable = TRUE) DTAColumnSpec(id = id, type = "SAS Char", nullable = nullable)
ip2_num <- function(id) DTAColumnSpec(id = id, type = "SAS Num", nullable = TRUE)

# `dir` comes from the test, not from here: qa_tempdir() removes its directory
# when the function that asked for it returns, and a streamed table reads its
# file again whenever it is inspected.
ip2_run <- function(dir, specs, lines, stream, name = "ip2.csv") {
  path <- file.path(dir, name)
  writeLines(lines, path)
  ds <- DTADataSetTabular(id = "ip2", specs = specs, files = list(DTAFileCSV(filename = basename(path))))
  ds <- load_file(ds, file = path, handler_index = 1, stream = stream)
  check(ds, persist = FALSE, quiet = TRUE)
}

# The rows inspect() lists as failing for the one rule message of a dataset.
ip2_failing_rows <- function(ds) {
  msgs <- messages(ds, as_tibble = FALSE)
  info <- inspect(ds, id = msgs$id[msgs$source == "rule"], as_tibble = FALSE)
  rows <- info[["failing_.row"]]
  if (is.null(rows)) integer(0) else sort(unique(as.integer(rows)))
}

test_that("OQ-STREAM-033 | inspect() lists the rows check() counted, on the values as the column specifications type them, for a streamed table as for one in memory | REQ-STREAM-026", {
  dir <- qa_tempdir()
  cases <- list(
    # AGE "abc" is an import error and a missing value; only 70 (row 3) is
    # outside 18 to 65.
    list(
      what = "a range on a declared number: 30, abc, 70",
      specs = DTAColumnSpecCollection(
        columns = list(ID = ip2_chr("ID"), AGE = ip2_num("AGE")),
        rules = list(DTARuleFactory("age_range", "col_range", columns = "AGE", min = 18, max = 65))
      ),
      lines = c("ID,AGE", "a,30", "b,abc", "c,70"), expected = 3L
    ),
    # 1.50 and 1.5 are one number, so rows 1 and 2 are a duplicate set.
    list(
      what = "a unique rule on a declared number: 1.50, 1.5, 2",
      specs = DTAColumnSpecCollection(
        columns = list(AMOUNT = ip2_num("AMOUNT")),
        rules = list(DTARuleFactory("amount_unique", "col_unique", columns = "AMOUNT"))
      ),
      lines = c("AMOUNT", "1.50", "1.5", "2"), expected = c(1L, 2L)
    ),
    # IF AGE >= 18 THEN CONSENT is not empty. Row 2's AGE is missing, so its IF
    # is not met; row 3 is 40 with no consent.
    list(
      what = "an IF/THEN whose IF column is a declared number: 25, abc, 40",
      specs = DTAColumnSpecCollection(
        columns = list(AGE = ip2_num("AGE"), CONSENT = ip2_chr("CONSENT")),
        rules = list(DTARuleFactory(
          "adult_consent", "col_condition",
          condition = list(AGE = list(min = 18)), then = list(CONSENT = list(empty = FALSE))
        ))
      ),
      lines = c("AGE,CONSENT", "25,Y", "abc,", "40,"), expected = 3L
    ),
    # A group of one row whose SCORE is missing requires nothing; s3 (15, N)
    # is the one violation.
    list(
      what = "a grouped requirement whose IF column is a declared number",
      specs = DTAColumnSpecCollection(
        columns = list(SUBJ = ip2_chr("SUBJ"), SCORE = ip2_num("SCORE"), FLAG = ip2_chr("FLAG")),
        rules = list(DTARuleFactory(
          "high_needs_flag", "group_condition",
          group_by = "SUBJ",
          conditions = list(high = list(SCORE = list(min = 10)), flagged = list(FLAG = list(equals = "Y"))),
          constraints = list(list(id = "k1", type = "requires", `if` = "high", then = "flagged"))
        ))
      ),
      lines = c("SUBJ,SCORE,FLAG", "s1,12,Y", "s2,abc,N", "s3,15,N"), expected = 3L
    ),
    # A text column stays text: "007" is not "7".
    list(
      what = "an equality on a declared text column: 7, 007, x",
      specs = DTAColumnSpecCollection(
        columns = list(CODE = ip2_chr("CODE"), FLAG = ip2_chr("FLAG")),
        rules = list(DTARuleFactory(
          "code_needs_flag", "col_condition",
          condition = list(CODE = list(equals = "7")), then = list(FLAG = list(equals = "Y"))
        ))
      ),
      lines = c("CODE,FLAG", "7,N", "007,N", "x,N"), expected = 1L
    )
  )

  for (case in cases) {
    for (stream in c("never", "always")) {
      ds <- ip2_run(dir, case$specs, case$lines, stream)
      qa_step(
        sprintf("%s: the failing rows listed for the %s engine", case$what, if (stream == "always") "streaming" else "in-memory"),
        case$expected, ip2_failing_rows(ds)
      )
    }
  }

  # The row context of an import message is the typed value too: row 2 of the
  # file, whose AGE the declared type turns into a missing value.
  specs <- cases[[1]]$specs
  for (stream in c("never", "always")) {
    ds <- ip2_run(dir, specs, cases[[1]]$lines, stream)
    msgs <- messages(ds, as_tibble = FALSE)
    info <- inspect(ds, id = msgs$id[msgs$source == "import"], as_tibble = FALSE)
    qa_step(
      sprintf("the import message is about row 2 (%s engine)", stream),
      "2", as.character(info[["context_.row"]][[1]])
    )
    qa_check(
      sprintf("and shows its AGE as the missing value the declared type makes of it (%s engine)", stream),
      is.na(info[["context_AGE"]][[1]])
    )
  }
})

test_that("OQ-STREAM-034 | inspect() describes a rule the table cannot answer without an error and without a count, and explain_messages() says why | REQ-STREAM-027", {
  dir <- qa_tempdir()
  chr <- function(id) DTAColumnSpec(id = id, type = "SAS Char", nullable = TRUE)
  specs <- DTAColumnSpecCollection(
    columns = list(
      ID = DTAColumnSpec(id = "ID", type = "SAS Char", nullable = FALSE), VISITDT = chr("VISITDT"),
      AGE = ip2_num("AGE"), KEY = chr("KEY")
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

  for (stream in c("never", "always")) {
    # Only ID is delivered: VISITDT, AGE and KEY are declared and absent, so
    # check() cannot evaluate any of the four rules.
    ds <- ip2_run(dir, specs, c("ID", "a", "b"), stream, name = "unanswerable.csv")
    msgs <- messages(ds, as_tibble = FALSE)
    rule_msgs <- msgs[msgs$source == "rule", , drop = FALSE]
    qa_step(
      sprintf("check() could not evaluate each of the four rules (%s engine)", stream),
      c("r_cond", "r_group", "r_range", "r_unique"), sort(rule_msgs$rule_id)
    )

    info <- tryCatch(inspect(ds, as_tibble = FALSE), error = function(e) e)
    qa_check(sprintf("inspect() does not raise (%s engine)", stream), !inherits(info, "condition"))
    for (rule_id in rule_msgs$rule_id) {
      rec <- info[info$id == rule_msgs$id[rule_msgs$rule_id == rule_id], , drop = FALSE]
      qa_check(
        sprintf("%s: the record has no failing-row count, not a count of zero (%s engine)", rule_id, stream),
        nrow(rec) > 0 && is.na(rec$failing_row_count[[1]])
      )
    }

    explained <- suppressMessages(explain_messages(ds, n = Inf))
    actual <- explained$actual[explained$source == "rule"]
    qa_check(
      sprintf("explain_messages() gives the reason for each of the four (%s engine)", stream),
      length(actual) == 4L && all(grepl("could not be evaluated", actual, fixed = TRUE))
    )
    qa_check(
      sprintf("and does not say that nothing offended (%s engine)", stream),
      !any(grepl("No offending rows were captured", actual, fixed = TRUE))
    )
  }
})

test_that("OQ-STREAM-035 | the summary of a capped scan is the summary of every violation | REQ-STREAM-028", {
  specs <- DTAColumnSpecCollection(columns = list(
    ID = DTAColumnSpec(id = "ID", type = "SAS Char", length = 3, nullable = TRUE),
    CODE = DTAColumnSpec(id = "CODE", type = "SAS Char", pattern = "^[A-Z]{2}$", nullable = TRUE)
  ))
  # Rows 1-8: ID "TOOLONG" is longer than 3. Rows 9-12: CODE "x1" breaks the
  # pattern. Twelve violations in two groups, whatever is retained.
  path <- file.path(qa_tempdir(), "capped.csv")
  utils::write.csv(
    data.frame(
      ID = c(rep("TOOLONG", 8), rep("ok", 4)),
      CODE = c(rep("AB", 8), rep("x1", 4)),
      stringsAsFactors = FALSE
    ),
    path,
    row.names = FALSE, quote = FALSE
  )

  for (max_errors in list(NULL, 100, 5, 1, 0)) {
    label <- if (is.null(max_errors)) "no cap" else paste("max_errors =", max_errors)
    details <- validate_file_stream(specs, path, max_errors = max_errors, verbose = FALSE)
    summary <- details$columnspec_errors$summarised_error
    summary <- summary[order(summary$column), , drop = FALSE]

    qa_step(sprintf("%s: twelve violations are counted", label), 12L, as.integer(details$n_columnspec_errors))
    qa_step(sprintf("%s: the groups are the pattern on CODE and the length on ID", label), c("pattern", "maxLength"), summary$keyword)
    qa_step(sprintf("%s: first rows 9 and 1", label), c(9L, 1L), as.integer(summary$first.row.affected))
    qa_step(sprintf("%s: last rows 12 and 8", label), c(12L, 8L), as.integer(summary$last.row.affected))
    qa_step(sprintf("%s: counts 4 and 8", label), c(4L, 8L), as.integer(summary$n.rows.affected))
    qa_check(sprintf("%s: nothing is marked as left out", label), is.null(attr(summary, "truncated")))
  }
})

test_that("OQ-STREAM-036 | explain_messages() says that the rows of a rule finding and the value of a column-spec or import finding could not be read, and why, instead of saying none offended or the value is missing | REQ-STREAM-029 | tags: white-box", {
  dir <- qa_tempdir()
  specs <- DTAColumnSpecCollection(
    columns = list(
      ID = ip2_chr("ID"),
      AGE = DTAColumnSpec(id = "AGE", type = "SAS Num", nullable = FALSE)
    ),
    rules = list(DTARuleFactory("r_range", "col_range", columns = "AGE", min = 18, max = 65))
  )
  # AGE 70 is outside 18 to 65 (one rule finding); the third AGE is empty, in a
  # column that may not be (one column-spec finding); "abc" is no number (one
  # import finding).
  ds <- ip2_run(dir, specs, c("ID,AGE", "a,30", "b,70", "c,", "d,abc"), "never", name = "unreadable.csv")
  qa_check("the table has one rule finding", sum(messages(ds, as_tibble = FALSE)$source == "rule") == 1L)
  qa_check("the table has a column-spec finding", any(messages(ds, as_tibble = FALSE)$source == "columnspec"))
  qa_check("the table has one import finding", sum(messages(ds, as_tibble = FALSE)$source == "import") == 1L)

  # While inspect() works, the import finding shows the value that was no number.
  working <- suppressMessages(explain_messages(ds, n = Inf))
  qa_step("the import finding shows the offending value", "abc", working$actual[working$source == "import"])

  # Not a refusal to read: any other reason inspect() may fail for.
  testthat::local_mocked_bindings(
    inspect = function(x, id = NULL, ...) cli::cli_abort("simulated failure {{not interpolated}}"),
    .package = "DTAtools"
  )
  explained <- suppressMessages(explain_messages(ds, n = Inf))
  actual <- explained$actual[explained$source == "rule"]
  qa_step(
    "the rule finding says that its rows could not be read, with the reason as given",
    "The offending rows could not be read: simulated failure {not interpolated}", actual
  )
  qa_step(
    "every column-spec finding says that its value could not be read, with the reason as given",
    "The offending value could not be read: simulated failure {not interpolated}",
    unique(explained$actual[explained$source == "columnspec"])
  )
  qa_step(
    "the import finding says that its value could not be read, with the reason as given",
    "The offending value could not be read: simulated failure {not interpolated}",
    explained$actual[explained$source == "import"]
  )
})

test_that("OQ-STREAM-037 | explain_messages() still calls an absent column absent when the detail of its finding could not be read | REQ-STREAM-029 | tags: white-box", {
  dir <- qa_tempdir()

  # AGE is declared and not delivered: the finding is about an absent column.
  absent <- ip2_run(
    dir,
    DTAColumnSpecCollection(columns = list(ID = ip2_chr("ID"), AGE = ip2_num("AGE"))),
    c("ID", "a", "b"), "never",
    name = "absent.csv"
  )
  found <- messages(absent, as_tibble = FALSE)
  qa_check("the table has findings about the absent column", any(found$keyword == "required"))
  working <- suppressMessages(explain_messages(absent, n = Inf))
  qa_step(
    "an absent column is called absent while inspect() works", "(missing / not present)",
    unique(working$actual[working$source == "columnspec"])
  )
  testthat::local_mocked_bindings(
    inspect = function(x, id = NULL, ...) cli::cli_abort("simulated failure"),
    .package = "DTAtools"
  )
  broken <- suppressMessages(explain_messages(absent, n = Inf))
  qa_step(
    "an absent column is still called absent when the detail could not be read",
    "(missing / not present)", unique(broken$actual[broken$source == "columnspec"])
  )
})

test_that("OQ-STREAM-038 | explain_messages() tells a dataset only the failure of its own file, without the line break of the reader's message | REQ-STREAM-029", {
  dir <- qa_tempdir()
  specs <- DTAColumnSpecCollection(columns = list(ID = ip2_chr("ID"), AGE = ip2_num("AGE")))
  delivered <- function(id) {
    path <- file.path(dir, paste0(id, ".csv"))
    writeLines(c("ID,AGE", "a,30", "b,xyz"), path)
    ds <- DTADataSetTabular(id = id, specs = specs, files = list(DTAFileCSV(filename = basename(path))))
    ds <- load_file(ds, file = path, handler_index = 1, stream = "always")
    check(ds, persist = FALSE, quiet = TRUE)
  }
  dta <- DTA(
    datasets = list(good = delivered("good"), bad = delivered("bad")),
    metadata = DTAMetaData(title = "Two deliveries", version = "1")
  )
  dta <- check(dta, persist = FALSE, quiet = TRUE)
  # One delivery disappears after it was checked.
  unlink(file.path(dir, "bad.csv"))

  explained <- suppressWarnings(suppressMessages(explain_messages(dta, n = Inf)))
  good <- explained[explained$dataset == "good", , drop = FALSE]
  bad <- explained[explained$dataset == "bad", , drop = FALSE]
  qa_check("both datasets have a finding", nrow(good) > 0L && nrow(bad) > 0L)
  qa_step(
    "the dataset whose file is still there shows its offending value", "xyz",
    good$actual[good$source == "import"]
  )
  qa_check(
    "and is not told that anything could not be read",
    !any(grepl("could not be read", good$actual, fixed = TRUE))
  )
  unread <- bad$actual[bad$source == "import"]
  qa_check("the dataset whose file is gone says its value could not be read", startsWith(unread, "The offending value could not be read: "))
  qa_check("and the reason ends with the last character of the reader's message", !grepl("[[:space:]]$", unread))
})

test_that("OQ-STREAM-039 | explain_messages() says the field of a matrix header could not be read, and does not call it empty, when the detail of its finding could not be read | REQ-STREAM-029 | tags: white-box", {
  # The one field above the row label holds a wrong text where the header text
  # is the empty one; and the field is empty where the header text "named" is
  # declared. Either way the finding is about a field that is there, and what
  # was in it is not known when the detail could not be read.
  wrong <- mx_checked(mx_ds(), mx_path("wrong\tS1\nr1\t1\n"), "never")
  emptied <- mx_checked(mx_ds(row_header = "named"), mx_path("\tS1\nr1\t1\n"), "never")
  qa_step("a wrong text above the row label is one header finding", mx_expect("columnspec", NA, "ID", "rowLabelHeader"), mx_found(wrong))
  qa_step("and so is an empty field where a text is declared", mx_expect("columnspec", NA, "ID", "rowLabelHeader"), mx_found(emptied))

  # With the detail at hand the finding shows the text that stands there.
  shown <- suppressMessages(explain_messages(wrong, n = Inf))$actual
  qa_step("with the detail readable the wrong text is shown", TRUE, grepl("wrong", shown, fixed = TRUE))
  qa_step("and the finding does not say it could not be read", FALSE, grepl("could not be read", shown, fixed = TRUE))

  testthat::local_mocked_bindings(
    inspect = function(x, id = NULL, ...) cli::cli_abort("simulated failure"),
    .package = "DTAtools"
  )
  for (case in list(list(label = "a wrong text", ds = wrong), list(label = "an empty field", ds = emptied))) {
    broken <- suppressMessages(explain_messages(case$ds, n = Inf))
    qa_step(
      sprintf("with %s the finding says its value could not be read", case$label),
      "The offending value could not be read: simulated failure", broken$actual
    )
  }
})

test_that("OQ-STREAM-040 | after a streamed delivery is rewritten, inspect(), the export and the report do not give what the file holds now as what was validated | REQ-STREAM-024 REQ-REPORT-015 REQ-PERF-003", {
  dir <- qa_tempdir()
  specs <- DTAColumnSpecCollection(
    columns = list(ID = ip2_chr("ID"), AGE = ip2_num("AGE")),
    rules = list(DTARuleFactory("age_range", "col_range", columns = "AGE", min = 18, max = 65))
  )
  # Only 70, in row 2, is outside 18 to 65.
  ds <- ip2_run(dir, specs, c("ID,AGE", "a,30", "b,70", "c,40"), "always")
  path <- file.path(dir, "ip2.csv")
  dta <- DTA(datasets = list(ip2 = ds), metadata = create_example_DTAMetaData())
  inputs <- function(report) {
    html <- paste(readLines(report, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    section <- regmatches(html, regexpr("(?s)<section class=\"report-inputs\">.*?</section>", html, perl = TRUE))
    list(all = html, inputs = section)
  }
  write_report <- function(name) {
    out <- file.path(dir, name)
    suppressWarnings(write_validation_report(dta, out, quiet = TRUE))
    inputs(out)
  }

  qa_step("as delivered, inspect() lists row 2 as failing", 2L, ip2_failing_rows(ds))
  before <- write_report("before.html")
  qa_check(
    "and the report gives the size of the delivered file",
    grepl(sprintf(">%.0f<", file.size(path)), before$inputs, fixed = TRUE)
  )

  writeLines(c("ID,AGE", "REWRITTEN1,1", "REWRITTEN2,2", "REWRITTEN3,3", "REWRITTEN4,4"), path)
  refused <- tryCatch(ip2_failing_rows(ds), dta_delivery_changed = function(e) "refused")
  qa_step("once rewritten, inspect() refuses the rows", "refused", refused)
  after <- write_report("after.html")
  qa_check("the report shows no value of the new file", !grepl("REWRITTEN", after$all, fixed = TRUE))
  qa_check(
    "its inputs say the file changed since validation",
    grepl("changed since validation", after$inputs, fixed = TRUE)
  )
  qa_check(
    "and do not give the size of the new file",
    !grepl(sprintf(">%.0f<", file.size(path)), after$inputs, fixed = TRUE)
  )
  export <- function(x) {
    out <- tempfile(tmpdir = dir, fileext = ".tsv")
    said <- tryCatch(
      {
        write_table_to_file(x, table = names(tables(x))[[1]], filename = out, quiet = TRUE, get_md5sum = FALSE)
        "written"
      },
      dta_delivery_changed = function(e) "refused"
    )
    list(said = said, file = file.exists(out))
  }
  qa_step("nor is the new file exported", list(said = "refused", file = FALSE), export(ds))

  # A query over a delivered file is the same delivery, read the same way.
  behind <- file.path(dir, "query.parquet")
  arrow::write_parquet(data.frame(ID = c("a", "b", "c"), AGE = c(30, 70, 40)), behind)
  query <- dplyr::select(arrow::open_dataset(behind), ID, AGE)
  ds <- check(DTADataSetTabular(id = "ip2", specs = specs, tables = list(q = query)), persist = FALSE, quiet = TRUE)
  dta <- DTA(datasets = list(ip2 = ds), metadata = create_example_DTAMetaData())
  qa_step("a query: as delivered, inspect() lists row 2 as failing", 2L, ip2_failing_rows(ds))
  qa_step("and its export is written", list(said = "written", file = TRUE), export(ds))

  arrow::write_parquet(data.frame(ID = c("REWRITTEN1", "REWRITTEN2"), AGE = c(1, 2)), behind)
  refused <- tryCatch(ip2_failing_rows(ds), dta_delivery_changed = function(e) "refused")
  qa_step("once rewritten, inspect() refuses the query's rows", "refused", refused)
  qa_step("and so does the export", list(said = "refused", file = FALSE), export(ds))
  after <- write_report("query.html")
  qa_check(
    "and the report's inputs say the file changed since validation",
    grepl("changed since validation", after$inputs, fixed = TRUE) && !grepl("REWRITTEN", after$all, fixed = TRUE)
  )
})
