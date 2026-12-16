# The `pattern` of a column and of a rule is matched by PCRE, with a match limit
# of the package's own. File-name patterns are matched by ICU
# (test-regex-limits.R).

# 40 capitals and a "!" against a nested quantifier: far beyond the match limit.
pcre_hostile <- paste0(strrep("A", 40), "!")
pcre_nested <- "^([A-Z]+ ?)+$"

test_that("a column and a rule pattern are read by PCRE", {
  cases <- list(
    list("^a\\N$", "ab", TRUE),
    list("(?|(a)|(b))\\1", "bb", TRUE),
    list("abc\\Z", "abc\n", TRUE),
    list("^\\o{101}$", "A", TRUE),
    list("^(a)\\g1$", "aa", TRUE),
    list("(*UTF)^a$", "a", TRUE),
    list("^\\w$", "\u00e4", FALSE)
  )
  for (case in cases) {
    pattern <- case[[1]]
    expect_identical(dta_spec_pattern_match(case[[2]], pattern), case[[3]], info = pattern)
    expect_identical(DTAColumnSpec(id = "V", type = "SAS Char", pattern = pattern)@pattern, pattern)
    rule <- DTARuleColCondition(
      id = "r", condition = list(V = list(pattern = pattern)), then = list(B = list(equals = "y"))
    )
    expect_identical(rule@condition$V$pattern, pattern)
  }
})

test_that("a file-name pattern lets its last line end in any line ending, as before", {
  expect_true(dta_str_detect("data.csv\r", "^data\\.csv$"))
  expect_true(dta_str_detect("data.csv ", "^data\\.csv$"))
})

test_that("a value that reaches the match limit is not checked, its neighbours are", {
  expect_identical(
    dta_spec_pattern_match(c("AB", pcre_hostile, "cd"), pcre_nested),
    c(TRUE, NA, FALSE)
  )
})

test_that("a DNA sequence as long as a SAS text value is checked", {
  expect_identical(dta_spec_pattern_match(strrep("T", 32767), "^(A|C|G|T)+$"), TRUE)
})

test_that("an example that cannot be matched against the pattern refuses the column", {
  invalid <- paste0("A", rawToChar(as.raw(0xff)))
  Encoding(invalid) <- "UTF-8"
  for (example in c(pcre_hostile, invalid)) {
    expect_error(
      DTAColumnSpec(id = "V", type = "SAS Char", pattern = pcre_nested, examples = example),
      regexp = "could not be checked against the pattern",
      class = "dta_spec_example_not_checked"
    )
  }
  expect_identical(DTAColumnSpec(id = "V", type = "SAS Char", pattern = pcre_nested, examples = "AB")@examples, "AB")
})

test_that("text that is not valid UTF-8 is not checked and uses up none of the cap", {
  bad <- paste0("a\xff", 1:6)
  Encoding(bad) <- "UTF-8"
  expect_identical(dta_spec_pattern_match(c(bad, "ok"), "^ok$"), c(rep(NA, 6), TRUE))
})

test_that("values after the last trip allowed are not checked, and not looked at", {
  seen <- character(0)
  testthat::local_mocked_bindings(
    dta_regex_chunk = 4L,
    dta_pcre_grepl = function(pattern, x) {
      seen <<- c(seen, x)
      for (value in x[startsWith(x, "H")]) warning("trip")
      !startsWith(x, "H")
    }
  )
  values <- c(paste0("H", 1:8), paste0("ok", 1:8))
  expect_identical(dta_spec_pattern_match(values, "x"), rep(NA, 16))
  expect_false(any(startsWith(seen, "ok")))

  seen <- character(0)
  specs <- DTAColumnSpecCollection(columns = list(
    DTAColumnSpec(id = "V", type = "SAS Char", pattern = "x")
  ))
  details <- validate_table_detailed(specs, data.frame(V = values), verbose = FALSE)
  expect_false(any(startsWith(seen, "ok")))
  expect_false(details$ok)
  errors <- details$columnspec_errors$full_error
  expect_identical(nrow(errors), 16L)
  expect_true(all(grepl("was not checked", errors$message, fixed = TRUE)))
})

test_that("a scan in batches stops at the same value as the whole table", {
  testthat::local_mocked_bindings(
    dta_pcre_grepl = function(pattern, x) {
      for (value in x[startsWith(x, "H")]) warning("trip")
      !startsWith(x, "H")
    }
  )
  withr::local_options(DTAtools.stream_batch_rows = 3L)
  csv <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("V", paste0("H", 1:6), paste0("ok", 1:6)), csv)
  for (stream in c("never", "always")) {
    ds <- DTADataSetTabular(
      id = "d",
      specs = DTAColumnSpecCollection(columns = list(
        DTAColumnSpec(id = "V", type = "SAS Char", pattern = "x")
      )),
      files = list(DTAFileCSV(filename = basename(csv)))
    )
    ds <- suppressWarnings(load_file(ds, csv, stream = stream))
    status <- validation_status(suppressWarnings(check(ds, quiet = TRUE, persist = FALSE)))
    expect_identical(status$n_columnspec_errors, 12L, info = stream)
  }
})

test_that("a trip in an if, a then or a group condition is never a pass", {
  pcre_test <- list(V = list(pattern = pcre_nested))
  rules <- list(
    "if" = DTARuleColCondition(id = "r", condition = pcre_test, then = list(FLAG = list(equals = "ok"))),
    "then" = DTARuleColCondition(id = "r", condition = list(FLAG = list(equals = "bad")), then = pcre_test),
    group = DTARuleGroupCondition(
      id = "r", group_by = "FLAG",
      conditions = list(c1 = pcre_test, c2 = list(FLAG = list(equals = "ok"))),
      constraints = list(list(type = "requires", `if` = "c1", then = "c2"))
    )
  )
  df <- data.frame(V = pcre_hostile, FLAG = "bad")
  for (name in names(rules)) {
    rule <- rules[[name]]
    state <- dta_rule_stream_update(dta_rule_stream_init(rule), rule, df)
    streamed <- dta_rule_stream_finalise(state, rule)
    expect_false(streamed$valid, info = name)
    expect_match(streamed$message, "could not be evaluated", info = name)
    specs <- DTAColumnSpecCollection(columns = list(
      DTAColumnSpec(id = "V", type = "SAS Char"), DTAColumnSpec(id = "FLAG", type = "SAS Char")
    ), rules = list(rule))
    eager <- suppressWarnings(validate_table_detailed(specs, df, verbose = FALSE))
    expect_false(eager$rules_valid, info = name)
    expect_match(eager$rule_errors[[1]]$message, "could not be evaluated", info = name)
  }
})

test_that("a rule pattern that needs UTF-8 is matched in it, whichever chunk a value is in", {
  testthat::local_mocked_bindings(dta_regex_chunk = 1L)
  pattern <- "^[\\x{100}-\\x{200}]$"
  expect_s3_class(
    DTARuleColCondition(id = "r", condition = list(V = list(pattern = pattern)), then = list(B = list(equals = "y"))),
    "DTAtools::DTARuleColCondition"
  )
  expect_identical(dta_pattern_mask(c("\u0101", "abc"), pattern), c(TRUE, FALSE))
  # A batch may hold no value that is not ASCII.
  expect_identical(dta_pattern_mask(c("abc", "def"), pattern), c(FALSE, FALSE))
})

test_that("a value marked as bytes does not change how the values beside it are read", {
  marked <- "z\xff"
  Encoding(marked) <- "bytes"
  expect_identical(dta_spec_pattern_match(c("\u00e4", marked), "^..$"), c(FALSE, TRUE))
})

test_that("a column or rule pattern cannot set a matching limit of its own", {
  expect_error(
    DTAColumnSpec(id = "V", type = "SAS Char", pattern = "(*LIMIT_MATCH=99999999)^a$"),
    regexp = "matching\\s+limit",
    class = "dta_spec_invalid_pattern"
  )
  expect_error(
    DTARuleColCondition(
      id = "r", condition = list(V = list(pattern = "(*limit_heap=1)a")), then = list(B = list(equals = "y"))
    ),
    regexp = "matching\\s+limit",
    class = "dta_spec_invalid_pattern"
  )
  expect_error(
    DTARuleColCondition(
      id = "r", condition = list(V = list(pattern = factor("(*LIMIT_MATCH=99999999)^a$"))), then = list(B = list(equals = "y"))
    ),
    regexp = "matching\\s+limit",
    class = "dta_spec_invalid_pattern"
  )
  path <- withr::local_tempfile(fileext = ".yaml")
  writeLines(c(
    "datasets:",
    "  - id: d",
    "    type: tabular",
    "    files:",
    "      - type: csv",
    "        filename: d.csv",
    "    columns:",
    "      - id: V",
    "        type: SAS Char",
    "        pattern: '(*LIMIT_MATCH=99999999)^a$'"
  ), path)
  found <- suppressWarnings(lint_dta(path))
  expect_true(any(found$severity == "error" & grepl("LIMIT", found$message)))
})
