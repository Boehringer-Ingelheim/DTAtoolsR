# The condition operator vocabulary. REQ-RULE-001 .. REQ-RULE-010, the
# number of values each operator takes, REQ-RULE-033, the operators on a
# column of R logical values, REQ-RULE-034 and REQ-RULE-035, and what a
# pattern makes of a number, REQ-RULE-037.
#
# One test case per operator. Each builds a table holding a row the operator
# selects, a row it does not, and a row whose value is missing, so that the
# answer to "what does this operator do with an absent value" is recorded
# rather than left to be discovered later by a delivery that slipped through.
#
# The rules are exercised through rule_check_col_condition(), which is where an
# operator is actually consumed: a condition selects the rows in scope, and the
# THEN clause decides whether those rows are acceptable.

# A rule that puts `operator` in the IF clause and requires the selected rows
# to be flagged "yes" in the FLAG column. Any row the operator selects whose
# FLAG is not "yes" is a violation, so the set of violations reveals exactly
# which rows the operator selected.
ro_rule <- function(operator, value, column = "V") {
  condition <- list(list(operator = value))
  names(condition[[1]]) <- operator
  names(condition) <- column
  DTARuleColCondition(
    id = paste0("op_", operator),
    condition = condition,
    then = list(FLAG = list(equals = "yes"))
  )
}

# The rows the operator selected, as their labels. Every row is flagged "no",
# so every selected row violates and the violation count is the selection size.
ro_selected <- function(operator, value, values, labels = seq_along(values)) {
  frame <- data.frame(
    V = values,
    FLAG = rep("no", length(values)),
    LABEL = as.character(labels),
    stringsAsFactors = FALSE
  )
  result <- rule_check_col_condition(ro_rule(operator, value), frame)
  # The message names how many rows failed; the count is what the selection is.
  if (isTRUE(result$valid)) {
    return(0L)
  }
  as.integer(sub("^.*: ([0-9]+) rows.*$", "\\1", result$message))
}

test_that("OQ-RULE-001 | the accepted operator vocabulary is exactly the documented one | REQ-RULE-001", {
  qa_step(
    "the package accepts these fifteen operators and no others",
    c(
      "equals", "equal", "not_equals", "not_equal", "in", "not_in",
      "greater", "less", "greater_equal", "less_equal",
      "min", "max", "range", "pattern", "empty"
    ),
    dta_condition_operators()
  )

  # An operator nobody implemented must be an error. Accepting it silently
  # would turn a mistyped rule into a rule that selects nothing, which reads
  # exactly like a delivery with nothing wrong in it.
  err <- tryCatch(
    rule_check_col_condition(
      DTARuleColCondition(
        id = "bad", condition = list(V = list(nonsense = 1)),
        then = list(V = list(equals = 1))
      ),
      data.frame(V = c(1, 2))
    ),
    error = function(e) e
  )
  qa_check("an unsupported operator raises a condition", inherits(err, "condition"))
  # The fifteen names REQ-RULE-001 lists.
  supported <- c(
    "equals", "equal", "not_equals", "not_equal", "in", "not_in", "greater", "less",
    "greater_equal", "less_equal", "min", "max", "range", "pattern", "empty"
  )
  text <- if (inherits(err, "condition")) paste(conditionMessage(err), collapse = " ") else ""
  qa_step(
    "and the condition names every supported operator",
    character(0),
    supported[!vapply(paste0("\\b", supported, "\\b"), grepl, logical(1), x = text)]
  )
})

test_that("OQ-RULE-002 | equals and its alias select the matching rows | REQ-RULE-002", {
  values <- c("A", "B", NA)
  qa_step("equals selects the one matching row", 1L, ro_selected("equals", "A", values))
  qa_step("the alias 'equal' behaves identically", 1L, ro_selected("equal", "A", values))
  qa_step("a missing value is not selected", 0L, ro_selected("equals", "ZZZ", values))
})

test_that("OQ-RULE-003 | not_equals and its alias select the non-matching rows | REQ-RULE-002", {
  values <- c("A", "B", NA)
  qa_step("not_equals selects the row that differs", 1L, ro_selected("not_equals", "A", values))
  qa_step("the alias 'not_equal' behaves identically", 1L, ro_selected("not_equal", "A", values))
})

test_that("OQ-RULE-004 | in selects members of the permitted set | REQ-RULE-003", {
  values <- c("A", "B", "C", NA)
  qa_step("two of the four rows are members", 2L, ro_selected("in", c("A", "B"), values))
  qa_step("a set matching nothing selects nothing", 0L, ro_selected("in", "ZZZ", values))
})

test_that("OQ-RULE-005 | not_in selects everything outside the set | REQ-RULE-003", {
  values <- c("A", "B", "C", NA)
  # A missing value is not a member of the set, so it is selected by not_in.
  # Recorded because it is the opposite of how `in` treats it, and a rule
  # author has to know which way round it goes.
  qa_step(
    "the non-member C and the missing value are selected",
    2L, ro_selected("not_in", c("A", "B"), values)
  )
})

test_that("OQ-RULE-006 | greater and less exclude the bound | REQ-RULE-004", {
  values <- c(10, 20, 30, NA)
  qa_step("greater than 20 selects only 30", 1L, ro_selected("greater", 20, values))
  qa_step("less than 20 selects only 10", 1L, ro_selected("less", 20, values))
})

test_that("OQ-RULE-007 | greater_equal and less_equal include the bound | REQ-RULE-004", {
  values <- c(10, 20, 30, NA)
  qa_step("at least 20 selects 20 and 30", 2L, ro_selected("greater_equal", 20, values))
  qa_step("at most 20 selects 10 and 20", 2L, ro_selected("less_equal", 20, values))

  # The difference between the two pairs is one row at the boundary, which is
  # the row a range specification is usually written to include.
  qa_step(
    "the boundary row is the whole difference between them",
    1L,
    ro_selected("greater_equal", 20, values) - ro_selected("greater", 20, values)
  )
})

test_that("OQ-RULE-008 | a missing value is never selected by an ordering comparison | REQ-RULE-004", {
  # Against -1e6 the two numbers are greater and neither is less, so each count
  # below is that of the numbers alone.
  values <- c(10, 20, NA)
  expected <- c(greater = 2L, less = 0L, greater_equal = 2L, less_equal = 0L)
  for (operator in names(expected)) {
    qa_step(
      sprintf("%s does not select the missing value", operator),
      expected[[operator]], ro_selected(operator, -1e6, values)
    )
  }
})

test_that("OQ-RULE-009 | min and max together select one inclusive band | REQ-RULE-005", {
  # Two independent tests would put every row in scope, because every row
  # satisfies at least one of them. One band puts three rows in scope.
  rule <- DTARuleColCondition(
    id = "band", condition = list(V = list(min = 2, max = 4)),
    then = list(FLAG = list(equals = "yes"))
  )
  frame <- data.frame(
    V = c(1, 2, 3, 4, 5),
    FLAG = rep("no", 5),
    stringsAsFactors = FALSE
  )
  result <- rule_check_col_condition(rule, frame)
  qa_step(
    "the band selects the three rows between the bounds inclusive",
    3L, as.integer(sub("^.*: ([0-9]+) rows.*$", "\\1", result$message))
  )

  clean <- data.frame(
    V = c(1, 2, 3, 4, 5),
    FLAG = c("no", "yes", "yes", "yes", "no"),
    stringsAsFactors = FALSE
  )
  qa_step(
    "and rows outside the band are not required to satisfy the consequent",
    TRUE, rule_check_col_condition(rule, clean)$valid
  )
})

test_that("OQ-RULE-010 | range selects the inclusive band between its two values | REQ-RULE-006", {
  values <- c(1, 2, 3, 4, 5)
  qa_step("the band from 2 to 4 selects three rows", 3L, ro_selected("range", c(2, 4), values))
  qa_step("a band of one value selects that value", 1L, ro_selected("range", c(3, 3), values))
})

test_that("OQ-RULE-011 | pattern matches a regular expression and rejects missing and empty | REQ-RULE-007", {
  values <- c("ABC123", "abc123", "", NA)
  qa_step(
    "the pattern selects only the row that matches, case-sensitively",
    1L, ro_selected("pattern", "^[A-Z]{3}[0-9]{3}$", values)
  )

  # An empty string and a missing value both fail to match, whatever the
  # expression (REQ-RULE-007). A rule author writing "the code must look like
  # this" would otherwise have to remember that absent values quietly satisfy
  # it. Every column below holds an empty string AND a missing value, and each
  # expected count is the number of rows that hold some text and fit the
  # expression, counted by hand from the values.
  qa_step(
    "^$, which only an empty string fits, selects nothing: not the empty string, not the missing value",
    0L, ro_selected("pattern", "^$", c("x", "", NA, ""))
  )
  qa_step(
    ".*, which fits any text, selects the rows that hold text and neither the empty string nor the missing value",
    1L, ro_selected("pattern", ".*", c("x", "", NA))
  )
  qa_step(
    "an expression that allows no characters at all still selects only the text that fits it",
    1L, ro_selected("pattern", "^[A-Z]*$", c("", NA, "ABC", "abc"))
  )
  qa_step(
    "an optional group that fits an empty value selects only the value that fills it",
    1L, ro_selected("pattern", "^(AB1)?$", c("", NA, "AB1", "x"))
  )

  # Text of spaces only is not an empty string: `empty` is the operator that
  # counts blanks (REQ-RULE-008), and a pattern that asks for spaces gets them.
  qa_step(
    "text of spaces only is matched like any other text",
    2L, ro_selected("pattern", "^ +$", c(" ", "  ", ""))
  )

  # The THEN side: a row the IF selects must satisfy the pattern, and a value
  # that cannot match fails it. Three rows are all in scope; only "x" holds text.
  then_rule <- DTARuleColCondition(
    id = "then_pattern",
    condition = list(GRP = list(equals = "a")),
    then = list(V = list(pattern = ".*"))
  )
  then_frame <- data.frame(GRP = "a", V = c("x", "", NA), stringsAsFactors = FALSE)
  then_result <- rule_check_col_condition(then_rule, then_frame)
  qa_step(
    "a THEN pattern fails the empty string and the missing value and passes the text, so two of three rows violate",
    2L, as.integer(sub("^.*: ([0-9]+) rows.*$", "\\1", then_result$message))
  )
})

test_that("OQ-RULE-056 | pattern matches a number as its plain decimal text, whatever it is stored as | REQ-RULE-037", {
  # R writes the double 100000 as 1e+05 and 0.00001 as 1e-05. The requirement
  # says the number is matched as its plain decimal text, so the expected
  # counts below follow from how the numbers are written in decimal, not from
  # how R prints them.
  qa_step(
    "100000 held as a double is selected by a pattern for its six digits",
    1L, ro_selected("pattern", "^100000$", c(100000, 100001))
  )
  qa_step(
    "the same number held as an integer is selected too",
    1L, ro_selected("pattern", "^100000$", c(100000L, 100001L))
  )
  qa_step(
    "and so is the same number held as text",
    1L, ro_selected("pattern", "^100000$", c("100000", "100001"))
  )
  qa_step(
    "0.00001 is selected by a pattern for its decimal digits",
    1L, ro_selected("pattern", "^0[.]00001$", c(0.00001, 0.0001, 1))
  )
  qa_step(
    "a whole number of fifteen zeros and a one is written out in full",
    1L, ro_selected("pattern", "^1000000000000000$", c(1e15, 1e14))
  )
  qa_step(
    "a negative number keeps its sign",
    1L, ro_selected("pattern", "^-5$", c(-5, 5))
  )
  qa_step(
    "no number is written with an exponent, so a pattern that looks for one selects nothing",
    0L, ro_selected("pattern", "e[+-]", c(100000, 0.00001, 1e15))
  )
  qa_step(
    "a missing value of a numeric column, NA or NaN, matches nothing, and .* selects the one number",
    1L, ro_selected("pattern", ".*", c(1, NA, NaN))
  )
})

test_that("OQ-RULE-012 | empty selects absent values, and blanks in text columns | REQ-RULE-008", {
  qa_step(
    "in a text column, a missing value and a blank are both empty",
    2L, ro_selected("empty", TRUE, c("a", "", NA))
  )
  qa_step(
    "and empty = FALSE selects the rest",
    1L, ro_selected("empty", FALSE, c("a", "", NA))
  )

  # In a numeric column only a missing value is empty: there is no blank to
  # confuse it with.
  qa_step(
    "in a numeric column only the missing value is empty",
    1L, ro_selected("empty", TRUE, c(1, 2, NA))
  )
  qa_step(
    "in a factor column a blank level and a missing value are both empty",
    2L, ro_selected("empty", TRUE, factor(c("a", "", NA)))
  )
  qa_step(
    "written as a list of one value, as a JSON [true] is read, empty: true selects the same row",
    1L,
    ro_selected("empty", list(TRUE), c("x", ""))
  )
})

test_that("OQ-RULE-013 | a numeric bound is compared as a number, not as text | REQ-RULE-009", {
  # 1e6 and 1000000 are one value stored two ways. Compared as text they are
  # different, and the verdict would then depend on whether the reader narrowed
  # the column to integer -- a decision the whole-column and streaming engines
  # legitimately make differently. The same file would pass on one path and
  # fail on the other.
  holdings <- list(double = c(1e6, 999999), integer = c(1000000L, 999999L))
  # The bounds as text, which is where a comparison of texts differs from a
  # comparison of numbers: R writes the double 1e6 as "1e+06" and the integer
  # as "1000000".
  for (holding in names(holdings)) {
    for (bound in list(1000000, "1000000", "1e6")) {
      qa_step(
        sprintf("the %s bound %s selects the one equal row of the %s column", class(bound), format(bound), holding),
        1L, ro_selected("equals", bound, holdings[[holding]])
      )
    }
  }
})

test_that("OQ-RULE-014 | a text column keeps its leading zeros in a comparison | REQ-RULE-010", {
  # Subject identifiers are the reason this matters. Comparing "007" as a
  # number would make it equal to "7", and two distinct subjects would become
  # one.
  frame <- data.frame(
    V = c("007", "7", "07"),
    FLAG = rep("no", 3),
    stringsAsFactors = FALSE
  )
  result <- rule_check_col_condition(ro_rule("equals", "007"), frame)
  qa_step(
    "only the exact text matches",
    1L, as.integer(sub("^.*: ([0-9]+) rows.*$", "\\1", result$message))
  )
})

test_that("OQ-RULE-050 | an operator given the wrong number of values is rejected when the rule is built | REQ-RULE-033", {
  rejects <- function(operator, value) {
    err <- tryCatch(ro_rule(operator, value), error = function(e) e)
    inherits(err, "dta_condition_arity_error")
  }
  qa_check("equals with two values is rejected", rejects("equals", c("A", "B")))
  qa_check("not_equals with two values is rejected", rejects("not_equals", c("A", "B")))
  qa_check("greater with two values is rejected", rejects("greater", c(1, 2)))
  qa_check("pattern with two patterns is rejected", rejects("pattern", c("^A", "^B")))
  qa_check("min with a missing value is rejected", rejects("min", NA))
  qa_check("range with one value is rejected", rejects("range", 25))
  qa_check("range with three values is rejected", rejects("range", c(0, 100, 5)))
  qa_check("in with no values is rejected", rejects("in", character(0)))
  qa_check("empty with a non-logical value is rejected", rejects("empty", "yes"))
  # YAML reads an unquoted no as FALSE, which is no number.
  for (operator in c("greater", "less_equal", "range")) {
    value <- if (identical(operator, "range")) list(FALSE, 5) else FALSE
    cond <- tryCatch(ro_rule(operator, value), error = function(e) e)
    qa_check(
      paste("TRUE or FALSE as the operand of", operator, "is rejected"),
      inherits(cond, "dta_condition_bound_error")
    )
  }
  twice <- tryCatch(
    DTARuleColCondition(
      id = "seq", condition = list(list(A = list(greater = 0)), list(A = list(less = 5))),
      then = list(B = list(equals = "y"))
    ),
    error = function(e) e
  )
  qa_check("a column named by two entries of a sequence is rejected", inherits(twice, "dta_condition_duplicate_error"))
  qa_check(
    "a consequent with two values is rejected as a condition clause is",
    inherits(
      tryCatch(
        DTARuleColCondition(
          id = "then_two", condition = list(A = list(equals = "x")), then = list(B = list(equals = c("y", "z")))
        ),
        error = function(e) e
      ),
      "dta_condition_arity_error"
    )
  )
  qa_check(
    "and a condition of a grouped rule with two values",
    inherits(
      tryCatch(
        DTARuleGroupCondition(
          id = "group_two", group_by = "S", conditions = list(two = list(B = list(equals = c("y", "z")))),
          constraints = list(list(type = "mutually_exclusive", left = "two", right = "two"))
        ),
        error = function(e) e
      ),
      "dta_condition_arity_error"
    )
  )

  qa_step("in with two values is accepted and selects both", 2L, ro_selected("in", c("A", "B"), c("A", "B", "C")))
  qa_step("range with two values is accepted", 3L, ro_selected("range", c(2, 4), c(1, 2, 3, 4, 5)))
})

test_that("OQ-RULE-051 | an empty YAML entry in an in or not_in list matches a missing value | REQ-RULE-033", {
  # `~` in a YAML list is an empty member. It stands for "missing": `in: [A, ~]`
  # selects the rows that are A or missing, never the text "NULL".
  members <- yaml::yaml.load("v: [A, ~]")$v
  text <- c("A", NA, "B", "NULL")
  qa_step("in selects the A row and the missing row of a text column", 2L, ro_selected("in", members, text))
  qa_step("not_in selects the B row and the text NULL row", 2L, ro_selected("not_in", members, text))

  numbers <- yaml::yaml.load("v: [1, ~]")$v
  qa_step("in selects the 1 row and the missing row of a number column", 2L, ro_selected("in", numbers, c(1, NA, 2)))
  qa_step("not_in selects only the 2 row of a number column", 1L, ro_selected("not_in", numbers, c(1, NA, 2)))
})

# ---- a column of R logical values -----------------------------------------------------
#
# REQ-RULE-034 and REQ-RULE-035. A logical column holds TRUE, FALSE and missing,
# and a rule operand written as text (equals: T) has to be read as the logical it
# spells. Rows 1 and 4 below hold TRUE, rows 2 and 5 FALSE, rows 3 and 6 are
# missing, so every operand selects a number of rows that is counted by hand.

ro_flags <- c(TRUE, FALSE, NA, TRUE, FALSE, NA)

# How many rows a conditional rule's message says failed its THEN clause.
ro_rows <- function(message) as.integer(sub("^.*: ([0-9]+) rows.*$", "\\1", message))

test_that("OQ-RULE-052 | equals, not_equals, in and not_in read T, true, True and a YAML true as the logical they spell, and a non-spelling matches nothing | REQ-RULE-034", {
  for (spelling in list("T", "TRUE", "true", "True", TRUE)) {
    qa_step(
      sprintf("equals %s selects the two TRUE rows", format(spelling)),
      2L, ro_selected("equals", spelling, ro_flags)
    )
  }
  for (spelling in list("F", "FALSE", "false", "False", FALSE)) {
    qa_step(
      sprintf("equals %s selects the two FALSE rows", format(spelling)),
      2L, ro_selected("equals", spelling, ro_flags)
    )
  }
  qa_step("the alias equal reads T the same way", 2L, ro_selected("equal", "T", ro_flags))

  qa_step("not_equals T selects the FALSE rows, and not the missing ones", 2L, ro_selected("not_equals", "T", ro_flags))
  qa_step("the alias not_equal reads F the same way", 2L, ro_selected("not_equal", "F", ro_flags))
  qa_step("not_equals true (a YAML true) selects the FALSE rows", 2L, ro_selected("not_equals", TRUE, ro_flags))

  qa_step("in [T, F] selects all four rows that hold a value", 4L, ro_selected("in", c("T", "F"), ro_flags))
  qa_step("in [T, False] written as a YAML list selects all four", 4L, ro_selected("in", list("T", "False"), ro_flags))
  qa_step("in [true, F], a YAML logical beside a text", 4L, ro_selected("in", list(TRUE, "F"), ro_flags))
  qa_step("in [T] selects the two TRUE rows", 2L, ro_selected("in", "T", ro_flags))

  # As for every other column, not_in selects the missing values (REQ-RULE-003).
  qa_step("not_in [T] selects the FALSE rows and the missing ones", 4L, ro_selected("not_in", "T", ro_flags))
  qa_step("not_in [T, F] selects the two missing rows only", 2L, ro_selected("not_in", c("T", "F"), ro_flags))

  # An operand that is no spelling of a logical value.
  for (operand in c("yes", "1", " T", "T ", "tRuE", "maybe")) {
    qa_step(sprintf("equals '%s' selects no row and raises nothing", operand), 0L, ro_selected("equals", operand, ro_flags))
    qa_step(sprintf("in ['%s'] selects no row", operand), 0L, ro_selected("in", operand, ro_flags))
    qa_step(
      sprintf("not_equals '%s' selects every row that holds a value", operand),
      4L, ro_selected("not_equals", operand, ro_flags)
    )
  }
  qa_step(
    "a set of a spelling and a non-spelling selects the rows of the spelling",
    2L, ro_selected("in", list("T", "yes"), ro_flags)
  )
})

test_that("OQ-RULE-053 | an ordering operator on a logical column reads TRUE as 1 and FALSE as 0 | REQ-RULE-004 REQ-RULE-034", {
  # LIM-032: the ordering operators are numeric, and a logical value is a
  # number in R, so greater: 0 means "is TRUE". Pinned as it is; the linter
  # does not report it either (OQ-SPEC-062).
  qa_step("greater 0 selects the two TRUE rows", 2L, ro_selected("greater", 0, ro_flags))
  qa_step("less_equal 0 selects the two FALSE rows", 2L, ro_selected("less_equal", 0, ro_flags))
  qa_step("greater_equal 1 selects the two TRUE rows", 2L, ro_selected("greater_equal", 1, ro_flags))
})

test_that("OQ-RULE-054 | the values a column holds decide how an operand is read, not the type its specification declares | REQ-RULE-035", {
  # The same operand against the same spellings, held as text and held as logical.
  qa_step(
    "a text column of T, TRUE, F, true and a missing value: equals T selects the text T only",
    1L, ro_selected("equals", "T", c("T", "TRUE", "F", "true", NA))
  )
  qa_step(
    "the same spellings typed as logical values: equals T selects the three TRUE rows",
    3L, ro_selected("equals", "T", c(TRUE, TRUE, FALSE, TRUE, NA))
  )

  # A rule that selects the TRUE rows and requires their ID to be a.
  rule <- DTARuleColCondition(
    id = "flagged",
    condition = list(FLAG = list(equals = "T")),
    then = list(ID = list(`in` = list("a")))
  )
  specs <- DTAColumnSpecCollection(
    columns = list(
      ID = DTAColumnSpec(id = "ID", type = "R character", nullable = FALSE),
      FLAG = DTAColumnSpec(id = "FLAG", type = "R logical", nullable = TRUE)
    ),
    rules = list(rule)
  )

  # validate_table() types nothing. The column is text there whatever it
  # declares (and its text is a type finding of its own), so only the text T
  # meets the condition, and its row is the one allowed to be a.
  raw <- data.frame(
    ID = c("a", "b", "c", "d", "e"), FLAG = c("T", "TRUE", "F", "true", NA),
    stringsAsFactors = FALSE
  )
  untyped <- validate_table(specs, raw, verbose = FALSE)
  qa_step(
    "validated as the text it is, the rule holds",
    TRUE, isTRUE(untyped$rules_valid)
  )

  # A file is typed first: TRUE, TRUE, FALSE, TRUE, missing. Rows a, b and d meet
  # the condition, b and d are not a, so the rule reports two rows.
  path <- file.path(qa_tempdir(), "flags.csv")
  writeLines(c("ID,FLAG", "a,T", "b,TRUE", "c,F", "d,true", "e,"), path)
  ds <- DTADataSetTabular(id = "flags", specs = specs, files = list(DTAFileCSV(filename = "flags.csv")))
  ds <- check(load_file(ds, file = path, handler_index = 1, stream = "never"), persist = FALSE, quiet = TRUE)
  msgs <- as.data.frame(messages(ds))
  qa_step("read from a file and typed by its declaration, the rule is violated once", 1L, as.integer(validation_status(ds)$n_rule_errors))
  qa_step(
    "and reports the two rows b and d",
    2L,
    ro_rows(msgs$message[msgs$source == "rule"])
  )
})

# IF A <clause> THEN B is "y".
ro_if_a <- function(clause) {
  DTARuleColCondition(id = "r", condition = list(A = clause), then = list(B = list(equals = "y")))
}

ro_class_of <- function(expr) {
  tryCatch(
    {
      expr
      "evaluated"
    },
    error = function(e) if (inherits(e, "dta_rule_not_applicable")) "not evaluated" else class(e)[[1L]]
  )
}

test_that("OQ-RULE-064 | a bound that cannot be compared is not evaluated, and a date bound uses the column's zone | REQ-RULE-041", {
  day <- data.frame(A = as.Date("2025-03-01"), B = "n", stringsAsFactors = FALSE)
  qa_step(
    "a day-month-year bound on a date column is refused",
    "not evaluated", ro_class_of(rule_check_col_condition(ro_if_a(list(greater = "01/02/2025")), day))
  )
  qa_step(
    "a word as the bound of a number column is refused",
    "not evaluated",
    ro_class_of(rule_check_col_condition(ro_if_a(list(greater = "soon")), data.frame(A = 5, B = "n")))
  )
  # 23:30 on 31 December UTC is before 1 January in UTC, the column's zone, so
  # the row is in scope and its "n" violates the rule wherever the run happens.
  stamp <- data.frame(A = as.POSIXct("2024-12-31 23:30:00", tz = "UTC"), B = "n", stringsAsFactors = FALSE)
  qa_check(
    "the date bound is read in UTC",
    isFALSE(rule_check_col_condition(ro_if_a(list(less = "2025-01-01")), stamp)$valid)
  )
})

test_that("OQ-RULE-067 | equals and in read their value as a date, and a skipped local time is refused | REQ-RULE-041", {
  day <- data.frame(A = as.Date("2025-02-01"), B = "y", stringsAsFactors = FALSE)
  qa_step(
    "a day-month-year value of equals on a date column is refused",
    "not evaluated", ro_class_of(rule_check_col_condition(ro_if_a(list(equals = "01/02/2025")), day))
  )
  qa_step(
    "one day-month-year member of an in list is refused",
    "not evaluated",
    ro_class_of(rule_check_col_condition(ro_if_a(list(`in` = list("2025-02-01", "01/02/2025"))), day))
  )
  # The row is noon UTC, so equals with noon puts it in scope, and its "n"
  # violates THEN B = "y" whatever the time zone of the run.
  noon <- data.frame(A = as.POSIXct("2025-01-31 12:00:00", tz = "UTC"), B = "n", stringsAsFactors = FALSE)
  qa_check(
    "a time in equals is read in the column's zone",
    withr::with_timezone(
      "Europe/Berlin",
      isFALSE(rule_check_col_condition(ro_if_a(list(equals = "2025-01-31 12:00")), noon)$valid)
    )
  )
  # German clocks jump from two to three o'clock on 30 March 2025.
  spring <- data.frame(A = as.POSIXct("2025-03-30 04:00:00", tz = "Europe/Berlin"), B = "n", stringsAsFactors = FALSE)
  qa_step(
    "a time the clocks skip is refused",
    "not evaluated", ro_class_of(rule_check_col_condition(ro_if_a(list(less = "2025-03-30 02:30")), spring))
  )
})

test_that("OQ-RULE-065 | a number meets a text column as its plain decimal text | REQ-RULE-042", {
  # R writes the double 100000 as 1e+05; the cell holds 100000.
  frame <- data.frame(A = "100000", B = "n", stringsAsFactors = FALSE)
  qa_check(
    "equals selects the row, so the THEN is violated",
    isFALSE(rule_check_col_condition(ro_if_a(list(equals = 100000)), frame)$valid)
  )
  qa_check(
    "in selects it too",
    isFALSE(rule_check_col_condition(ro_if_a(list(`in` = c(100000, 200000))), frame)$valid)
  )
  qa_check(
    "not_in leaves it out of scope",
    isTRUE(rule_check_col_condition(ro_if_a(list(not_in = 100000)), frame)$valid)
  )
})

test_that("OQ-RULE-068 | a rule pattern cannot set a matching limit of its own | REQ-RULE-007", {
  # PCRE takes the last limit a pattern names, so this one would replace ours.
  build <- function(pattern) {
    tryCatch(
      DTARuleColCondition(
        id = "r", condition = list(A = list(pattern = pattern)), then = list(B = list(equals = "y"))
      ),
      error = function(e) e
    )
  }
  qa_check(
    "it is refused as an invalid pattern",
    inherits(build("(*LIMIT_MATCH=99999999)^[A-Z]+$"), "dta_spec_invalid_pattern")
  )
  qa_check(
    "the same pattern without the limit is accepted",
    !inherits(build("^[A-Z]+$"), "error")
  )
})

test_that("OQ-RULE-069 | a SAS date column that declares no format is compared as text, and a value that is not ISO is warned about | REQ-RULE-044", {
  path <- tempfile(fileext = ".yaml")
  csv <- tempfile(fileext = ".csv")
  on.exit(unlink(c(path, csv)), add = TRUE)
  # The specification "if X equals <value> then B equals n", as loaded from YAML,
  # and whether loading it warned about the value.
  load_rule <- function(type, value) {
    writeLines(c(
      "columns:",
      "  - id: X",
      paste0("    type: ", type),
      "  - id: B",
      "    type: SAS Char",
      "rules:",
      "  - id: r",
      "    type: col_condition",
      "    condition:",
      paste0("      X: {equals: '", value, "'}"),
      "    then:",
      "      B: {equals: 'n'}"
    ), path)
    warned <- FALSE
    specs <- withCallingHandlers(
      import_specs_from_yaml(path),
      dta_lint_warning = function(w) {
        warned <<- grepl("rule_condition_value_unfit", conditionMessage(w), fixed = TRUE)
        invokeRestart("muffleWarning")
      }
    )
    list(specs = specs, warned = warned)
  }
  # B is "y", so the rule fails exactly when its condition selects the row.
  selects <- function(loaded, cell) {
    writeLines(c("X,B", paste0(cell, ",y")), csv)
    !validate_file_stream(loaded$specs, csv, verbose = FALSE)$rules_valid
  }

  day_first <- load_rule("SAS Date", "31.01.2025")
  qa_check("a day-first value loads, with the warning", day_first$warned)
  qa_check("it selects a cell written day first", selects(day_first, "31.01.2025"))
  qa_check("and not the same day written as ISO", !selects(day_first, "2025-01-31"))
  iso <- load_rule("SAS Date", "2025-01-31")
  qa_check("an ISO value loads without it", !iso$warned)
  qa_check("and selects the ISO cell", selects(iso, "2025-01-31"))

  qa_check(
    "on a date-time column a day-first value is warned about too",
    load_rule("SAS DateTime", "31.01.2025 10:00")$warned
  )
  day <- load_rule("SAS DateTime", "2025-01-31")
  qa_check("there a date alone does not select the cell at midnight", !selects(day, "2025-01-31 00:00:00"))
  spaced <- load_rule("SAS DateTime", "2025-01-31 10:00:00")
  qa_check("a value with a space selects the cell with a space", selects(spaced, "2025-01-31 10:00:00"))
  qa_check("and not the cell with a T", !selects(spaced, "2025-01-31T10:00:00"))
})

test_that("OQ-RULE-070 | a pattern that cannot be matched against a value leaves its rule not evaluated | REQ-RULE-007", {
  rule <- DTARuleColCondition(
    id = "r", condition = list(A = list(pattern = "^([A-Z]+ ?)+$")), then = list(B = list(equals = "y"))
  )
  # B breaks the THEN, so a value read as not matching would leave its row out of
  # scope and the rule would pass.
  run <- function(value) {
    frame <- data.frame(A = value, B = "n", stringsAsFactors = FALSE)
    ro_class_of(suppressWarnings(rule_check_col_condition(rule, frame)))
  }
  qa_step(
    "a value that reaches the match limit", "not evaluated", run(paste0(strrep("A", 40), "!"))
  )
  broken <- "A\xffB"
  Encoding(broken) <- "UTF-8"
  qa_step("a value that is not valid UTF-8", "not evaluated", run(broken))
  qa_step("control: a value that plainly does not match is evaluated", "evaluated", run("abc"))
})

test_that("OQ-RULE-071 | a date bound on a date-time column, and a date-time bound on a date column, are not compared in seconds | REQ-RULE-041", {
  # In Berlin, 1 January 2025 begins at midnight local time. The three rows are
  # before it, exactly on it and ten hours after it.
  times <- data.frame(
    A = as.POSIXct(c("2024-12-31 23:00", "2025-01-01 00:00", "2025-01-01 10:00"), tz = "Europe/Berlin"),
    B = "n", stringsAsFactors = FALSE
  )
  day <- as.Date("2025-01-01")
  selected <- function(clause, frame) {
    result <- rule_check_col_condition(ro_if_a(clause), frame)
    if (isTRUE(result$valid)) 0L else as.integer(sub("^.*: ([0-9]+) rows.*$", "\\1", result$message))
  }
  qa_step("greater than the day selects the last row only", 1L, selected(list(greater = day), times))
  qa_step("equals the day selects the row at midnight", 1L, selected(list(equals = day), times))
  qa_step("less than the day selects the first row only", 1L, selected(list(less = day), times))

  days <- data.frame(
    A = as.Date(c("2024-12-31", "2025-01-01", "2025-01-02")),
    B = "n", stringsAsFactors = FALSE
  )
  midnight <- as.POSIXct("2025-01-01", tz = "UTC")
  qa_step("less than a midnight selects the day before it", 1L, selected(list(less = midnight), days))
  qa_step("not_equals a midnight selects the two other days", 2L, selected(list(not_equals = midnight), days))
  qa_step(
    "ten o'clock is no date, so the rule is not evaluated",
    "not evaluated",
    ro_class_of(rule_check_col_condition(ro_if_a(list(less = midnight + 36000)), days))
  )
})

test_that("OQ-RULE-072 | a column or an operator given twice in a clause is refused | REQ-RULE-033", {
  build <- function(then) {
    tryCatch(
      {
        DTARuleColCondition(id = "r", condition = list(K = list(equals = "1")), then = then)
        "built"
      },
      dta_condition_duplicate_error = function(e) "refused"
    )
  }
  qa_step(
    "a column named twice",
    "refused", build(list(A = list(greater = 0), A = list(less = 5)))
  )
  qa_step("min given twice", "refused", build(list(A = list(min = 0, min = 5))))
  qa_step("an operator given twice", "refused", build(list(A = list(greater = 0, greater = 5))))
  qa_step("control: min and max together", "built", build(list(A = list(min = 0, max = 5))))
})

test_that("OQ-RULE-073 | a 64-bit integer is compared with a number exactly, in rules, codelists and bounds | REQ-RULE-045", {
  one <- bit64::as.integer64(1)
  # A maximum of 1 as a 64-bit integer: 0.5 and 1 are within it, 1.5 is not.
  frame <- data.frame(A = c(0.5, 1, 1.5), stringsAsFactors = FALSE)
  rule <- DTARuleColRange(id = "r", columns = "A", min = 0, max = one)
  qa_step("a range up to 1 fails one row", FALSE, rule_check_range(rule, frame)$valid)
  qa_step("and it is the row holding 1.5", c(FALSE, FALSE, TRUE), dta_range_violated(rule, frame))

  # 2^53 + 1 is no double. As one it would round to 2^53, which the data holds.
  big <- DTARuleColCondition(
    id = "c",
    condition = list(A = list(`in` = list(bit64::as.integer64("9007199254740993")))),
    then = list(B = list(equals = "y"))
  )
  qa_check(
    "the 64-bit 2^53 is not in a list holding 2^53 + 1",
    isTRUE(rule_check_col_condition(big, data.frame(A = bit64::as.integer64("9007199254740992"), B = "n"))$valid)
  )
  # A double 2^53 may be 2^53 + 1 rounded on reading: no pass and no failure.
  cond <- tryCatch(rule_check_col_condition(big, data.frame(A = 2^53, B = "n")), error = function(e) e)
  qa_check("against a double of 2^53 the rule is not evaluated", inherits(cond, "dta_rule_not_applicable"))

  # A list of doubles against 64-bit data: 3000000000 is in it, 1 is not.
  listed <- DTARuleColCondition(
    id = "l",
    condition = list(A = list(not_in = list(3e9, 5))),
    then = list(B = list(equals = "y"))
  )
  data <- data.frame(A = bit64::as.integer64(c("3000000000", "1")), B = "n")
  qa_step("only the row holding 1 is outside the list", c(FALSE, TRUE), dta_condition_mask("A", "not_in", list(3e9, 5), data$A))
  qa_step("and the rule fails on it", FALSE, rule_check_col_condition(listed, data)$valid)

  # A permitted value past 2^53 is another number as a double, and no file.
  exact <- DTAColumnSpecCollection(columns = list(
    ID = DTAColumnSpec(id = "ID", type = "SAS Num", values = bit64::as.integer64("9007199254740993"))
  ))
  errors <- function(x) validate_table_detailed(exact, data.frame(ID = x), verbose = FALSE)$n_columnspec_errors
  qa_step(
    "2^53 + 1 is permitted and 2^53 is not",
    c(listed = 0L, neighbour = 1L),
    c(listed = errors(bit64::as.integer64("9007199254740993")), neighbour = errors(2^53))
  )
  for (write in list(write_columns_to_yaml, write_columns_to_json)) {
    cond <- tryCatch(write(exact, tempfile()), error = function(e) e)
    qa_check("a writer refuses it", inherits(cond, "dta_spec_number_not_writable"))
  }

  # Quoted, such a number cannot be compared with a value read from a file, so a
  # numeric column refuses it, among its permitted values and in a rule.
  cond <- tryCatch(DTAColumnSpec(id = "ID", type = "SAS Num", values = "9007199254740993"), error = function(e) e)
  qa_check("the quoted 2^53 + 1 is refused as a permitted value", inherits(cond, "dta_spec_number_inexact"))
  for (op in c("not_in", "not_equals", "less")) {
    cond <- tryCatch(
      DTAColumnSpecCollection(
        columns = list(ID = DTAColumnSpec(id = "ID", type = "SAS Num")),
        rules = list(DTARuleColCondition(
          id = "q", condition = list(ID = list(empty = FALSE)),
          then = list(ID = stats::setNames(list("9007199254740993"), op))
        ))
      ),
      error = function(e) e
    )
    qa_check(
      paste("a specification with the quoted 2^53 + 1 as operand of", op, "does not load"),
      inherits(cond, "error") && grepl("rule_condition_value_unfit", conditionMessage(cond), fixed = TRUE)
    )
  }

  # Only the digits written count: 2^53 + 1 spelt with an exponent or in
  # hexadecimal is read as another number, also against exact 64-bit data.
  cell <- bit64::as.integer64("9007199254740993")
  qa_step("written in plain digits it equals the 64-bit cell", TRUE, dta_condition_mask("A", "equals", "9007199254740993", cell))
  for (written in c("9.007199254740993e15", "0x20000000000001")) {
    cond <- tryCatch(dta_condition_mask("A", "not_equals", written, cell), error = function(e) e)
    qa_check(paste("not_equals", written, "is not evaluated"), inherits(cond, "dta_rule_not_applicable"))
  }
  # Past 2^63 a number of more than 17 digits is refused; 17 are a double.
  for (written in c("9007199254740992.5", "12345678901234567890")) {
    cond <- tryCatch(DTAColumnSpec(id = "ID", type = "SAS Num", values = written), error = function(e) e)
    qa_check(paste(written, "is refused"), inherits(cond, "dta_spec_number_inexact"))
  }
  for (written in c("12345678901234567000", "1.0e+30")) {
    cond <- tryCatch(DTAColumnSpec(id = "ID", type = "SAS Num", values = written), error = function(e) e)
    qa_check(paste(written, "loads"), !inherits(cond, "error"))
  }

  # A JSON integer past 2^53 is read as written.
  json <- file.path(qa_tempdir(), "specs.json")
  column <- function(type, extra = "") {
    writeLines(paste0('{"columns": [{"id": "V", "type": "', type, '"', extra, "}]}"), json)
    tryCatch(import_specs_from_json(json), error = function(e) e)
  }
  qa_check(
    "the JSON 2^53 + 1 is refused on a numeric column",
    inherits(column("SAS Num", ', "values": [9007199254740993]'), "dta_spec_number_inexact")
  )
  qa_step(
    "and kept digit for digit on a text column",
    "12345678901234567",
    column("SAS Char", ', "values": [12345678901234567]')@columns$V@values
  )
  ranged <- function(max) {
    writeLines(paste0(
      '{"columns": [{"id": "V", "type": "SAS Num"}], "rules": [{"id": "r", "type": "col_range", "columns": ["V"], "min": 5, "max": ',
      max, "}]}"
    ), json)
    tryCatch(import_specs_from_json(json), error = function(e) e)
  }
  qa_step("a JSON bound of 1e16 written as an integer is that number", 1e16, ranged("10000000000000000")@rules[[1]]@max)
  qa_check("and one of 2^53 + 1 is refused", inherits(ranged("9007199254740993"), "dta_spec_number_inexact"))
  # Past 2^63 the parser rounds: doubles are 2048 apart near 1.2e19, so these
  # are not held, and 2^64 is.
  qa_check(
    "a JSON bound it would round is refused",
    inherits(ranged("12345678901234569001"), "dta_spec_number_inexact")
  )
  qa_check(
    "so is a listed number of a text column",
    inherits(column("SAS Char", ', "values": [12345678901234567890]'), "dta_spec_number_inexact")
  )
  qa_check(
    "and 9007199254740995.0, which lies between two doubles",
    inherits(ranged("9007199254740995.0"), "dta_spec_number_inexact")
  )
  qa_step("a JSON bound of 2^64 is that number", 2^64, ranged("18446744073709551616")@rules[[1]]@max)
  qa_step(
    "and 2^60 written with 17 digits, as the writer may, is 2^60",
    2^60,
    ranged("1.152921504606847e+18")@rules[[1]]@max
  )
  # The smallest double above 0 is 2^-1074, about 4.94e-324.
  qa_check("a JSON bound that would be read as 0 is refused", inherits(ranged("1e-400"), "dta_spec_number_inexact"))
  # 1234567 + 2^-20 is a double, and its 15 digits are those of another.
  mixed <- column("SAS Num", ', "values": [1234567.00000095367431640625, 9007199254740994]')
  qa_check(
    "a fraction listed beside an integer past 2^53 keeps its digits",
    identical(mixed@columns$V@values, c(1234567 + 2^-20, 2^53 + 2))
  )
  # No double holds 2^53 + 1: beside it the fraction would be cut, so refused.
  writeLines('{"columns": [{"id": "V", "values": [1234567.00000095367431640625, 9007199254740993]}]}', json)
  qa_check(
    "a fraction beside an integer no double holds is refused",
    inherits(tryCatch(import_specs_from_json(json), error = function(e) e), "dta_spec_number_inexact")
  )
  # A missing cell of 64 bits is taken as a missing number is.
  missing <- function(members) dta_condition_mask("A", "in", members, bit64::NA_integer64_)
  qa_step(
    "an NA among numbers selects a missing 64-bit integer, beside text it does not",
    c(TRUE, FALSE),
    c(missing(list(5, NA)), missing(list("a", NA)))
  )

  # 2^60 and the next double up, 256 above it, written as a data file holds them.
  listed <- column("SAS Num", ', "values": [1152921504606846976]')
  path <- file.path(qa_tempdir(), "big.csv")
  found <- function(cell) {
    writeLines(c("V", cell), path)
    ds <- DTADataSetTabular(id = "big", specs = listed, files = list(DTAFileCSV(filename = "big.csv")))
    ds <- check(load_file(ds, file = path, handler_index = 1), persist = FALSE, quiet = TRUE)
    as.integer(validation_status(ds)$n_columnspec_errors)
  }
  qa_step(
    "a cell past 2^53 passes where it is listed, and the next double does not",
    c(0L, 1L),
    c(found("1152921504606846976"), found("1152921504606847232"))
  )

  # 64-bit data against a fractional bound and a codelist of doubles.
  specs <- DTAColumnSpecCollection(columns = list(
    LOW = DTAColumnSpec(id = "LOW", type = "SAS Num", nullable = FALSE),
    CODE = DTAColumnSpec(id = "CODE", type = "SAS Num", nullable = FALSE, values = c(100000, 2))
  ), rules = list(DTARuleColRange(id = "r", columns = "LOW", min = 0.5, max = 10)))
  data <- data.frame(LOW = bit64::as.integer64(c(0, 1)), CODE = bit64::as.integer64(c(100000, 2)))
  found <- validate_table_detailed(specs, data, verbose = FALSE)
  qa_step(
    "0 is below a minimum of 0.5, and 100000 is in the list",
    c(columnspec = 0L, rule = 1L),
    c(columnspec = found$n_columnspec_errors, rule = found$n_rule_errors)
  )
})

test_that("OQ-RULE-074 | a nested sequence in a rule is read as the flat list of its entries | REQ-RULE-045", {
  # Each expectation is what the flat list selects: [1, "UNK", 2], [A, B, C].
  nested <- list(list(1, "UNK"), 2)
  qa_step(
    "on numbers, not_in [[1, UNK], 2] excludes 1 and 2, and in selects them",
    c(not_in = 1L, `in` = 2L),
    c(not_in = ro_selected("not_in", nested, c(1, 2, 5)), `in` = ro_selected("in", nested, c(1, 2, 5)))
  )
  codes <- list(c("A", "B"), "C")
  letters4 <- c("A", "B", "C", "D")
  qa_step(
    "on text, not_in [[A, B], C] excludes all three, and in selects them",
    c(not_in = 1L, `in` = 3L),
    c(not_in = ro_selected("not_in", codes, letters4), `in` = ro_selected("in", codes, letters4))
  )
  qa_step(
    "a missing entry of a nested list matches a missing value, not the text NULL",
    2L,
    ro_selected("in", list(list("A", NULL), "C"), c("A", NA, "NULL"))
  )

  path <- file.path(qa_tempdir(), "alias.yaml")
  writeLines(c(
    "columns:", "  - {id: A, type: SAS Char}", "rules:",
    "  - id: first", "    type: col_condition", "    condition: {A: {empty: false}}",
    "    then: {A: {in: &codes [A, B]}}",
    "  - id: second", "    type: col_condition", "    condition: {A: {empty: false}}",
    "    then: {A: {not_in: [*codes, C]}}"
  ), path)
  specs <- import_specs_from_yaml(path)
  qa_step(
    "through a YAML alias, not_in [*codes, C] fails the rows holding A, B and C",
    3L,
    ro_rows(rule_check_col_condition(specs@rules[[2]], data.frame(A = letters4))$message)
  )

  # Counted as the flat list: two values, where one is taken.
  two <- tryCatch(ro_rule("equals", list("A", NULL)), error = function(e) e)
  qa_check("equals [A, ~] is refused", inherits(two, "dta_condition_arity_error"))

  qa_step(
    "a list of one, as JSON holds [UNK]: not_equals excludes no number",
    3L,
    ro_selected("not_equals", list("UNK"), c(1, 2, 5))
  )
  qa_step(
    "factors in a list are compared by their labels, not their level codes",
    2L,
    ro_selected("in", list(factor(c("A", "B"))), c("A", "B", "1", "2"))
  )
  # 20089 is the day count stored behind 2025-01-01.
  qa_step(
    "a date in a list is compared as its text, not its day count",
    1L,
    ro_selected("in", list(as.Date("2025-01-01")), c("2025-01-01", "20089"))
  )

  dated <- specs@rules[[2]]
  dated@then <- list(A = list(`in` = as.Date("2025-01-01")))
  specs@rules[[2]] <- dated
  out <- file.path(qa_tempdir(), "dated.yaml")
  write_columns_to_yaml(specs, out)
  cells <- data.frame(A = c("2025-01-01", "2025-01-01", "20089"))
  qa_step(
    "a date operand is written to YAML as its text: read back, one row fails",
    1L,
    ro_rows(rule_check_col_condition(import_specs_from_yaml(out)@rules[[2]], cells)$message)
  )

  numbers <- file.path(qa_tempdir(), "numbers.yaml")
  writeLines(c(
    "columns:", "  - {id: A, type: SAS Num}", "rules:",
    "  - id: counted", "    type: col_condition", "    condition: {A: {empty: false}}",
    "    then: {A: {not_in: [1]}}"
  ), numbers)
  counted <- import_specs_from_yaml(numbers)
  rule <- counted@rules[[1]]
  rule@then <- list(A = list(not_in = list(as.Date("2025-01-01"))))
  counted@rules[[1]] <- rule
  write_columns_to_yaml(counted, numbers)
  # 20089 is that date's day count.
  qa_step(
    "under a number column a date operand is written as its day count: that row fails",
    1L,
    ro_rows(rule_check_col_condition(import_specs_from_yaml(numbers)@rules[[1]], data.frame(A = c(20089, 20090)))$message)
  )
})

test_that("OQ-RULE-075 | a date-time bound written to a file is one instant in every time zone, and a date-time value of equals, not_equals, in or not_in a clock time | REQ-RULE-041 REQ-RULE-045", {
  zones <- c("UTC", "Europe/Berlin", "America/New_York")
  # 2025-01-01 09:00:00 UTC is 20089 days and 9 hours after 1970-01-01.
  instant <- 20089 * 86400 + 9 * 3600
  session <- Sys.getenv("TZ", unset = NA)
  on.exit(if (is.na(session)) Sys.unsetenv("TZ") else Sys.setenv(TZ = session))
  path <- file.path(qa_tempdir(), "operand.txt")
  failing <- function(test, file, cells, streamed = FALSE) {
    specs <- suppressWarnings(DTAColumnSpecCollection(
      columns = list(A = DTAColumnSpec(id = "A", type = "SAS DateTime"), B = DTAColumnSpec(id = "B", type = "SAS Char")),
      rules = list(DTARuleFactory("t", "col_condition", condition = list(B = list(equals = "y")), then = list(A = test)))
    ))
    if (file == "yaml") write_columns_to_yaml(specs, path) else write_columns_to_json(specs, path)
    back <- suppressWarnings(if (file == "yaml") import_specs_from_yaml(path) else import_specs_from_json(path))
    frame <- data.frame(A = cells, B = "y")
    if (streamed) {
      parquet <- file.path(qa_tempdir(), "operand.parquet")
      arrow::write_parquet(frame, parquet)
      return(ro_rows(validate_file_stream(back, parquet, verbose = FALSE)$rule_errors[[1]]$message))
    }
    ro_rows(rule_check_col_condition(back@rules[[1]], frame)$message)
  }
  # An hour before the operand, the operand, an hour after it.
  around <- instant + c(-3600, 0, 3600)
  for (session_zone in zones) {
    Sys.setenv(TZ = session_zone)
    for (zone in zones) {
      at <- .POSIXct(instant, tz = zone)
      for (file in c("yaml", "json")) {
        # greater_equal fails the first cell, less the last two, range both ends.
        for (data_zone in zones) {
          qa_step(
            sprintf("%s, session in %s, bound in %s, data in %s", file, session_zone, zone, data_zone),
            c(greater_equal = 1L, less = 2L, range = 2L),
            vapply(
              list(greater_equal = list(greater_equal = at), less = list(less = at), range = list(range = c(at, at + 1800))),
              failing, integer(1),
              file = file, cells = .POSIXct(around, tz = data_zone)
            )
          )
        }
        # LIM-127: equals fails two cells and not_in one, in the operand's zone.
        qa_step(
          sprintf("%s, session in %s, value and data in %s", file, session_zone, zone),
          c(equals = 2L, not_in = 1L),
          vapply(
            list(equals = list(equals = at), not_in = list(not_in = at)),
            failing, integer(1),
            file = file, cells = .POSIXct(around, tz = zone)
          )
        )
      }
    }
  }

  berlin <- .POSIXct(instant, tz = "Europe/Berlin")
  qa_step(
    "a streamed Parquet file gives the same answer across time zones", 1L,
    failing(list(greater_equal = berlin), "yaml", .POSIXct(around, tz = "America/New_York"), streamed = TRUE)
  )
  # Berlin clocks show 02:30 twice on 26 October 2025: at 00:30 and at 01:30 UTC.
  second <- as.numeric(as.POSIXct("2025-10-26 01:30:00", tz = "UTC"))
  twice <- .POSIXct(second + c(-3600, 0), tz = "Europe/Berlin")
  cells <- c(twice[1] - 1, twice)
  qa_step("the first 02:30 as the bound fails only the second before it", 1L, failing(list(min = twice[1]), "yaml", cells))
  qa_step("the second 02:30 as the bound fails the first 02:30 too", 2L, failing(list(min = twice[2]), "yaml", cells))
  # Exact binary fractions, so that no expectation rests on rounding.
  qa_step(
    "a bound of a quarter of a second fails the cell an eighth before it", 1L,
    failing(list(min = berlin + 0.25), "json", .POSIXct(instant + c(0.125, 0.25, 0.375), tz = "UTC"))
  )

  # LIM-127: 10:00 in Berlin is 09:00 UTC, but UTC data reads the text as 10:00
  # UTC. not_in so passes the one cell at 09:00 and fails the two at 10:00.
  qa_step(
    "a value of 10:00 in Berlin is 10:00 UTC for data in UTC",
    2L, failing(list(not_in = berlin), "yaml", .POSIXct(around[c(2, 3, 3)], tz = "UTC"))
  )
  # A text cell is compared with the clock time.
  at_nine <- "2025-01-01 09:00:00"
  qa_step("equals 10:00 in Berlin fails the text cell 09:00", 1L, failing(list(equals = berlin), "yaml", at_nine))
  qa_step(
    "and accepts the text cell 10:00 beside it",
    1L, failing(list(equals = berlin), "yaml", c(at_nine, "2025-01-01 10:00:00"))
  )
})

test_that("OQ-RULE-076 | a date bound built in R is not evaluated on a column that holds text or numbers, and is refused on a numeric column | REQ-RULE-041 REQ-SPEC-030", {
  # DEV-092. 20240101 and 20240101100000 are days a year before the bounds and,
  # read as numbers, greater than their days and seconds since 1970.
  day <- as.Date("2025-01-01")
  time <- as.POSIXct("2025-01-01 10:00:00", tz = "UTC")
  build <- function(type, clause) {
    suppressWarnings(DTAColumnSpecCollection(
      columns = list(A = DTAColumnSpec(id = "A", type = type), B = DTAColumnSpec(id = "B", type = "SAS Char")),
      rules = list(DTARuleFactory("t", "col_condition", condition = list(B = list(equals = "y")), then = list(A = clause)))
    ))
  }
  cases <- list(
    list("SAS DateTime", "20240101100000", list(greater_equal = time)),
    list("SAS DateTime", "20240101100000", list(range = list(time, time + 1))),
    list("SAS Date", "20240101", list(min = day)),
    list("SAS Date", "20240101", list(less = day))
  )
  for (case in cases) {
    specs <- build(case[[1]], case[[3]])
    said <- paste(names(case[[3]]), "on a", case[[1]], "column holding", case[[2]])
    frame <- data.frame(A = case[[2]], B = "y", stringsAsFactors = FALSE)
    qa_step(paste(said, "in memory"), "not evaluated", ro_class_of(rule_check_col_condition(specs@rules[[1]], frame)))
    csv <- file.path(qa_tempdir(), "text.csv")
    writeLines(c("A,B", paste0(case[[2]], ",y")), csv)
    errors <- validate_file_stream(specs, csv, verbose = FALSE)$rule_errors
    qa_check(
      paste(said, "in a streamed file: reported as not comparable"),
      length(errors) == 1L &&
        grepl("holds text, not dates", gsub("[[:space:]]+", " ", cli::ansi_strip(errors[[1]]$message)), fixed = TRUE)
    )
    frame$A <- as.numeric(frame$A)
    qa_step(paste(said, "as a number"), "not evaluated", ro_class_of(rule_check_col_condition(specs@rules[[1]], frame)))
  }
  for (clause in list(list(min = day), list(range = list(day, day + 1)), list(range = list(time, time + 1)))) {
    refused <- tryCatch(build("SAS Num", clause), error = identity)
    qa_check(
      paste("on a SAS Num column the specification is refused:", names(clause), class(clause[[1]])[[1]]),
      inherits(refused, "error") && grepl("needs a numeric bound", conditionMessage(refused), fixed = TRUE)
    )
  }
})
