# The four rule types and the rule set as a whole.
# REQ-RULE-011 .. REQ-RULE-021 and REQ-RULE-029 .. REQ-RULE-032, REQ-RULE-036,
# REQ-RULE-039, and REQ-RULE-007 and REQ-RULE-037 as a file reaches them.
#
# Each rule type is checked for what it reports, what it ignores, and what it
# does when it cannot be evaluated at all. The last of those matters most: a
# rule that cannot run is not a rule that passed, and a caller has to be able
# to tell the two apart or an unevaluated constraint reads as a satisfied one.

rt_frame <- function(...) data.frame(..., stringsAsFactors = FALSE)

# The number of rows a rule reported, taken from its message. Zero when the
# rule held.
rt_violations <- function(result) {
  if (isTRUE(result$valid)) {
    return(0L)
  }
  found <- regmatches(result$message, regexpr("[0-9]+", result$message))
  if (length(found) == 0) 0L else as.integer(found)
}

# ---- conditional rules -------------------------------------------------------

test_that("OQ-RULE-020 | a conditional rule reports rows where IF holds and THEN does not | REQ-RULE-011", {
  rule <- DTARuleColCondition(
    id = "adult_status",
    condition = list(AGE = list(greater_equal = 18)),
    then = list(STATUS = list(equals = "OK"))
  )
  # Row 1 satisfies both, row 2 is in scope and fails, row 3 is out of scope
  # and so its failing status is irrelevant.
  frame <- rt_frame(
    AGE = c(20, 20, 10),
    STATUS = c("OK", "BAD", "BAD")
  )
  result <- rule_check_col_condition(rule, frame)

  qa_step("the rule is violated", FALSE, result$valid)
  qa_step("by exactly the one row that was in scope and failed", 1L, rt_violations(result))
})

test_that("OQ-RULE-021 | several operators and several columns are combined conjunctively | REQ-RULE-012", {
  # Two operators on one column: the band is an intersection, not a union.
  banded <- DTARuleColCondition(
    id = "banded",
    condition = list(AGE = list(greater_equal = 18, less_equal = 65)),
    then = list(STATUS = list(equals = "OK"))
  )
  frame <- rt_frame(
    AGE = c(10, 30, 70),
    STATUS = c("BAD", "BAD", "BAD")
  )
  qa_step(
    "only the row satisfying both operators is in scope",
    1L, rt_violations(rule_check_col_condition(banded, frame))
  )

  # Two columns: likewise an intersection.
  paired <- DTARuleColCondition(
    id = "paired",
    condition = list(AGE = list(greater_equal = 18), SEX = list(equals = "F")),
    then = list(STATUS = list(equals = "OK"))
  )
  frame2 <- rt_frame(
    AGE = c(30, 30, 10),
    SEX = c("F", "M", "F"),
    STATUS = c("BAD", "BAD", "BAD")
  )
  qa_step(
    "only the row satisfying both columns is in scope",
    1L, rt_violations(rule_check_col_condition(paired, frame2))
  )
})

test_that("OQ-RULE-022 | a row whose condition cannot be decided is out of scope | REQ-RULE-013", {
  rule <- DTARuleColCondition(
    id = "adult_status",
    condition = list(AGE = list(greater_equal = 18)),
    then = list(STATUS = list(equals = "OK"))
  )
  # The second row's age is unknown. Treating it as in scope would report a
  # violation the data does not support; treating it as out of scope reports
  # nothing, and the missing value is the column specification's business.
  frame <- rt_frame(
    AGE = c(20, NA, 10),
    STATUS = c("OK", "BAD", "BAD")
  )
  qa_step(
    "a missing value in the condition puts the row out of scope",
    TRUE, rule_check_col_condition(rule, frame)$valid
  )
})

# ---- range rules -------------------------------------------------------------

test_that("OQ-RULE-023 | a range rule reports values outside its inclusive bounds | REQ-RULE-014", {
  rule <- DTARuleColRange(id = "age_range", columns = "AGE", range = c(18, 70))
  frame <- rt_frame(AGE = c(18, 70, 17, 71))

  result <- rule_check_range(rule, frame)
  qa_step("the rule is violated", FALSE, result$valid)
  qa_step(
    "by the two values outside the band, while both bounds themselves pass",
    2L, rt_violations(result)
  )
})

test_that("OQ-RULE-024 | a range rule accepts its bounds either way round | REQ-RULE-014", {
  # YAML reads an unquoted no as FALSE, which is no bound.
  cond <- tryCatch(DTARuleColRange(id = "r", columns = "AGE", range = list(FALSE, 70)), error = function(e) e)
  qa_check("a bound of FALSE is refused", inherits(cond, "dta_rule_invalid_range"))

  frame <- rt_frame(AGE = c(17, 30, 71))
  by_range <- rule_check_range(
    DTARuleColRange(id = "r", columns = "AGE", range = c(18, 70)), frame
  )
  by_min_max <- rule_check_range(
    DTARuleColRange(id = "r", columns = "AGE", min = 18, max = 70), frame
  )
  # 17 and 71 lie outside 18 to 70; 30 does not.
  qa_step(
    "a range and a min/max pair naming the same band both find the two values outside it",
    list(range = 2L, min_max = 2L),
    list(range = rt_violations(by_range), min_max = rt_violations(by_min_max))
  )
})

test_that("OQ-RULE-025 | a range rule ignores missing values | REQ-RULE-015", {
  rule <- DTARuleColRange(id = "age_range", columns = "AGE", range = c(18, 70))
  qa_step(
    "a column of nothing but missing values satisfies the rule",
    TRUE, rule_check_range(rule, rt_frame(AGE = c(NA_real_, NA_real_)))$valid
  )
  qa_step(
    "and a missing value alongside a bad one costs only the bad one",
    1L, rt_violations(rule_check_range(rule, rt_frame(AGE = c(NA, 99, 30))))
  )
})

test_that("OQ-RULE-026 | a range rule requires exactly one target column | REQ-RULE-016", {
  # Two columns would make "outside the range" ambiguous: outside for either,
  # or for both? Refusing to guess is the right answer.
  err <- tryCatch(
    DTARuleColRange(id = "r", columns = c("A", "B"), range = c(1, 2)),
    error = function(e) e
  )
  qa_step(
    "naming two columns is refused at construction with the range-columns class",
    TRUE, inherits(err, "dta_rule_range_columns")
  )
  none <- tryCatch(
    DTARuleColRange(id = "r", columns = character(0), range = c(1, 2)),
    error = function(e) e
  )
  qa_check(
    "naming no column is refused as well, naming what is missing",
    inherits(none, "condition") && grepl("columns", conditionMessage(none), fixed = TRUE)
  )
})

test_that("OQ-RULE-027 | a range rule whose column is absent is not applicable | REQ-RULE-017", {
  err <- tryCatch(
    rule_check_range(
      DTARuleColRange(id = "r", columns = "NOPE", range = c(1, 2)),
      rt_frame(A = c(1, 2))
    ),
    error = function(e) e
  )
  # The class is what lets a caller distinguish "this rule could not be
  # evaluated" from "this rule passed". Without it, a specification naming a
  # column the delivery never sent would look like a clean result.
  qa_step(
    "the condition carries the not-applicable class",
    TRUE, inherits(err, "dta_rule_not_applicable")
  )
})

# ---- uniqueness rules --------------------------------------------------------

test_that("OQ-RULE-028 | a uniqueness rule keys on the combination of its columns | REQ-RULE-018", {
  rule <- DTARuleColUnique(id = "subj_visit", columns = c("SUBJ", "VISIT"))

  # Neither column is unique on its own; the pair is, except for the repeat.
  frame <- rt_frame(
    SUBJ = c("A", "A", "B"),
    VISIT = c("V1", "V1", "V1")
  )
  qa_step("the repeated pair is reported", 1L, rt_violations(rule_check_unique(rule, frame)))

  distinct <- rt_frame(
    SUBJ = c("A", "A", "B"),
    VISIT = c("V1", "V2", "V1")
  )
  qa_step(
    "while a column repeating within a distinct pair is not",
    TRUE, rule_check_unique(rule, distinct)$valid
  )
})

test_that("OQ-RULE-029 | repeated missing values count as duplicates | REQ-RULE-019", {
  # Pinned as observed. It follows base R, and it is the stricter reading, but
  # it is not the only defensible one: two keys of unknown value are arguably
  # not known to be equal. A rule author needs to know which way it goes.
  rule <- DTARuleColUnique(id = "k_unique", columns = "K")
  frame <- rt_frame(
    K = c("a", NA_character_, NA_character_),
    SITE = c("S01", "S02", "S03")
  )
  qa_step(
    "two missing keys are reported as one duplicate",
    1L, rt_violations(rule_check_unique(rule, frame))
  )
})

test_that("OQ-RULE-030 | a uniqueness rule compares case-sensitively | REQ-RULE-020", {
  rule <- DTARuleColUnique(id = "k_unique", columns = "K")
  qa_step(
    "values differing only in case are distinct",
    TRUE, rule_check_unique(rule, rt_frame(K = c("abc", "ABC")))$valid
  )
})

test_that("OQ-RULE-031 | a uniqueness rule whose column is absent is not applicable | REQ-RULE-021", {
  err <- tryCatch(
    rule_check_unique(DTARuleColUnique(id = "k", columns = "NOPE"), rt_frame(A = c(1, 2))),
    error = function(e) e
  )
  qa_step(
    "the condition carries the not-applicable class",
    TRUE, inherits(err, "dta_rule_not_applicable")
  )
})

# ---- the rule set ------------------------------------------------------------

test_that("OQ-RULE-032 | every rule is evaluated, whatever the ones before it did | REQ-RULE-029", {
  rules <- list(
    DTARuleColRange(id = "first", columns = "A", range = c(0, 1)),
    DTARuleColRange(id = "second", columns = "A", range = c(0, 100)),
    DTARuleColUnique(id = "third", columns = "A")
  )
  # The first rule fails. If evaluation stopped there, a delivery would be
  # fixed one rule at a time, one round trip each.
  results <- apply_rules(rules, rt_frame(A = c(5, 5)), verbose = FALSE)

  qa_step("one result per rule", 3L, length(results))
  qa_step(
    "and each is reported on its own merits",
    c(first = FALSE, second = TRUE, third = FALSE),
    c(
      first = results[[1]]$valid,
      second = results[[2]]$valid,
      third = results[[3]]$valid
    )
  )
})

test_that("OQ-RULE-033 | two rules sharing an identifier are both evaluated | REQ-RULE-029", {
  # Nothing rejects a repeated identifier, so both rules run and both are
  # reported under the same name. Pinned as observed: a reader of the report
  # cannot tell which of the two a result belongs to, which is worth knowing
  # before writing a specification that repeats one.
  rules <- list(
    DTARuleColRange(id = "same", columns = "A", range = c(0, 10)),
    DTARuleColRange(id = "same", columns = "A", range = c(100, 200))
  )
  results <- apply_rules(rules, rt_frame(A = c(5, 5)), verbose = FALSE)

  qa_step("both rules are evaluated", 2L, length(results))
  qa_step(
    "both report under the same identifier",
    c("same", "same"),
    vapply(results, function(x) as.character(x$id), character(1))
  )
  qa_step(
    "and their verdicts differ, so the identifier does not identify the result",
    c(TRUE, FALSE),
    vapply(results, function(x) isTRUE(x$valid), logical(1))
  )
})

test_that("OQ-RULE-034 | the rule factory builds each type and rejects the rest | REQ-RULE-030", {
  built <- list(
    col_condition = DTARuleFactory(
      id = "a", type = "col_condition",
      condition = list(A = list(equals = 1)), then = list(B = list(equals = 2))
    ),
    col_range = DTARuleFactory(id = "b", type = "col_range", columns = "A", range = c(1, 2)),
    col_unique = DTARuleFactory(id = "c", type = "col_unique", columns = "A"),
    group_condition = DTARuleFactory(
      id = "d", type = "group_condition", group_by = "A",
      conditions = list(x = list(B = list(empty = FALSE))),
      constraints = list(list(type = "requires", `if` = "x", then = "x"))
    )
  )
  qa_step(
    "each documented type builds the class that implements it",
    c(
      col_condition = "DTAtools::DTARuleColCondition",
      col_range = "DTAtools::DTARuleColRange",
      col_unique = "DTAtools::DTARuleColUnique",
      group_condition = "DTAtools::DTARuleGroupCondition"
    ),
    vapply(built, function(x) class(x)[[1]], character(1))
  )

  # The retired spellings are not aliases: they are unknown types.
  err_old <- tryCatch(
    DTARuleFactory(id = "e", type = "check_range", columns = "A", range = c(1, 2)),
    error = function(e) e
  )
  qa_check("the retired check_range type is rejected", inherits(err_old, "error"))
  qa_check(
    "and the message names the type it did not recognise",
    grepl("Unknown rule type: check_range", conditionMessage(err_old), fixed = TRUE)
  )

  # `column` is an abbreviation of the `columns` argument, not a spelling of it.
  err_key <- tryCatch(
    DTARuleFactory(id = "g", type = "col_range", column = "A", range = c(1, 2)),
    error = function(e) e
  )
  qa_check("an inexact argument name is rejected", inherits(err_key, "error"))
  qa_check(
    "and the message names the offending argument",
    grepl("Unknown argument", conditionMessage(err_key), fixed = TRUE) &&
      grepl("column", conditionMessage(err_key), fixed = TRUE)
  )

  err <- tryCatch(DTARuleFactory(id = "f", type = "no_such_rule"), error = function(e) e)
  qa_check("an unknown type raises a condition", inherits(err, "condition"))
})

test_that("OQ-RULE-036 | rule_preview summarises a rule set by its identifiers | REQ-RULE-031", {
  make <- function(n) {
    DTAColumnSpecCollection(
      columns = list(A = DTAColumnSpec(id = "A", type = "SAS Num", nullable = TRUE)),
      rules = lapply(
        seq_len(n),
        function(i) DTARuleColRange(id = sprintf("r%d", i), columns = "A", range = c(0, 1))
      )
    )
  }

  qa_step(
    "a short rule set is listed in full",
    "r1, r2, r3", rule_preview(make(3))
  )

  # A long list is abbreviated in the middle rather than truncated at the end,
  # so a reader can still see how the set finishes.
  qa_step(
    "a long rule set keeps its first four and its last",
    "r1, r2, r3, r4, ..., r7", rule_preview(make(7))
  )

  qa_step(
    "a specification with no rules says so rather than showing nothing",
    "not set",
    rule_preview(DTAColumnSpecCollection(
      columns = list(A = DTAColumnSpec(id = "A", type = "SAS Num", nullable = TRUE))
    ))
  )
})

test_that("OQ-RULE-035 | validate_rules reports every violated rule at once | REQ-RULE-032", {
  specs <- DTAColumnSpecCollection(
    columns = list(A = DTAColumnSpec(id = "A", type = "SAS Num", nullable = TRUE)),
    rules = list(
      DTARuleColRange(id = "narrow", columns = "A", range = c(0, 1)),
      DTARuleColUnique(id = "unique_a", columns = "A")
    )
  )
  err <- suppressMessages(
    tryCatch(validate_rules(specs, rt_frame(A = c(5, 5))), error = function(e) e)
  )

  qa_check("a violated rule set raises a condition", inherits(err, "condition"))
  # Both rules are named, so a supplier can fix everything in one pass.
  text <- paste(conditionMessage(err), collapse = " ")
  qa_step(
    "and the condition names every violated rule",
    c(narrow = TRUE, unique_a = TRUE),
    c(narrow = grepl("narrow", text, fixed = TRUE), unique_a = grepl("unique_a", text, fixed = TRUE))
  )

  clean <- suppressMessages(tryCatch(
    {
      validate_rules(specs, rt_frame(A = c(0, 1)))
      "no condition"
    },
    error = function(e) "condition"
  ))
  qa_step("a satisfied rule set raises nothing", "no condition", clean)
})

# ---- a uniqueness rule on a logical column ------------------------------------------------

test_that("OQ-RULE-055 | T, TRUE, true and True are one key in an R logical column, held in memory or scanned in batches, and two in a character one | REQ-RULE-036", {
  # Seven rows. As logical values they are T, T, F, missing, missing, F, T: three
  # keys, so 7 - 3 = 4 rows repeat a key (the missing rows repeat one, REQ-RULE-019).
  lines <- c("ID,FLAG", "a,T", "b,TRUE", "c,F", "d,yes", "e,", "f,false", "g,True")
  path <- file.path(qa_tempdir(), "flag_keys.csv")
  writeLines(lines, path)

  rule <- DTARuleColUnique(id = "flag_unique", columns = "FLAG")
  duplicates <- function(flag_type, stream, batch_rows = NULL) {
    specs <- DTAColumnSpecCollection(
      columns = list(
        ID = DTAColumnSpec(id = "ID", type = "R character", nullable = FALSE),
        FLAG = DTAColumnSpec(id = "FLAG", type = flag_type, nullable = TRUE)
      ),
      rules = list(rule)
    )
    ds <- DTADataSetTabular(id = "k", specs = specs, files = list(DTAFileCSV(filename = "flag_keys.csv")))
    ds <- load_file(ds, file = path, handler_index = 1, stream = stream)
    ds <- if (is.null(batch_rows)) {
      check(ds, persist = FALSE, quiet = TRUE)
    } else {
      check(ds, persist = FALSE, quiet = TRUE, batch_rows = batch_rows)
    }
    msgs <- as.data.frame(messages(ds))
    found <- msgs$message[msgs$source == "rule" & msgs$rule_id %in% "flag_unique"]
    if (length(found) == 0L) 0L else rt_violations(list(valid = FALSE, message = found[[1L]]))
  }

  qa_step("held in memory, four rows repeat a key", 4L, duplicates("R logical", "never"))
  for (rows in c(1L, 2L, 3L, 100L)) {
    qa_step(
      sprintf("scanned in batches of %d rows, the same four", rows),
      4L, duplicates("R logical", "always", rows)
    )
  }
  qa_step(
    "declared as text, T and TRUE are two keys and nothing repeats, held in memory",
    0L, duplicates("R character", "never")
  )
  qa_step(
    "...and scanned in batches of two rows",
    0L, duplicates("R character", "always", 2L)
  )
})

# ---- a pattern on a file: missing values and numbers ---------------------------------------

test_that("OQ-RULE-057 | a pattern reaches the same verdict on a file held in memory and scanned in batches, for an empty field and for a number in every numeric type | REQ-RULE-007 REQ-RULE-037", {
  # Five rows. CODE is empty on row 2, which the reader reads as missing
  # (REQ-FILE-004): an empty string never reaches a rule from a file, a missing
  # value does, and a pattern matches neither (REQ-RULE-007). N holds whole
  # numbers; by their decimal digits, 100000, 100001 and 200000 are six digits
  # that start with 1 or 2, 999999 starts with 9 and 1000000 has seven digits.
  # Row 3 is written 2e5, which is the number 200000: what a pattern sees is
  # the number, never the characters the file held.
  lines <- c(
    "GRP,CODE,N",
    "a,x,100000", "a,,100001", "a,y,2e5", "a,z,999999", "a,w,1000000"
  )
  path <- file.path(qa_tempdir(), "pattern_file.csv")
  writeLines(lines, path)

  # Row 2 is the only row whose CODE holds no text, so `.*` fails it alone.
  code_rule <- DTARuleColCondition(
    id = "code_text", condition = list(GRP = list(equals = "a")),
    then = list(CODE = list(pattern = ".*"))
  )
  # The IF selects rows 1, 2 and 3 by the digits of N; none of them is "none",
  # so each is a violation: the rows the pattern selected.
  n_rule <- DTARuleColCondition(
    id = "n_pattern", condition = list(N = list(pattern = "^[12][0-9]{5}$")),
    then = list(CODE = list(equals = "none"))
  )
  reported <- function(n_type, stream, rule_id, batch_rows = NULL) {
    specs <- DTAColumnSpecCollection(
      columns = list(
        GRP = DTAColumnSpec(id = "GRP", type = "R character", nullable = FALSE),
        CODE = DTAColumnSpec(id = "CODE", type = "R character", nullable = TRUE),
        N = DTAColumnSpec(id = "N", type = n_type, nullable = FALSE)
      ),
      rules = list(code_rule, n_rule)
    )
    ds <- DTADataSetTabular(id = "p", specs = specs, files = list(DTAFileCSV(filename = "pattern_file.csv")))
    ds <- load_file(ds, file = path, handler_index = 1, stream = stream)
    ds <- if (is.null(batch_rows)) {
      check(ds, persist = FALSE, quiet = TRUE)
    } else {
      check(ds, persist = FALSE, quiet = TRUE, batch_rows = batch_rows)
    }
    msgs <- as.data.frame(messages(ds))
    found <- msgs$message[msgs$source == "rule" & msgs$rule_id %in% rule_id]
    if (length(found) == 0L) 0L else rt_violations(list(valid = FALSE, message = found[[1L]]))
  }

  for (n_type in c("SAS Int", "SAS Num", "R integer", "R numeric")) {
    qa_step(
      sprintf("N read as %s, held in memory: the empty CODE fails a THEN pattern", n_type),
      1L, reported(n_type, "never", "code_text")
    )
    qa_step(
      sprintf("N read as %s, held in memory: the pattern selects the three six-digit numbers", n_type),
      3L, reported(n_type, "never", "n_pattern")
    )
    for (rows in c(1L, 2L, 100L)) {
      qa_step(
        sprintf("N read as %s, scanned in batches of %d rows: the empty CODE fails the same", n_type, rows),
        1L, reported(n_type, "always", "code_text", rows)
      )
      qa_step(
        sprintf("N read as %s, scanned in batches of %d rows: the same three numbers", n_type, rows),
        3L, reported(n_type, "always", "n_pattern", rows)
      )
    }
  }
})

test_that("OQ-RULE-058 | a range rule accepts equal bounds and reports every other value | REQ-RULE-014", {
  rule <- DTARuleColRange(id = "exact", columns = "AGE", min = 5, max = 5)
  result <- rule_check_range(rule, rt_frame(AGE = c(4, 5, 6)))
  qa_step("the values 4 and 6 are reported, the value 5 passes", 2L, rt_violations(result))
})

test_that("OQ-RULE-059 | a range rule whose lower bound exceeds its upper bound is refused with a classed condition | REQ-RULE-014", {
  qa_check(
    "min 6 with max 5 raises dta_rule_invalid_range",
    inherits(
      tryCatch(
        DTARuleColRange(id = "r", columns = "AGE", min = 6, max = 5),
        error = function(e) e
      ),
      "dta_rule_invalid_range"
    )
  )
})

test_that("OQ-RULE-060 | a range rule given both a range and min or max is refused with a classed condition | REQ-RULE-014", {
  refused <- function(...) {
    inherits(
      tryCatch(DTARuleColRange(id = "r", columns = "AGE", ...), error = function(e) e),
      "dta_rule_range_conflict"
    )
  }
  qa_check("range with min is refused", refused(range = c(1, 2), min = 0))
  qa_check("range with max is refused", refused(range = c(1, 2), max = 9))
  qa_check("range with min and max is refused", refused(range = c(1, 2), min = 0, max = 9))
  qa_check("range alone is accepted", !refused(range = c(1, 2)))
})


# REQ-RULE-039. R completes `ty` to the argument `type` before the factory sees
# it; the factory judges the names as they were written.
test_that("OQ-RULE-062 | DTARuleFactory() refuses an argument name that is not written exactly | REQ-RULE-039", {
  cond <- function(expr) tryCatch(expr, error = function(e) e)

  for (written in c("ty", "typ")) {
    args <- list(id = "u", columns = "A")
    args[[written]] <- "col_unique"
    err <- cond(do.call(DTARuleFactory, args))
    qa_check(paste0(written, " for type is refused with the class dta_rule_unknown_argument"), inherits(err, "dta_rule_unknown_argument"))
    qa_step("and named", written, err$keys)
  }
  err <- cond(DTARuleFactory(i = "u", type = "col_unique", columns = "A"))
  qa_step("i for id is refused and named", "i", err$keys)
  err <- cond(DTARuleFactory("u", "col_unique", columns = "A", min = 1))
  qa_check("an argument of another rule type is refused with the same class", inherits(err, "dta_rule_unknown_argument"))
  qa_step("and named", "min", err$keys)
  err <- cond(DTARuleFactory("u", "col_unique", columns = "A", min = 1, zz = 1))
  qa_step("every refused argument is named at once", c("min", "zz"), sort(err$keys, method = "radix"))

  rule <- DTARuleFactory("u", "col_unique", columns = "A")
  qa_step("id and type are still taken positionally", "u", rule@id)
  rule <- DTARuleFactory(type = "col_range", id = "r", columns = "A", min = 0, max = 2, description = "d")
  qa_step("and every name written exactly is taken", "r", rule@id)
})
