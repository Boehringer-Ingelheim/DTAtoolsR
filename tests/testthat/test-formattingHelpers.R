# R/formattingHelpers.R had no test file. These tests pin the display-formatting
# contract that every export format (DOCX tables, Markdown bullets) depends on.
#
# Note on locale: this suite runs on machines with non-English locales, so base
# R condition messages are translated. Assertions here match condition classes
# or package-authored text only, never translated prose.

test_that(".format_scalar_value renders the empty and typed cases", {
  expect_equal(.format_scalar_value(NULL), "(not specified)")
  expect_equal(.format_scalar_value(""), "(not specified)")
  expect_equal(.format_scalar_value(list()), "(not specified)")

  expect_equal(.format_scalar_value(TRUE), "Yes")
  expect_equal(.format_scalar_value(FALSE), "No")

  expect_equal(.format_scalar_value(as.Date("2026-01-15")), "2026-01-15")

  # A vector collapses to a comma-separated line ...
  expect_equal(.format_scalar_value(c(1, 2, 3)), "1, 2, 3")
  expect_equal(.format_scalar_value(c("a", "b")), "a, b")
  # ... while a named list degrades to its NAMES, discarding the values. This is
  # documented as a should-not-happen path (callers are expected to flatten
  # first, see .format_scalar_value()).
  expect_equal(.format_scalar_value(list(a = 1, b = 2)), "a, b")
})

test_that(".format_scalar_value writes a number in plain digits, never in an exponent", {
  # A value a DTA author typed as 100000 (a YAML double) or 1000000000000000 is
  # shown as typed in the exported agreement, not as "1e+05" or "1e+15".
  expect_equal(.format_scalar_value(1e15), "1000000000000000")
  expect_equal(.format_scalar_value(1e14), "100000000000000")
  expect_equal(.format_scalar_value(100000), "100000")
  expect_equal(.format_scalar_value(2.5e9), "2500000000")
  expect_equal(.format_scalar_value(1000), "1000")
  expect_equal(.format_scalar_value(0.25), "0.25")
  expect_equal(.format_scalar_value(c(100000, 0.5)), "100000, 0.5")
})

test_that(".format_scalar_value writes a number as the text that reads back as it, in plain digits up to 25 characters", {
  # 1e-300 in plain digits is "0." and 299 zeros and a 1: cut at 77 characters
  # it read as zero. Past 25 characters a number keeps its exponent form.
  expect_identical(.format_scalar_value(exact_double("1e-300")), "1e-300")
  expect_identical(.format_scalar_value(exact_double("1e-24")), "1e-24")
  expect_identical(.format_scalar_value(exact_double("1e25")), "1e+25")
  expect_identical(.format_scalar_value(exact_double("1e40")), "1e+40")
  expect_identical(.format_scalar_value(c(100000, exact_double("1e-300"))), "100000, 1e-300")
  expect_identical(.format_scalar_value(exact_double("1e-300"), truncate = FALSE), "1e-300")
  # at 25 characters or fewer the digits are written out
  expect_identical(.format_scalar_value(1e-5), "0.00001")
  expect_identical(.format_scalar_value(1e22), "10000000000000000000000")
  expect_identical(.format_scalar_value(1.5e-20), "0.000000000000000000015")
  # and the formatter itself, not the cut of the round-2 code (dta_numeric_text()
  # and a 25-character cut), writes these: 1e23 is the double 99999999999999991611392
  # and 2^70 is 1180591620717411303424, whose 17 digits 11805916207174113 read back
  expect_identical(.format_scalar_value(exact_double("1e23")), "100000000000000000000000")
  expect_identical(.format_scalar_value(2^70), "1180591620717411300000")
  expect_identical(.format_scalar_value(c(0.1 + 0.2, 1 / 3)), "0.30000000000000004, 0.3333333333333333")
  # every one of these is written as the text that reads back as exactly it
  for (x in c(
    exact_double("1e-300"), exact_double("5e-324"), exact_double("1.234e-100"), -exact_double("1e-150"),
    exact_double("9e99"), 2^70, 0.1 + 0.2, 1 / 3, exact_double("9999999999999998"),
    exact_double("12345678901234567890"), .Machine$double.xmax, .Machine$double.xmin, exact_double("1e23")
  )) {
    shown <- .format_scalar_value(x)
    expect_identical(exact_double(shown), x, info = shown)
  }
})

test_that("dta_display_number writes the first of its roundings to 15, 16 and 17 digits that reads back as the same number", {
  # hand-derived: 2^70 is 1180591620717411303424; its 17 significant digits
  # 1.1805916207174113e21 read back as it (the neighbours of 2^70 are 131072
  # and 262144 away, and 1180591620717411300000 is 3424 away), 16 digits do not.
  expect_identical(dta_display_number(2^70), "1180591620717411300000")
  expect_identical(dta_display_number(exact_double("1e40")), "1e+40")
  expect_identical(dta_display_number(exact_double("1e25")), "1e+25")
  expect_identical(dta_display_number(exact_double("1e-300")), "1e-300")
  expect_identical(dta_display_number(exact_double("1e-24")), "1e-24")
  # 15, 16 or 17 digits, as many as it takes to read back as the same double
  expect_identical(dta_display_number(exact_double("9999999999999998")), "9999999999999998")
  expect_identical(dta_display_number(exact_double("1234567890123456")), "1234567890123456")
  # 12345678901234567890 is the double 12345678901234567168, whose 17 digits are
  # 1.2345678901234567e19 (16 digits, 1.234567890123457e19, are 2832 away: the
  # neighbours are 2048 apart)
  expect_identical(dta_display_number(exact_double("12345678901234567890")), "12345678901234567000")
  # a whole number from 1e15 up is no exception: 2^60 is 1152921504606846976
  # (128 below, 256 above), 16 digits (1.152921504606847e18, 24 away) read back
  # as it and 15 do not; 123456789012345678 is the double 123456789012345680
  # (spaced 16), whose 16 digits (...700) read back as its neighbour ...696
  expect_identical(dta_display_number(2^60), "1152921504606847000")
  expect_identical(dta_display_number(exact_double("123456789012345678")), "123456789012345680")
  expect_identical(dta_display_number(0.1 + 0.2), "0.30000000000000004")
  expect_identical(dta_display_number(1 / 3), "0.3333333333333333")
  expect_identical(dta_display_number(c(0.1, 0.3, 3.5)), c("0.1", "0.3", "3.5"))
  # up to 25 characters, the sign counted: plain, never an exponent
  expect_identical(
    dta_display_number(c(100000, 250, 3.5, 1e15, 1e22, 1.2345e22, -1e22, 1e-5, 1.5e-20)),
    c(
      "100000", "250", "3.5", "1000000000000000", "10000000000000000000000",
      "12345000000000000000000", "-10000000000000000000000", "0.00001", "0.000000000000000000015"
    )
  )
  # 1e23 is 1 and 23 zeros (24 characters), 1e24 is 1 and 24 zeros (25), 1e25
  # would be 26 characters and keeps its exponent; the sign counts: -1e24 is 26
  expect_identical(dta_display_number(exact_double("1e23")), "100000000000000000000000")
  expect_identical(dta_display_number(exact_double("1e24")), "1000000000000000000000000")
  expect_identical(dta_display_number(-exact_double("1e24")), "-1e+24")
  expect_identical(dta_display_number(c(NA, Inf, -Inf, 0)), c(NA, "Inf", "-Inf", "0"))
  expect_identical(dta_display_number(c(5L, NA)), c("5", NA))
  # an integer is no double: it keeps all its digits, 64-bit integers too
  expect_identical(dta_display_number(2147483647L), "2147483647")
  skip_if_not_installed("bit64")
  expect_identical(dta_display_number(bit64::as.integer64("1234567890123456789")), "1234567890123456789")
})

test_that("dta_display_number writes a value next to a power of two as the text that reads back as it", {
  # Built by arithmetic, so that no parser stands between the number and the
  # expectation: 2 - 2^-52 is the largest double below 2, so each of these is
  # 1.fffffffffffffp+k (a double just below a power of two) except the one that
  # is the power itself. The doubles just below a power of two are half as far
  # from it as the ones above, and a text of 15 or 16 digits can land on the
  # power: it then does not read back, and the next length is written. The
  # expected texts come from CPython: the %.{14,15,16}e of the exact value (fed
  # as its hexadecimal), the first that float() reads back as the value.
  below <- c(
    (2 - 2^-52) * 2^651, (2 - 2^-52) * 2^-507, (2 - 2^-52) * 2^593, (2 - 2^-52) * 2^-595
  )
  expect_identical(
    dta_display_number(below),
    c("1.868775676978051e+196", "4.773338067968132e-153", "6.483618076376551e+178", "1.5423487136658457e-179")
  )
  # 2^594 is 6.48361807637655149767e+178: its 16-digit rounding,
  # 6.483618076376551e+178, is the double just below it, so the rule takes 17
  # digits. The 16-digit text 6.483618076376552e+178 reads back as 2^594 too, but
  # it is not that rounding: the rule is the first rounding that reads back, not
  # the shortest text that does.
  expect_identical(dta_display_number(2^594), "6.4836180763765515e+178")
  expect_identical(dta_display_number(2^-594), "1.542348713665846e-179")
  # 15 digits are enough where they land inside the gap: the 14 digits of this
  # value, 1.2938158758247e-172, with the trailing zero of 15 left off
  expect_identical(dta_display_number((2 - 17 * 2^-52) * 2^-572), "1.2938158758247e-172")
  # and a correctly rounded reader (arrow's) reads every one of them back as
  # itself; R's own parser is not correctly rounded
  values <- c(below, 2^594, 2^-594, (2 - 17 * 2^-52) * 2^-572)
  expect_identical(exact_double(dta_display_number(values)), values)
})

test_that("dta_display_number writes a text that reads back as the number, for every double of a sweep", {
  # The powers of two, the double below and the double above each (the doubles
  # whose rounding interval is not symmetric), and 3000 doubles of random
  # magnitude, most of which need 16 or 17 digits. A text of 17 digits is never
  # checked by the writer, so this is where it is: a correctly rounded reader
  # (arrow's) reads every text back as exactly its double.
  k <- -1000:1000
  set.seed(11)
  random <- runif(3000, 1, 10) * 10^sample(-300:300, 3000, replace = TRUE) *
    sample(c(-1, 1), 3000, replace = TRUE)
  sweep <- c(2^k, 2^k * (1 - 2^-53), 2^k * (1 + 2^-52), random)
  shown <- dta_display_number(sweep)
  expect_identical(exact_double(shown), sweep)
  # the sweep does reach the 17-digit texts, or it would not be testing them
  digits <- nchar(gsub("[-.]|e.*$", "", shown))
  expect_gt(sum(digits == 17L), 100L)
})

test_that("the digits of %g, the whole numbers and the exponent layout write the same text between 1e-4 and 1e15", {
  # dta_display_number() takes the plain digits of "%g" in that range, writes a
  # whole number with sprintf("%.0f") and lays the exponent form out outside it;
  # the three must not disagree where they meet
  set.seed(7)
  v <- c(
    0.1 + 0.2, 1 / 3, 2 / 3, 123456.789, 1e-4, 0.00012345678901234567, 999999999999999.9,
    1e14 + 0.5, 1234567890123.4567, -0.5, -123456.789012345678, 2^-13, 1e15 - 0.125,
    1, 7, 100000, -3, -250000, 2^40, 123456789012345, 999999999999999,
    10^runif(200, -4, 14.9) * sample(c(-1, 1), 200, replace = TRUE)
  )
  expect_identical(dta_display_number(v), dta_display_exponent(dta_first_reading(v, "e")))
  expect_false(any(grepl("e", dta_display_number(v), fixed = TRUE)))
})

test_that(".format_scalar_value renders a vector element by element", {
  # A logical vector used to read "No" whatever it held, and a missing element
  # of a vector was spelled "NA".
  expect_equal(.format_scalar_value(c(TRUE, TRUE)), "Yes, Yes")
  expect_equal(.format_scalar_value(c(TRUE, FALSE, NA)), "Yes, No, (not specified)")
  expect_equal(.format_scalar_value(c("A", NA)), "A, (not specified)")
  expect_equal(.format_scalar_value(c(1, NA)), "1, (not specified)")
  expect_equal(
    .format_any_value(list(flags = c(TRUE, TRUE), n = 100000)),
    "Flags: Yes, Yes\nN: 100000"
  )
})

test_that(".format_scalar_value truncates strings longer than 80 characters", {
  # .format_scalar_value(): >80 chars becomes the first 77 plus "...",
  # i.e. exactly 80 characters wide.
  short <- strrep("B", 80)
  expect_identical(.format_scalar_value(short), short)

  long <- strrep("A", 100)
  truncated <- .format_scalar_value(long)
  expect_equal(nchar(truncated), 80)
  expect_equal(truncated, paste0(strrep("A", 77), "..."))

  # The boundary: 81 characters is already truncated.
  expect_equal(nchar(.format_scalar_value(strrep("B", 81))), 80)
})

test_that(".format_scalar_value renders every flavour of NA as one display string", {
  # A missing value has exactly one representation, MISSING_VALUE_DISPLAY, and
  # the formatter always hands back a character scalar -- previously
  # nchar(NA_character_) fed NA to `if (nchar(val) > 80)` and aborted, while a
  # logical NA escaped through ifelse(NA, "Yes", "No") as a non-character NA.
  expect_identical(MISSING_VALUE_DISPLAY, "(not specified)")

  for (missing in list(NA_character_, NA, NA_integer_, NA_real_, NULL, "")) {
    out <- .format_scalar_value(missing)
    expect_type(out, "character")
    expect_length(out, 1L)
    expect_equal(out, MISSING_VALUE_DISPLAY)
  }

  # The bare text "NA" must never reach a rendered document.
  expect_false(grepl("NA", .format_scalar_value(NA), fixed = TRUE))
})

test_that("an NA metadata field no longer breaks any export format", {
  # A transmission field left as NA -- a state the Shiny editor and YAML
  # round-trips can produce -- used to take down both the Markdown and the DOCX
  # export via .format_scalar_value().
  dta <- DTA(
    datasets = list(create_example_DTADataSetTabular(2)),
    metadata = DTAMetaData(transmission = list(type = NA_character_), version = "1.0")
  )

  out_md <- tempfile(fileext = ".md")
  on.exit(unlink(out_md, force = TRUE), add = TRUE)
  expect_no_error(
    write_dta(dta, file = out_md, format = "md", overwrite = TRUE, quiet = TRUE)
  )
  # Not merely "no error": the NA field must be rendered as the missing-value
  # placeholder, not as the literal "NA".
  md_lines <- readLines(out_md, warn = FALSE)
  expect_true("| Transfer method | (not specified) |" %in% md_lines)
  expect_false("| Transfer method | NA |" %in% md_lines)

  out_docx <- tempfile(fileext = ".docx")
  on.exit(unlink(out_docx, force = TRUE), add = TRUE)
  expect_no_error(
    write_dta(dta, file = out_docx, format = "docx", overwrite = TRUE, quiet = TRUE)
  )
  expect_true(grepl("(not specified)", .docx_text(out_docx), fixed = TRUE))
})

test_that(".format_document_date renders ISO 8601 regardless of LC_TIME", {
  old_lc_time <- Sys.getlocale("LC_TIME")
  on.exit(Sys.setlocale("LC_TIME", old_lc_time), add = TRUE)

  d <- as.Date("2026-01-15")
  expect_equal(.format_document_date(d), "2026-01-15")

  # Whichever non-English time locale this machine offers; the assertion is
  # locale-independent either way, so nothing is skipped.
  for (loc in c("de_DE.UTF-8", "German_Germany.1252", "fr_FR.UTF-8", "French_France.1252")) {
    if (nzchar(suppressWarnings(Sys.setlocale("LC_TIME", loc)))) break
  }
  expect_equal(.format_document_date(d), "2026-01-15")
  expect_false(grepl("[A-Za-z]", .format_document_date(d)))

  Sys.setlocale("LC_TIME", "C")
  expect_equal(.format_document_date(d), "2026-01-15")

  # POSIXct is narrowed to the date, and non-date input passes through.
  expect_equal(.format_document_date(as.POSIXct("2026-01-15 13:45:00", tz = "UTC")), "2026-01-15")
  expect_equal(.format_document_date("2 weeks after approval"), "2 weeks after approval")
  expect_equal(.format_document_date(NULL), "")
  expect_equal(.format_document_date(NA), "")
})

test_that(".title_case_field normalizes snake and dotted field names", {
  expect_equal(.title_case_field("date_first_transfer"), "Date First Transfer")
  expect_equal(.title_case_field("name"), "Name")
})

test_that(".title_case_field capitalises non-ASCII letters in any locale", {
  # Under LC_CTYPE=C toupper() leaves a non-ASCII letter as it is.
  withr::local_locale(c(LC_CTYPE = "C"))
  expect_equal(.title_case_field("\u00fcbertragung_art"), "\u00dcbertragung Art")
  expect_equal(.title_case_field("\u00e9tape"), "\u00c9tape")
})

# ---- .rule_text(): the plain-text rule wording -------------------------------
# The shared wording in R/rulePhrasing.R, as the Word exports show it. The expected
# strings below are written out by hand from the wording specification at the
# top of that file (sentence forms, operator table, notes), never copied from
# the function's output. U+201C/U+201D quote text values, U+2022 starts a list
# item.

.gc_rule <- function(...) {
  args <- list(...)
  do.call(DTAtools::DTARuleGroupCondition, args)
}

test_that("a range rule reads as a sentence with its bounds and notes", {
  rule <- DTARuleColRange(id = "age_range", columns = "AGE", min = 18, max = 65)
  expect_identical(
    .rule_text(rule),
    paste(
      "Every value in column AGE must be a number from 18 to 65, inclusive.",
      "Missing values: Not checked.",
      "Non-numeric values: A value that is present but is not a number violates the rule.",
      sep = "\n"
    )
  )
})

test_that("a unique rule over two columns reads as a combination", {
  rule <- DTARuleColUnique(id = "unique_keys", columns = c("A", "B"))
  expect_identical(
    .rule_text(rule),
    paste(
      "No two rows may have the same combination of values in columns A and B.",
      paste(
        "Missing values: Two missing values are equal; so are two",
        "\u201cnot a number\u201d (NaN) values, which are not missing."
      ),
      sep = "\n"
    )
  )
})

test_that("a column-condition rule reads its operators, not their key names", {
  rule <- DTARuleColCondition(
    id = "adult_status",
    condition = list(AGE = list(greater = 17)),
    then = list(STATUS = list(equal = "adult"))
  )
  expected <- paste(
    "When AGE is greater than 17, STATUS must be equal to \u201cadult\u201d.",
    "Missing values:",
    "\u2022 If AGE is missing, the condition is not met and the row is not checked.",
    "\u2022 If STATUS is missing in a row that meets the condition, the rule is violated.",
    "Non-numeric values: A value in AGE that is not a number does not by itself exempt the row from the check.",
    sep = "\n"
  )
  expect_identical(.rule_text(rule), expected)

  # The author's description is its own Purpose line on top; it never
  # replaces the condition. An empty description counts as none.
  described <- DTARuleColCondition(
    id = "adult_status",
    description = "Adults are marked as such",
    condition = list(AGE = list(greater = 17)),
    then = list(STATUS = list(equal = "adult"))
  )
  expect_identical(
    .rule_text(described),
    paste("Purpose: Adults are marked as such", expected, sep = "\n")
  )
  blank <- DTARuleColCondition(
    id = "adult_status",
    description = "",
    condition = list(AGE = list(greater = 17)),
    then = list(STATUS = list(equal = "adult"))
  )
  expect_identical(.rule_text(blank), expected)
})

test_that(".rule_text expands a group_condition into its parts", {
  rule <- .gc_rule(
    id = "visit_logic",
    group_by = c("SUBJECT_ID", "VISIT"),
    conditions = list(
      c_failed = list(REASND = list(empty = FALSE)),
      c_reported = list(REASND = list(empty = TRUE), ORRES = list(empty = FALSE))
    ),
    constraints = list(
      list(
        type = "requires", `if` = "c_failed", `then` = "c_reported",
        id = "needs_report", message = "Missing report"
      )
    )
  )

  expect_identical(
    .rule_text(rule),
    paste(
      paste(
        "Rows are grouped by the combination of values in columns SUBJECT_ID and VISIT;",
        "within each group, the requirements below must hold."
      ),
      "Conditions:",
      "\u2022 c_failed: a row in which REASND is not empty",
      "\u2022 c_reported: a row in which REASND is empty and ORRES is not empty",
      "Requirements:",
      paste(
        "\u2022 needs_report: If at least one row of a group meets condition c_failed,",
        "then at least one row of that group must meet condition c_reported.",
        "A violation is reported with the message \u201cMissing report\u201d."
      ),
      "Missing values:",
      paste(
        "\u2022 A missing value in a grouping column counts as a value of its own:",
        "rows missing it are grouped together."
      ),
      "\u2022 A row in which REASND is missing does not meet condition c_failed.",
      "\u2022 If REASND is missing, this part of condition c_reported counts as met.",
      "\u2022 A row in which ORRES is missing does not meet condition c_reported.",
      sep = "\n"
    )
  )
})

test_that("group_condition descriptions distinguish the any and all scopes", {
  # dta_group_scope_truth() reads "any" as at-least-one-row and "all" as
  # every-row; the prose must not blur the two.
  mk <- function(if_scope, then_scope) {
    .rule_text(.gc_rule(
      id = "scoped",
      group_by = "G",
      conditions = list(a = list(A = list(empty = FALSE)), b = list(B = list(empty = FALSE))),
      constraints = list(list(
        type = "requires", `if` = "a", `then` = "b", id = "r",
        if_scope = if_scope, then_scope = then_scope
      ))
    ))
  }
  expect_match(
    mk("any", "all"),
    "r: If at least one row of a group meets condition a, then every row of that group must meet condition b.",
    fixed = TRUE
  )
  expect_match(
    mk("all", "any"),
    "r: If every row of a group meets condition a, then at least one row of that group must meet condition b.",
    fixed = TRUE
  )
})

test_that("group_condition descriptions state mutual exclusivity, also under its alias", {
  mk <- function(type) {
    .rule_text(.gc_rule(
      id = "excl",
      group_by = "G",
      conditions = list(a = list(A = list(equals = "X")), b = list(B = list(equals = "Y"))),
      constraints = list(list(type = type, left = "a", right = "b", id = "x"))
    ))
  }
  expected <- paste(
    "x: Within a group, it must not happen that at least one row meets condition a",
    "and also at least one row meets condition b.",
    "A violation is reported with a message naming the group and its rows."
  )
  expect_match(mk("mutually_exclusive"), expected, fixed = TRUE)
  # The alias not_both normalises to the same wording.
  expect_identical(mk("not_both"), mk("mutually_exclusive"))
})

test_that(".rule_text never renders a rule as code", {
  rules <- list(
    DTARuleColRange(id = "r", columns = "AGE", min = 0.123456789, max = 99999.999),
    DTARuleColCondition(
      id = "c",
      condition = list(CODE = list(pattern = "a```b")),
      then = list(NOTE = list(empty = TRUE))
    ),
    .gc_rule(
      id = "g", group_by = "S",
      conditions = list(a = list(X = list(empty = FALSE)), b = list(X = list(empty = TRUE))),
      constraints = list(list(type = "mutually_exclusive", left = "a", right = "b", id = "cx"))
    )
  )
  for (rule in rules) {
    txt <- .rule_text(rule)
    lines <- strsplit(txt, "\n", fixed = TRUE)[[1]]
    expect_false(any(grepl("^\\s*(type|condition|then|columns|constraints):", lines)), info = rule@id)
    expect_false(grepl("```", gsub("\u201ca```b\u201d", "", txt, fixed = TRUE), fixed = TRUE), info = rule@id)
  }
  # Full precision, plain decimals.
  expect_match(.rule_text(rules[[1]]), "from 0.123456789 to 99999.999, inclusive.", fixed = TRUE)
})

test_that(".rule_text rejects something that is not a rule", {
  expect_error(.rule_text("not a rule"), class = "dta_rule_phrasing_error")
})

test_that("dta_rbind_fill() writes the numbers beside text as one vector", {
  calls <- 0L
  write_text <- .report_cell_text
  local_mocked_bindings(.report_cell_text = function(x) {
    calls <<- calls + 1L
    write_text(x)
  })
  numbers <- c(0.5, NA, 100000, NaN, -0.25, 1e-5, 2^53, 2^64)
  out <- dta_rbind_fill(list(data.frame(a = "x"), data.frame(a = numbers)))
  # 2^64 is 18446744073709551616; a double's digits past the 17th are zeros.
  expect_identical(
    out$a,
    c("x", "0.5", NA, "100000", NA, "-0.25", "0.00001", "9007199254740992", "18446744073709552000")
  )
  expect_identical(calls, 1L)
  # Times keep their own digits: as one vector each would get a decimal.
  times <- dta_rbind_fill(list(data.frame(a = "x"), data.frame(a = hms::hms(c(1, 1.5)))))
  expect_identical(times$a, c("x", "00:00:01", "00:00:01.5"))
})
