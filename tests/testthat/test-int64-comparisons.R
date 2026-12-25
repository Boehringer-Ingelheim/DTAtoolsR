# A `bit64::integer64` keeps its bits in a double, and bit64 converts the other
# side of a mixed comparison to a 64-bit integer first, so `1.5 > 1` was FALSE
# and a maximum of 1 let 1.5 pass. Every expectation here is the arithmetic of
# the numbers as written.

i64 <- function(x) bit64::as.integer64(x)

test_that("a 64-bit integer bound does not cut a fraction off the data", {
  x <- c(0.5, 1, 1.5, -0.5)
  one <- i64(1)
  expected <- list(
    equals = c(FALSE, TRUE, FALSE, FALSE),
    not_equals = c(TRUE, FALSE, TRUE, TRUE),
    greater = c(FALSE, FALSE, TRUE, FALSE),
    less = c(TRUE, FALSE, FALSE, TRUE),
    greater_equal = c(FALSE, TRUE, TRUE, FALSE),
    less_equal = c(TRUE, TRUE, FALSE, TRUE),
    `in` = c(FALSE, TRUE, FALSE, FALSE),
    not_in = c(TRUE, FALSE, TRUE, TRUE)
  )
  for (op in names(expected)) {
    expect_identical(dta_condition_mask("A", op, one, x), expected[[op]], info = op)
  }
  # 0 <= x <= 1
  expect_identical(
    dta_condition_mask("A", "range", list(i64(0), one), x),
    c(TRUE, TRUE, FALSE, FALSE)
  )
})

test_that("a fractional or infinite bound is not cut against 64-bit integer data", {
  x <- i64(c(0, 1, 2))
  mask <- function(op, bound) dta_condition_mask("A", op, bound, x)
  none <- c(FALSE, FALSE, FALSE)
  all3 <- c(TRUE, TRUE, TRUE)

  expect_identical(mask("equals", 1.5), none)
  expect_identical(mask("in", list(0.5, 1.5)), none)
  expect_identical(mask("greater", 0.5), c(FALSE, TRUE, TRUE))
  expect_identical(mask("greater_equal", 1.5), c(FALSE, FALSE, TRUE))
  expect_identical(mask("less", 0.5), c(TRUE, FALSE, FALSE))
  expect_identical(mask("less_equal", 1.5), c(TRUE, TRUE, FALSE))
  # bit64 turns a number outside its range into NA, which a range rule skipped.
  expect_identical(mask("less", Inf), all3)
  expect_identical(mask("greater", -Inf), all3)
  expect_identical(mask("greater", Inf), none)
  expect_identical(mask("less", 1e30), all3)
  expect_identical(dta_condition_mask("A", "greater", 0.5, i64(NA)), NA)
})

test_that("64-bit integers past 2^53 are compared with a number exactly", {
  # 2^53 + 1 is no double: as one it rounds to 2^53.
  x <- i64(c("9007199254740993", "9007199254740992", "-9007199254740993"))
  p53 <- 2^53

  expect_identical(dta_condition_mask("A", "equals", p53, x), c(FALSE, TRUE, FALSE))
  expect_identical(dta_condition_mask("A", "greater", p53, x), c(TRUE, FALSE, FALSE))
  expect_identical(dta_condition_mask("A", "less", -p53, x), c(FALSE, FALSE, TRUE))
  rule <- DTARuleColRange(id = "r", columns = "A", min = 0, max = p53)
  # 2^53 + 1 is above the maximum, the negative one below the minimum.
  expect_identical(dta_range_violated(rule, data.frame(A = x)), c(TRUE, FALSE, TRUE))
})

test_that("a range rule keeps its bounds apart when one is a 64-bit integer", {
  # c(0, as.integer64(5)) is c(0, 2.47e-323): the bits read as a double. Under
  # it a value of 1 passed a minimum of 5.
  from_list <- DTARuleColRange(id = "r", columns = "A", range = list(i64(5), 10))
  expect_identical(c(from_list@min, from_list@max), c(5, 10))
  expect_identical(
    dta_range_violated(from_list, data.frame(A = c(1, 7))),
    c(TRUE, FALSE)
  )

  mixed <- DTARuleColRange(id = "r", columns = "A", min = 0, max = i64(1))
  expect_identical(
    dta_range_violated(mixed, data.frame(A = c(0.5, 1, 1.5))),
    c(FALSE, FALSE, TRUE)
  )
  expect_identical(
    dta_rule_failure_row_indices(mixed, data.frame(A = c(0.5, 1, 1.5))),
    3L
  )

  big <- DTARuleColRange(id = "r", columns = "A", min = 0, max = i64("9007199254740993"))
  expect_identical(
    dta_range_violated(big, data.frame(A = c(0.5, Inf))),
    c(FALSE, TRUE)
  )

  # A reversed range is refused whatever its bounds are stored as.
  expect_error(
    DTARuleColRange(id = "r", columns = "A", min = 1.5, max = i64(1)),
    class = "dta_rule_invalid_range"
  )
})

test_that("a rule or specification holds a double, not a 64-bit integer", {
  # Stored as given, the YAML writer wrote max: 1 as 4.9406565e-324.
  rule <- DTARuleColCondition(
    id = "r",
    condition = list(A = list(`in` = list(i64(5), 7))),
    then = list(B = list(greater = i64(1)))
  )
  expect_identical(rule@condition$A$`in`, list(5, 7))
  expect_identical(rule@then$B$greater, 1)

  group <- DTARuleGroupCondition(
    id = "g", group_by = "K",
    conditions = list(c1 = list(A = list(equals = i64(3))), c2 = list(B = list(empty = TRUE))),
    constraints = list(list(type = "mutually_exclusive", left = "c1", right = "c2"))
  )
  expect_identical(group@conditions$c1$A$equals, 3)

  cell <- DTAColumnSpecCell(type = "SAS Num", minimum = i64(0), maximum = i64(1))
  expect_identical(c(cell@minimum, cell@maximum), c(0, 1))

  spec <- DTAColumnSpec(id = "v", type = "SAS Num", values = list(i64(1), 2.5))
  expect_identical(spec@values, c(1, 2.5))
})

test_that("cell bounds and codelists are exact for 64-bit integers", {
  cell <- DTAColumnSpecCell(type = "SAS Num", maximum = i64(1))
  found <- dta_check_column_spec("v", as_json_schema(cell), c(0.5, 1, 1.5))
  expect_identical(found$row, 3L)
  expect_identical(found$keyword, "maximum")

  # 0 is below a minimum of 0.5, and everything is below an infinite maximum.
  schema <- list(type = "integer", minimum = 0.5, maximum = Inf)
  found <- dta_check_column_spec("v", schema, i64(c(0, 1)))
  expect_identical(found$row, 1L)
  expect_identical(found$keyword, "minimum")

  # match() compares a 64-bit integer by its text, and "100000" is not "1e+05".
  schema <- list(type = "number", enum = c(1e5, 2))
  found <- dta_check_column_spec("v", schema, i64(c(100000, 1, 2)))
  expect_identical(found$row, 2L)
  rule <- DTARuleColCondition(
    id = "r",
    condition = list(B = list(equals = "y")),
    then = list(A = list(not_in = 1e5))
  )
  expect_false(
    rule_check_col_condition(rule, data.frame(A = i64(100000), B = "y"))$valid
  )
})

test_that("a list holding only integers past 2^53 is not read as its bits", {
  # 2^53 + 1 and 2^53 + 3: neither is a double.
  bounds <- list(i64("9007199254740993"), i64("9007199254740995"))
  x <- i64(c(
    "1", "9007199254740993", "9007199254740994",
    "9007199254740995", "9007199254740996"
  ))

  expect_identical(
    dta_condition_mask("A", "range", bounds, x),
    c(FALSE, TRUE, TRUE, TRUE, FALSE)
  )
  expect_identical(
    dta_condition_mask("A", "in", bounds, x),
    c(FALSE, TRUE, FALSE, TRUE, FALSE)
  )
  # The doubles 2^53 and 2^53 + 4 are not listed.
  expect_identical(
    dta_condition_mask("A", "in", bounds, c(2^53, 2^53 + 4)),
    c(FALSE, FALSE)
  )
})

test_that("a list that mixes 64-bit integers, doubles and missing entries is exact", {
  # 2^53 + 1 is no double; as one it is 2^53, which the list does not hold.
  big <- i64("9007199254740993")
  expect_identical(dta_condition_mask("A", "in", list(3e9, 5), i64(c("3000000000", "1"))), c(TRUE, FALSE))
  expect_identical(dta_condition_mask("A", "not_in", list(3e9, 5), i64(c("3000000000", "1"))), c(FALSE, TRUE))
  expect_identical(dta_condition_mask("A", "equals", list(1.5), i64(c(1, 3))), c(FALSE, FALSE))
  for (other in list(NA, 0.5)) {
    rule <- DTARuleColCondition(
      id = "r",
      condition = list(A = list(`in` = list(big, other))),
      then = list(B = list(equals = "y"))
    )
    # The row of 2^53 is not selected, so its "n" is no violation.
    expect_true(rule_check_col_condition(rule, data.frame(A = 2^53, B = "n"))$valid)
  }
  expect_identical(dta_condition_mask("A", "in", list(big, 0.5), c(2^53, 0.5)), c(FALSE, TRUE))
  # Both bounds hold their row: 0.5 and 2^53 + 1.
  expect_identical(
    dta_condition_mask("A", "range", list(0.5, big), c(i64("0"), i64("1"), big, big + i64(1))),
    c(FALSE, TRUE, TRUE, FALSE)
  )
  # A number written as text means the same against either kind of integer.
  expect_identical(dta_condition_mask("A", "not_equals", "5.0", i64(c(5, 6))), c(FALSE, TRUE))
})

test_that("a specification keeps a permitted value past 2^53 exact, and no file is written with it", {
  specs <- DTAColumnSpecCollection(columns = list(
    V = DTAColumnSpec(id = "V", type = "SAS Num", values = i64("9007199254740993"))
  ))
  errors <- function(x) validate_table_detailed(specs, data.frame(V = x), verbose = FALSE)$n_columnspec_errors
  expect_identical(errors(i64("9007199254740993")), 0L)
  expect_identical(errors(2^53), 1L)
  expect_match(as_json_schema(specs), "\"const\":9007199254740993", fixed = TRUE)
  expect_error(write_columns_to_yaml(specs, tempfile()), class = "dta_spec_number_not_writable")
  expect_error(write_columns_to_json(specs, tempfile()), class = "dta_spec_number_not_writable")
})

test_that("a quoted permitted value past 2^53 is exact, and a fraction cannot stand beside one", {
  check <- function(values, x) {
    specs <- DTAColumnSpecCollection(columns = list(
      V = DTAColumnSpec(id = "V", type = "SAS Num", values = values)
    ))
    suppressWarnings(validate_table_detailed(specs, data.frame(V = x), verbose = FALSE))
  }
  # As a double the quoted text would be 2^53.
  expect_identical(check("9007199254740993", 2^53)$n_columnspec_errors, 1L)
  expect_identical(check("9007199254740993", i64("9007199254740993"))$n_columnspec_errors, 0L)
  # A double holds 2^53 + 2, so it can stand beside a fraction.
  expect_identical(check(c("9007199254740994", "0.5"), 0.5)$n_columnspec_errors, 0L)
  found <- check(list(i64("9007199254740993"), 2.5), 2^53)
  expect_identical(found$columnspec_errors$full_error$keyword, "dta_check_not_run")
})

test_that("cell bounds past 2^53 are ordered exactly", {
  # As doubles both are 2^53, and the pair would pass for one point.
  expect_error(
    DTAColumnSpecCell(type = "SAS Num", minimum = i64("9007199254740993"), maximum = 2^53),
    class = "dta_cell_range_invalid"
  )
  # 1e30 is beyond 64 bits, where bit64 has no answer at all.
  cell <- DTAColumnSpecCell(type = "SAS Num", minimum = i64("9007199254740993"), maximum = 1e30)
  expect_identical(cell@maximum, 1e30)
})
