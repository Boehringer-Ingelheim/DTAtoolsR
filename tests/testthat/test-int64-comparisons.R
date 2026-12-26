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
  # A double of that size may have been rounded: the row is not judged.
  expect_error(dta_condition_mask("A", "in", bounds, c(2^53, 2^53 + 4)), class = "dta_rule_not_applicable")
  expect_identical(dta_condition_mask("A", "in", bounds, c(5, 2^52)), c(FALSE, FALSE))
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
    # The double 2^53 may be a rounded 2^53 + 1: the rule is not run on it.
    expect_error(rule_check_col_condition(rule, data.frame(A = 2^53, B = "n")), class = "dta_rule_not_applicable")
    expect_true(rule_check_col_condition(rule, data.frame(A = 2^52, B = "n"))$valid)
  }
  expect_identical(dta_condition_mask("A", "in", list(big, 0.5), c(2^52, 0.5)), c(FALSE, TRUE))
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

test_that("a number past 2^53 written as text is refused in the values of a numeric column", {
  # 2^53 + 1 is no double, and neither is a 20-digit number.
  for (values in list(
    "9007199254740993", c("9007199254740993", "0.5"), "12345678901234567890",
    list(i64("9007199254740993"), 2.5)
  )) {
    for (type in c("SAS Num", "SAS Int", "R numeric", "R integer")) {
      expect_error(DTAColumnSpec(id = "V", type = type, values = values), class = "dta_spec_number_inexact")
    }
  }
  expect_identical(DTAColumnSpec(id = "V", type = "SAS Char", values = "9007199254740993")@values, "9007199254740993")
  # A double holds 2^53 + 2, so it can be written, also beside a fraction.
  specs <- DTAColumnSpecCollection(columns = list(
    V = DTAColumnSpec(id = "V", type = "SAS Num", values = c("9007199254740994", "0.5"))
  ))
  errors <- function(x) validate_table_detailed(specs, data.frame(V = x), verbose = FALSE)$n_columnspec_errors
  expect_identical(errors(c(0.5, 2^53 + 2)), 0L)
  expect_identical(errors(2^53), 1L)
})

test_that("a 64-bit operand is compared exactly or the rule is not run, on every operator and both engines", {
  # 2^53 + 1, which no double holds.
  text <- "9007199254740993"
  ops <- c(
    "equals", "equal", "not_equals", "not_equal", "in", "not_in", "greater", "less",
    "greater_equal", "less_equal", "min", "max", "range"
  )
  specs_for <- function(op, operand, type) {
    value <- if (op == "range") c(operand, operand) else operand
    DTAColumnSpecCollection(
      columns = list(
        K = DTAColumnSpec(id = "K", type = "SAS Char"),
        A = if (is.null(type)) DTAColumnSpec(id = "A") else DTAColumnSpec(id = "A", type = type)
      ),
      rules = list(DTARuleFactory("r", "col_condition",
        condition = list(K = list(equals = "y")),
        then = list(A = stats::setNames(list(value), op))
      ))
    )
  }
  # "passed", "violated" or "not run", the same from both engines.
  verdict <- function(specs, cell) {
    tab <- data.frame(K = "y", A = cell)
    read <- function(found) {
      message <- vapply(found$rule_errors, function(e) e$message, character(1))
      if (length(message) == 0L) {
        "passed"
      } else if (grepl("compared with the rule's whole number", message, fixed = TRUE)) {
        "not run"
      } else {
        expect_match(message, "violated", fixed = TRUE)
        "violated"
      }
    }
    eager <- read(validate_table_detailed(specs, tab, verbose = FALSE))
    streamed <- read(dta_validate_table_stream(
      specs, dta_as_batch_reader(arrow::as_arrow_table(tab), batch_rows = 2L),
      verbose = FALSE, coerce = FALSE
    ))
    expect_identical(streamed, eager)
    eager
  }
  # What a value equal to the operand breaks, and one far below it.
  equal <- ifelse(ops %in% c("not_equals", "not_equal", "not_in", "greater", "less"), "violated", "passed")
  below <- ifelse(ops %in% c("equals", "equal", "in", "greater", "greater_equal", "min", "range"), "violated", "passed")

  for (operand in list(text, i64(text))) {
    # A column of no declared type takes the operand written as text too.
    for (type in if (is.character(operand)) list(NULL) else list(NULL, "SAS Num")) {
      found <- function(cell) {
        unname(vapply(ops, function(op) verdict(specs_for(op, operand, type), cell), character(1)))
      }
      info <- paste(class(operand), type)
      expect_identical(found(i64(text)), equal, info = info)
      expect_identical(found(i64("5")), below, info = info)
      expect_identical(found(5), below, info = info)
      # Read as a double the cell is 2^53: neither pass nor fail is known.
      expect_identical(found(9007199254740993), rep("not run", length(ops)), info = info)
    }
  }
  for (type in c("SAS Num", "SAS Int", "R numeric", "R integer")) {
    for (op in ops) {
      expect_error(specs_for(op, text, type), "rule_condition_value_unfit", fixed = TRUE, info = paste(type, op))
    }
  }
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

test_that("a number past 2^63, or spelt with a fraction, an exponent or in hexadecimal, is judged by its digits", {
  # 2^53 + 1 in other spellings, and two numbers past the 64-bit range.
  inexact <- c(
    "9.007199254740993e15", "90071992547409930e-1", "9007199254740992.5", "9007199254740993.0e+0",
    "0x20000000000001", "12345678901234567890", "-9223372036854775809"
  )
  for (written in inexact) {
    expect_error(DTAColumnSpec(id = "V", type = "SAS Num", values = written), class = "dta_spec_number_inexact", info = written)
    # On a column of no declared type it loads, and a rounded cell decides nothing.
    cell <- suppressWarnings(as.numeric(written))
    expect_error(dta_condition_mask("A", "less_equal", written, cell), class = "dta_rule_not_applicable", info = written)
    expect_error(dta_condition_mask("A", "in", list(written), cell), class = "dta_rule_not_applicable", info = written)
  }
  # Held as written, or written with no more digits than a double keeps.
  for (written in c("1.0e+30", "9.007199254740994e15", "009007199254740994", "1152921504606846976")) {
    expect_no_error(DTAColumnSpec(id = "V", type = "SAS Num", values = written))
  }
  # Against 64-bit data, which is exact, such a spelling is not the number
  # written either: 2^53 + 1 must not pass not_equals as another number.
  cell <- i64("9007199254740993")
  for (written in c("9.007199254740993e15", "90071992547409930e-1", "0x20000000000001", "9007199254740993.0e+0")) {
    for (op in c("equals", "not_equals", "in", "not_in", "less", "greater_equal")) {
      expect_error(dta_condition_mask("A", op, written, cell), class = "dta_rule_not_applicable", info = paste(op, written))
    }
    # A small cell cannot be mistaken for it.
    expect_identical(dta_condition_mask("A", "not_equals", written, i64("5")), TRUE)
  }
  expect_identical(dta_condition_mask("A", "equals", "9007199254740993.0", cell), TRUE)
  # An infinite cell is not a rounded one.
  expect_identical(dta_condition_mask("A", "greater", i64("9007199254740993"), Inf), TRUE)
})

test_that("a JSON specification reads an integer past 2^53 as written", {
  json <- withr::local_tempfile(fileext = ".json")
  writeLines('{"columns": [{"id": "V", "type": "SAS Num", "values": [9007199254740993]}]}', json)
  expect_error(import_specs_from_json(json), class = "dta_spec_number_inexact")
  writeLines('{"columns": [{"id": "V", "type": "SAS Char", "values": [12345678901234567]}]}', json)
  expect_identical(import_specs_from_json(json)@columns$V@values, "12345678901234567")

  # A range bound is a number: 1e16 is a double, 2^53 + 1 is not.
  bounds <- function(rule) {
    writeLines(paste0(
      '{"columns": [{"id": "V", "type": "SAS Num"}], "rules": [{"id": "r", "type": "col_range", "columns": ["V"], ',
      rule, "}]}"
    ), json)
    import_specs_from_json(json)@rules[[1]]
  }
  held <- list(
    list('"range": [5, 10000000000000000]', c(5, 1e16)),
    list('"min": 5, "max": 10000000000000000', c(5, 1e16)),
    list('"range": [0, 9007199254740994]', c(0, 2^53 + 2)),
    list('"min": 0, "max": 1152921504606846976', c(0, 2^60))
  )
  for (case in held) {
    read <- bounds(case[[1]])
    expect_identical(as.numeric(c(read@min, read@max)), case[[2]], info = case[[1]])
  }
  for (rule in c('"range": [9007199254740993, 1e20]', '"min": 9007199254740993, "max": 1e20')) {
    expect_error(bounds(rule), class = "dta_spec_number_inexact", info = rule)
  }
  # "Inf" opens a side; other text that only reads as infinite is no bound.
  expect_identical(bounds('"min": 0, "max": "Inf"')@max, Inf)
  for (rule in c('"min": 0, "max": "1e400"', '"min": 0, "max": "infinity"')) {
    expect_error(bounds(rule), "@max must be", info = rule)
  }
})

test_that("a matrix cell bound past 2^53 is read where a double holds it, and refused otherwise", {
  # A JSON file has no matrix loader: the cell bounds come through YAML.
  file <- withr::local_tempfile(fileext = ".yaml")
  dataset <- function(max) {
    writeLines(c(
      "id: m", "type: matrix", "row_labels:", "  - {id: G, type: SAS Char, nullable: false}",
      "matrix:", "  columns: {pattern: '^S[0-9]+$'}", "  cells:", "    type: SAS Num",
      paste0("    range: {min: 0, max: ", max, "}")
    ), file)
    suppressWarnings(read_dataset_from_yaml(file))
  }
  expect_s3_class(dataset("9007199254740994.0"), "DTAtools::DTADataSetMatrix")
  for (max in c("9007199254740993.0", "9007199254740994", "'9007199254740994'")) {
    expect_error(dataset(max), class = "dta_lint_error", info = max)
  }
})

test_that("a JSON number the parser would round is refused", {
  json <- withr::local_tempfile(fileext = ".json")
  load <- function(value, type = "SAS Char", before = "") {
    writeLines(paste0(before, '{"columns": [{"id": "V", "type": "', type, '", "values": [', value, "]}]}"), json)
    suppressWarnings(import_specs_from_json(json))@columns$V@values
  }
  # Doubles are 2 apart from 2^53 on and 2048 apart near 1.2e19.
  rounded <- c(
    "12345678901234569001", "-12345678901234567890", "12345678901234567000", "9007199254740995.0",
    "9.007199254740993e15", "1e400", strrep("9", 310)
  )
  for (value in rounded) {
    expect_error(load(value), class = "dta_spec_number_inexact", info = value)
  }
  expect_error(load("12345678901234569001", "SAS Num"), class = "dta_spec_number_inexact")
  # A comment holding a quote does not hide the number after it.
  expect_error(load("9007199254740995.0", before = "// 5\" wide\n"), class = "dta_spec_number_inexact")
  # Read as written, and digits in text or in a comment are no numbers.
  expect_identical(load("9223372036854775807"), "9223372036854775807")
  expect_identical(load('"12345678901234569001"'), "12345678901234569001")
  expect_identical(load('"x"', before = "/* 12345678901234569001 */"), "x")
  for (value in c("0.1", "1e20", "1.0e+30", "1.15292150460685e+18", "1.152921504606847e+18")) {
    expect_equal(as.numeric(load(value, "SAS Num")), as.numeric(value), info = value)
  }
  # A held number past 2^63 lists its own digits on a text column.
  load("18446744073709551616")
  specs <- suppressWarnings(import_specs_from_json(json))
  errors <- function(cell) validate_table_detailed(specs, data.frame(V = cell), verbose = FALSE)$n_columnspec_errors
  expect_equal(errors("18446744073709551616"), 0)
  expect_equal(errors("18446744073709552000"), 1)
})

test_that("a JSON specification written with 17 digits is read back", {
  # The largest double turns the whole file to 17 digits, 2^60 among them.
  specs <- DTAColumnSpecCollection(
    columns = list(V = DTAColumnSpec(id = "V", type = "SAS Num", values = c(2^60, -2^62))),
    rules = list(DTARuleColRange(id = "r", columns = "V", min = -.Machine$double.xmax, max = .Machine$double.xmax))
  )
  json <- withr::local_tempfile(fileext = ".json")
  suppressMessages(write_columns_to_json(specs, json))
  back <- suppressWarnings(import_specs_from_json(json))
  expect_identical(as.numeric(back@columns$V@values), c(2^60, -2^62))
  expect_identical(back@rules[[1]]@max, .Machine$double.xmax)
})

test_that("a JSON rules entry that is no list is named as such", {
  for (rules in c('"x"', "5")) {
    text <- paste0('{"columns": [{"id": "V", "type": "SAS Num"}], "rules": ', rules, "}")
    expect_error(import_specs_from_json(text), "must be a list or null", info = rules)
  }
  text <- '{"columns": [{"id": "V", "type": "SAS Num"}], "rules": ["x"]}'
  expect_error(import_specs_from_json(text), "must be an object")
})

# 1234567 + 2^-20 is a double whose 15-digit text, 1234567.00000095, is another.
fraction <- 1234567 + 2^-20

test_that("a JSON list keeps a fraction's digits beside an integer past 2^53", {
  json <- withr::local_tempfile(fileext = ".json")
  load <- function(type, key = "values", big = "9007199254740994") {
    writeLines(paste0(
      '{"columns": [{"id": "V", ', type, '"', key, '": [1234567.00000095367431640625, ', big, "]}]}"
    ), json)
    suppressWarnings(import_specs_from_json(json))
  }
  for (type in c('"type": "SAS Num", ', "")) {
    for (key in c("values", "examples")) {
      read <- S7::prop(load(type, key)@columns$V, key)
      expect_identical(read, c(fraction, 2^53 + 2), info = paste(type, key))
    }
  }
  specs <- load('"type": "SAS Num", ')
  errors <- function(cell) validate_table_detailed(specs, data.frame(V = cell), verbose = FALSE)$n_columnspec_errors
  expect_equal(errors(fraction), 0)
  expect_equal(errors(1234567 + 95e-8), 1)

  # No double holds 2^53 + 1, so the list stays text, which cannot carry the
  # fraction: refused, unless no number of it loses digits or all are quoted.
  expect_error(load("", big = "9007199254740993"), class = "dta_spec_number_inexact")
  writeLines('{"columns": [{"id": "V", "values": [0.5, 9007199254740993]}]}', json)
  expect_identical(import_specs_from_json(json)@columns$V@values, c("0.5", "9007199254740993"))
  expect_no_error(load("", big = '"9007199254740993"'))

  # A nested list is read as its entries.
  nested <- function(type, values) {
    writeLines(paste0('{"columns": [{"id": "V", ', type, '"values": ', values, "}]}"), json)
    suppressWarnings(import_specs_from_json(json))@columns$V@values
  }
  for (type in c('"type": "SAS Num", ', "")) {
    read <- nested(type, "[[1234567.00000095367431640625, 9007199254740994]]")
    expect_identical(read, c(fraction, 2^53 + 2), info = type)
  }
  expect_error(nested("", "[1234567.00000095367431640625, [2, 9007199254740993]]"), class = "dta_spec_number_inexact")
  expect_identical(nested("", '[1, 9007199254740993, ["a"]]'), c("1", "9007199254740993", "a"))
  expect_error(nested('"type": "SAS Num", ', '[1, 9007199254740993, ["a"]]'), class = "dta_spec_number_inexact")

  # A text column compares what was written, and quoted digits are text.
  expect_identical(load('"type": "SAS Char", ')@columns$V@values[[2]], "9007199254740994")
  expect_identical(load("", big = '"9007199254740994"')@columns$V@values[[2]], "9007199254740994")
})

test_that("a nested list of a JSON rule compares each number as written", {
  json <- withr::local_tempfile(fileext = ".json")
  # IF B is "y" THEN A is (not) in the list.
  errors <- function(op, members, cell) {
    writeLines(paste0(
      '{"columns": [{"id": "A", "type": "SAS Num"}, {"id": "B", "type": "SAS Char"}], ',
      '"rules": [{"id": "r", "type": "col_condition", "condition": {"B": {"equals": "y"}}, ',
      '"then": {"A": {"', op, '": ', members, "}}}]}"
    ), json)
    specs <- suppressWarnings(import_specs_from_json(json))
    validate_table_detailed(specs, data.frame(A = cell, B = "y"), verbose = FALSE)$n_rule_errors
  }
  # The fraction and 2^53 + 2 are listed; 1234567 + 95e-8 is the fraction's
  # 15-digit neighbour.
  cells <- list(fraction, 1234567 + 95e-8, bit64::as.integer64("9007199254740994"))
  for (members in c(
    "[[1234567.00000095367431640625, 9007199254740994]]",
    "[1234567.00000095367431640625, [9007199254740994]]"
  )) {
    for (i in seq_along(cells)) {
      expect_equal(errors("in", members, cells[[i]]), c(0, 1, 0)[[i]], info = paste(members, i))
      expect_equal(errors("not_in", members, cells[[i]]), c(1, 0, 1)[[i]], info = paste(members, i))
    }
  }
})

test_that("a list of numbers past 2^53 applies to the same rows after JSON", {
  # The largest double makes the writer use 17 digits, and 2^53 + 2 plain ones.
  specs <- DTAColumnSpecCollection(
    columns = list(V = DTAColumnSpec(id = "V", type = "SAS Num", values = c(fraction, 2^53 + 2))),
    rules = list(DTARuleColRange(id = "r", columns = "V", min = 0, max = .Machine$double.xmax))
  )
  json <- withr::local_tempfile(fileext = ".json")
  suppressMessages(write_columns_to_json(specs, json))
  back <- suppressWarnings(import_specs_from_json(json))
  expect_identical(back@columns$V@values, c(fraction, 2^53 + 2))
  for (read in list(specs, back)) {
    found <- validate_table_detailed(read, data.frame(V = c(fraction, 2^53 + 2, 1234567)), verbose = FALSE)
    expect_equal(found$n_columnspec_errors, 1)
  }
})

# IF B is "y" THEN A is (not) in the list. `members` as YAML writes them.
listed <- function(members, op = "in", type = "") {
  yaml <- withr::local_tempfile(fileext = ".yaml")
  writeLines(c(
    "columns:", paste0("  - {id: A, nullable: true", type, "}"), "  - {id: B, type: SAS Char, nullable: true}",
    "rules:", "  - id: r", "    type: col_condition", "    condition: {B: {equals: 'y'}}",
    paste0("    then: {A: {", op, ": [", members, "]}}")
  ), yaml)
  suppressWarnings(import_specs_from_yaml(yaml))
}
rule_errors <- function(specs, cell) {
  validate_table_detailed(specs, data.frame(A = cell, B = "y"), verbose = FALSE)$n_rule_errors
}
after_json <- function(specs) {
  json <- withr::local_tempfile(fileext = ".json")
  suppressMessages(write_columns_to_json(specs, json))
  suppressWarnings(import_specs_from_json(json))
}

test_that("a JSON export does not lose an NA beside a number past 2^53", {
  # The list holds a missing value: neither form of the file selects what
  # this does on every column, so none is written.
  for (big in c("'9007199254740993'", "'9.007199254740993e15'")) {
    specs <- listed(paste0(big, ", .na"), "not_in")
    expect_equal(rule_errors(specs, NA_real_), 1, info = big)
    expect_equal(rule_errors(specs, 7), 0, info = big)
    expect_error(after_json(specs), class = "dta_json_export_error", info = big)
  }
  # On a numeric column it is null.
  specs <- listed("9007199254740994.0, .na", "not_in", ", type: SAS Num")
  back <- after_json(specs)
  for (read in list(specs, back)) {
    expect_equal(rule_errors(read, NA_real_), 1)
    expect_equal(rule_errors(read, 7), 0)
  }
})

test_that("an NA beside text selects no missing 64-bit integer, as no missing number", {
  for (type in c("", ", type: SAS Char")) {
    specs <- listed("'a', .na", type = type)
    for (read in list(specs, after_json(specs))) {
      for (cell in list(bit64::NA_integer64_, NA_real_)) {
        expect_equal(rule_errors(read, cell), 1, info = paste(type, class(cell)))
      }
    }
  }
  # A missing 64-bit integer is selected exactly where a missing number is: an
  # NA alone in a list is no number, a typed NA alone is one, and beside text
  # neither is missing. YAML reads `[.na]` as a vector, whose NA is missing.
  lists <- list(
    list(NA), list(NA_real_), list(NA_integer_), NA, list("a", NA_real_), list("a", NA_integer_),
    list(TRUE, NA), list(5, NA), list("a", NA_character_)
  )
  selected <- c(FALSE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, TRUE, TRUE)
  for (i in seq_along(lists)) {
    for (cell in list(bit64::NA_integer64_, NA_real_)) {
      expect_identical(dta_condition_mask("A", "in", lists[[i]], cell), selected[[i]], info = paste(i, class(cell)))
    }
  }
  expect_equal(rule_errors(listed(".na"), NA_real_), rule_errors(listed(".na"), bit64::NA_integer64_))
  # A nested sequence is its entries.
  for (cells in list(bit64::as.integer64(c(NA, 5, 9)), c(NA, 5, 9))) {
    found <- function(members) evaluate_conditions(list(A = list(`in` = members)), data.frame(A = cells))
    expect_identical(found(list(NA, list("5", list("6")))), c(TRUE, TRUE, FALSE), info = class(cells))
    expect_identical(found(list(c("5", "6"), 7)), c(FALSE, TRUE, FALSE), info = class(cells))
  }
  # Among numbers only, and written `~`, it is a missing value.
  for (members in c("5, .na", "'a', ~")) {
    expect_equal(rule_errors(listed(members), bit64::NA_integer64_), 0, info = members)
  }
})

test_that("a non-zero JSON number that would be read as 0 is refused", {
  load <- function(value) {
    text <- paste0('{"columns": [{"id": "V", "type": "SAS Num", "values": [', value, "]}]}")
    suppressWarnings(import_specs_from_json(text))@columns$V@values
  }
  # The smallest double above 0 is 2^-1074, about 4.94e-324.
  for (value in c("1e-400", "2e-324", "-1e-400")) {
    expect_error(load(value), class = "dta_spec_number_inexact", info = value)
  }
  for (value in c("0", "-0.0", "0e5", "0.000")) {
    expect_true(load(value) == 0, info = value)
  }
  expect_identical(load("4.9e-324"), 2^-1074)
  # 2^64, spelt with more zeros than a double keeps digits.
  expect_identical(load("1.844674407370955161600e19"), 2^64)
})

test_that("a JSON text whose numbers cannot all be checked is not accepted", {
  # PCRE gives up on a string with millions of escapes. Where it does not, the
  # number behind it is found.
  text <- paste0('["', strrep("\\n", 6e6), '", 9007199254740995.0]')
  refused <- tryCatch(dta_refuse_rounded_json(text), error = identity)
  expect_true(inherits(refused, c("dta_spec_number_unchecked", "dta_spec_number_inexact")))
})

test_that("a rule without an id is named as such", {
  for (rules in c("[{}]", "[[]]", '[{"type": "col_range"}]')) {
    text <- paste0('{"columns": [{"id": "V", "type": "SAS Num"}], "rules": ', rules, "}")
    expect_error(import_specs_from_json(text), class = "dta_rule_no_id", info = rules)
  }
  expect_error(DTARuleFactory(type = "col_range"), class = "dta_rule_no_id")
})

# R's reader of a number text is not correctly rounded, and where a long double
# is a plain double (macOS arm64) it misses by more and reads the largest double
# as Inf. Such a reader in its place must not change how a text is judged.
test_that("a number text past 2^53 is judged the same where as.numeric() misreads it", {
  env <- new.env(parent = asNamespace("DTAtools"))
  env$as.numeric <- function(x, ...) {
    number <- base::as.numeric(x, ...)
    if (is.character(x)) {
      big <- which(abs(number) >= 2^53)
      number[big] <- ifelse(abs(number[big]) > 2^1000, sign(number[big]) * Inf, number[big] * (1 + 2^-50))
    }
    number
  }
  for (name in c(
    "dta_nearest_double", "dta_inexact_whole", "dta_cell_number", "dta_reread_overflow",
    "dta_exact_number", "dta_exact_numbers", "dta_refuse_rounded_json", "dta_json_bounds",
    "dta_json_numbers", ".rule_numeric_bound", "dta_numeric_operands", "dta_equality_bound",
    "dta_lint_yaml_rewritten"
  )) {
    f <- get(name, asNamespace("DTAtools"))
    environment(f) <- env
    assign(name, f, env)
  }
  expect_false(env$as.numeric("1152921504606846976") == 2^60)

  expect_identical(env$dta_cell_number("1152921504606846976"), 2^60)
  expect_identical(env$dta_exact_number("1152921504606846976"), 2^60)
  expect_identical(env$.rule_numeric_bound("1152921504606846976")$value, 2^60)
  expect_identical(
    env$dta_inexact_whole(c("1152921504606846976", "9007199254740993", "1.7976931348623157e+308")),
    c(FALSE, TRUE, FALSE)
  )
  expect_no_error(env$dta_refuse_rounded_json(
    "[-1.7976931348623157e+308, 1.7976931348623157e+308, 1152921504606846976.0]"
  ))
  expect_identical(env$dta_json_bounds(list(id = "r", max = "1152921504606846976"))$max, 2^60)
  read <- env$dta_json_numbers(
    list(id = "V", type = "SAS Num", values = list(0.5, "1152921504606846976")),
    list(values = list(0.5, 2^60))
  )
  expect_identical(read$values, list(0.5, 2^60))

  # The operand of a comparison, text beside a number in a list or a vector.
  big <- "1152921504606846976"
  expect_identical(env$dta_numeric_operands(2^60, big)$value, 2^60)
  expect_identical(env$dta_equality_bound(2^60, list(0.5, big)), c(0.5, 2^60))
  expect_identical(env$dta_equality_bound(2^60, c(big, "5")), c(2^60, 5))
  # The lint asks whether a number is finite: the largest double is.
  yaml <- withr::local_tempfile(fileext = ".yaml")
  writeLines("max: [1.7976931348623157e+308, 1152921504606846976.0]", yaml)
  expect_identical(nrow(env$dta_lint_yaml_rewritten(yaml)), 0L)
})

test_that("a data cell and a listed number past 2^53 are read as one double", {
  # 2^60 and the next double up, as a CSV file holds them.
  cells <- c("1152921504606846976", "1152921504606847232")
  for (members in c("1152921504606846976.0", "'1152921504606846976'")) {
    specs <- listed(members, type = ", type: SAS Num")
    expect_identical(vapply(cells, function(cell) rule_errors(specs, cell), 0, USE.NAMES = FALSE), c(0, 1))
  }
  path <- file.path(withr::local_tempdir(), "d.csv")
  for (value in list(2^60, "1152921504606846976")) {
    specs <- DTAColumnSpecCollection(columns = list(V = DTAColumnSpec(id = "V", type = "SAS Num", values = value)))
    errors <- vapply(cells, function(cell) {
      writeLines(c("V", cell), path)
      ds <- DTADataSetTabular(id = "d", specs = specs, files = list(DTAFileCSV(filename = "d.csv")))
      ds <- check(load_file(ds, file = path, handler_index = 1), persist = FALSE, quiet = TRUE)
      as.numeric(validation_status(ds)$n_columnspec_errors)
    }, 0, USE.NAMES = FALSE)
    expect_equal(errors, c(0, 1))
  }
})
