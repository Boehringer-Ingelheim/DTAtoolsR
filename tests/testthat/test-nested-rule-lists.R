# A nested sequence in a rule, such as a YAML alias inside a list, is its
# entries: every expected row below is that of the flat list.

# Column A of `type`; IF B is "y" THEN A satisfies each of `then`, one rule each.
yaml_rules <- function(then, type = "SAS Char") {
  path <- withr::local_tempfile(fileext = ".yaml")
  rules <- unlist(lapply(seq_along(then), function(i) {
    c(
      paste0("  - id: r", i), "    type: col_condition", "    condition: {B: {equals: 'y'}}",
      paste0("    then: {A: ", then[[i]], "}")
    )
  }))
  writeLines(c(
    "columns:", paste0("  - {id: A, nullable: true, type: ", type, "}"),
    "  - {id: B, type: SAS Char}", "rules:", rules
  ), path)
  suppressWarnings(import_specs_from_yaml(path))
}
passes <- function(specs, cells, rule = 1L) {
  evaluate_conditions(specs@rules[[rule]]@then, data.frame(A = cells))
}

test_that("a nested list on a text column is compared as its entries", {
  cells <- c("A", "B", "C", "D", NA)
  listed <- c(TRUE, TRUE, TRUE, FALSE, FALSE)
  for (members in c("[[A, B], C]", "[A, [B, C]]", "[[[A], B], [C]]")) {
    expect_identical(passes(yaml_rules(paste0("{in: ", members, "}")), cells), listed, info = members)
    expect_identical(passes(yaml_rules(paste0("{not_in: ", members, "}")), cells), !listed, info = members)
  }
  alias <- yaml_rules(c("{in: &codes [A, B]}", "{not_in: [*codes, C]}", "{in: [*codes, C]}"))
  expect_identical(passes(alias, cells, 2L), !listed)
  expect_identical(passes(alias, cells, 3L), listed)

  expect_identical(passes(yaml_rules("{equals: [[A]]}"), cells[1:2]), c(TRUE, FALSE))
  expect_identical(passes(yaml_rules("{not_equals: [[A]]}"), cells[1:2]), c(FALSE, TRUE))
  # `~` is a missing entry, and the text "NULL" is not listed.
  expect_identical(
    passes(yaml_rules("{in: [[A, ~], C]}"), c("A", NA, "C", "NULL")),
    c(TRUE, TRUE, TRUE, FALSE)
  )
})

test_that("a nested list from JSON, in a group condition or built in R is its entries", {
  json <- withr::local_tempfile(fileext = ".json")
  writeLines(paste0(
    '{"columns": [{"id": "A", "type": "SAS Char"}], "rules": [{"id": "r", "type": "col_condition", ',
    '"condition": {"A": {"empty": false}}, "then": {"A": {"in": [["A", "B"], ["C", "D"]]}}}]}'
  ), json)
  expect_identical(passes(import_specs_from_json(json), c("A", "D", "E")), c(TRUE, TRUE, FALSE))

  rule <- DTARuleFactory("g", "group_condition",
    group_by = "B",
    conditions = list(
      listed = list(A = list(`in` = list(c("A", "B"), "C"))),
      yes = list(B = list(equals = "y"))
    ),
    constraints = list(list(type = "mutually_exclusive", left = "listed", right = "yes"))
  )
  expect_false(rule_check_group_condition(rule, data.frame(A = "B", B = "y"))$valid)
  expect_true(rule_check_group_condition(rule, data.frame(A = "D", B = "y"))$valid)
})

test_that("a nested list is its entries on numeric, logical and date columns", {
  expect_identical(
    passes(yaml_rules('{not_in: [[1, "UNK"], 2]}', "SAS Num"), c(1, 2, 5)),
    c(FALSE, FALSE, TRUE)
  )
  # 0.1 + 0.2 and 0.3 share their 15 digits.
  expect_identical(
    passes(yaml_rules("{in: [[0.30000000000000004, ~], '5']}", "SAS Num"), c(0.1 + 0.2, 0.3, NA, 5)),
    c(TRUE, FALSE, TRUE, TRUE)
  )
  expect_identical(passes(yaml_rules("{in: [[true]]}", "R logical"), c(TRUE, FALSE)), c(TRUE, FALSE))
  days <- as.Date(c("2025-01-01", "2025-01-02", "2025-01-03"))
  expect_identical(
    passes(yaml_rules("{in: [['2025-01-01', '2025-01-02']]}", "SAS Date"), days),
    c(TRUE, TRUE, FALSE)
  )
  expect_identical(passes(yaml_rules("{range: [[1, 2]]}", "SAS Num"), c(1, 3)), c(TRUE, FALSE))
})

test_that("a streamed table is judged by the flat list too", {
  specs <- yaml_rules("{not_in: [[A, B], C]}")
  csv <- file.path(withr::local_tempdir(), "d.csv")
  # Two of the three rows are listed.
  writeLines(c("A,B", "A,y", "C,y", "D,y"), csv)
  for (stream in c(FALSE, TRUE)) {
    ds <- DTADataSetTabular(id = "d", specs = specs, files = list(DTAFileCSV(filename = "d.csv")))
    ds <- check(load_file(ds, file = csv, handler_index = 1, stream = stream), persist = FALSE, quiet = TRUE)
    errors <- as.data.frame(validation_errors(ds, names(tables(ds))[[1]]))
    expect_match(paste(errors$message, collapse = " "), "2 rows", info = stream)
  }
})

test_that("the rule text, the linter and an export read the flat list", {
  nested <- yaml_rules("{in: [[A, ~], C]}")
  flat <- yaml_rules("{in: [A, ~, C]}")
  expect_identical(.rule_text(nested@rules[[1]], nested), .rule_text(flat@rules[[1]], flat))
  expect_identical(nested@rules[[1]]@then, flat@rules[[1]]@then)

  # Refused in the flat list, so refused in a nested one.
  found <- function(members, type) {
    out <- lint_dta(list(
      columns = list(list(id = "A", type = type)),
      rules = list(list(
        id = "r", type = "col_condition",
        condition = list(A = list(empty = FALSE)), then = list(A = list(not_in = members))
      ))
    ))
    out$code
  }
  expect_true("rule_condition_value_unfit" %in% found(list(list(TRUE), "U"), "SAS Char"))
  expect_true("rule_condition_value_unfit" %in% found(list(list("9007199254740993"), 1), "SAS Num"))

  json <- withr::local_tempfile(fileext = ".json")
  missing <- yaml_rules("{in: [[.na, 7]]}", "SAS Num")
  suppressMessages(write_columns_to_json(missing, json))
  cells <- c(7, NA, 1)
  expect_identical(passes(missing, cells), c(TRUE, TRUE, FALSE))
  expect_identical(passes(import_specs_from_json(json), cells), c(TRUE, TRUE, FALSE))
})

test_that("a nested list is stored as the flat list is", {
  # What the flat list gives is what the nested one gives, whatever reads it.
  for (case in list(
    c("SAS Num", "[1, 5]", "[[1, 5]]"), c("R logical", "[true, false]", "[[true], false]"),
    c("R logical", "[.na, true]", "[[.na], true]"), c("SAS Char", "[.na, .na]", "[[.na, .na]]"),
    c("SAS Char", "[A, B]", "[[A], [B]]"), c("SAS Char", "[1, A]", "[[1], A]"),
    # A mapping's key is no part of its entry.
    c("SAS Char", "[A, 1]", "[{a: A}, 1]")
  )) {
    stored <- function(members) yaml_rules(paste0("{in: ", members, "}"), case[[1]])@rules[[1]]@then
    expect_identical(stored(case[[3]]), stored(case[[2]]), info = case[[3]])
  }
  # An empty sequence holds no entry, so it is no missing one.
  expect_identical(passes(yaml_rules("{in: [A, []]}"), c("A", NA)), c(TRUE, FALSE))
})

test_that("a JSON list of one entry is read as YAML reads it", {
  json_rules <- function(then, type) {
    path <- withr::local_tempfile(fileext = ".json")
    writeLines(paste0(
      '{"columns": [{"id": "A", "type": "', type, '", "nullable": true}, {"id": "B", "type": "SAS Char"}], ',
      '"rules": [{"id": "r", "type": "col_condition", "condition": {"B": {"equals": "y"}}, ',
      '"then": {"A": ', then, "}}]}"
    ), path)
    suppressWarnings(import_specs_from_json(path))
  }
  cases <- c(
    lapply(c("equals", "equal", "not_equals", "not_equal", "in", "not_in", "pattern"), function(op) {
      c("SAS Char", op, '"A"')
    }),
    lapply(c("greater", "less", "greater_equal", "less_equal", "min", "max"), function(op) c("SAS Num", op, "1")),
    list(c("SAS Num", "not_equals", '"UNK"'), c("SAS Char", "empty", "true"))
  )
  for (case in cases) {
    then <- paste0("[", case[[3]], "]")
    expect_identical(
      json_rules(paste0('{"', case[[2]], '": ', then, "}"), case[[1]])@rules[[1]]@then,
      yaml_rules(paste0("{", case[[2]], ": ", then, "}"), case[[1]])@rules[[1]]@then,
      info = paste(case, collapse = " ")
    )
  }
  # "UNK" is no number, so every number differs from it.
  expect_identical(passes(json_rules('{"not_equals": ["UNK"]}', "SAS Num"), c(1, 2)), c(TRUE, TRUE))
})

test_that("a factor, a date and a time in a list are compared as their text", {
  mask <- function(operator, value, cells) {
    rule <- DTARuleColCondition(
      id = "r", condition = list(A = list(empty = FALSE)),
      then = list(A = stats::setNames(list(value), operator))
    )
    evaluate_conditions(rule@then, data.frame(A = cells))
  }
  days <- as.Date(c("2025-01-01", "2025-01-02"))
  times <- as.POSIXct("2025-01-01 10:00:00", tz = "UTC") + 0:1
  local_times <- as.POSIXlt(times)
  # The third cell is what is stored behind the first value: level code, day
  # count since 1970, seconds since 1970.
  kinds <- list(
    factor = list(
      cells = c("A", "B", "1", "x"),
      forms = list(list(factor(c("A", "B"))), list(factor("A"), factor("B")), factor(c("A", "B")))
    ),
    Date = list(
      cells = c("2025-01-01", "2025-01-02", "20089", "x"),
      forms = list(list(days), list(days[1], days[2]), days)
    ),
    POSIXct = list(
      cells = c("2025-01-01 10:00:00", "2025-01-01 10:00:01", "1735725600", "x"),
      forms = list(list(times), list(times[1], times[2]), times)
    ),
    POSIXlt = list(
      cells = c("2025-01-01 10:00:00", "2025-01-01 10:00:01", "1735725600", "x"),
      forms = list(list(local_times), list(local_times[1], local_times[2]), local_times)
    )
  )
  for (kind in names(kinds)) {
    for (i in seq_along(kinds[[kind]]$forms)) {
      operand <- kinds[[kind]]$forms[[i]]
      info <- paste(kind, i)
      expect_identical(mask("in", operand, kinds[[kind]]$cells), c(TRUE, TRUE, FALSE, FALSE), info = info)
      expect_identical(mask("not_in", operand, kinds[[kind]]$cells), c(FALSE, FALSE, TRUE, TRUE), info = info)
    }
  }
})

test_that("an in list longer than an R name loads", {
  # 1,000 codes of nine bytes pass the 10,000 bytes a name may hold.
  for (n in c(1000, 10000)) {
    codes <- paste0("CODE", 10000 + seq_len(n))
    specs <- yaml_rules(paste0("{in: [", paste(codes, collapse = ", "), "]}"))
    expect_identical(passes(specs, c(codes[[1]], codes[[n]], "x")), c(TRUE, TRUE, FALSE), info = n)
  }
  numbers <- yaml_rules(paste0("{in: [", paste(100000 + 1:1500, collapse = ", "), "]}"), "SAS Num")
  expect_identical(passes(numbers, c(100001, 101500, 1)), c(TRUE, TRUE, FALSE))
})

test_that("the lint compares a number with the values in all its digits", {
  found <- function(equals) {
    lint_dta(list(
      columns = list(list(id = "A", type = "SAS Num", values = c(0.1 + 0.2, 1))),
      rules = list(list(
        id = "r", type = "col_condition",
        condition = list(A = list(empty = FALSE)), then = list(A = list(equals = equals))
      ))
    ))$code
  }
  expect_false("rule_condition_value_outside_values" %in% found("0.30000000000000004"))
  expect_true("rule_condition_value_outside_values" %in% found("0.3"))
})

test_that("the lint judges a list that mixes numbers and text member by member", {
  third <- 1 / 3
  refused <- function(values, members) {
    "rule_condition_value_outside_values" %in% lint_dta(list(
      columns = list(list(id = "A", type = "SAS Num", values = values)),
      rules = list(list(
        id = "r", type = "col_condition",
        condition = list(A = list(empty = FALSE)), then = list(A = list(`in` = members))
      ))
    ))$code
  }
  # A quoted entry beside the number.
  expect_false(refused(c(third, 5), list(third, "5")))
  expect_true(refused(c(third, 5), list(third, "7")))
  # A quoted entry in `values`, which are then text of 15 digits.
  expect_false(refused(list(third, "5"), third))
  expect_false(refused(list(third, "5"), list(third, 5)))
  expect_true(refused(list(third, "5"), list(third, 7)))
})

test_that("a date operand is written as the text it is compared as", {
  specs <- yaml_rules("{in: [x]}")
  rule <- specs@rules[[1]]
  cells <- c("2025-01-01", "2025-01-02 10:00:00", "20089", "1735689600")
  cases <- list(
    list(as.Date("2025-01-01"), c(TRUE, FALSE, FALSE, FALSE)),
    list(list(as.Date("2025-01-01")), c(TRUE, FALSE, FALSE, FALSE)),
    list(
      as.POSIXct(c("2025-01-01 00:00:00", "2025-01-02 10:00:00"), tz = "UTC"),
      c(TRUE, TRUE, FALSE, FALSE)
    )
  )
  writers <- list(
    yaml = list(write_columns_to_yaml, import_specs_from_yaml),
    json = list(write_columns_to_json, import_specs_from_json)
  )
  for (case in cases) {
    rule@then <- list(A = list(`in` = case[[1]]))
    specs@rules[[1]] <- rule
    expect_identical(passes(specs, cells), case[[2]])
    for (format in names(writers)) {
      path <- withr::local_tempfile(fileext = paste0(".", format))
      suppressMessages(writers[[format]][[1]](specs, path))
      expect_identical(passes(writers[[format]][[2]](path), cells), case[[2]], info = format)
    }
  }
})

test_that("empty: [true], as JSON holds it, is empty: true", {
  json <- withr::local_tempfile(fileext = ".json")
  for (value in c("true", "[true]", "[[true]]")) {
    writeLines(paste0(
      '{"columns": [{"id": "A", "type": "SAS Char", "nullable": true}], "rules": [{"id": "r", ',
      '"type": "col_condition", "condition": {"A": {"not_equals": "z"}}, "then": {"A": {"empty": ',
      value, "}}}]}"
    ), json)
    expect_identical(passes(import_specs_from_json(json), c("x", "")), c(FALSE, TRUE), info = value)
  }
})

test_that("a clause assigned after construction is exported and described flat", {
  specs <- yaml_rules('{in: [.na, "7", "5"]}')
  flat <- specs@rules[[1]]
  rule <- flat
  rule@then <- list(A = list(`in` = list(list(NA, "7"), "5")))
  specs@rules[[1]] <- rule
  expect_identical(.rule_text(rule, specs), .rule_text(flat, specs))
  json <- withr::local_tempfile(fileext = ".json")
  suppressMessages(write_columns_to_json(specs, json))
  # An NA of a list is the text "NA" on a text column.
  cells <- c("7", "NA", NA)
  expect_identical(passes(specs, cells), c(TRUE, TRUE, FALSE))
  expect_identical(passes(import_specs_from_json(json), cells), c(TRUE, TRUE, FALSE))

  # The condition of a column rule and a group rule are exported flat too.
  rule@condition <- list(B = list(`in` = list(c("y", "z"))))
  expect_identical(as.list(rule)$condition, list(B = list(`in` = c("y", "z"))))
  group <- DTARuleFactory("g", "group_condition",
    group_by = "B",
    conditions = list(p = list(A = list(`in` = c("A", "B"))), q = list(B = list(equals = "y"))),
    constraints = list(list(type = "mutually_exclusive", left = "p", right = "q"))
  )
  assigned <- group
  assigned@conditions <- list(p = list(A = list(`in` = list(c("A", "B")))), q = list(B = list(equals = "y")))
  expect_identical(as.list(assigned), as.list(group))
})

test_that("an operand is counted as its flat list", {
  # `[A, ~]` was two values to the comparison and one to the count, so the
  # verdict followed the order of the rows.
  for (then in c("equals: [A, ~]", "equals: [~, A]", "equals: [[A, B]]", "in: [[]]", "range: [1, ~, 5]")) {
    expect_error(
      DTARuleFactory("r", "col_condition",
        condition = list(A = list(empty = FALSE)), then = list(A = yaml::yaml.load(paste0("{", then, "}")))
      ),
      class = "dta_condition_arity_error", info = then
    )
  }
})

test_that("a date operand is written as its number under a numeric column", {
  # Column A is numeric and B text; 20089 is the day count of 2025-01-01.
  specs <- yaml_rules(c("{in: [1]}", "{in: [1]}"), "SAS Num")
  day <- list(as.Date("2025-01-01"))
  rule <- specs@rules[[1]]
  rule@condition <- list(B = list(`in` = day))
  rule@then <- list(A = list(not_in = day))
  specs@rules[[1]] <- rule
  specs@rules[[2]] <- DTARuleFactory("r2", "group_condition",
    group_by = "B",
    conditions = list(p = list(A = list(`in` = day)), q = list(B = list(`in` = day))),
    constraints = list(list(type = "mutually_exclusive", left = "p", right = "q"))
  )
  data <- data.frame(A = c(20089, 20090), B = "2025-01-01")
  check_rules <- function(specs, info) {
    expect_identical(dta_condition_violated(specs@rules[[1]], data), c(TRUE, FALSE), info = info)
    expect_false(rule_check_group_condition(specs@rules[[2]], data)$valid, info = info)
  }
  check_rules(specs, "R")
  path <- withr::local_tempfile(fileext = ".yaml")
  write_columns_to_yaml(specs, path)
  check_rules(import_specs_from_yaml(path), "yaml")
  path <- withr::local_tempfile(fileext = ".json")
  suppressMessages(write_columns_to_json(specs, path))
  check_rules(import_specs_from_json(path), "json")
})

test_that("a date-time bound written to a file selects the same rows in every time zone", {
  back <- function(test, file) {
    specs <- suppressWarnings(DTAColumnSpecCollection(
      columns = list(DTAColumnSpec(id = "A", type = "SAS DateTime")),
      rules = list(DTARuleColCondition(id = "r", condition = list(A = list(empty = FALSE)), then = list(A = test)))
    ))
    path <- withr::local_tempfile()
    if (file == "yaml") write_columns_to_yaml(specs, path) else write_columns_to_json(specs, path)
    suppressWarnings(if (file == "yaml") import_specs_from_yaml(path) else import_specs_from_json(path))
  }
  selected <- function(specs, x) evaluate_conditions(specs@rules[[1]]@then, data.frame(A = x))
  utc <- function(text) as.numeric(as.POSIXct(text, tz = "UTC"))
  instants <- c(
    utc("2025-01-01 09:00:00"),
    # midnight in Berlin
    utc("2024-12-31 23:00:00"),
    # the two times that Berlin clocks show as 02:30, and New York clocks as 01:30
    utc("2025-10-26 00:30:00"), utc("2025-10-26 01:30:00"), utc("2025-11-02 05:30:00"), utc("2025-11-02 06:30:00"),
    # the second the clocks are moved forward
    utc("2025-03-30 01:00:00"), utc("2025-03-09 07:00:00"),
    utc("2025-07-01 09:00:00") + 0.125, utc("2025-07-01 09:00:00") + 0.123456
  )
  # A quarter of an hour and 1/16 second on either side.
  around <- c(-900, -0.0625, 0, 0.0625, 900)
  before <- c(TRUE, TRUE, FALSE, FALSE, FALSE)
  # NULL: no stated time zone, the one of the session.
  zones <- list("UTC", "Europe/Berlin", "America/New_York", "Asia/Kolkata", "America/St_Johns", NULL)
  for (session in c("UTC", "Europe/Berlin", "America/New_York")) {
    withr::local_timezone(session)
    for (instant in instants) {
      for (zone in zones) {
        at <- .POSIXct(instant, tz = zone)
        for (file in c("yaml", "json")) {
          least <- back(list(greater_equal = at), file)
          band <- back(list(range = c(at, at + 1)), file)
          for (data_zone in zones) {
            x <- .POSIXct(instant + around, tz = data_zone)
            info <- paste(session, file, format(at, usetz = TRUE), data_zone)
            expect_identical(selected(least, x), !before, info = info)
            expect_identical(selected(band, x), c(FALSE, FALSE, TRUE, TRUE, FALSE), info = info)
          }
        }
      }
    }
  }

  # In the condition of a rule, and in a condition of a grouped rule.
  path <- withr::local_tempfile()
  at <- as.POSIXct("2025-01-01 10:00:00", tz = "Europe/Berlin")
  write_columns_to_yaml(suppressWarnings(DTAColumnSpecCollection(
    columns = list(DTAColumnSpec(id = "A", type = "SAS DateTime")),
    rules = list(
      DTARuleColCondition(id = "r", condition = list(A = list(less = at)), then = list(A = list(empty = FALSE))),
      DTARuleGroupCondition(
        id = "g", group_by = "A", conditions = list(c1 = list(A = list(max = at))),
        constraints = list(list(type = "mutually_exclusive", left = "c1", right = "c1"))
      )
    )
  )), path)
  rules <- suppressWarnings(import_specs_from_yaml(path))@rules
  frame <- data.frame(A = .POSIXct(utc("2025-01-01 09:00:00") + c(-1, 0, 1), tz = "America/New_York"))
  expect_identical(evaluate_conditions(rules[[1]]@condition, frame), c(TRUE, FALSE, FALSE))
  expect_identical(evaluate_conditions(rules[[2]]@conditions$c1, frame), c(TRUE, TRUE, FALSE))

  # The operators that read the same text, and a midnight on a column of days.
  x <- .POSIXct(utc("2025-01-01 09:00:00") + c(-1, 0, 1), tz = "UTC")
  expected <- list(
    greater = c(FALSE, FALSE, TRUE), less = c(TRUE, FALSE, FALSE), less_equal = c(TRUE, TRUE, FALSE),
    min = c(FALSE, TRUE, TRUE), max = c(TRUE, TRUE, FALSE)
  )
  for (op in names(expected)) {
    expect_identical(selected(back(stats::setNames(list(at), op), "yaml"), x), expected[[op]], info = op)
  }
  midnight <- as.POSIXct("2025-01-01", tz = "Europe/Berlin")
  expect_identical(
    selected(back(list(min = midnight), "yaml"), as.Date(c("2024-12-31", "2025-01-01"))), c(FALSE, TRUE)
  )
})

test_that("a date-time bound is written with its offset and every digit of its seconds", {
  expect_identical(
    dta_zoned_text(as.POSIXct("2025-01-01 10:00:00", tz = "Europe/Berlin") + c(0, 0.5, 0.1, 50400)),
    c("2025-01-01 10:00:00+01:00", "2025-01-01 10:00:00.5+01:00", "2025-01-01 10:00:00.1+01:00", "2025-01-02 00:00:00+01:00")
  )
  expect_identical(dta_zoned_text(as.POSIXct("2025-07-01 10:00:00", tz = "America/St_Johns")), "2025-07-01 10:00:00-02:30")
  expect_identical(dta_zoned_text(as.POSIXlt("2025-07-01 10:00:00", tz = "UTC")), "2025-07-01 10:00:00+00:00")
  # Berlin clocks were 53 minutes and 28 seconds ahead of UTC until April 1893,
  # which an offset in minutes cannot say.
  old <- as.POSIXct("1890-01-01 12:00:00", tz = "UTC")
  expect_identical(dta_zoned_text(.POSIXct(as.numeric(old), tz = "Europe/Berlin")), "1890-01-01 12:00:00+00:00")
  withr::with_seed(1, {
    stamps <- c(stats::runif(500, 0, 2e9), -stats::runif(500, 0, 2e9))
  })
  text <- dta_zoned_text(.POSIXct(stamps, tz = "Asia/Kathmandu"))
  expect_identical(as.numeric(dta_zoned_bound(.POSIXct(0, tz = "UTC"), text)), stamps)
})
