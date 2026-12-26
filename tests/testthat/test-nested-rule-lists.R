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
    c("SAS Char", "[A, B]", "[[A], [B]]"), c("SAS Char", "[1, A]", "[[1], A]")
  )) {
    stored <- function(members) yaml_rules(paste0("{in: ", members, "}"), case[[1]])@rules[[1]]@then
    expect_identical(stored(case[[3]]), stored(case[[2]]), info = case[[3]])
  }
  # An empty sequence holds no entry, so it is no missing one.
  expect_identical(passes(yaml_rules("{in: [A, []]}"), c("A", NA)), c(TRUE, FALSE))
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
