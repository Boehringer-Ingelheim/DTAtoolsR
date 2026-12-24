# The cross-object invariant and the linter. REQ-SPEC-027 .. REQ-SPEC-029.
#
# A rule is only meaningful against the columns beside it. These cases check
# that a collection will not hold a rule that contradicts its columns, and that
# lint_dta() reports every such problem in one pass. Every expected value is
# derived from the requirement text and the fixture written in the test, never
# from a first run of the software.

sl_columns <- function() {
  list(
    SUBJ = DTAColumnSpec(id = "SUBJ", type = "SAS Char", length = 8),
    SEX = DTAColumnSpec(id = "SEX", type = "SAS Char", length = 1, values = c("M", "F")),
    AGE = DTAColumnSpec(id = "AGE", type = "SAS Num")
  )
}

# The refusal message of an expression, or NULL when it was accepted.
sl_refusal <- function(expr) {
  tryCatch(
    {
      force(expr)
      NULL
    },
    error = function(e) conditionMessage(e)
  )
}

sl_has_code <- function(msg, code) {
  !is.null(msg) && grepl(code, msg, fixed = TRUE)
}

sl_codes <- c(
  "rule_id_duplicate", "rule_column_undeclared", "rule_range_non_numeric",
  "rule_condition_value_outside_values"
)

# The same four contradictions as raw lists, as a YAML file would carry them.
sl_raw_columns <- function() {
  list(
    list(id = "SUBJ", type = "SAS Char", length = 8),
    list(id = "SEX", type = "SAS Char", length = 1, values = c("M", "F")),
    list(id = "AGE", type = "SAS Num")
  )
}

sl_raw_rules <- function() {
  list(
    list(id = "r1", type = "col_unique", columns = "SUBJ"),
    list(id = "r1", type = "col_unique", columns = "SEX"),
    list(id = "r2", type = "col_unique", columns = "NOPE"),
    list(id = "r3", type = "col_range", columns = "SEX", min = 1, max = 2),
    list(
      id = "r4", type = "col_condition",
      condition = list(SEX = list(equals = "X")), then = list(AGE = list(greater_equal = 0))
    )
  )
}

test_that("OQ-SPEC-049 | a collection whose rules contradict its columns is refused, naming every error | REQ-SPEC-027", {
  clean <- DTAColumnSpecCollection(
    columns = sl_columns(),
    rules = list(
      DTARuleColRange(id = "age", columns = "AGE", range = c(0, 120)),
      DTARuleColCondition(
        id = "sex_m", condition = list(SEX = list(equals = "M")),
        then = list(AGE = list(greater_equal = 0))
      )
    )
  )
  qa_step("rules that fit their columns are accepted", 2L, length(clean@rules))

  dup <- DTARuleColUnique(id = "r1", columns = "SUBJ")
  undeclared <- DTARuleColUnique(id = "r2", columns = "NOPE")
  range_on_text <- DTARuleColRange(id = "r3", columns = "SEX", range = c(1, 2))
  outside <- DTARuleColCondition(
    id = "r4", condition = list(SEX = list(equals = "X")),
    then = list(AGE = list(greater_equal = 0))
  )
  single <- list(
    rule_id_duplicate = list(dup, DTARuleColUnique(id = "r1", columns = "SEX")),
    rule_column_undeclared = list(undeclared),
    rule_range_non_numeric = list(range_on_text),
    rule_condition_value_outside_values = list(outside)
  )
  for (code in names(single)) {
    msg <- sl_refusal(DTAColumnSpecCollection(columns = sl_columns(), rules = single[[code]]))
    qa_check(
      paste0("a collection with only ", code, " is refused, naming that code"),
      sl_has_code(msg, paste0("(", code, ")"))
    )
  }

  all_four <- c(single$rule_id_duplicate, list(undeclared, range_on_text, outside))
  msg <- sl_refusal(DTAColumnSpecCollection(columns = sl_columns(), rules = all_four))
  qa_step(
    "all four contradictions in one collection are named in the one refusal",
    setNames(rep(TRUE, 4), sl_codes),
    vapply(sl_codes, function(code) sl_has_code(msg, paste0("(", code, ")")), logical(1))
  )
})

test_that("OQ-SPEC-050 | assigning columns or rules that contradict the other is refused and changes nothing; warnings are accepted | REQ-SPEC-027", {
  x <- DTAColumnSpecCollection(
    columns = sl_columns(),
    rules = list(DTARuleColRange(id = "age", columns = "AGE", range = c(0, 120)))
  )
  before <- x

  bad_rule <- DTARuleColUnique(id = "dangling", columns = "NOPE")
  msg_rules <- sl_refusal(x@rules <- c(x@rules, list(bad_rule)))
  qa_check(
    "adding a rule on an undeclared column is refused",
    sl_has_code(msg_rules, "(rule_column_undeclared)")
  )
  qa_check("and the collection is as it was", identical(x, before))

  without_age <- x@columns[names(x@columns) != "AGE"]
  msg_cols <- sl_refusal(x@columns <- without_age)
  qa_check(
    "dropping the column a rule uses is refused",
    sl_has_code(msg_cols, "(rule_column_undeclared)")
  )
  qa_check("and the collection is as it was again", identical(x, before))

  # Warning only: a rule, and not one declared column.
  warn_only <- DTAColumnSpecCollection(
    columns = list(),
    rules = list(DTARuleColUnique(id = "r1", columns = "ANY"))
  )
  qa_step("rules with no declared column are accepted", 1L, length(warn_only@rules))
  found <- lint_dta(warn_only)
  qa_step("and reported as rules_without_columns", "rules_without_columns", found$code)
  qa_step("at severity warning", "warning", found$severity)
})

test_that("OQ-SPEC-051 | one pass reports every contradiction with its rule id, object and severity | REQ-SPEC-028", {
  out <- lint_dta(list(columns = sl_raw_columns(), rules = sl_raw_rules()))

  qa_step(
    "the result has the documented columns",
    c("dataset", "object", "id", "severity", "code", "message"), names(out)
  )
  # Sorted by dataset, object, id: r1, r2, r3, r4, one finding each (the
  # duplicated id r1 is one finding, not two).
  qa_step("one finding per contradicted rule, in id order", c("r1", "r2", "r3", "r4"), out$id)
  qa_step(
    "each under its own code",
    c(
      "rule_id_duplicate", "rule_column_undeclared", "rule_range_non_numeric",
      "rule_condition_value_outside_values"
    ),
    out$code
  )
  qa_step("each about a rule", rep("rule", 4), out$object)
  qa_step("each at severity error", rep("error", 4), out$severity)
  qa_check("the messages are text", is.character(out$message) && all(nzchar(out$message)))

  # not_equals against a value outside the list can only be true: pointless,
  # not wrong.
  mild <- lint_dta(list(columns = sl_raw_columns(), rules = list(list(
    id = "r5", type = "col_condition",
    condition = list(SEX = list(not_equals = "X")), then = list(AGE = list(greater_equal = 0))
  ))))
  qa_step("a negated operand outside the values list is not an error", 0L, sum(mild$severity == "error"))
})

test_that("OQ-SPEC-052 | each remaining code is reported alone, at its severity | REQ-SPEC-028", {
  columns <- list(
    list(id = "SEX", type = "SAS Char", values = c("M", "F")),
    list(id = "NAME", type = "SAS Char", length = 5),
    list(id = "AGE", type = "SAS Num")
  )
  one_rule <- function(rule) list(columns = columns, rules = list(rule))

  cases <- list(
    list(
      code = "rule_condition_operator_invalid", severity = "error",
      input = one_rule(list(
        id = "r", type = "col_condition",
        condition = list(AGE = list(bogus = 1)), then = list(NAME = list(empty = FALSE))
      ))
    ),
    # greater compares numbers, NAME is text.
    list(
      code = "rule_condition_numeric_on_text", severity = "error",
      input = one_rule(list(
        id = "r", type = "col_condition",
        condition = list(NAME = list(greater = 3)), then = list(AGE = list(empty = FALSE))
      ))
    ),
    # NAME holds at most five characters; the operand has ten.
    list(
      code = "rule_condition_value_unfit", severity = "error",
      input = one_rule(list(
        id = "r", type = "col_condition",
        condition = list(NAME = list(equals = "waytoolong")), then = list(AGE = list(empty = FALSE))
      ))
    ),
    # The constraint names condition "nope", which conditions does not define.
    list(
      code = "group_constraint_unknown_condition", severity = "error",
      input = one_rule(list(
        id = "g", type = "group_condition", group_by = "SEX",
        conditions = list(a = list(AGE = list(empty = FALSE))),
        constraints = list(list(type = "requires", `if` = "a", then = "nope"))
      ))
    ),
    # "x" is not a whole number under Int.
    list(
      code = "column_spec_invalid", severity = "error",
      input = list(columns = list(list(id = "A", type = "SAS Int", values = "x")))
    ),
    list(
      code = "rule_invalid", severity = "error",
      input = one_rule(list(id = "r", type = "no_such_type"))
    ),
    list(
      code = "column_id_duplicate", severity = "error",
      input = list(columns = list(list(id = "A", type = "SAS Char"), list(id = "A", type = "SAS Char")))
    ),
    # A $3. format shows three characters of a column declared eight long.
    list(
      code = "format_narrower_than_length", severity = "warning",
      input = list(columns = list(list(id = "X", type = "SAS Char", format = "SAS $3.", length = 8)))
    ),
    list(
      code = "rules_without_columns", severity = "warning",
      input = list(rules = list(list(id = "r", type = "col_unique", columns = "X")))
    ),
    # Column Specimen.type beside column Specimen: type is a column field.
    list(
      code = "column_id_shadows_field", severity = "warning",
      input = list(columns = list(
        list(id = "Specimen", type = "SAS Char"), list(id = "Specimen.type", type = "SAS Char")
      ))
    )
  )
  for (case in cases) {
    out <- lint_dta(case$input)
    qa_step(paste0(case$code, " is the only code reported"), case$code, unique(out$code))
    qa_step(paste0("and at severity ", case$severity), case$severity, unique(out$severity))
  }

  # column_id_shadows_field (REQ-SPEC-028): the ids reported are the X.<field>
  # ones, for every field the requirement names that is tried here; a dotted id
  # that does not spell a field is not reported, and neither is X.<field> when
  # there is no column X. Every "not reported" input holds the parent column,
  # so that it could be reported and is not.
  shadowed <- function(...) {
    ids <- c(...)
    out <- lint_dta(list(columns = lapply(ids, function(id) list(id = id, type = "SAS Char"))))
    sort(out$id[out$code == "column_id_shadows_field"], method = "radix")
  }
  qa_step(
    "X.<field> beside X is reported for the fields type, values, values_from, length and header",
    c("Dose.length", "GENE.header", "Specimen.type", "V.values_from", "a.values"),
    shadowed(
      "Specimen", "Specimen.type", "a", "a.values", "V", "V.values_from", "Dose", "Dose.length",
      "GENE", "GENE.header"
    )
  )
  qa_step(
    "a dotted id beside its parent that does not spell a field is not reported",
    character(0),
    shadowed("a", "a.b", "Wt", "Wt. (kg)", "No", "No. of Doses")
  )
  qa_step("X.<field> with no column X is not reported", character(0), shadowed("Specimen.type"))

  doc <- lint_dta(list(
    metadata = list(title = "T", version = "1"),
    datasets = list(
      list(id = "d", type = "tabular"),
      list(id = "d", type = "tabular"),
      list(type = "tabular")
    )
  ))
  qa_step(
    "a duplicate and a missing dataset id are both reported",
    c("dataset_id_duplicate", "dataset_id_missing"), sort(unique(doc$code))
  )
  qa_step(
    "a document whose metadata lacks a title is metadata_invalid",
    "metadata_invalid",
    lint_dta(list(metadata = list(version = "1"), datasets = list()))$code
  )

  path <- file.path(qa_tempdir(), "unquoted.yaml")
  writeLines(c("metadata:", "  title: T", "  version: 1.10", "datasets: []"), path)
  unquoted <- lint_dta(path)
  qa_check("an unquoted numeric version in a file is version_unquoted", "version_unquoted" %in% unquoted$code)
  qa_step("at severity warning", "warning", unquoted$severity[unquoted$code == "version_unquoted"])
})

test_that("OQ-SPEC-053 | a clean specification lints with zero rows | REQ-SPEC-028", {
  path <- system.file("extdata", "clinical_dta.yaml", package = "DTAtools")
  if (!nzchar(path)) testthat::skip("bundled example not installed: clinical_dta.yaml")

  out <- lint_dta(path)
  qa_step("the bundled clinical specification has no findings", 0L, nrow(out))
  qa_step(
    "yet the result keeps its columns",
    c("dataset", "object", "id", "severity", "code", "message"), names(out)
  )
  qa_step("the object read from it has none either", 0L, nrow(lint_dta(read_dta_from_yaml(path))))
})

test_that("OQ-SPEC-054 | strict mode and the readers abort with every error and class dta_lint_error | REQ-SPEC-029", {
  columns <- sl_raw_columns()
  rules <- sl_raw_rules()

  strict <- tryCatch(lint_dta(list(columns = columns, rules = rules), strict = TRUE), error = function(e) e)
  qa_check("strict mode aborts with class dta_lint_error", inherits(strict, "dta_lint_error"))
  qa_step("carrying the four findings", 4L, if (inherits(strict, "dta_lint_error")) nrow(strict$findings) else NA_integer_)

  warn_only <- tryCatch(
    lint_dta(list(rules = list(list(id = "r", type = "col_unique", columns = "X"))), strict = TRUE),
    error = function(e) e
  )
  qa_check("but a warning alone does not abort", is.data.frame(warn_only))

  dir <- qa_tempdir()
  doc <- list(
    metadata = list(title = "T", version = "1"),
    datasets = list(list(
      id = "d", name = "D", type = "tabular",
      files = list(filename = "d.csv", type = "csv"),
      columns = columns, rules = rules
    ))
  )
  yaml_path <- file.path(dir, "bad_dta.yaml")
  yaml::write_yaml(doc, yaml_path)
  got <- tryCatch(read_dta_from_yaml(yaml_path), error = function(e) e)
  qa_check("read_dta_from_yaml() aborts with class dta_lint_error", inherits(got, "dta_lint_error"))
  qa_step("carrying every error", 4L, if (inherits(got, "dta_lint_error")) nrow(got$findings) else NA_integer_)
  msg <- if (inherits(got, "condition")) conditionMessage(got) else ""
  qa_step(
    "and the message names all four codes",
    setNames(rep(TRUE, 4), sl_codes),
    vapply(sl_codes, function(code) grepl(code, msg, fixed = TRUE), logical(1))
  )

  # import_specs_from_yaml() reads columns as a mapping keyed by id.
  specs_path <- file.path(dir, "bad_specs.yaml")
  yaml::write_yaml(
    list(
      columns = stats::setNames(
        lapply(columns, function(col) col[names(col) != "id"]),
        vapply(columns, function(col) col$id, character(1))
      ),
      rules = rules
    ),
    specs_path
  )
  got_specs <- tryCatch(import_specs_from_yaml(specs_path), error = function(e) e)
  qa_check("import_specs_from_yaml() aborts with class dta_lint_error", inherits(got_specs, "dta_lint_error"))
})

test_that("OQ-SPEC-055 | a numeric operator on a Date, Time or DateTime column (SAS or R) is a warning, on a Char or R character column an error, on a numeric column no finding | REQ-SPEC-030", {
  # One condition column X of the type under test and one numeric column Y for
  # the consequence, so the only thing that varies is the type of X.
  numeric_on <- function(type, op = "greater") {
    out <- lint_dta(list(
      columns = list(list(id = "X", type = type), list(id = "Y", type = "SAS Num")),
      rules = list(list(
        id = "r1", type = "col_condition",
        condition = list(X = stats::setNames(list(5), op)),
        then = list(Y = list(greater_equal = 0))
      ))
    ))
    out[out$code == "rule_condition_numeric_on_text", c("id", "severity")]
  }

  for (type in c("SAS Date", "SAS Time", "SAS DateTime")) {
    qa_step(
      paste0("a numeric operator on a ", type, " column is one warning on the rule"),
      "r1:warning",
      paste(numeric_on(type)$id, numeric_on(type)$severity, sep = ":")
    )
  }
  qa_step(
    "another numeric operator on a Date column is a warning too",
    "warning", numeric_on("SAS Date", "less_equal")$severity
  )
  qa_step(
    "on a Char column the same finding is an error",
    "error", numeric_on("SAS Char")$severity
  )
  for (type in c("SAS Num", "SAS Int")) {
    qa_step(paste0("on a ", type, " column there is no such finding"), 0L, nrow(numeric_on(type)))
  }

  # The same three outcomes for the R vocabulary: the kind of column decides.
  for (type in c("R Date", "R POSIXct", "R hms")) {
    qa_step(
      paste0("a numeric operator on an ", type, " column is one warning on the rule"),
      "r1:warning",
      paste(numeric_on(type)$id, numeric_on(type)$severity, sep = ":")
    )
  }
  qa_step(
    "another numeric operator on an R Date column is a warning too",
    "warning", numeric_on("R Date", "less_equal")$severity
  )
  qa_step(
    "on an R character column the same finding is an error",
    "error", numeric_on("R character")$severity
  )
  for (type in c("R numeric", "R integer")) {
    qa_step(paste0("on an ", type, " column there is no such finding"), 0L, nrow(numeric_on(type)))
  }

  # A warning does not refuse the specification: it still constructs.
  built <- tryCatch(
    DTAColumnSpecCollection(
      columns = list(
        DTAColumnSpec(id = "D", type = "SAS Date", format = "SAS DATE9."),
        DTAColumnSpec(id = "Y", type = "SAS Num")
      ),
      rules = list(DTARuleColCondition(
        id = "r1", condition = list(D = list(greater = 5)),
        then = list(Y = list(greater_equal = 0))
      ))
    ),
    error = function(e) e
  )
  qa_check("the specification with the warning still constructs", !inherits(built, "condition"))
  built_r <- tryCatch(
    DTAColumnSpecCollection(
      columns = list(
        DTAColumnSpec(id = "D", type = "R Date"),
        DTAColumnSpec(id = "Y", type = "R numeric")
      ),
      rules = list(DTARuleColCondition(
        id = "r1", condition = list(D = list(greater = 5)),
        then = list(Y = list(greater_equal = 0))
      ))
    ),
    error = function(e) e
  )
  qa_check("and so does the one written in R types", !inherits(built_r, "condition"))
})

# ---- matrix datasets ----------------------------------------------------------

# The error codes lint_dta() reports for one dataset list.
sl_codes <- function(body, severity = "error") {
  out <- lint_dta(body)
  sort(out$code[out$severity == severity], method = "radix")
}

test_that("OQ-SPEC-058 | lint_dta() reports each problem of a matrix dataset under its own code, and a clean one with no row | REQ-SPEC-032", {
  qa_step("a clean matrix dataset, as a bare dataset", 0L, nrow(lint_dta(mx_body())))
  qa_step("inside a document", 0L, nrow(lint_dta(list(datasets = list(mx_body())))))
  qa_step(
    "as a DTADataSetMatrix object",
    0L, nrow(lint_dta(dta_dataset_from_list(mx_body())))
  )

  labels <- list(list(id = "ID", type = "SAS Char"))
  tabular <- list(id = "t", type = "tabular", files = list(filename = "t.csv", type = "csv"))
  matrix <- function(columns = list(), cells = list(type = "SAS Int"), ...) {
    mx_body(matrix = c(list(columns = columns, cells = cells), list(...)))
  }
  two_labels <- function(first, second) {
    mx_body(row_labels = list(
      list(id = "ID", header = first, type = "SAS Char", nullable = FALSE),
      list(id = "DESC", header = second, type = "SAS Char", nullable = TRUE)
    ))
  }
  cases <- list(
    list("columns on a matrix", mx_body(columns = labels), "matrix_columns_key"),
    list("row_labels on a tabular dataset", c(tabular, list(row_labels = labels)), "row_labels_key"),
    list("matrix on a tabular dataset", c(tabular, list(matrix = list(cells = list(type = "SAS Int")))), "matrix_key"),
    list(
      "matrix on a file dataset",
      list(id = "f", type = "file", files = list(filename = "f.pdf", type = "any"), matrix = list()),
      "matrix_key"
    ),
    list("no row label", mx_body(row_labels = list()), "matrix_row_labels_missing"),
    list(
      "a SAS file", mx_body(files = list(filename = "m.sas7bdat", type = "sas7bdat")),
      "matrix_file_type"
    ),
    list(
      "a file without a header line",
      mx_body(files = list(filename = "m.tsv", type = "tsv", has_header = FALSE)), "matrix_file_type"
    ),
    list("no matrix block", mx_body(matrix = NULL), "matrix_field_missing"),
    list("no cells block", mx_body(matrix = list(columns = list(pattern = "^S"))), "matrix_field_missing"),
    list("an unknown key under matrix", matrix(rnage = 1), "matrix_field_unknown"),
    list("an unknown key under cells", matrix(cells = list(type = "SAS Int", rnage = 1)), "matrix_field_unknown"),
    list("a data-column count of 0", matrix(columns = list(count = 0)), "matrix_count_invalid"),
    list("a header that is a number", two_labels(7, "d"), "row_label_header_invalid"),
    list("a header that is a list", two_labels(list("a", "b"), "d"), "row_label_header_invalid"),
    list("header: No on a row label that is not the first", two_labels("a", FALSE), "row_label_header_position"),
    list(
      "more data-column labels required than matrix.columns.values lists",
      matrix(columns = list(values = list("S1", "S2"), count = list(min = 3))),
      "matrix_columns_count_unsatisfiable"
    ),
    list("a row key that is not a row label", matrix(rows = list(key = "NOPE")), "matrix_row_key_invalid"),
    list(
      "a key column declared nullable",
      mx_body(row_labels = list(list(id = "ID", type = "SAS Char", nullable = TRUE))), "matrix_key_nullable"
    ),
    list("a bound written as the text 1e3", matrix(cells = list(type = "SAS Num", range = list(min = "1e3"))), "matrix_number_text"),
    list(
      "a rule id that starts with .matrix:",
      mx_body(rules = list(list(id = ".matrix:mine", type = "col_unique", columns = "ID"))),
      "matrix_rule_id_reserved"
    ),
    list(
      "a row-label id with a space (the exact header text belongs under header)",
      mx_body(row_labels = list(list(id = "Sample ID", header = "", type = "SAS Char", nullable = FALSE))),
      "matrix_row_label_id_invalid"
    ),
    list("a range on a Char cell", matrix(cells = list(type = "SAS Char", range = list(min = 1))), "cell_range_type"),
    list("a range with min above max", matrix(cells = list(type = "SAS Int", range = list(min = 5, max = 1))), "cell_range_invalid"),
    list("infinite on an Int cell", matrix(cells = list(type = "SAS Int", infinite = TRUE)), "cell_finite_type"),
    list(
      "a rule naming a data column",
      mx_body(rules = list(list(id = "r", type = "col_unique", columns = "S1"))), "rule_column_undeclared"
    )
  )
  for (cs in cases) {
    qa_step(sprintf("%s is exactly one error, with its code", cs[[1]]), cs[[3]], sl_codes(cs[[2]]))
  }
})

# ---- the operands of a rule on a logical column -----------------------------------

test_that("OQ-SPEC-062 | an operand on an R logical column is true, false or one of eight spellings, any other is an error, and a range is refused | REQ-SPEC-036", {
  # Column FLAG of the type under test and a text column ID the rule consequence
  # sits on, so the type of FLAG is the only thing that varies.
  on_flag <- function(op, value, type = "R logical") {
    lint_dta(list(
      columns = list(list(id = "FLAG", type = type), list(id = "ID", type = "R character", length = 5)),
      rules = list(list(
        id = "r1", type = "col_condition",
        condition = list(FLAG = stats::setNames(list(value), op)),
        then = list(ID = list(empty = FALSE))
      ))
    ))
  }
  codes <- function(out) paste(out$code, out$severity, sep = ":")

  accepted <- list(TRUE, FALSE, "TRUE", "T", "true", "True", "FALSE", "F", "false", "False")
  for (op in c("equals", "not_equals")) {
    for (value in accepted) {
      qa_step(sprintf("%s %s is accepted", op, format(value)), character(0), codes(on_flag(op, value)))
    }
  }
  qa_step("in [T, false, True] is accepted", character(0), codes(on_flag("in", list("T", FALSE, "True"))))
  qa_step("not_in [F] is accepted", character(0), codes(on_flag("not_in", list("F"))))

  refused <- list("maybe", "yes", "1", " T", "T ", "tRuE", "NA", 1, 0, 2.5)
  for (op in c("equals", "not_equals")) {
    for (value in refused) {
      qa_step(
        sprintf("%s %s is one operand-type error", op, format(value)),
        "rule_condition_value_unfit:error", codes(on_flag(op, value))
      )
    }
  }
  qa_step(
    "a set holding one text that is no spelling is one error",
    "rule_condition_value_unfit:error", codes(on_flag("in", list("T", "maybe")))
  )
  qa_step(
    "so is a negated set",
    "rule_condition_value_unfit:error", codes(on_flag("not_in", list("maybe")))
  )

  # LIM-032: a numeric operator on the column reads TRUE as 1 and is not reported.
  qa_step("greater 0 is accepted", character(0), codes(on_flag("greater", 0)))

  # A range rule needs a number.
  qa_step(
    "a range rule on an R logical column is refused",
    "rule_range_non_numeric:error",
    codes(lint_dta(list(
      columns = list(list(id = "FLAG", type = "R logical")),
      rules = list(list(id = "r1", type = "col_range", columns = "FLAG", min = 0, max = 1))
    )))
  )

  # A YAML true or false is a logical value: right on a logical column, an error
  # beside any other type, SAS or R.
  for (type in c("R character", "R numeric", "SAS Char")) {
    qa_step(
      paste("an unquoted YAML true against", type, "is an error"),
      "rule_condition_value_unfit:error", codes(on_flag("equals", TRUE, type))
    )
  }

  # A specification with such an error is not built.
  columns <- list(
    DTAColumnSpec(id = "FLAG", type = "R logical"),
    DTAColumnSpec(id = "ID", type = "R character", length = 5)
  )
  rule_with <- function(value) {
    DTARuleColCondition(
      id = "r1", condition = list(FLAG = list(equals = value)),
      then = list(ID = list(empty = FALSE))
    )
  }
  refusal <- sl_refusal(DTAColumnSpecCollection(columns = columns, rules = list(rule_with("maybe"))))
  qa_check(
    "a collection whose rule compares the column with maybe is refused, naming the code",
    sl_has_code(refusal, "rule_condition_value_unfit")
  )
  qa_step(
    "while the same rule with T builds",
    NULL, sl_refusal(DTAColumnSpecCollection(columns = columns, rules = list(rule_with("T"))))
  )
})

test_that("OQ-SPEC-063 | the pattern operator in a rule condition is an error on an R logical column and accepted on R character and SAS Char | REQ-SPEC-037", {
  # Column FLAG of the type under test and a text column ID the rule consequence
  # sits on, so the type of FLAG is the only thing that varies.
  columns_for <- function(type) {
    list(
      DTAColumnSpec(id = "FLAG", type = type),
      DTAColumnSpec(id = "ID", type = "R character", length = 5)
    )
  }
  rule <- function() {
    DTARuleColCondition(
      id = "r1", condition = list(FLAG = list(pattern = "^T")),
      then = list(ID = list(empty = FALSE))
    )
  }
  body <- function(type) {
    list(
      columns = list(list(id = "FLAG", type = type), list(id = "ID", type = "R character", length = 5)),
      rules = list(list(
        id = "r1", type = "col_condition",
        condition = list(FLAG = list(pattern = "^T")),
        then = list(ID = list(empty = FALSE))
      ))
    )
  }
  codes <- function(out) paste(out$code, out$severity, sep = ":")

  qa_step(
    "pattern on an R logical column is one operand error",
    "rule_condition_operator_invalid:error", codes(lint_dta(body("R logical")))
  )
  for (type in c("R character", "SAS Char")) {
    qa_step(
      paste("pattern on", type, "is accepted"),
      character(0), codes(lint_dta(body(type)))
    )
  }

  # A specification with the error is not built; the same rule on text builds.
  refusal <- sl_refusal(DTAColumnSpecCollection(columns = columns_for("R logical"), rules = list(rule())))
  qa_check(
    "a collection whose rule applies pattern to the logical column is refused, naming the code",
    sl_has_code(refusal, "rule_condition_operator_invalid")
  )
  for (type in c("R character", "SAS Char")) {
    qa_step(
      paste("while the same rule on", type, "builds"),
      NULL, sl_refusal(DTAColumnSpecCollection(columns = columns_for(type), rules = list(rule())))
    )
  }
})

test_that("OQ-SPEC-068 | lint_dta reports a file name pattern that is not a regular expression instead of aborting | REQ-SPEC-040", {
  bad <- "lab_[0-9.csv" # the bracket never closes
  document <- function(first, pattern = TRUE, second = "^dm_.*[.]csv$") {
    ds <- function(id, filename) {
      list(
        id = id, type = "tabular",
        files = list(list(type = "csv", filename = filename, pattern = pattern)),
        columns = list(list(id = "A", type = "SAS Char"))
      )
    }
    list(datasets = if (is.null(second)) list(ds("ae", first)) else list(ds("ae", first), ds("dm", second)))
  }
  shape <- function(out) list(code = out$code, severity = out$severity, dataset = out$dataset, id = out$id)
  expected <- list(code = "file_pattern_invalid", severity = "error", dataset = "ae", id = bad)

  qa_step("one dataset: one error finding for the pattern", expected, shape(lint_dta(document(bad, second = NULL))))
  qa_step("two datasets: the same finding, no abort", expected, shape(lint_dta(document(bad))))
  qa_check("the finding names the pattern", grepl(bad, lint_dta(document(bad))$message, fixed = TRUE))

  among <- lint_dta(document(c("^ok_.*[.]csv$", bad), second = NULL))
  qa_step("of several patterns only the invalid one is named", c(TRUE, FALSE), c(grepl(bad, among$message, fixed = TRUE), grepl("^ok_", among$message, fixed = TRUE)))

  qa_step("a valid pattern raises no such finding", 0L, sum(lint_dta(document("^lab_[0-9]+[.]csv$"))$code == "file_pattern_invalid"))
  qa_step("a literal name is no regular expression", 0L, sum(lint_dta(document(bad, pattern = FALSE))$code == "file_pattern_invalid"))
  qa_step(
    "a malformed date mask stays date_pattern_invalid alone", "date_pattern_invalid",
    lint_dta(document("^ae_<<mmm>>[.]csv$", second = NULL))$code
  )

  path <- qa_tempdir()
  file <- file.path(path, "doc.yaml")
  yaml::write_yaml(document(bad), file)
  qa_step("a YAML file gives the same finding", "file_pattern_invalid", lint_dta(file)$code)
  strict <- tryCatch(lint_dta(file, strict = TRUE), error = function(e) e)
  qa_check("and strict mode refuses it with class dta_lint_error", inherits(strict, "dta_lint_error"))

  ds <- function(id, filename) {
    DTADataSetTabular(
      id = id, specs = create_example_DTAColumnSpecCollection(1),
      files = list(DTAFileCSV(filename, pattern = TRUE))
    )
  }
  dta <- DTA(datasets = list(ds("ae", bad), ds("dm", "^dm_.*[.]csv$")), metadata = create_example_DTAMetaData())
  from_object <- lint_dta(dta)
  qa_step(
    "a DTA object gives the same finding, for the dataset holding the pattern",
    list(code = "file_pattern_invalid", dataset = "ae"),
    as.list(from_object[from_object$code == "file_pattern_invalid", c("code", "dataset")])
  )
})

test_that("OQ-SPEC-075 | an operand YAML reads as true or false is an error on a column of no declared type, in a list and as a pattern | REQ-SPEC-036", {
  on_code <- function(op, value, type = NULL) {
    lint_dta(list(
      columns = list(
        c(list(id = "CODE"), if (!is.null(type)) list(type = type)),
        list(id = "ID", type = "SAS Char", length = 5)
      ),
      rules = list(list(
        id = "r1", type = "col_condition",
        condition = list(CODE = stats::setNames(list(value), op)),
        then = list(ID = list(empty = FALSE))
      ))
    ))
  }
  codes <- function(out) paste(out$code, out$severity, sep = ":")
  refused <- "rule_condition_value_unfit:error"
  for (op in c("equals", "not_equals", "pattern")) {
    qa_step(sprintf("%s false on a column without a type", op), refused, codes(on_code(op, FALSE)))
  }
  qa_step("in [false, U] on a column without a type", refused, codes(on_code("in", list(FALSE, "U"))))
  qa_step("not_in [U, true] on a SAS Char column", refused, codes(on_code("not_in", list("U", TRUE), "SAS Char")))
  qa_step("control: the quoted text N", character(0), codes(on_code("equals", "N")))
})
