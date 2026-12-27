# Reading and writing a specification. REQ-SPEC-001 .. REQ-SPEC-006,
# REQ-SPEC-014 .. REQ-SPEC-017, REQ-SPEC-025, REQ-SPEC-038, REQ-SPEC-039,
# REQ-SPEC-041 .. REQ-SPEC-044.
#
# The specification is the agreement between the two parties to a transfer.
# Everything the package later decides follows from how it was read, so a
# specification misread produces a check against rules nobody agreed to -- and
# that check looks entirely successful while it does it.

# What clinical_dta.yaml declares for its dataset, copied from the file by hand.
sy_ids <- c(
  "STUDYID", "VISIT", "AGE", "GENDER", "INCLUDE", "HEIGHT", "WEIGHT", "BMI",
  "STATUS", "CONSENT", "CONSENT_DATE", "AE_TERM", "SAE_TERM", "SUBJECT_ID"
)
sy_labels <- stats::setNames(c(
  "Study Identifier", "Visit", "Age", "Gender", "Include in analysis",
  "Height (cm)", "Weight (kg)", "Body Mass Index", "Visit Status",
  "Consent Given", "Consent Date", "Adverse Event Term",
  "Serious Adverse Event Term", "Subject Identifier"
), sy_ids)
sy_descriptions <- stats::setNames(c(
  "Unique study ID", "Visit code", "Age in years", "Gender of subject",
  "Flag for inclusion", "Height in centimeters", "Weight in kilograms",
  "Calculated BMI", "Status of visit", "Consent status", "Date of consent",
  "Adverse event term", "Serious adverse event term", "Unique subject ID"
), sy_ids)
# Each rule as the file writes it: what it applies to, its limits and outcome.
sy_grouped <- function(description, conditions, constraint, if_name, then_name) {
  list(
    type = "group_condition", description = description, group_by = "SUBJECT_ID",
    conditions = conditions,
    constraints = list(list(
      id = constraint, type = "requires", "if" = if_name, then = then_name,
      if_scope = "any", then_scope = "all"
    ))
  )
}
sy_when <- function(column, value, then) {
  list(type = "col_condition", condition = stats::setNames(list(list(equals = value)), column), then = then)
}
sy_bodies <- list(
  rule_equal_example = sy_when("VISIT", "V03", list(STATUS = list(equals = "COMPLETED"))),
  rule_unequal_example = sy_when("VISIT", "V03", list(STATUS = list(not_equals = "DROPPED"))),
  rule_range_example = list(type = "col_range", columns = "AGE", min = 18, max = 65),
  rule_dependency_example = sy_when("CONSENT", "YES", list(CONSENT_DATE = list(empty = FALSE))),
  rule_unique_example = list(type = "col_unique", columns = c("SUBJECT_ID", "VISIT")),
  check_col_condition_example = sy_when("VISIT", "V03", list(
    STATUS = list(equals = "COMPLETED"),
    VISIT = list(`in` = c("V03", "EOT")),
    AGE = list(min = 10, max = 100),
    WEIGHT = list(greater_equal = 5)
  )),
  group_condition_pass_example = sy_grouped(
    "Grouped pass showcase - every row with a visit must have status",
    list(
      c_has_visit = list(VISIT = list(empty = FALSE)),
      c_has_status = list(STATUS = list(empty = FALSE))
    ),
    "visit_requires_status", "c_has_visit", "c_has_status"
  ),
  group_condition_fail_example = sy_grouped(
    "Grouped fail showcase - consented records need a consent date",
    list(
      c_consent_yes = list(CONSENT = list(equals = "YES")),
      c_consent_date_present = list(CONSENT_DATE = list(empty = FALSE))
    ),
    "consent_requires_date_grouped", "c_consent_yes", "c_consent_date_present"
  )
)
# A loaded rule in the same shape: unset parts left out, numbers as doubles.
sy_plain <- function(x) {
  if (is.list(x)) {
    return(lapply(Filter(Negate(is.null), x), sy_plain))
  }
  if (is.numeric(x)) as.numeric(x) else x
}
sy_rule_contents <- function(rules) {
  contents <- lapply(unname(rules), function(r) {
    parts <- S7::props(r)
    sy_plain(parts[names(parts) != "id"])
  })
  stats::setNames(contents, vapply(unname(rules), function(r) r@id, character(1)))
}

test_that("OQ-SPEC-001 | the shipped specification reads into a complete transfer object | REQ-SPEC-001", {
  dta <- read_dta_from_yaml(qa_example_path("clinical_dta.yaml"))

  qa_check("a transfer object is built", inherits(dta, "DTAtools::DTA"))
  qa_step(
    "it carries the dataset the specification names",
    "clinical_data", names(datasets(dta))
  )

  ds <- dta[["clinical_data"]]
  qa_check("the dataset is tabular", inherits(ds, "DTAtools::DTADataSetTabular"))
  # The three descriptive fields are separate: the id keys the dataset, the
  # name is the label a reader sees, and the description is the long text.
  lead <- "Subject-level clinical observations for the study,"
  qa_step(
    "it carries the id, the label and the long description the specification gives",
    list(id = "clinical_data", name = "Clinical data table", description_starts = lead),
    list(id = ds@id, name = ds@name, description_starts = substr(ds@description, 1, nchar(lead)))
  )
  qa_step(
    "it carries the file handler the file declares",
    "clinical_data.*.csv$", unname(vapply(files(ds), function(h) h@filename, character(1)))
  )
  qa_step("it carries the column specifications, in file order", sy_ids, names(columns(ds)))
  qa_step(
    "each with the label and the description the file gives it",
    list(label = sy_labels, description = sy_descriptions),
    list(
      label = vapply(columns(ds), function(c) c@label, character(1)),
      description = vapply(columns(ds), function(c) c@description, character(1))
    )
  )
  qa_step(
    "it carries the rules, with their limits and outcomes, in file order",
    sy_bodies, sy_rule_contents(rules(specs(ds)))
  )
  qa_step(
    "and the transfer carries the metadata the file declares",
    list(title = "Clinical Data Specification", version = "0.1"),
    list(title = metadata(dta)@title, version = metadata(dta)@version)
  )
})

test_that("OQ-SPEC-002 | a single-dataset specification reads on its own | REQ-SPEC-002", {
  ds <- read_dataset_from_yaml(qa_example_path("gf_dataset.yaml"))

  qa_check("a dataset is built", inherits(ds, "DTAtools::DTADataSet"))
  qa_step("with the id the specification gives", "gf_data_specs_pattern", ds@id)
  qa_step("and the label the specification gives", "Genomic Findings data table", ds@name)
  qa_step(
    "and with the column specifications the file declares",
    c(
      "STUDYID", "DOMAIN", "SUBJIDN", "GFGRPID", "GFREFID", "GFTESTCD", "GFTEST",
      "GFTSTDTL", "GFCAT", "GFORRES", "GFORRESU", "GFORREF", "GFRESCAT",
      "GFGENREF", "GFSYM", "GFGENLOC", "GFGENSR", "GFSEQID", "GFPVRID", "GFSTAT",
      "GFREASND", "GFNAM", "GFSPEC", "MATRIX", "GFMETHOD", "GFANMETH", "VISIT",
      "GFDTC", "GFTPT", "GFTPTREF", "GFTPTNUM", "GFSIGDTL", "SWVER"
    ),
    names(specs(ds))
  )
  # The file writes "GFORRES must have a range"; a rule read from YAML has the
  # spaces of its id written as underscores (REQ-SPEC-033).
  qa_step(
    "its rules",
    c(
      "check_equals", "unequal_check", "unique_check", "GFORRES_must_have_a_range",
      "dependency_check", "mutual_exclusivity_check", "overlap_check"
    ),
    unname(vapply(rules(specs(ds)), function(r) r@id, character(1)))
  )
  qa_step(
    "and its file handler",
    "gf_data_small_smirna.tsv", unname(vapply(files(ds), function(h) h@filename, character(1)))
  )
})

test_that("OQ-SPEC-003 | a column specification file reads into a collection | REQ-SPEC-003", {
  # A columns-rooted file, which is how a shared column dictionary is written
  # for reuse across transfers. It is a different document from the transfer
  # specification, and this reader takes only the former.
  dir <- qa_tempdir()
  path <- file.path(dir, "columns.yaml")
  writeLines(
    c(
      "columns:",
      "  SUBJID:",
      "    id: SUBJID",
      "    type: SAS Char",
      "    length: 8",
      "    nullable: false",
      "  AGE:",
      "    id: AGE",
      "    type: SAS Num",
      "    nullable: true"
    ),
    path
  )
  collection <- import_specs_from_yaml(path)

  qa_check("a collection is built", inherits(collection, "DTAtools::DTAColumnSpecCollection"))
  qa_step("carrying the columns the file names", c("SUBJID", "AGE"), names(collection))
  qa_step(
    "each column is keyed by its own identifier",
    TRUE,
    all(vapply(
      names(collection),
      function(id) identical(colspec(collection, id)@id, id),
      logical(1)
    ))
  )
  qa_step(
    "and each keeps its declared nullability",
    c(SUBJID = FALSE, AGE = TRUE),
    c(
      SUBJID = colspec(collection, "SUBJID")@nullable,
      AGE = colspec(collection, "AGE")@nullable
    )
  )

  # A transfer specification is not a column dictionary, and the reader says so
  # rather than returning an empty collection that would check nothing.
  transfer <- qa_example_path("clinical_dta.yaml")
  qa_check(
    "a transfer specification is rejected by this reader",
    inherits(tryCatch(import_specs_from_yaml(transfer), error = function(e) e), "condition")
  )
})

test_that("OQ-SPEC-004 | the parsed form of a specification builds the same object | REQ-SPEC-004", {
  path <- qa_example_path("clinical_dta.yaml")
  parsed <- yaml::read_yaml(path)
  entry <- parsed$datasets[[1]]

  # What the file declares, written out by hand: comparing the two readers with
  # each other alone would pass with whatever both of them lost.
  by_id <- function(x) stats::setNames(x, sy_ids)
  declared <- list(
    type = by_id(c(
      "SAS Char", "SAS Char", "SAS Num", "SAS Char", "SAS Char", "SAS Num",
      "SAS Num", "SAS Num", "SAS Char", "SAS Char", "SAS Char", "SAS Char",
      "SAS Char", "SAS Char"
    )),
    nullable = by_id(sy_ids %in% c("INCLUDE", "STATUS", "CONSENT", "CONSENT_DATE", "AE_TERM", "SAE_TERM")),
    length = by_id(c(10, 12, NA, NA, 1, rep(NA, 9))),
    values = list(
      STUDYID = "1234-5678",
      VISIT = c("V01", "V02", "V03", "EOT"),
      GENDER = c("Male", "Female", "Other"),
      INCLUDE = c("Y", "N"),
      STATUS = c("COMPLETED", "DROPPED", "PENDING"),
      CONSENT = c("YES", "NO")
    ),
    label = sy_labels,
    description = sy_descriptions,
    rules = sy_bodies
  )
  handler <- list(filename = "clinical_data.*.csv$", pattern = TRUE, min = 1, max = 1, csv = TRUE)

  described <- function(collection) {
    columns <- stats::setNames(
      lapply(names(collection), function(id) colspec(collection, id)),
      names(collection)
    )
    with_values <- Filter(function(column) length(column@values) > 0, columns)
    list(
      type = vapply(columns, function(c) paste(c@structure@backend, c@structure@type), character(1)),
      nullable = vapply(columns, function(c) c@nullable, logical(1)),
      length = vapply(
        columns,
        function(c) if (is.null(c@structure@length)) NA_real_ else as.numeric(c@structure@length),
        numeric(1)
      ),
      values = lapply(with_values, function(c) as.character(unlist(c@values))),
      label = vapply(columns, function(c) c@label, character(1)),
      description = vapply(columns, function(c) c@description, character(1)),
      rules = sy_rule_contents(rules(collection))
    )
  }
  handlers <- function(x) {
    lapply(unname(x), function(h) {
      list(
        filename = h@filename, pattern = h@pattern,
        min = as.numeric(h@min_number_of_files), max = as.numeric(h@max_number_of_files),
        csv = inherits(h, "DTAtools::DTAFileCSV")
      )
    })
  }

  from_file <- read_dta_from_yaml(path)[["clinical_data"]]
  from_list <- dta_from_list(parsed)[["clinical_data"]]
  from_entry <- dta_dataset_from_list(entry)

  built <- list(
    "read_dta_from_yaml()" = from_file,
    "dta_from_list()" = from_list,
    "dta_dataset_from_list()" = from_entry
  )
  for (reader in names(built)) {
    qa_step(
      paste(reader, "builds the columns and rules the file declares"),
      declared, described(specs(built[[reader]]))
    )
    qa_step(
      paste(reader, "builds the file handler the file declares"),
      list(handler), handlers(files(built[[reader]]))
    )
  }

  qa_step(
    "specs_from_list() builds the same columns and rules from the parsed entry",
    declared, described(specs_from_list(entry$columns, entry$rules))
  )
  qa_step(
    "dta_file_handlers_from_list() builds the same file handler",
    list(handler), handlers(dta_file_handlers_from_list(entry$files))
  )
})

test_that("OQ-SPEC-005 | an unreadable specification raises rather than half-loading | REQ-SPEC-005", {
  dir <- qa_tempdir()
  put <- function(name, lines) {
    path <- file.path(dir, name)
    writeLines(lines, path)
    path
  }
  # The outcome of a read: the condition it raised, or the object it returned.
  read <- function(expr) tryCatch(expr, error = function(e) e)
  # The class of a refusal and the words that say what is wrong. Each word is
  # something the case itself wrote into the file, or a lint code the
  # documentation of lint_dta() lists.
  refused <- function(result, class, words) {
    text <- if (inherits(result, "condition")) paste(conditionMessage(result), collapse = " ") else ""
    inherits(result, class) && all(vapply(words, grepl, logical(1), x = text, fixed = TRUE))
  }

  # A file that is not YAML at all.
  broken <- put("broken.yaml", c("datasets: [", "  this is not: valid: yaml:"))
  qa_check(
    "malformed YAML is refused as unreadable, naming the file",
    refused(read(read_dta_from_yaml(broken)), "dta_lint_error", c("yaml_unreadable", "broken.yaml"))
  )

  # A file that parses but describes nothing the package can use.
  unknown <- put("empty.yaml", "something_else: true")
  qa_check(
    "a document of unknown keys is refused, naming the key",
    refused(read(read_dta_from_yaml(unknown)), "dta_lint_error", c("document_field_unknown", "something_else"))
  )

  # The dangerous outcome: a specification that is half right. Yielding an
  # object here would run the checks it did describe, report success, and the
  # ones it lost would never be missed. The control is the same file without
  # the misspelt key.
  whole <- c(
    "datasets:",
    "  - id: ae",
    "    type: tabular",
    "    files: {filename: ae.csv, type: csv}",
    "    columns:",
    "      USUBJID: {id: USUBJID, type: SAS Char}"
  )
  control <- read(read_dta_from_yaml(put("whole.yaml", whole)))
  qa_step("the control file reads, with its one dataset", "ae", names(datasets(control)))
  half <- put("half.yaml", c(whole, "dataset:", "  - id: dm"))
  qa_check(
    "a misspelt second key refuses the whole file instead of yielding the part that was read",
    refused(read(read_dta_from_yaml(half)), "dta_lint_error", c("document_field_unknown", "'dataset'"))
  )

  qa_check(
    "a path that does not exist is refused as not found, naming the path",
    refused(read(read_dta_from_yaml(file.path(dir, "does-not-exist.yaml"))), "dta_file_not_found", "does-not-exist.yaml")
  )

  # The column specification reader, which covers the same requirement.
  qa_check(
    "a column file that is not YAML is refused, naming the file and the line",
    refused(
      read(import_specs_from_yaml(put("broken-columns.yaml", c("columns: [", "  this is not: valid: yaml:")))),
      "error", c("broken-columns.yaml", "line 2")
    )
  )
  qa_check(
    "a misspelt column key is refused, naming it",
    refused(
      read(import_specs_from_yaml(put("typo.yaml", c("columns:", "  A:", "    id: A", "    type: SAS Char", "    lenght: 3")))),
      "dta_lint_error", c("column_spec_invalid", "lenght")
    )
  )
  qa_check(
    "a column file that does not exist is refused as not found, naming the path",
    refused(read(import_specs_from_yaml(file.path(dir, "no-columns.yaml"))), "dta_file_not_found", "no-columns.yaml")
  )
})

test_that("OQ-SPEC-006 | a code written with leading zeros stays text | REQ-SPEC-006", {
  dir <- qa_tempdir()
  path <- file.path(dir, "codes.yaml")

  # YAML would read a bare 007 as the number seven. A specification that lost
  # the leading zeros would then permit "7" and reject "007", which is the
  # opposite of what was written -- and every delivery using the real code
  # would fail for a reason nobody could see in the specification.
  writeLines(
    c(
      "columns:",
      "  CODE:",
      "    id: CODE",
      "    type: SAS Char",
      "    length: 3",
      "    nullable: false",
      "    values:",
      '      - "007"',
      '      - "010"'
    ),
    path
  )
  collection <- import_specs_from_yaml(path)

  qa_step(
    "the permitted values keep the text they were written with",
    c("007", "010"),
    as.character(colspec(collection, "CODE")@values)
  )
  qa_step(
    "a column built directly keeps them too",
    c("007", "010"),
    as.character(DTAColumnSpec(id = "CODE", type = "SAS Char", values = c("007", "010"))@values)
  )

  # Unquoted, YAML itself types the value as a number before the package sees
  # it (DTA_YAML_GUIDE.md, "Quote anything that must stay text"). The package
  # cannot recover the text; what it must not do is take it silently.
  warnings_of <- function(name, type, lines) {
    file <- file.path(dir, name)
    writeLines(c("columns:", "  CODE:", "    id: CODE", paste("    type:", type), "    values:", lines), file)
    said <- character(0)
    withCallingHandlers(
      import_specs_from_yaml(file),
      warning = function(w) {
        said <<- c(said, gsub("[[:space:]]+", " ", conditionMessage(w)))
        invokeRestart("muffleWarning")
      }
    )
    said
  }
  bare <- warnings_of("unquoted.yaml", "SAS Char", c("      - 7", "      - 10"))
  qa_step(
    "unquoted values on a text column raise one warning, naming the column and that they are numbers",
    list(warnings = 1L, column = TRUE, numbers = TRUE),
    list(warnings = length(bare), column = any(grepl("CODE", bare, fixed = TRUE)), numbers = any(grepl("numbers", bare, fixed = TRUE)))
  )
  mixed <- warnings_of("mixed.yaml", "SAS Char", c("      - 1.10", '      - "A"'))
  qa_step(
    "one unquoted number beside quoted text is not taken silently either",
    list(warnings = 1L, column = TRUE),
    list(warnings = length(mixed), column = any(grepl("CODE", mixed, fixed = TRUE)))
  )
  # KNOWN DEFECT, pinned rather than endorsed (LIM-046): YAML reads 1.10 as
  # the number 1.1, so its trailing zero is gone.
  qa_step(
    "the spelling of that number is not recovered",
    c("1.1", "A"),
    suppressWarnings(as.character(colspec(import_specs_from_yaml(file.path(dir, "mixed.yaml")), "CODE")@values))
  )
  numbers <- c("      - 0", "      - 10", "      - -3", "      - 0.5", "      - 2147483647")
  qa_step(
    "the control, a numeric column with unquoted decimal numbers, raises none",
    0L, length(warnings_of("numeric.yaml", "SAS Num", numbers))
  )
  qa_step(
    "and they are read as those numbers",
    c(0, 10, -3, 0.5, 2147483647),
    as.numeric(colspec(import_specs_from_yaml(file.path(dir, "numeric.yaml")), "CODE")@values)
  )

  # YAML 1.1 would read 007 as seven, 010 as eight (octal), 0x1F as 31, +5 as 5
  # and the next two as missing; 1,234.5, 1.0e+400 and 1.0e-400 are missing too, and
  # 2^53 + 1 written with .0 is 2^53. None of them loads, on a text column or on
  # a numeric one.
  for (written in c("007", "010", "0x1F", "+5", "2147483648", "1,000", "1,234.5", "1.0e+400", "1.0e-400", "9007199254740993.0")) {
    for (type in c("SAS Char", "SAS Num")) {
      file <- file.path(dir, "rewritten.yaml")
      writeLines(c(
        "columns:", "  CODE:", "    id: CODE", paste("    type:", type),
        "    values:", paste("      -", written)
      ), file)
      findings <- suppressWarnings(lint_dta(file))
      loaded <- tryCatch(
        {
          suppressWarnings(import_specs_from_yaml(file))
          "loaded"
        },
        dta_lint_error = function(e) "refused"
      )
      qa_step(
        paste("an unquoted", written, "on a", type, "column is reported and refused"),
        list(errors = "yaml_value_rewritten", load = "refused"),
        list(
          errors = findings$code[findings$severity == "error" & findings$code == "yaml_value_rewritten"],
          load = loaded
        )
      )
    }
  }
})

test_that("OQ-SPEC-077 | an unquoted number against a text column in a rule is warned about, member by member | REQ-SPEC-006", {
  dir <- qa_tempdir()
  findings <- function(operand, values = NULL) {
    file <- file.path(dir, "operand.yaml")
    writeLines(c(
      "columns:", "  - id: V", "    type: SAS Char", "    nullable: false", values,
      "rules:", "  - id: r", "    type: col_condition",
      "    condition: {V: {empty: false}}", paste0("    then: {V: {", operand, "}}")
    ), file)
    paste(lint_dta(file)$severity, lint_dta(file)$code)
  }
  warned <- "warning rule_condition_value_unfit"
  listed <- "    values: ['1.10', '1.2']"
  qa_step("a decimal is warned about where the column lists values", warned, findings("not_equals: 1.10", listed))
  qa_step("and as a member of a list beside text", warned, findings("not_in: [1.10, 'A']"))
  qa_step("a whole number is warned about without a list of values", warned, findings("not_equals: 5"))
  qa_step("and not with one", character(0), findings("not_in: [1, 2]", "    values: ['1', '2']"))
  qa_step("-0 is not refused", character(0), grep("yaml_value_rewritten", findings("not_equals: -0"), value = TRUE))
})

test_that("OQ-SPEC-020 | a specification survives a round trip through YAML | REQ-SPEC-014", {
  dir <- qa_tempdir()
  original <- DTAColumnSpecCollection(
    columns = list(
      SUBJID = DTAColumnSpec(
        id = "SUBJID", type = "SAS Char", length = 8, nullable = FALSE,
        pattern = "^S[0-9]{7}$"
      ),
      SEX = DTAColumnSpec(
        id = "SEX", type = "SAS Char", length = 1, nullable = FALSE,
        values = c("M", "F")
      ),
      CODE = DTAColumnSpec(
        id = "CODE", type = "SAS Char", length = 3, nullable = TRUE,
        values = c("007", "010")
      ),
      AGE = DTAColumnSpec(id = "AGE", type = "SAS Num", nullable = TRUE)
    )
  )

  path <- file.path(dir, "roundtrip.yaml")
  write_columns_to_yaml(original, file = path)
  restored <- import_specs_from_yaml(path)

  qa_step(
    "the same columns come back",
    names(original), names(restored)
  )
  # Written down from the constructor calls above.
  declared <- list(
    SUBJID = list(type = "Char", backend = "SAS", length = 8, nullable = FALSE, values = character(0), pattern = "^S[0-9]{7}$"),
    SEX = list(type = "Char", backend = "SAS", length = 1, nullable = FALSE, values = c("M", "F"), pattern = NA_character_),
    CODE = list(type = "Char", backend = "SAS", length = 3, nullable = TRUE, values = c("007", "010"), pattern = NA_character_),
    AGE = list(type = "Num", backend = "SAS", length = NA_real_, nullable = TRUE, values = character(0), pattern = NA_character_)
  )
  for (id in names(declared)) {
    after <- colspec(restored, id)
    qa_step(
      sprintf("column %s keeps its type, length, nullability, permitted values and pattern", id),
      declared[[id]],
      list(
        type = after@structure@type,
        backend = after@structure@backend,
        length = as.numeric(after@structure@length %||% NA_real_),
        nullable = after@nullable,
        values = as.character(after@values %||% character(0)),
        pattern = as.character(after@pattern %||% NA_character_)
      )
    )
  }

  # The leading-zero case again, this time through the writer: a specification
  # that loses it on the way out describes a different column than the one
  # agreed.
  qa_step(
    "and a code with leading zeros survives being written and read",
    c("007", "010"), as.character(colspec(restored, "CODE")@values)
  )
})

test_that("OQ-SPEC-021 | a specification written to JSON parses and describes the same columns | REQ-SPEC-015", {
  dir <- qa_tempdir()
  collection <- DTAColumnSpecCollection(
    columns = list(
      ID = DTAColumnSpec(id = "ID", type = "SAS Char", length = 8, nullable = FALSE),
      AGE = DTAColumnSpec(id = "AGE", type = "SAS Num", nullable = TRUE)
    ),
    rules = list(DTARuleColRange(id = "age_range", columns = "AGE", range = c(18, 70)))
  )
  path <- file.path(dir, "columns.json")
  write_columns_to_json(collection, file = path)

  qa_check("the file parses as JSON", jsonlite::validate(paste(readLines(path), collapse = "\n")))
  back <- import_specs_from_json(path)
  qa_step("read back, it has the same columns", c("ID", "AGE"), names(back))
  qa_step(
    "with the same types, lengths and nullability",
    list(types = c("Char", "Num"), length = 8, nullable = c(FALSE, TRUE)),
    list(
      types = vapply(c("ID", "AGE"), function(id) colspec(back, id)@structure@type, character(1), USE.NAMES = FALSE),
      length = as.numeric(colspec(back, "ID")@structure@length),
      nullable = vapply(c("ID", "AGE"), function(id) colspec(back, id)@nullable, logical(1), USE.NAMES = FALSE)
    )
  )
  qa_step("and one rule", 1L, length(rules(back)))
  rule <- rules(back)[[1]]
  qa_step(
    "the same one, on the same column with the same bounds",
    list(id = "age_range", range_rule = TRUE, columns = "AGE", bounds = c(18, 70)),
    list(
      id = rule@id, range_rule = S7::S7_inherits(rule, DTARuleColRange),
      columns = as.character(unlist(rule@columns)), bounds = as.numeric(c(rule@min, rule@max))
    )
  )
})

test_that("OQ-SPEC-022 | a column renders as a JSON Schema fragment, and a collection as the schema of its rows | REQ-SPEC-016 REQ-SPEC-017", {
  bounded <- DTAColumnSpec(
    id = "ID", type = "SAS Char", length = 8, nullable = FALSE,
    pattern = "^S[0-9]{7}$"
  )
  schema <- as_json_schema(bounded)

  qa_check("a schema fragment is produced", is.list(schema))
  qa_step(
    "it names the type, the maximum length and the pattern",
    c("type", "maxLength", "pattern"), names(schema)
  )
  # The two contributors return the bare values the fragment is assembled from,
  # not fragments of their own.
  qa_step(
    "the length contributor yields the declared length",
    8, as.numeric(as_json_schema_length(bounded))
  )
  qa_step(
    "and the declared length reaches the fragment",
    8, as.numeric(schema$maxLength)
  )

  # Nullability decides whether an absent value is a violation, so it has to
  # reach the schema. A non-nullable column that admitted null would accept
  # every gap in the delivery.
  qa_step(
    "a non-nullable column is typed as a plain string",
    "string", as.character(unlist(as_json_schema_type(bounded)))
  )
  nullable <- DTAColumnSpec(id = "OPT", type = "SAS Char", length = 8, nullable = TRUE)
  qa_step(
    "while a nullable one does",
    TRUE, "null" %in% unlist(as_json_schema_type(nullable))
  )

  coded <- DTAColumnSpec(
    id = "SEX", type = "SAS Char", length = 1, nullable = FALSE,
    values = c("M", "F")
  )
  qa_step(
    "a codelist reaches the schema as its permitted values",
    c("M", "F"), as.character(unlist(as_json_schema(coded)$enum))
  )

  whole <- jsonlite::fromJSON(
    as_json_schema(DTAColumnSpecCollection(columns = list(bounded, coded))),
    simplifyVector = FALSE
  )
  qa_step("a collection is an array of objects", c("array", "object"), c(whole$type, whole$items$type))
  qa_step("each requires the declared columns", list("ID", "SEX"), whole$items$required)
  qa_step("and holds no other", FALSE, whole$items$additionalProperties)

  # matrix_dta.yaml declares two row labels for gene_counts; the samples of the
  # delivery are data columns, which the labels do not declare.
  matrix_specs <- read_dta_from_yaml(
    system.file("extdata", "matrix_dta.yaml", package = "DTAtools")
  )[["gene_counts"]]@specs
  open <- jsonlite::fromJSON(as_json_schema(matrix_specs, additional_columns = TRUE), simplifyVector = FALSE)
  qa_step("additional_columns = TRUE leaves room for the data columns of a matrix", TRUE, open$items$additionalProperties)
  qa_step("and still requires its row labels", list("GENE_ID", "GENE_NAME"), open$items$required)
  said <- tryCatch(
    {
      as_json_schema(matrix_specs)
      "no warning"
    },
    dta_schema_data_columns_refused = function(w) "warned"
  )
  qa_step("without it the caller is told that the data columns are refused", "warned", said)
})

test_that("OQ-SPEC-046 | a dataset entry without an id is refused | REQ-SPEC-025", {
  dir <- qa_tempdir()
  column <- c(
    "    columns:",
    "      - id: ID",
    "        type: SAS Char",
    "        length: 8",
    "        nullable: false"
  )
  refusal <- function(expr) {
    err <- tryCatch(expr, error = function(e) e)
    if (!inherits(err, "error")) {
      return(NA_character_)
    }
    gsub("[[:space:]]+", " ", conditionMessage(err))
  }

  # `name` is the human-readable label, never the identifier: an entry that
  # carries only a name must not be keyed by its label.
  qa_check(
    "a list with a name and a type but no id is refused, naming the missing id",
    grepl("needs an `id`", refusal(dta_dataset_from_list(list(name = "dm", type = "tabular"))), fixed = TRUE)
  )

  single <- file.path(dir, "no_id_dataset.yaml")
  writeLines(
    c("name: Demographics", "type: tabular", "columns:", "  - id: ID", "    type: SAS Char", "    length: 8", "    nullable: false"),
    single
  )
  qa_check(
    "a single dataset file without an id is refused",
    grepl("dataset_id_missing", refusal(read_dataset_from_yaml(single)), fixed = TRUE)
  )

  mixed <- file.path(dir, "mixed.yaml")
  writeLines(
    c(
      "metadata:",
      "  title: One entry lacks an id",
      '  version: "1"',
      "datasets:",
      "  - id: lb_current",
      "    type: tabular",
      "    name: Laboratory results",
      column,
      "  - name: Demographics",
      "    type: tabular",
      column
    ),
    mixed
  )
  qa_check(
    "a specification with one id-less entry among valid ones is refused as a whole",
    grepl("dataset_id_missing", refusal(read_dta_from_yaml(mixed)), fixed = TRUE)
  )

  current <- file.path(dir, "current.yaml")
  writeLines(
    c(
      "metadata:",
      "  title: Current shape",
      '  version: "1"',
      "datasets:",
      "  - id: lb_current",
      "    type: tabular",
      "    name: Laboratory results",
      "    description: Long free text about the laboratory results.",
      column
    ),
    current
  )
  dta <- read_dta_from_yaml(current)
  qa_step(
    "an entry that has an id keeps its id, name and description unchanged",
    list(
      id = "lb_current", name = "Laboratory results",
      description = "Long free text about the laboratory results."
    ),
    list(
      id = dta[["lb_current"]]@id, name = dta[["lb_current"]]@name,
      description = dta[["lb_current"]]@description
    )
  )
})

# ---- a specification is read strictly ----------------------------------------
#
# A key the reader does not know is an error that names it. It is never read as
# another key, as a default, or as nothing: a constraint dropped without a word
# reads as a delivery that satisfied it.

sy_cond <- function(expr) {
  tryCatch(
    {
      force(expr)
      NULL
    },
    error = function(e) e
  )
}

sy_file_dataset <- function(...) {
  list(id = "report", type = "file", files = list(type = "any", filename = "report.pdf"), ...)
}

test_that("OQ-SPEC-064 | a file dataset that declares columns or rules is refused when it is built | REQ-SPEC-038", {
  columns <- list(list(id = "ID", type = "SAS Char", length = 8))
  rules <- list(list(id = "u", type = "col_unique", columns = "ID"))
  files <- list(type = "any", filename = "report.pdf")

  qa_check(
    "columns on a file dataset is refused with the class dta_file_columns_key",
    inherits(sy_cond(DTADataSetFactory("file", id = "report", files = files, columns = columns)), "dta_file_columns_key")
  )
  qa_check(
    "rules on a file dataset is refused with the class dta_file_rules_key",
    inherits(sy_cond(DTADataSetFactory("file", id = "report", files = files, rules = rules)), "dta_file_rules_key")
  )
  qa_check(
    "the same refusal reaches a dataset built from a list, as a YAML file is",
    inherits(sy_cond(dta_dataset_from_list(sy_file_dataset(columns = columns))), "dta_file_columns_key")
  )

  qa_check(
    "an empty columns and an empty rules declare nothing, and a file dataset accepts them",
    inherits(
      DTADataSetFactory("file", id = "report", files = files, columns = list(), rules = list()),
      "DTAtools::DTADataSetFile"
    )
  )

  # The control: the same keys on a tabular dataset, whose files must be readable.
  tabular <- DTADataSetFactory(
    "tabular",
    id = "t", files = list(type = "csv", filename = "t.csv"), columns = columns, rules = rules
  )
  qa_step(
    "a tabular dataset keeps the one column and the one rule it declares",
    list(columns = "ID", rules = 1L),
    list(columns = names(specs(tabular)), rules = length(rules(specs(tabular))))
  )
})

test_that("OQ-SPEC-065 | lint_dta() reports columns and rules on a file dataset and a document carrying either is not read | REQ-SPEC-038", {
  dir <- qa_tempdir()
  header <- c("id: report", "type: file", "files:", "  type: any", "  filename: report.pdf")
  write <- function(name, extra = character()) {
    path <- file.path(dir, name)
    writeLines(c(header, extra), path)
    path
  }
  columns <- write("file_columns.yaml", c("columns:", "  - id: ID", "    type: SAS Char", "    length: 8"))
  rules <- write("file_rules.yaml", c("rules:", "  - id: u", "    type: col_unique", "    columns: ID"))
  both <- write("file_both.yaml", c(
    "columns:", "  - id: ID", "    type: SAS Char", "    length: 8",
    "rules:", "  - id: u", "    type: col_unique", "    columns: ID"
  ))
  clean <- write("file_clean.yaml")

  qa_step("columns alone is one finding, file_columns_key", "file_columns_key", lint_dta(columns)$code)
  qa_step("rules alone is one finding, file_rules_key", "file_rules_key", lint_dta(rules)$code)
  qa_step(
    "both are two findings, one each, all errors",
    list(codes = c("file_columns_key", "file_rules_key"), severities = c("error", "error")),
    list(codes = sort(lint_dta(both)$code), severities = lint_dta(both)$severity)
  )
  qa_step("a file dataset that declares neither lints clean", 0L, nrow(lint_dta(clean)))

  qa_check(
    "a dataset file carrying columns is not read",
    inherits(sy_cond(read_dataset_from_yaml(columns)), "dta_lint_error")
  )
  qa_check(
    "a dataset file carrying rules is not read",
    inherits(sy_cond(read_dataset_from_yaml(rules)), "dta_lint_error")
  )
  qa_step("while the clean file dataset is read", "report", read_dataset_from_yaml(clean)@id)

  # The same file dataset inside a document, as a transfer specification is written.
  document <- function(name, dataset_lines) {
    path <- file.path(dir, name)
    writeLines(
      c(
        "metadata:", "  title: A file dataset", "  version: \"1\"",
        "datasets:", paste0("  - ", dataset_lines[1]), paste0("    ", dataset_lines[-1])
      ),
      path
    )
    path
  }
  in_document <- document("doc_columns.yaml", c(
    header, "columns:", "  - id: ID", "    type: SAS Char", "    length: 8"
  ))
  qa_check(
    "a document whose file dataset declares columns is not read",
    inherits(sy_cond(read_dta_from_yaml(in_document)), "dta_lint_error")
  )
  qa_step(
    "while the same document with a file dataset that declares neither is read",
    "report",
    names(datasets(read_dta_from_yaml(document("doc_clean.yaml", header))))
  )
})

test_that("OQ-SPEC-066 | a column key that is not exactly an allowed key is refused, naming it and listing the allowed keys | REQ-SPEC-039", {
  allowed <- c(
    "id", "label", "type", "format", "length", "nullable", "pattern",
    "values", "examples", "description", "colclass"
  )
  refused <- function(...) {
    sy_cond(specs_from_list(list(list(id = "A", type = "SAS Char", ...))))
  }

  typo <- refused(exmaples = "x")
  qa_check("a misspelt key is refused with the class dta_column_unknown_field", inherits(typo, "dta_column_unknown_field"))
  qa_step("the condition names the misspelt key", "exmaples", typo$keys)
  qa_step(
    "and the message lists every allowed key",
    setNames(rep(TRUE, length(allowed)), allowed),
    vapply(allowed, function(key) grepl(key, conditionMessage(typo), fixed = TRUE), logical(1))
  )

  # R completes a name from its first letters; the specification does not.
  for (abbreviated in c("example", "desc", "null", "pat")) {
    column <- list(list(id = "A", type = "SAS Char"))
    column[[1]][[abbreviated]] <- "x"
    err <- sy_cond(specs_from_list(column))
    qa_step(paste0("the abbreviation ", abbreviated, " is refused, not completed"), abbreviated, err$keys)
  }

  # The same refusal reaches a dataset built from a list, and the row labels of a
  # matrix, whose own key `header` is not a misspelling.
  qa_step(
    "a misspelt key in a tabular dataset built from a list is refused",
    "nulable",
    sy_cond(dta_dataset_from_list(list(
      id = "t", type = "tabular", files = list(type = "csv", filename = "t.csv"),
      columns = list(list(id = "A", type = "SAS Char", nulable = FALSE))
    )))$keys
  )
  matrix_dataset <- function(label) {
    dta_dataset_from_list(list(
      id = "m", type = "matrix", files = list(type = "tsv", filename = "m.tsv"),
      row_labels = list(label), matrix = list(cells = list(type = "SAS Num"))
    ))
  }
  qa_step(
    "a misspelt key in a matrix row label is refused",
    "nulable",
    sy_cond(matrix_dataset(list(id = "G", type = "SAS Char", header = "gene", nulable = FALSE)))$keys
  )
  qa_step(
    "while a row label with header and every other key right is built",
    "G",
    names(specs(matrix_dataset(list(id = "G", type = "SAS Char", header = "gene", nullable = FALSE))))
  )

  value <- refused(zz = "SENTINEL_VALUE_Q7")
  qa_check(
    "an unknown key is named without printing its value",
    inherits(value, "dta_column_unknown_field") &&
      !grepl("SENTINEL_VALUE_Q7", conditionMessage(value), fixed = TRUE)
  )

  # `values` excludes `pattern` and `examples`, so three columns use the eleven keys.
  qa_step(
    "columns that use every allowed key are built and keep their ids",
    c("A", "B", "C"),
    names(specs_from_list(list(
      list(
        id = "A", label = "L", type = "SAS Char", length = 8, nullable = FALSE,
        values = c("X", "Y"), description = "d", colclass = "study_info"
      ),
      list(id = "B", type = "SAS Char", format = "SAS $8.", pattern = "^[A-Z]+$"),
      list(id = "C", type = "SAS Char", examples = "X")
    )))
  )
})

test_that("OQ-SPEC-067 | lint_dta() reports a misspelt or abbreviated column key as an invalid column, naming it | REQ-SPEC-039", {
  dir <- qa_tempdir()
  write <- function(name, key) {
    path <- file.path(dir, name)
    writeLines(
      c(
        "id: t", "type: tabular", "files:", "  type: csv", "  filename: t.csv",
        "columns:", "  - id: ID", "    type: SAS Char", "    length: 8",
        paste0("    ", key, ": x")
      ),
      path
    )
    path
  }
  typo <- lint_dta(write("typo.yaml", "exmaples"))
  qa_step("a misspelt key is one column_spec_invalid finding", "column_spec_invalid", typo$code[typo$severity == "error"])
  qa_check("whose message names the key", grepl("exmaples", typo$message[typo$code == "column_spec_invalid"], fixed = TRUE))

  abbreviated <- lint_dta(write("abbreviated.yaml", "example"))
  qa_step(
    "an abbreviated key is the same finding, not accepted as examples",
    "column_spec_invalid", abbreviated$code[abbreviated$severity == "error"]
  )

  exact <- lint_dta(write("exact.yaml", "examples"))
  qa_step("the exact spelling lints clean", 0L, sum(exact$code == "column_spec_invalid"))
  qa_check(
    "and the document with the misspelt key is not read",
    inherits(sy_cond(read_dataset_from_yaml(write("typo2.yaml", "exmaples"))), "dta_lint_error")
  )
})

# ---- the keys of a dataset ----------------------------------------------------
#
# REQ-SPEC-041. A dataset key the reader does not know is refused by name: a
# misspelt `colums` declares no column, and an abbreviation is not the key.

sy_dataset <- function(...) {
  list(
    id = "t", type = "tabular", files = list(type = "csv", filename = "t.csv"),
    columns = list(list(id = "ID", type = "SAS Char", length = 8)), ...
  )
}

test_that("OQ-SPEC-069 | a dataset key that is not exactly a key of its type is refused, naming it and listing the accepted keys | REQ-SPEC-041", {
  refused <- function(...) sy_cond(dta_dataset_from_list(sy_dataset(...)))
  accepted <- c(
    "id", "type", "name", "description", "files",
    "template_source", "template_version", "template_date", "columns", "rules"
  )

  typo <- refused(colums = list())
  qa_check("a misspelt key is refused with the class dta_dataset_unknown_key", inherits(typo, "dta_dataset_unknown_key"))
  qa_step("the condition names it", "colums", typo$keys)
  qa_step(
    "and the message lists every key a tabular dataset accepts",
    setNames(rep(TRUE, length(accepted)), accepted),
    # Quoted, as the message lists them: the bare word "name" is also in its hint.
    vapply(accepted, function(key) grepl(paste0("\"", key, "\""), conditionMessage(typo), fixed = TRUE), logical(1))
  )
  misnamed <- sy_cond(dta_dataset_from_list(list(idd = "t", type = "tabular", files = list(type = "csv", filename = "t.csv"))))
  qa_step("a misspelt id is named, not reported as a missing one", "idd", misnamed$keys)
  for_file <- sy_cond(DTADataSetFactory("file", id = "report", zz = 1))
  qa_check(
    "DTADataSetFactory() lists the keys of the type it was asked for, not those of a matrix",
    inherits(for_file, "dta_dataset_unknown_key") && !grepl("\"row_labels\"", conditionMessage(for_file), fixed = TRUE)
  )

  # R completes a name from its first letters; the specification does not.
  for (written in c("desc", "descr", "column", "rule", "file", "nam")) {
    dataset <- sy_dataset()
    dataset[[written]] <- "x"
    err <- sy_cond(dta_dataset_from_list(dataset))
    qa_step(paste0("the key ", written, " is refused, not completed"), written, err$keys)
  }

  both <- sy_cond(dta_dataset_from_list(list(
    id = "report", type = "file", files = list(type = "any", filename = "report.pdf"),
    column = list(), rule = list()
  )))
  qa_step("a singular column and rule on a file dataset are both named", c("column", "rule"), sort(both$keys, method = "radix"))

  value <- refused(zz = "SENTINEL_VALUE_Q7")
  qa_check(
    "an unknown key is named without printing its value",
    inherits(value, "dta_dataset_unknown_key") &&
      !grepl("SENTINEL_VALUE_Q7", conditionMessage(value), fixed = TRUE)
  )

  abbreviated <- sy_cond(DTADataSetFactory(
    "tabular",
    id = "t", files = list(type = "csv", filename = "t.csv"),
    columns = list(list(id = "ID", type = "SAS Char", length = 8)), desc = "x"
  ))
  qa_step("DTADataSetFactory() refuses an abbreviated argument", "desc", abbreviated$keys)
  qa_step(
    "and an abbreviation of its own first argument",
    "ty",
    sy_cond(DTADataSetFactory(ty = "file", id = "report", files = list(type = "any", filename = "r.pdf")))$keys
  )

  # Controls: every accepted key, for each of the three types.
  full <- dta_dataset_from_list(sy_dataset(
    name = "N", description = "D", rules = list(list(id = "u", type = "col_unique", columns = "ID")),
    template_source = "lib", template_version = "1.0", template_date = "2026-01-02"
  ))
  qa_step(
    "a tabular dataset with every key of its type is built and keeps them",
    list(name = "N", description = "D", columns = "ID", rules = 1L),
    list(name = full@name, description = full@description, columns = names(specs(full)), rules = length(rules(specs(full))))
  )
  matrix_set <- dta_dataset_from_list(list(
    id = "m", type = "matrix", name = "N", description = "D", files = list(type = "tsv", filename = "m.tsv"),
    row_labels = list(list(id = "G", type = "SAS Char")), matrix = list(cells = list(type = "SAS Num")), rules = list(),
    template_source = "lib", template_version = "1.0", template_date = "2026-01-02"
  ))
  qa_step("and a matrix dataset with every key of its type", "G", names(specs(matrix_set)))
  file_set <- dta_dataset_from_list(list(
    id = "report", type = "file", name = "N", description = "D", files = list(type = "any", filename = "report.pdf"),
    template_source = "lib", template_version = "1.0", template_date = "2026-01-02"
  ))
  qa_step("and a file dataset", "report", file_set@id)
})

test_that("OQ-SPEC-070 | lint_dta() reports unknown dataset keys as one dataset_field_unknown error and the file is not read | REQ-SPEC-041", {
  dir <- qa_tempdir()
  write <- function(name, lines) {
    path <- file.path(dir, name)
    writeLines(lines, path)
    path
  }
  tabular <- c("id: t", "type: tabular", "files:", "  type: csv", "  filename: t.csv")
  columns <- c("  - id: ID", "    type: SAS Char", "    length: 8")
  typo <- write("typo.yaml", c(tabular, "colums:", columns))
  found <- lint_dta(typo)
  found <- found[found$code == "dataset_field_unknown", ]
  qa_step("a misspelt columns is one dataset_field_unknown error", "error", found$severity)
  qa_check("whose message names the key", grepl("colums", found$message, fixed = TRUE))
  qa_check("and the file is not read", inherits(sy_cond(read_dataset_from_yaml(typo)), "dta_lint_error"))

  document <- write("doc.yaml", c(
    "metadata:", "  title: Singular keys", "  version: \"1\"",
    "datasets:", "  - id: report", "    type: file",
    "    files:", "      type: any", "      filename: report.pdf",
    "    rule: []", "    column: []"
  ))
  found <- lint_dta(document)
  qa_step("two unknown keys of one dataset are one finding", "dataset_field_unknown", found$code[found$severity == "error"])
  qa_check(
    "that names both",
    all(vapply(c("'rule'", "'column'"), grepl, logical(1), x = found$message[found$code == "dataset_field_unknown"], fixed = TRUE))
  )
  qa_check("and the document is not read", inherits(sy_cond(read_dta_from_yaml(document)), "dta_lint_error"))

  placed <- lint_dta(write("container.yaml", c(tabular, "columns:", columns, "container: sdtm.zip")))
  qa_step(
    "a container key on a dataset stays file_container_misplaced alone",
    "file_container_misplaced", placed$code[placed$severity == "error"]
  )

  clean <- write("clean.yaml", c(tabular, "columns:", columns))
  qa_step("the exact keys lint without an error", 0L, sum(lint_dta(clean)$severity == "error"))
  qa_step("and are read", "t", read_dataset_from_yaml(clean)@id)
})

# ---- the keys of a specification ----------------------------------------------

test_that("OQ-SPEC-071 | a specification with a fourth top-level key is refused, and a bare dataset is not read as an empty specification | REQ-SPEC-042", {
  dataset <- list(id = "report", type = "file", files = list(type = "any", filename = "report.pdf"))
  metadata <- list(title = "Keys", version = "1")

  for (written in c("datsets", "datasets_old")) {
    document <- list(metadata = metadata)
    document[[written]] <- list(dataset)
    found <- lint_dta(document)
    found <- found[found$code == "document_field_unknown", ]
    qa_step(paste(written, "is one document_field_unknown error"), "error", found$severity)
    qa_check("that names it", grepl(written, found$message, fixed = TRUE))
    qa_check(
      "and the list is refused, not built without it",
      inherits(sy_cond(dta_from_list(document)), "dta_lint_error")
    )
  }

  bare <- sy_cond(dta_from_list(dataset))
  qa_step(
    "a bare dataset is refused, every key of it named",
    c("files", "id", "type"), sort(bare$keys, method = "radix")
  )

  qa_step("an empty list builds a specification without a dataset", 0L, length(datasets(dta_from_list(list()))))
  qa_step(
    "and one with the three keys keeps its dataset",
    "report",
    names(datasets(dta_from_list(list(metadata = metadata, containers = list(), datasets = list(dataset)))))
  )

  dir <- qa_tempdir()
  write <- function(name, extra) {
    path <- file.path(dir, name)
    writeLines(
      c(
        "metadata:", "  title: Keys", "  version: \"1\"",
        "datasets:", "  - id: report", "    type: file",
        "    files:", "      type: any", "      filename: report.pdf",
        extra
      ),
      path
    )
    path
  }
  two <- write("two.yaml", c("datasets_old: []", "x-notes: parked"))
  found <- lint_dta(two)
  found <- found[found$code == "document_field_unknown", ]
  qa_step("each unknown top-level key is one error", c("error", "error"), found$severity)
  qa_check(
    "each naming its key",
    any(grepl("datasets_old", found$message, fixed = TRUE)) && any(grepl("x-notes", found$message, fixed = TRUE))
  )
  qa_check("and the file is not read", inherits(sy_cond(read_dta_from_yaml(two)), "dta_lint_error"))
  qa_step("without them it is read", "report", names(datasets(read_dta_from_yaml(write("ok.yaml", character())))))
})

# ---- the keys of a file entry, and a key written twice -------------------------

test_that("OQ-SPEC-072 | a file entry with an abbreviated, misspelt or missing type is refused, and no message prints a value | REQ-SPEC-043", {
  dir <- qa_tempdir()
  write <- function(name, entry) {
    path <- file.path(dir, name)
    writeLines(
      c(
        "metadata:", "  title: File keys", "  version: \"1\"",
        "datasets:", "  - id: t", "    type: tabular", "    files:", paste0("      ", entry),
        "    columns:", "      - id: ID", "        type: SAS Char", "        length: 8"
      ),
      path
    )
    path
  }
  secret <- "SENTINEL_Q43"

  for (key in c("typ", "t")) {
    entry <- stats::setNames(list("csv", "t.csv"), c(key, "filename"))
    path <- write(paste0(key, ".yaml"), c(paste0(key, ": csv"), "filename: t.csv", paste0("delimeter: ", secret)))
    found <- lint_dta(path)
    unknown <- found[found$code == "file_field_unknown", ]
    qa_check(paste(key, "is a file_field_unknown error"), "error" %in% unknown$severity)
    qa_check("naming it and the misspelt key", all(vapply(
      c(key, "delimeter"),
      function(k) any(grepl(k, unknown$message, fixed = TRUE)), logical(1)
    )))
    qa_check("without a value", !any(grepl(secret, found$message, fixed = TRUE)))
    qa_check("and the file is not read", inherits(sy_cond(read_dta_from_yaml(path)), "dta_lint_error"))

    refused <- sy_cond(dta_file_handlers_from_list(entry))
    qa_check("the handler builder refuses it too", inherits(refused, "dta_file_unknown_key"))
    qa_step("naming the key", key, refused$keys)
  }

  factory <- sy_cond(DTAFileFactory(type = "csv", file = "t.csv"))
  qa_check("DTAFileFactory() does not complete file to filename", inherits(factory, "dta_file_unknown_key"))
  qa_step("and names it", "file", factory$keys)
  qa_step("it still takes its arguments by position", "t.csv", DTAFileFactory("csv", "t.csv")@filename)

  for (case in list(missing = "filename: t.csv", unsupported = c("type: csvx", "filename: t.csv"))) {
    path <- write("type.yaml", case)
    found <- lint_dta(path)
    qa_step("the type is one file_type_invalid error", "error", found$severity[found$code == "file_type_invalid"])
    qa_check("and the file is not read", inherits(sy_cond(read_dta_from_yaml(path)), "dta_lint_error"))
  }
  qa_check(
    "and the builder says so by class",
    inherits(sy_cond(dta_file_handlers_from_list(list(filename = "t.csv"))), "dta_file_type_invalid")
  )

  qa_step("the exact keys lint without an error", 0L, sum(lint_dta(write("ok.yaml", c("type: csv", "filename: t.csv")))$severity == "error"))
})

test_that("OQ-SPEC-073 | a specification list that writes a key twice is refused, not read as the first | REQ-SPEC-044", {
  secret <- "SENTINEL_Q44"
  dataset <- list(id = "report", type = "file", files = list(type = "any", filename = "report.pdf"))
  metadata <- list(title = "Twice", version = "1")
  refused <- function(label, document, code) {
    found <- lint_dta(document)
    qa_check(paste(label, "is a", code, "error"), "error" %in% found$severity[found$code == code])
    failed <- sy_cond(dta_from_list(document))
    qa_check("and the list is refused", inherits(failed, "dta_lint_error"))
    qa_check("with no value printed", !any(grepl(secret, c(found$message, conditionMessage(failed)), fixed = TRUE)))
  }

  refused("a second datasets section", list(metadata = metadata, datasets = list(), datasets = list(dataset)), "key_duplicate")
  refused(
    "a second title",
    list(metadata = c(metadata, list(title = secret)), datasets = list(dataset)),
    "key_duplicate"
  )
  described <- c(dataset, list(description = "a", description = secret))
  refused("a second description", list(metadata = metadata, datasets = list(described)), "key_duplicate")
  twice <- dataset
  twice$files <- list(type = "any", filename = "report.pdf", filename = secret)
  refused("a second file name", list(metadata = metadata, datasets = list(twice)), "key_duplicate")
  refused(
    "a second container file name",
    list(metadata = metadata, containers = list(list(id = "c", filename = "a.zip", filename = secret)), datasets = list(dataset)),
    "key_duplicate"
  )
  nested <- c(metadata, list(transmission = list(type = "a", type = secret)))
  refused("a second transmission type", list(metadata = nested, datasets = list(dataset)), "metadata_invalid")
  recorded <- c(metadata, list(template = list(id = "a", id = secret, version = "1")))
  refused("a second id of the template record", list(metadata = recorded, datasets = list(dataset)), "metadata_invalid")
  table <- list(id = "t", type = "tabular", files = list(type = "csv", filename = "a.csv"))
  column <- c(table, list(columns = list(list(id = "A", type = "SAS Char", type = secret))))
  refused("a second type of a column", list(metadata = metadata, datasets = list(column)), "key_duplicate")
  rule <- c(table, list(
    columns = list(list(id = "A", type = "SAS Char")),
    rules = list(list(id = "r", type = "col_unique", columns = "A", columns = secret))
  ))
  refused("a second columns key of a rule", list(metadata = metadata, datasets = list(rule)), "key_duplicate")
  for (case in list(list(column, "type"), list(rule, "columns"))) {
    failed <- sy_cond(dta_dataset_from_list(case[[1]]))
    qa_check("dta_dataset_from_list() refuses it by class", inherits(failed, "dta_duplicate_key"))
    qa_step("naming the key", case[[2]], failed$keys)
    qa_check("with no value printed", !grepl(secret, conditionMessage(failed), fixed = TRUE))
  }
  failed <- sy_cond(DTAMetaData(template = recorded$template))
  qa_check("DTAMetaData() refuses the template record by class", inherits(failed, "dta_duplicate_key"))
  qa_step("naming the key", "id", failed$keys)

  built <- sy_cond(dta_dataset_from_list(described))
  qa_check("dta_dataset_from_list() refuses it by class", inherits(built, "dta_duplicate_key"))
  qa_step("naming the key", "description", built$keys)
  handlers <- sy_cond(dta_file_handlers_from_list(twice$files))
  qa_check("so does dta_file_handlers_from_list()", inherits(handlers, "dta_duplicate_key"))
  qa_step("naming the key", "filename", handlers$keys)
  md <- sy_cond(DTAMetaData(transmission = list(type = "a", type = secret)))
  qa_check("and DTAMetaData()", inherits(md, "dta_duplicate_key"))
  qa_check(
    "none printing a value",
    !any(grepl(secret, vapply(list(built, handlers, md), conditionMessage, character(1)), fixed = TRUE))
  )
})

test_that("OQ-SPEC-075 | an unknown or repeated top-level key of a specification file is refused, so is a condition that names a column twice, and JSON keeps a missing list member and an open range side | REQ-SPEC-046", {
  dir <- qa_tempdir()
  columns <- c("columns:", "- {id: A, type: SAS Num}")
  rule <- "- {id: r, type: col_range, columns: A, min: 0, max: 1}"
  yaml <- file.path(dir, "specs.yaml")
  writeLines(c(columns, "rule:", rule), yaml)
  refused <- sy_cond(import_specs_from_yaml(yaml))
  qa_check("a YAML file with rule: for rules: is refused by class", inherits(refused, "dta_dataset_unknown_key"))
  qa_step("naming the key", "rule", refused$keys)
  writeLines(c("id: d", "type: tabular", "files: {filename: a.csv, type: csv}", columns, "rules:", rule), yaml)
  qa_step("a standalone dataset file is read, with its rule", 1L, length(import_specs_from_yaml(yaml)@rules))

  json <- file.path(dir, "specs.json")
  head <- "{\"columns\":[{\"id\":\"A\",\"type\":\"SAS Num\"}],"
  range <- "[{\"id\":\"r\",\"type\":\"col_range\",\"columns\":\"A\",\"min\":0,\"max\":1}]"
  writeLines(paste0(head, "\"rule\":", range, "}"), json)
  refused <- sy_cond(import_specs_from_json(json))
  qa_check("a JSON file with it is refused by class", inherits(refused, "dta_dataset_unknown_key"))
  writeLines(paste0(head, "\"rules\":[],\"rules\":", range, "}"), json)
  qa_check("and one with rules twice", inherits(sy_cond(import_specs_from_json(json)), "dta_duplicate_key"))

  # Written and read back. IF A is x or missing THEN B is not empty: a row with
  # both missing breaks it.
  through <- function(specs) {
    write_columns_to_json(specs, json)
    import_specs_from_json(json)
  }
  listed <- specs_from_list(
    list(list(id = "A", type = "SAS Char", nullable = TRUE), list(id = "B", type = "SAS Char", nullable = TRUE)),
    list(list(
      id = "r", type = "col_condition",
      condition = list(A = list(`in` = list("x", NULL))), then = list(B = list(empty = FALSE))
    ))
  )
  valid <- function(specs) {
    dataset <- DTADataSetTabular(id = "d", specs = specs, tables = list(t = data.frame(A = NA_character_, B = NA_character_)))
    validation_status(check(dataset, quiet = TRUE, persist = FALSE))$ok
  }
  qa_step("the rule fails a row with both columns missing", FALSE, valid(listed))
  qa_step("and still does after JSON", FALSE, valid(through(listed)))
  # The same with an NA inside a list built in R, on a number column.
  numbers <- specs_from_list(
    list(list(id = "A", type = "SAS Num", nullable = TRUE), list(id = "B", type = "SAS Char", nullable = TRUE)),
    list(list(
      id = "r", type = "col_condition",
      condition = list(A = list(`in` = list(5, NA_real_))), then = list(B = list(empty = FALSE))
    ))
  )
  valid_number <- function(specs, a) {
    dataset <- DTADataSetTabular(id = "d", specs = specs, tables = list(t = data.frame(A = a, B = NA_character_)))
    validation_status(check(dataset, quiet = TRUE, persist = FALSE))$ok
  }
  read <- through(numbers)
  qa_step(
    "a list of 5 and NA still selects a missing number and 5, and not 6", c(FALSE, FALSE, TRUE),
    c(valid_number(read, NA_real_), valid_number(read, 5), valid_number(read, 6))
  )
  # On a text column a logical NA in a list stands for the text NA.
  na_text <- listed
  na_text@rules[[1]]@condition <- list(A = list(`in` = list("x", NA)))
  qa_step("a logical NA on a text column does not select a missing value", TRUE, valid(na_text))
  qa_step("nor does it after JSON", TRUE, valid(through(na_text)))
  # Without a type it would depend on the data, which JSON cannot say.
  untyped <- specs_from_list(
    list(list(id = "A", nullable = TRUE), list(id = "B", type = "SAS Char", nullable = TRUE)),
    list(list(
      id = "r", type = "col_condition",
      condition = list(A = list(`in` = list(5, NA))), then = list(B = list(empty = FALSE))
    ))
  )
  qa_step("a list of 5 and a logical NA selects a missing number", FALSE, valid_number(untyped, NA_real_))
  qa_check("on a column without a type JSON refuses it", inherits(sy_cond(through(untyped)), "dta_json_export_error"))
  # A number past 2^53 in the list does not hide what the NA selects.
  huge <- untyped
  huge@rules[[1]]@condition <- list(A = list(not_in = list("9007199254740993", NA)))
  qa_check("also beside 2^53 + 1", inherits(sy_cond(through(huge)), "dta_json_export_error"))

  twice <- list(A = list(less = 5), A = list(greater = 4))
  refusal <- sy_cond(DTARuleColCondition(id = "r", condition = list(A = list(greater = 0)), then = twice))
  qa_check("a condition that names a column twice is refused", grepl("more than once", conditionMessage(refusal), fixed = TRUE))
  writeLines(paste0(
    head, "\"rules\":[{\"id\":\"r\",\"type\":\"col_condition\",\"condition\":{\"A\":{\"greater\":0}},",
    "\"then\":{\"A\":{\"less\":5},\"A\":{\"greater\":4}}}]}"
  ), json)
  refusal <- sy_cond(import_specs_from_json(json))
  qa_check("also in a JSON file", grepl("more than once", conditionMessage(refusal), fixed = TRUE))

  open <- through(DTAColumnSpecCollection(
    columns = list(A = DTAColumnSpec(id = "A", type = "SAS Num")),
    rules = list(
      DTARuleColRange(id = "low", columns = "A", min = 0, max = Inf),
      DTARuleColRange(id = "high", columns = "A", min = -Inf, max = 1)
    )
  ))@rules
  qa_step("a range from 0 is open above after JSON", c(0, Inf), c(open[[1]]@min, open[[1]]@max))
  qa_step("a range to 1 is open below", c(-Inf, 1), c(open[[2]]@min, open[[2]]@max))
})
