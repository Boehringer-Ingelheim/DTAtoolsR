# Reaching into a specification. REQ-SPEC-018 .. REQ-SPEC-022.
#
# These are how a caller asks a transfer object what it contains, and how the
# Shiny application and the document exporters read it. Each answers on one
# kind of object, and the qualification records which -- a caller reaching for
# the wrong one gets an error rather than a wrong answer, which is the right
# way round but only if it is written down.

sa_transfer <- function() {
  path <- system.file("extdata", "clinical_dta.yaml", package = "DTAtools")
  if (!nzchar(path)) {
    testthat::skip("the bundled example specification is not installed")
  }
  read_dta_from_yaml(path)
}

sa_loaded <- function() {
  dta <- sa_transfer()
  csv <- system.file("extdata", "clinical_data.csv", package = "DTAtools")
  ds <- load_file(dta[["clinical_data"]], file = csv, handler_index = 1, stream = "never")
  dta@datasets[["clinical_data"]] <- ds
  dta
}

# What clinical_dta.yaml declares, copied from the file by hand.
sa_ids <- c(
  "STUDYID", "VISIT", "AGE", "GENDER", "INCLUDE", "HEIGHT", "WEIGHT", "BMI",
  "STATUS", "CONSENT", "CONSENT_DATE", "AE_TERM", "SAE_TERM", "SUBJECT_ID"
)
sa_labels <- stats::setNames(
  c(
    "Study Identifier", "Visit", "Age", "Gender", "Include in analysis",
    "Height (cm)", "Weight (kg)", "Body Mass Index", "Visit Status",
    "Consent Given", "Consent Date", "Adverse Event Term",
    "Serious Adverse Event Term", "Subject Identifier"
  ),
  sa_ids
)
sa_rules <- c(
  "rule_equal_example", "rule_unequal_example", "rule_range_example",
  "rule_dependency_example", "rule_unique_example",
  "check_col_condition_example", "group_condition_pass_example",
  "group_condition_fail_example"
)

# Two tables that differ, stored in an order that is not alphabetical: with one
# table, "the right table" and "a table" cannot be told apart.
sa_two_tables <- function() {
  DTADataSetFactory(
    id = "two", type = "tabular",
    columns = list(list(id = "K", type = "SAS Char")),
    tables = list(zeta = data.frame(K = c("z1", "z2")), alpha = data.frame(K = "a1"))
  )
}

test_that("OQ-SPEC-040 | a transfer object answers for each of its parts | REQ-SPEC-018", {
  dta <- sa_transfer()
  ds <- dta[["clinical_data"]]

  qa_step("its datasets are named", "clinical_data", names(datasets(dta)))
  qa_step(
    "its metadata is the one the file declares",
    list(title = "Clinical Data Specification", version = "0.1"),
    list(title = metadata(dta)@title, version = metadata(dta)@version)
  )
  qa_step(
    "a dataset reports the file handler the file declares",
    "clinical_data.*.csv$",
    unname(vapply(files(ds), function(h) h@filename, character(1)))
  )
  qa_step("its column specification", sa_ids, names(specs(ds)))
  qa_step(
    "and its rules",
    sa_rules, unname(vapply(rules(specs(ds)), function(r) r@id, character(1)))
  )

  # Tables are what a delivery puts into a dataset, so an unbound dataset has
  # none. Reporting an empty set rather than failing is what lets a caller ask
  # before knowing.
  qa_step("an unbound dataset holds no tables", 0L, length(tables(ds)))

  # clinical_data.csv: a header of the 14 columns and 500 data lines, the first
  # for SUBJ0001 and the last for SUBJ0500.
  bound <- tables(sa_loaded()[["clinical_data"]])
  qa_step("and holds one once a delivery is bound", 1L, length(bound))
  table <- as.data.frame(bound[[1]])
  qa_step(
    "which is the delivery",
    list(rows = 500L, columns = sa_ids, first = "SUBJ0001", last = "SUBJ0500"),
    list(
      rows = nrow(table), columns = names(table),
      first = table$SUBJECT_ID[[1]], last = table$SUBJECT_ID[[nrow(table)]]
    )
  )
})

test_that("OQ-SPEC-041 | the column accessors report a specification's columns | REQ-SPEC-019", {
  dta <- sa_transfer()
  ds <- dta[["clinical_data"]]
  collection <- specs(ds)

  # The same question asked of the dataset and of the collection, each against
  # the file: a caller reading a specification through either route has to see
  # the agreement that was written.
  qa_step("a dataset reports its column identifiers", sa_ids, names(columns(ds)))
  qa_step("and so does the collection", sa_ids, names(collection))
  qa_step(
    "a column named in the collection carries the label the file gives it",
    sa_labels,
    vapply(sa_ids, function(id) colspec(collection, id)@label, character(1))
  )
  qa_step(
    "and so does one retrieved from the dataset",
    list(id = "AGE", label = "Age"),
    list(id = colspec(ds, "AGE")@id, label = colspec(ds, "AGE")@label)
  )
  qa_step(
    "a column is retrievable by its position too",
    c("STUDYID", "AGE", "SUBJECT_ID"),
    c(colspec(collection, 1)@id, colspec(ds, 3)@id, colspec(collection, 14)@id)
  )

  # labels() on a collection is base R's default, which answers with names();
  # on a dataset it names the loaded tables.
  qa_step("labels() of the collection reports the column identifiers", sa_ids, labels(collection))
  qa_step(
    "labels() of a dataset names its tables, in the order they are held",
    c("zeta", "alpha"), labels(sa_two_tables())
  )

  # An absent column is a condition, never NULL: a NULL here was dereferenced
  # with `@` by the caller, far from the cause.
  not_found <- function(id) {
    inherits(tryCatch(colspec(collection, id), error = function(e) e), "dta_colspec_not_found")
  }
  qa_check("an identifier the specification does not contain raises a condition", not_found("NOT_A_COLUMN"))
  qa_check("and so does a position out of range", not_found(length(sa_ids) + 1))
  qa_check("and so does a fractional position", not_found(1.5))
})

test_that("OQ-SPEC-042 | a loaded table is retrievable by name and by position | REQ-SPEC-020", {
  ds <- sa_two_tables()
  cells <- function(table) as.data.frame(table)$K

  qa_step("a table comes back by name", "a1", cells(get_table(ds, "alpha")))
  qa_step("and so does the other", c("z1", "z2"), cells(get_table(ds, "zeta")))
  qa_step("by position, the first table is the first held", c("z1", "z2"), cells(get_table(ds, 1)))
  qa_step("and the second is the second", "a1", cells(get_table(ds, 2)))
  qa_step("with no argument the first table comes back", c("z1", "z2"), cells(get_table(ds)))

  # Asking for something that is not there must be an error. Returning an empty
  # table would let a caller validate nothing and report success.
  refused <- function(expr, message) {
    result <- tryCatch(expr, error = function(e) e)
    inherits(result, "condition") && grepl(message, conditionMessage(result), fixed = TRUE)
  }
  qa_check(
    "a name that does not exist raises a condition",
    refused(get_table(ds, "no_such_table"), "No table named")
  )
  qa_check("and so does a position past the end", refused(get_table(ds, 3), "out of bounds"))
  qa_check("and so does position 0", refused(get_table(ds, 0), "out of bounds"))
  qa_check(
    "and so does asking a dataset that holds no table",
    refused(get_table(sa_transfer()[["clinical_data"]]), "No tables found")
  )
})

test_that("OQ-SPEC-043 | a specification can be summarised without any data | REQ-SPEC-021", {
  collection <- specs(sa_transfer()[["clinical_data"]])
  preview <- column_preview(collection)

  qa_check("a preview is produced", is.character(preview) && nzchar(preview))
  qa_step(
    "naming the first columns of the specification",
    TRUE,
    all(vapply(
      utils::head(names(collection), 3),
      function(id) grepl(id, preview, fixed = TRUE),
      logical(1)
    ))
  )

  # A long specification is abbreviated rather than printed whole, so a preview
  # stays a preview.
  many <- DTAColumnSpecCollection(
    columns = stats::setNames(
      lapply(sprintf("C%02d", 1:20), function(id) DTAColumnSpec(id = id, type = "SAS Char")),
      sprintf("C%02d", 1:20)
    )
  )
  qa_step(
    "a specification of twenty columns is abbreviated",
    TRUE, grepl("...", column_preview(many), fixed = TRUE)
  )
})

test_that("OQ-SPEC-044 | describing an object does not change it | REQ-SPEC-022", {
  dta <- sa_transfer()
  ds <- dta[["clinical_data"]]

  before <- list(
    datasets = names(datasets(dta)),
    columns = names(columns(ds)),
    rules = vapply(rules(specs(ds)), function(r) r@id, character(1))
  )

  # Printing is what a user does first and most often. A print method that
  # mutated what it described would corrupt an object simply by being looked
  # at, and the corruption would be invisible until much later.
  # The print methods report through cli, which writes to the message stream
  # rather than to standard output, so both have to be captured -- and both
  # have to be captured rather than merely suppressed, or the qualification
  # run's own output would be interleaved with a fixture's.
  describe <- function() {
    print(dta)
    print(ds)
    print(specs(ds))
    print(colspec(ds, names(columns(ds))[[1]]))
    print_info(metadata(dta))
    print_short_info(ds)
  }
  messages <- utils::capture.output(
    on_stdout <- utils::capture.output(describe()),
    type = "message"
  )
  output <- c(on_stdout, messages)

  qa_check("printing produces output", length(output) > 0)
  qa_step(
    "which names the transfer it describes",
    TRUE,
    any(grepl("DTA", output, fixed = TRUE))
  )
  qa_step(
    "and leaves the object exactly as it was",
    before,
    list(
      datasets = names(datasets(dta)),
      columns = names(columns(ds)),
      rules = vapply(rules(specs(ds)), function(r) r@id, character(1))
    )
  )
})
