# A specification taken through the application and back.
# REQ-APP-084 and REQ-APP-085.
#
# The specifications are written here in R. A number that must survive is built
# by dividing integers that are exactly representable, so that no text parser
# takes part in the expectation.

qst_document <- function(columns, rules = list()) {
  DTA(
    datasets = DTADataSetTabular(
      id = "d", specs = DTAColumnSpecCollection(columns = columns, rules = rules), files = DTAFileCSV(filename = "a.csv")
    ),
    metadata = DTAMetaData(title = "t", version = "1")
  )
}

qst_specs <- function(document) datasets(document, "d")@specs

test_that("OQ-APP-105 | the YAML of a document applied unchanged, and a dataset written out in a template, keep every number and a missing list member | REQ-APP-084 | tags: white-box", {
  qapp_skip_unless_app_installed()
  applied <- function(document) {
    text <- qapp_fn("dta_to_yaml_text")(document)$value
    qst_specs(qapp_fn("dta_read_yaml_text")(text)$value)
  }
  low <- 12345678 / 1e8
  high <- 123456789123 / 1000
  num <- DTAColumnSpec(id = "A", type = "SAS Num", values = c(low, 2147483648))
  back <- applied(qst_document(list(A = num), list(DTARuleColRange(id = "r", columns = "A", min = low, max = high))))
  qa_step("the lower bound is the same double", low, back@rules[[1]]@min)
  qa_step("so is the upper bound", high, back@rules[[1]]@max)
  qa_step("and the permitted values", c(low, 2147483648), as.numeric(unlist(back@columns$A@values)))

  text <- function(id) DTAColumnSpec(id = id, type = "SAS Char", nullable = TRUE)
  back <- applied(qst_document(list(A = text("A"), B = text("B")), list(DTARuleColCondition(
    id = "r", condition = list(A = list(`in` = list("x", NULL))), then = list(B = list(empty = FALSE))
  ))))
  dataset <- DTADataSetTabular(id = "d", specs = back, tables = list(t = data.frame(A = NA_character_, B = NA_character_)))
  qa_step(
    "a rule for x or a missing value still fails a row with both columns missing",
    FALSE, validation_status(check(dataset, quiet = TRUE, persist = FALSE))$ok
  )

  built <- qapp_fn("dta_template_inline_dataset")(list(
    id = "d", type = "tabular", files = list(filename = "a.csv", type = "csv"),
    columns = list(list(id = "A", type = "SAS Num")),
    rules = list(list(id = "r", type = "col_range", columns = "A", min = low, max = high))
  ))
  qa_step("a dataset written out in a template keeps the lower bound", low, built@specs@rules[[1]]@min)
  qa_step("and the upper bound", high, built@specs@rules[[1]]@max)
})

test_that("OQ-APP-106 | the column form saved unchanged leaves values and pattern as they were, an added value leaves the others, and a list it cannot show is refused | REQ-APP-085 | tags: white-box", {
  qapp_skip_unless_app_installed()
  save <- function(column, add = NULL) {
    document <- qst_document(list(A = column))
    form <- qapp_fn("dta_column_fields")(document, "d", "A")
    qapp_fn("dta_set_column")(
      document, "d",
      id = "A", backend = form$backend, type = form$type, format = form$format, length = form$length,
      nullable = form$nullable, values = c(strsplit(form$values, "\n", fixed = TRUE)[[1]], add),
      # The browser drops a line break from a one-line text box.
      pattern = gsub("\n", "", form$pattern), old_id = "A"
    )
  }
  values <- function(result) qst_specs(result$value)@columns$A@values
  char <- function(...) DTAColumnSpec(id = "A", type = "SAS Char", nullable = TRUE, ...)
  # 0.1 + 0.2: the double after the one nearest to 0.3.
  above <- 5404319552844596 / 2^54
  num <- DTAColumnSpec(id = "A", type = "SAS Num", values = c(above, 100000))

  qa_step("spaces at the ends of a value are kept", c(" a", "b "), values(save(char(values = c(" a", "b ")))))
  qa_step("so is a line break in a value", c("a\nb", "c"), values(save(char(values = c("a\nb", "c")))))
  qa_step("and an empty value", c("", "b"), values(save(char(values = c("", "b")))))
  qa_step("and every digit of a number", c(above, 100000), values(save(num)))
  qa_step(
    "and a line break in the pattern", "^a\nb$",
    qst_specs(save(char(pattern = "^a\nb$"))$value)@columns$A@pattern
  )
  qa_step("an added value is trimmed, the others kept", c(" a", "b", "c"), values(save(char(values = c(" a", "b")), "  c ")))
  qa_step("also for numbers", c(above, 100000, 2), values(save(num, "2")))
  refused <- save(char(values = c("a\nb", "c")), "d")
  qa_step("a list with a value of two lines cannot be extended", FALSE, refused$ok)
  qa_check("the message says why", grepl("line break", refused$error, fixed = TRUE))
  qa_check("and no document comes back", is.null(refused$value))
})
