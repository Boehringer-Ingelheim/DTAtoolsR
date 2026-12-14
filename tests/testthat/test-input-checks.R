# Input a specification, a rule, a metadata record or a caller can hand over that
# used to end in a base R error from somewhere else, or -- worse -- in no error at
# all. Every expectation here is derived from the documented meaning of the input,
# never from what the code returns. Errors are matched by condition class: base R
# renders its own messages in the system language.

one_dataset_dta <- function() {
  DTA(
    datasets = list(d = DTADataSetTabular(
      id = "d",
      specs = DTAColumnSpecCollection(columns = list(
        DTAColumnSpec(id = "A", type = "SAS Char")
      )),
      tables = list(t1 = data.frame(A = "x"))
    )),
    metadata = create_example_DTAMetaData()
  )
}

# ---- the DTA constructor and its dataset selectors --------------------------

test_that("DTA() refuses arguments it would drop when metadata is given", {
  md <- create_example_DTAMetaData()
  expect_error(
    DTA(metadata = md, contaners = list()),
    class = "dta_unused_arguments"
  )
  expect_error(
    DTA(metadata = md, title = "Study 1"),
    class = "dta_unused_arguments"
  )
  # Without metadata the dots still build it.
  dta <- DTA(title = "Study 1", version = "1", header = "h", error_handling = "e")
  expect_identical(dta@metadata@title, "Study 1")
})

test_that("a numeric dataset index must be a whole, non-missing number in range", {
  dta <- one_dataset_dta()
  # 1.5 and 1.9 used to truncate to dataset 1 without a word.
  expect_error(datasets(dta, 1.9), class = "dta_dataset_index")
  expect_error(dta[[1.5]], class = "dta_dataset_index")
  expect_error(dta[1.5], class = "dta_dataset_index")
  expect_error(dta[NA_integer_], class = "dta_dataset_index")
  expect_error(dta[NA_real_], class = "dta_dataset_index")
  expect_error(dta[2], class = "dta_dataset_index")
  expect_error(dta[0], class = "dta_dataset_index")
  expect_error(check(dta, datasets = 1.5, quiet = TRUE), class = "dta_dataset_index")
  expect_error(check(dta, datasets = NA_real_, quiet = TRUE), class = "dta_dataset_index")
  expect_error(check(dta, datasets = 2, quiet = TRUE), class = "dta_dataset_index")
  # What is documented still works.
  expect_identical(datasets(dta, 1)@id, "d")
  expect_identical(names(dta[1]), "d")
})

test_that("check() validates a dataset named twice once", {
  dta <- one_dataset_dta()
  once <- check(dta, datasets = 1, quiet = TRUE)
  by_index <- check(dta, datasets = c(1, 1), quiet = TRUE)
  by_name <- check(dta, datasets = c("d", "d"), quiet = TRUE)
  # One dataset with one table: one summary row, however often it is named.
  expect_identical(nrow(attr(once, "last_validation_summary")), 1L)
  expect_identical(nrow(attr(by_index, "last_validation_summary")), 1L)
  expect_identical(nrow(attr(by_name, "last_validation_summary")), 1L)
})
