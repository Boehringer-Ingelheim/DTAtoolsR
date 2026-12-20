# The numbers of a specification -- a column's permitted numeric values, a range
# rule's bounds -- must reach a file, or a JSON Schema, as the decimal text the
# author wrote. jsonlite rounds to 4 decimals and yaml to 7 significant digits
# unless told otherwise, so 0.123456789012345 used to be written 0.1235 and
# 0.1234568.
#
# How the expectations are made:
# * The doubles are built by dividing two integers that are each exactly
#   representable: IEEE division is correctly rounded, so the result is the
#   double nearest to the decimal, on every platform. No expected value comes
#   from a text parser, from a numeric literal, or from the function under test
#   (R's own parser is not correctly rounded on macOS arm64; see
#   test-rulePhrasing.R).
# * What is asserted is the WRITTEN TEXT: the file (or schema) must contain the
#   decimal string below as a token of its own. The tokens are worked out by
#   hand: each value has at most 15 significant digits, so its decimal text is
#   the digits as written, with no padding and no exponent.
# * The text is then read back with jsonlite::parse_json(), which uses the C
#   library's strtod, and compared bit for bit. That strtod misreads some texts
#   next to a power of two on Windows; the texts here are not such texts.

pr_values <- list(
  list(text = "0.123456789012345", value = 123456789012345 / 1e15), # 15 digits
  list(text = "37.12345", value = 3712345 / 1e5),
  list(text = "0.123456", value = 123456 / 1e6),
  list(text = "1234567.89", value = 123456789 / 100)
)

pr_collection <- function() {
  DTAColumnSpecCollection(
    columns = list(
      V = DTAColumnSpec(
        id = "V", type = "SAS Num", nullable = TRUE,
        values = c(pr_values[[1]]$value, pr_values[[2]]$value)
      )
    ),
    rules = list(
      DTARuleColRange(id = "r", columns = "V", range = c(pr_values[[3]]$value, pr_values[[4]]$value))
    )
  )
}

# The numeric tokens of a text: digits, one point, no exponent (every value
# above is plain decimal).
pr_tokens <- function(text) {
  text <- paste(text, collapse = "\n")
  regmatches(text, gregexpr("[0-9]+[.][0-9]+", text))[[1]]
}

pr_exact <- function(token) as.double(jsonlite::parse_json(token))

expect_numbers_survive <- function(text, label) {
  tokens <- pr_tokens(text)
  for (v in pr_values) {
    expect_true(v$text %in% tokens, info = sprintf("%s holds the token %s", label, v$text))
    expect_identical(pr_exact(v$text), v$value, info = sprintf("%s: %s reads back bit for bit", label, v$text))
  }
}

test_that("write_columns_to_json() writes the numbers of a specification as the author wrote them", {
  f <- withr::local_tempfile(fileext = ".json")
  write_columns_to_json(pr_collection(), f)

  expect_numbers_survive(readLines(f, warn = FALSE), "the JSON file")
})

test_that("write_columns_to_yaml() writes the numbers of a specification as the author wrote them", {
  f <- withr::local_tempfile(fileext = ".yaml")
  write_columns_to_yaml(pr_collection(), f)

  expect_numbers_survive(readLines(f, warn = FALSE), "the YAML file")
})

test_that("as_json_schema() publishes the permitted values as the author wrote them", {
  schema <- as_json_schema(pr_collection())

  # Only the column's `values` reach the schema (a rule is not part of it).
  tokens <- pr_tokens(as.character(schema))
  for (v in pr_values[1:2]) {
    expect_true(v$text %in% tokens, info = v$text)
    expect_identical(pr_exact(v$text), v$value, info = v$text)
  }
})

test_that("a written JSON specification imports with the bounds it was written with", {
  f <- withr::local_tempfile(fileext = ".json")
  write_columns_to_json(pr_collection(), f)
  back <- import_specs_from_json(f)

  # The values and the bounds were built by integer division; the import reads
  # them with jsonlite (the C library's strtod, which reads these texts exactly).
  expect_identical(back@columns$V@values, c(pr_values[[1]]$value, pr_values[[2]]$value))
  expect_identical(c(back@rules[[1]]@min, back@rules[[1]]@max), c(pr_values[[3]]$value, pr_values[[4]]$value))
})

test_that("a written YAML specification imports with the values and bounds it was written with", {
  f <- withr::local_tempfile(fileext = ".yaml")
  write_columns_to_yaml(pr_collection(), f)
  back <- import_specs_from_yaml(f)

  # Each decimal has at most 15 significant digits and is read as a mantissa
  # below 2^53 over a power of ten, which any parser (R's own included, with or
  # without an extended long double) rounds correctly.
  expect_identical(back@columns$V@values, c(pr_values[[1]]$value, pr_values[[2]]$value))
  expect_identical(c(back@rules[[1]]@min, back@rules[[1]]@max), c(pr_values[[3]]$value, pr_values[[4]]$value))
})

test_that("the largest finite double is written with the 17 digits that read back as itself", {
  # Its 15-digit text, 1.79769313486232e+308, is above the largest double: yaml
  # reads it as NA and jsonlite as Inf. It is written with 17 digits, the
  # shortest text that reads back as itself. The expected text is the largest
  # double's well-known 17-digit decimal, not a rendering of it.
  big <- .Machine$double.xmax
  spec <- DTAColumnSpecCollection(
    columns = list(V = DTAColumnSpec(id = "V", type = "SAS Num", nullable = TRUE)),
    rules = list(DTARuleColRange(id = "r", columns = "V", min = 0, max = big))
  )
  token <- function(text) {
    text <- paste(text, collapse = "\n")
    regmatches(text, gregexpr("[0-9]+[.][0-9]+e[+][0-9]+", text))[[1]]
  }

  json <- withr::local_tempfile(fileext = ".json")
  write_columns_to_json(spec, json)
  yaml <- withr::local_tempfile(fileext = ".yaml")
  write_columns_to_yaml(spec, yaml)

  for (written in list(token(readLines(json, warn = FALSE)), token(readLines(yaml, warn = FALSE)))) {
    expect_identical(written, "1.7976931348623157e+308")
    expect_identical(pr_exact(written), big)
  }
})
