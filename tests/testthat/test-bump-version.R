# .github/scripts/bump_version.R refuses a version it must not write. The script
# is not part of the built package, so these run from a source checkout only.

test_that("bump_version.R refuses leading zeros and a lower version", {
  script <- test_path("..", "..", ".github", "scripts", "bump_version.R")
  skip_if_not(file.exists(script), "not a source checkout")
  script <- normalizePath(script, winslash = "/")
  # A repository that holds the current version and nothing else: a refusal has
  # to come before any other file is read or written.
  root <- withr::local_tempdir()
  description <- c("Package: DTAtools", "Version: 1.10.0")
  writeLines(description, file.path(root, "DESCRIPTION"))
  withr::local_dir(root)

  refusal <- function(version) {
    out <- suppressWarnings(system2(
      file.path(R.home("bin"), "Rscript"), c("--vanilla", shQuote(script), version),
      stdout = TRUE, stderr = TRUE
    ))
    expect_identical(attr(out, "status"), 1L)
    paste(out, collapse = "\n")
  }

  for (bad in c("01.11.0", "1.011.0", "1.11.00")) {
    expect_match(refusal(bad), "no leading zeros", fixed = TRUE)
  }
  # 1.9.0 is lower than 1.10.0 as a version, though not as text.
  for (lower in c("1.9.0", "0.99.9")) {
    expect_match(refusal(lower), "is lower than the current version 1.10.0", fixed = TRUE)
  }
  expect_identical(list.files(root, all.files = TRUE, no.. = TRUE), "DESCRIPTION")
  expect_identical(readLines(file.path(root, "DESCRIPTION")), description)
})
