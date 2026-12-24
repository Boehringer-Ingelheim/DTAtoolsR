# A streamed table is a reference to a file. REQ-STREAM-030, REQ-STREAM-031.
#
# DOSE must lie between 0 and 50, WEIGHT has no bound. The one row is DOSE 10,
# WEIGHT 80: valid as written, and not when the two columns are swapped.

sv_load <- function(path) {
  specs <- DTAColumnSpecCollection(
    columns = list(
      DOSE = DTAColumnSpec(id = "DOSE", type = "SAS Num"),
      WEIGHT = DTAColumnSpec(id = "WEIGHT", type = "SAS Num")
    ),
    rules = list(DTARuleFactory("dose_range", "col_range", columns = "DOSE", min = 0, max = 50))
  )
  writeLines(c("DOSE,WEIGHT", "10,80"), path)
  ds <- DTADataSetTabular(id = "d", specs = specs, files = list(DTAFileCSV(filename = basename(path))))
  load_file(ds, file = path, handler_index = 1, stream = "always")
}
sv_check <- function(ds) check(ds, persist = FALSE, quiet = TRUE)

test_that("OQ-STREAM-041 | a streamed file replaced after loading is judged under the header it has now | REQ-STREAM-030", {
  dir <- qa_tempdir()
  path <- file.path(dir, "swapped.csv")
  ds <- sv_check(sv_load(path))
  qa_step("as delivered, DOSE 10 is valid", TRUE, validation_status(ds)$ok)

  writeLines(c("WEIGHT,DOSE", "10,80"), path)
  ds <- sv_check(ds)
  qa_step("with the names swapped, DOSE is 80 and the table is not valid", FALSE, validation_status(ds)$ok)
  qa_step("for one rule error", 1L, as.integer(validation_status(ds)$n_rule_errors))

  path <- file.path(dir, "renamed.csv")
  ds <- sv_load(path)
  writeLines(c("DOSE,MASS", "10,80"), path)
  ds <- sv_check(ds)
  qa_step(
    "with WEIGHT renamed to MASS: one column missing in the one row, one column too many",
    2L, as.integer(validation_status(ds)$n_columnspec_errors)
  )

  path <- file.path(dir, "emptied.csv")
  ds <- sv_load(path)
  writeLines(character(0), path)
  ds <- sv_check(ds)
  qa_step("an emptied file fails its table", FALSE, validation_status(ds)$ok)
  qa_check(
    "and the message says that it cannot be opened again",
    any(grepl("cannot be opened again", messages(ds)$message, fixed = TRUE))
  )

  path <- file.path(dir, "query.csv")
  ds <- sv_load(path)
  ds@tables[[1]] <- dplyr::select(ds@tables[[1]], DOSE, WEIGHT)
  qa_step("a query over the file is valid as delivered", TRUE, validation_status(sv_check(ds))$ok)
  writeLines(c("WEIGHT,DOSE", "10,80"), path)
  ds <- sv_check(ds)
  qa_step("with the names swapped the query is not valid", FALSE, validation_status(ds)$ok)
  qa_check(
    "and the message says to build it again",
    any(grepl("build the query or union again", messages(ds)$message, fixed = TRUE))
  )
})

test_that("OQ-STREAM-042 | a streamed table restored with readRDS() keeps its recorded status, and check() says that it must be loaded again | REQ-STREAM-031", {
  dir <- qa_tempdir()
  ds <- sv_check(sv_load(file.path(dir, "restored.csv")))
  rds <- file.path(dir, "restored.rds")
  saveRDS(ds, rds)
  restored <- readRDS(rds)

  qa_step("results() gives the recorded status", "validated", results(restored)$status)
  said <- tryCatch(sv_check(restored), dta_table_detached = conditionMessage)
  qa_check("check() stops with dta_table_detached, naming the table", is.character(said) && grepl(names(tables(ds)), said, fixed = TRUE))
})
