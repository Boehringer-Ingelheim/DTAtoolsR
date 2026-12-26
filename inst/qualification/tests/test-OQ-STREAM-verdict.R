# A streamed table is a reference to a file. REQ-STREAM-030, REQ-STREAM-031.
#
# DOSE must lie between 0 and 50, WEIGHT has no bound. The one row is DOSE 10,
# WEIGHT 80: valid as written, and not when the two columns are swapped.

sv_load <- function(path, encoding = "UTF-8") {
  specs <- DTAColumnSpecCollection(
    columns = list(
      DOSE = DTAColumnSpec(id = "DOSE", type = "SAS Num"),
      WEIGHT = DTAColumnSpec(id = "WEIGHT", type = "SAS Num")
    ),
    rules = list(DTARuleFactory("dose_range", "col_range", columns = "DOSE", min = 0, max = 50))
  )
  writeLines(c("DOSE,WEIGHT", "10,80"), path)
  ds <- DTADataSetTabular(id = "d", specs = specs, files = list(DTAFileCSV(filename = basename(path), encoding = encoding)))
  load_file(ds, file = path, handler_index = 1, stream = "always")
}
sv_check <- function(ds) check(ds, persist = FALSE, quiet = TRUE)
sv_judged <- function(ds) {
  tryCatch(
    {
      sv_check(ds)
      "judged"
    },
    dta_dataset_not_counted = function(e) "refused"
  )
}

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

  path <- file.path(dir, "one.csv")
  parts <- list(tables(sv_load(path))[[1]], tables(sv_load(file.path(dir, "two.csv")))[[1]])
  ds <- sv_load(file.path(dir, "union.csv"))
  ds@tables[[1]] <- arrow::open_dataset(parts)
  qa_step("a union of two files is not judged", "refused", sv_judged(ds))
  writeLines(c("WEIGHT,DOSE", "10,80"), path)
  ds <- sv_check(ds)
  qa_step("with the names swapped in one of them it fails", FALSE, validation_status(ds)$ok)
  qa_check(
    "and the message names that file",
    any(grepl("one.csv' changed after it was loaded", messages(ds)$message, fixed = TRUE))
  )

  path <- file.path(dir, "query.csv")
  ds <- sv_load(path)
  ds@tables[[1]] <- dplyr::select(ds@tables[[1]], DOSE, WEIGHT)
  qa_step("a query over the file is not judged", "refused", sv_judged(ds))
  writeLines(c("WEIGHT,DOSE", "10,80"), path)
  ds <- sv_check(ds)
  qa_step("with the names swapped the query is not valid", FALSE, validation_status(ds)$ok)
  qa_check(
    "and the message names the file",
    any(grepl("query.csv' changed after it was loaded", messages(ds)$message, fixed = TRUE))
  )

  # A file in another encoding is scanned as a converted copy, which does not
  # follow the delivery, so any change to it counts.
  path <- file.path(dir, "latin.csv")
  other <- file.path(dir, "other.csv")
  parts <- list(tables(sv_load(path, "latin1"))[[1]], tables(sv_load(other, "latin1"))[[1]])
  ds <- sv_load(file.path(dir, "converted.csv"))
  ds@tables[[1]] <- arrow::open_dataset(parts)
  qa_step("a union of two latin1 files is not judged", "refused", sv_judged(ds))
  writeLines(c("DOSE,WEIGHT", "60,80"), path)
  ds <- sv_check(ds)
  qa_step("with another DOSE in one of them it fails", FALSE, validation_status(ds)$ok)
  qa_check(
    "and the message names that file",
    any(grepl("latin.csv' changed after it was loaded", messages(ds)$message, fixed = TRUE))
  )

  path <- file.path(dir, "broken.csv")
  parts <- list(tables(sv_load(path))[[1]], tables(sv_load(file.path(dir, "intact.csv")))[[1]])
  ds <- sv_load(file.path(dir, "unreadable.csv"))
  ds@tables[[1]] <- arrow::open_dataset(parts)
  writeLines(c("DOSE,WEIGHT", "10,\"80"), path)
  ds <- sv_check(ds)
  qa_step("with a quote left open in one of them it fails", FALSE, validation_status(ds)$ok)
  qa_check(
    "and the message names that file",
    any(grepl("broken.csv' changed after it was loaded", messages(ds)$message, fixed = TRUE))
  )
})

test_that("OQ-STREAM-042 | a streamed table restored with readRDS() keeps its recorded status, and check() says that it must be loaded again | REQ-STREAM-031", {
  dir <- qa_tempdir()
  ds <- sv_check(sv_load(file.path(dir, "restored.csv")))
  rds <- file.path(dir, "restored.rds")
  saveRDS(ds, rds)
  # In a new R process, as after a restart.
  elsewhere <- withr::with_envvar(c(QA_RDS = rds, QA_LOAD = qa_child_env()[["QA_LOAD"]]), qa_subprocess({
    eval(parse(text = Sys.getenv("QA_LOAD")))
    DTAtools::results(readRDS(Sys.getenv("QA_RDS")))$status
  }))
  qa_step("in a new R process results() gives the recorded status", "validated", elsewhere)
  restored <- readRDS(rds)

  qa_step("results() gives the recorded status", "validated", results(restored)$status)
  said <- tryCatch(sv_check(restored), dta_table_detached = conditionMessage)
  qa_check("check() stops with dta_table_detached, naming the table", is.character(said) && grepl(names(tables(ds)), said, fixed = TRUE))
})
