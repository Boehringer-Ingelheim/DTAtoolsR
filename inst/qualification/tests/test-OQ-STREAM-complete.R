# A read is complete or gives nothing. REQ-STREAM-032, REQ-STREAM-033.
#
# Arrow can end a scan of a delimited file early and report nothing, at random.
# These cases end a scan early on purpose, in place of the package's one way of
# starting a scan, and expect the refusal wherever the file is read whole.

sc_specs <- DTAColumnSpecCollection(
  columns = list(
    ID = DTAColumnSpec(id = "ID", type = "SAS Char", length = 8, nullable = FALSE),
    V = DTAColumnSpec(id = "V", type = "SAS Char", length = 8, nullable = TRUE)
  )
)

sc_file <- function(dir) {
  path <- file.path(dir, "a.csv")
  writeBin(charToRaw("ID,V\nA1,x\nA2,y\nA3,z\n"), path)
  path
}

sc_load <- function(path) {
  ds <- DTADataSetTabular(id = "d", specs = sc_specs, files = list(DTAFileCSV(filename = basename(path))))
  load_file(ds, file = path, stream = "always")
}

sc_class <- function(expr) {
  tryCatch(
    {
      force(expr)
      "no condition"
    },
    error = function(e) class(e)[[1L]]
  )
}

# Every scan gives its first row and then ends as if the file did.
sc_end_scans_early <- function(env = parent.frame()) {
  real <- utils::getFromNamespace("dta_batch_reader", "DTAtools")
  testthat::local_mocked_bindings(dta_batch_reader = function(x, ...) {
    reader <- real(x, ...)
    given <- 0L
    list(
      schema = reader$schema,
      read_next_batch = function() {
        given <<- given + 1L
        if (given > 1L) NULL else reader$read_next_batch()$Slice(0, 1)
      },
      read_table = function() reader$read_table()$Slice(0, 1)
    )
  }, .package = "DTAtools", .env = env)
}

test_that("OQ-STREAM-043 | a read that ends early gives no verdict, export or cache | REQ-STREAM-032", {
  dir <- qa_tempdir()
  path <- sc_file(dir)
  checked <- check(sc_load(path), quiet = TRUE)
  qa_step("a complete check counts the three rows written", 3, as.numeric(checked@validation_index[[1L]]$n_rows))
  cache <- file.path(dir, "cache")
  cache_as_parquet(sc_specs, path, cache_path = cache)
  parts <- list.files(cache, recursive = TRUE, full.names = TRUE)
  before <- unname(tools::md5sum(parts))

  unchecked <- sc_load(path)
  sc_end_scans_early()
  qa_step("check() gives no verdict", "dta_read_incomplete", sc_class(check(unchecked, quiet = TRUE)))
  qa_step("nor on a second call", "dta_read_incomplete", sc_class(check(unchecked, quiet = TRUE)))
  qa_step(
    "validate_file_stream() gives no result",
    "dta_read_incomplete", sc_class(validate_file_stream(sc_specs, path, verbose = FALSE))
  )
  out <- file.path(dir, "out.tsv")
  qa_step(
    "write_table_to_file() refuses",
    "dta_read_incomplete",
    sc_class(write_table_to_file(checked, names(checked@tables)[[1L]], out, quiet = TRUE))
  )
  qa_check("and writes no export", !file.exists(out))

  # cache_as_parquet() writes with Arrow itself, so here the count is one more
  # than the conversion can deliver.
  testthat::local_mocked_bindings(dta_expected_rows = function(x) 4, .package = "DTAtools")
  qa_step(
    "cache_as_parquet() refuses",
    "dta_read_incomplete", sc_class(cache_as_parquet(sc_specs, path, cache_path = cache))
  )
  qa_step("and leaves the existing cache as it was", before, unname(tools::md5sum(parts)))
})

test_that("OQ-STREAM-044 | check() refuses a text scan DTAtools did not open | REQ-STREAM-033", {
  dir <- qa_tempdir()
  path <- sc_file(dir)
  held <- function(table) DTADataSetTabular(id = "d", specs = sc_specs, tables = list(t = table))

  qa_step(
    "a dataset the caller opened on the CSV file",
    "dta_dataset_not_counted",
    sc_class(check(held(arrow::open_dataset(path, format = "csv")), quiet = TRUE))
  )
  filtered <- dplyr::filter(sc_load(path)@tables[[1L]], ID == "A1")
  qa_step("a query over a loaded file", "dta_dataset_not_counted", sc_class(check(held(filtered), quiet = TRUE)))

  parquet <- file.path(dir, "a.parquet")
  arrow::write_parquet(data.frame(ID = "A1", V = "x"), parquet)
  cached <- check(held(arrow::open_dataset(parquet)), quiet = TRUE)
  qa_check("a lazy table over Parquet is judged", cached@validation_index[[1L]]$ok)
})

test_that("OQ-STREAM-045 | a file delivered again is judged under its own header | REQ-STREAM-034", {
  dir <- qa_tempdir()
  path <- sc_file(dir)
  held <- sc_load(path)
  ok <- function(ds) check(ds, quiet = TRUE, persist = FALSE)@validation_index[[1L]]$ok
  qa_check("the file as first delivered passes", ok(held))
  # The columns swapped, and the required ID empty in every row.
  writeBin(charToRaw("V,ID\nx,\ny,\n"), path)
  out <- file.path(dir, "out.tsv")
  qa_step(
    "an export before the next check is refused", "dta_delivery_changed",
    sc_class(write_table_to_file(held, names(held@tables)[[1L]], out, quiet = TRUE))
  )
  qa_check("delivered again with the columns swapped and no ID, it fails", !ok(held))

  # In another encoding the table is read from a converted copy, which a new
  # delivery leaves as it was.
  latin_path <- file.path(qa_tempdir(), "a.csv")
  writeBin(charToRaw("ID,V\nA1,\xe4\n"), latin_path)
  latin <- DTADataSetTabular(
    id = "d", specs = sc_specs, files = list(DTAFileCSV(filename = "a.csv", encoding = "latin1"))
  )
  latin <- load_file(latin, file = latin_path, stream = "always")
  writeBin(charToRaw("ID,V\nB1,x\nB2,y\n"), latin_path)
  latin_out <- file.path(dir, "latin.tsv")
  qa_step(
    "the same export of a file in another encoding is refused", "dta_delivery_changed",
    sc_class(write_table_to_file(latin, names(latin@tables)[[1L]], latin_out, quiet = TRUE))
  )
  qa_check("and writes nothing", !file.exists(latin_out))

  matrix_path <- file.path(dir, "m.tsv")
  writeBin(charToRaw("ID\tS1\nr1\t1\n"), matrix_path)
  matrix <- DTADataSetMatrix(
    id = "m",
    specs = DTAColumnSpecCollection(columns = list(ID = sc_specs@columns$ID)),
    matrix = list(cells = list(type = "SAS Int", nullable = FALSE)),
    files = list(DTAFileTSV(filename = "m.tsv"))
  )
  matrix <- load_file(matrix, file = matrix_path, stream = "always")
  writeBin(charToRaw("ID\tother\nr1\t1\n"), matrix_path)
  qa_check("a matrix whose header changed fails", !ok(matrix))
})
