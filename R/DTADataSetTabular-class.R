#' @title DTADataSetTabular Class
#' @description Handles tabular data with column specifications and rules.
#' @import S7
#' @importFrom cli cli_alert_info cli_abort
#' @importFrom arrow arrow_table
#' @importFrom tools md5sum
#' @param id Character. Identifier of the dataset: its key in a DTA's
#'   \code{datasets}, in every validation message and in \code{load_file()}.
#' @param specs A DTAColumnSpecCollection object specifying the column specs.
#' @param files A list of DTAFile objects specifying input file information.
#'   Every handler must inherit \code{DTAFileTabular} (for example
#'   \code{DTAFileCSV} or \code{DTAFileTSV}) or be a \code{DTAFileSAS7BDAT} or
#'   \code{DTAFileXPT}, because a tabular dataset parses its files; a
#'   reader-less handler is rejected.
#' @param tables A named list of tabular objects. A materialised entry
#'   (data.frame or Arrow Table) is typed by `specs` and converted to an Arrow
#'   Table before storage. A lazy entry (Arrow Dataset, `arrow_dplyr_query`, or
#'   RecordBatchReader) is stored exactly as given -- it is typed and checked
#'   for import issues later, at scan time, in `check()`.
#' @param name Character or NULL. Human-readable name of the dataset, e.g.
#'   \code{"Demographics"}; shown in place of the \code{id} where one is set.
#' @param description Character or NULL. Long free-text description of the
#'   dataset.
#' @param template_source Character or NULL. Source of the template used to
#'   generate the dataset specification.
#' @param template_version Character or NULL. Version of the template used.
#' @param template_date Character or NULL. Date of the template used.
#' @details
#' A table handed to this constructor is a table already in memory, which is
#' the case [check()]'s retained-error cap is least suited to. `max_errors`
#' (default `getOption("DTAtools.max_errors", 10000L)`) exists because on a
#' large dirty file retention is one row per bad cell and an unbounded error
#' frame exhausts memory; a table small enough to have been built in R has
#' nothing to protect. Check such a table with `check(..., max_errors = Inf)`
#' when the complete per-cell detail is wanted -- there is no spill on the
#' materialising path, so detail dropped by the cap is recovered only by
#' checking again. The cap never affects the answer: the reported counts and
#' the verdict on every axis are exact at any cap, including the default.
#' @return An object of class DTADataSetTabular
#' @examples
#' # Create sample tables
#' table1 <- data.frame(STUDYID = c("1234", "1234", "1234"), VISIT = c("V03", "V03", "EOT"))
#' table2 <- data.frame(STUDYID = c("1234", "1234", "1234"), VISIT = c("EOT", "V05", "EOT"))
#'
#' # List of tables
#' tables <- list(table1 = table1, table2 = table2)
#'
#' # Create the DTADataSetTabular object
#' data_obj <- DTADataSetTabular(
#'   id = "example",
#'   specs = create_example_DTAColumnSpecCollection(1),
#'   tables = tables,
#'   name = "Example visits"
#' )
#' @export
DTADataSetTabular <- S7::new_class(
  "DTADataSetTabular",
  parent = DTADataSet,
  constructor = function(
    id,
    specs,
    tables = list(),
    files = list(),
    name = NULL,
    description = NULL,
    template_source = NULL,
    template_version = NULL,
    template_date = NULL
  ) {
    if (missing(id)) dta_abort_missing_dataset_id()
    if (inherits(files, "DTAtools::DTAFile")) {
      files <- list(files)
    }

    # Type every table by its column specs before it is stored, so the declared
    # type -- not the reader's per-column inference -- decides what each column
    # holds. Values that cannot be represented become NA and are recorded as
    # import issues, both here and on the table itself.
    #
    # A lazy holding (Dataset / arrow_dplyr_query / RecordBatchReader -- the same
    # set the class validator admits, via dta_table_is_lazy()) is passed through
    # UNTOUCHED: neither coerced nor collected. dta_coerce_table_to_specs()
    # materialises its input with as.data.frame(), and arrow::as_arrow_table()
    # COLLECTS a Dataset/query and DRAINS a RecordBatchReader -- so doing either
    # here would silently pull a table too large for memory into memory at
    # construction time, which is exactly what admitting a lazy holding exists to
    # avoid. Nothing is lost by skipping it: the lazy load_file() path already
    # pins column types when it opens the file, and check() applies
    # dta_coerce_table_to_specs() itself, per batch, while scanning -- so the
    # table is typed at scan time either way.
    is_lazy <- vapply(tables, dta_table_is_lazy, logical(1))

    # A data frame is coerced AS a data frame and converted to Arrow exactly
    # once, at the end. Converting it up front instead made
    # dta_coerce_table_to_specs() see an Arrow Table, which it immediately
    # turned back into a data frame with as.data.frame() and then rebuilt as a
    # Table -- three conversions of the whole table where one is needed, and on
    # a 1e6 x 20 frame that detour was half the construction cost and a copy of
    # the data in peak heap. The only thing it bought was the content stamp,
    # which the coercion applies only to an Arrow input; it is applied here
    # instead, from the same dta_table_content_hash() of the same coerced frame
    # (issues attribute included), so a frame-built table and an Arrow-built one
    # carrying the same data are stamped identically and check() skips both.
    #
    # That identity holds only while the frame survives the Arrow round trip
    # unchanged, because dta_table_change_signal() falls back to hashing
    # as.data.frame() of the stored Table. dta_frame_is_arrow_stable() names the
    # types for which it does not (integer64, difftime, a POSIXct with no named
    # timezone); such a frame takes the original route, where the stamp is again
    # taken from the round-tripped frame.
    #
    # Anything else materialised -- an Arrow Table, a RecordBatch -- keeps the
    # original route too: the coercion stamps the Table it returns, and
    # as_arrow_table() below both normalises a RecordBatch to a Table (the class
    # validator admits only Tables) and is a no-op for a Table.
    #
    # A lazy holding (Dataset / arrow_dplyr_query / RecordBatchReader) is not in
    # `tables[!is_lazy]` at all and is passed through untouched, for the reason
    # given above.
    coerced <- lapply(tables[!is_lazy], function(tbl) {
      if (dta_frame_is_arrow_stable(tbl)) {
        result <- dta_coerce_table_to_specs(tbl, specs)
        return(list(
          table = dta_stamp_table_hash(
            arrow::as_arrow_table(result$table),
            dta_table_content_hash(result$table)
          ),
          issues = result$issues
        ))
      }

      result <- dta_coerce_table_to_specs(arrow::as_arrow_table(tbl), specs)
      list(table = arrow::as_arrow_table(result$table), issues = result$issues)
    })

    # Transform the materialised entries to arrow tables; lazy entries keep the
    # class they arrived with.
    tables[!is_lazy] <- lapply(coerced, function(result) result$table)

    import_issues <- lapply(coerced, function(result) result$issues)
    import_issues <- import_issues[
      vapply(import_issues, function(issues) nrow(issues) > 0, logical(1))
    ]
    # Subsetting a named list keeps the (empty) names attribute, and a named
    # empty list is not `identical()` to `list()`. Normalise, so "no import
    # issues" is one value rather than two.
    if (length(import_issues) == 0) {
      import_issues <- list()
    }

    new_object(
      DTADataSet(
        id = id,
        type = "tabular",
        files = files,
        name = name,
        template_source = template_source,
        template_version = template_version,
        template_date = template_date,
        description = description
      ),
      specs = specs,
      tables = tables,
      validation_index = list(),
      validation_store = list(),
      import_issues = import_issues,
      validation_artifact_dir = NULL
    )
  },
  properties = list(
    specs = class_DTAColumnSpecCollection,
    tables = S7::new_property(S7::class_list, default = list()),
    validation_index = S7::new_property(S7::class_list, default = list()),
    validation_store = S7::new_property(S7::class_list, default = list()),
    # Import issues detected while typing a table, keyed by table name.
    import_issues = S7::new_property(S7::class_list, default = list()),
    validation_artifact_dir = class_character_or_null
  ),
  validator = function(self) {
    # check if all elements of list self@tables inherit from "Table"
    if (!inherits(self@specs, "DTAtools::DTAColumnSpecCollection")) {
      cli_abort("Property 'specs' must be of class 'DTAColumnSpecCollection'")
    }

    # A tabular dataset parses every file it is given, so each handler has to be
    # one that can actually read: it supplies the separator, header flag and
    # quoting `read_file()`/`open_file()` need, and only a DTAFileTabular
    # carries them. A SAS dataset is the other readable handler: it carries its
    # own columns, so it has no such settings, but it has a reader. A
    # reader-less handler (DTAFileAny, or a bare DTAFile) would
    # construct happily here and then abort deep inside the read with
    # "This method is not implemented", naming the wrong problem long after the
    # document that caused it was accepted.
    #
    # This is also what keeps `type: any` out of a tabular dataset without
    # threading the dataset's type down through dta_file_handlers_from_list()
    # into DTAFileFactory(): the handler is judged by the dataset that holds it,
    # which is the only place that knows whether it will be parsed.
    if (length(self@files) > 0) {
      readable <- vapply(
        self@files,
        function(file_info) {
          inherits(file_info, "DTAtools::DTAFileTabular") ||
            inherits(file_info, "DTAtools::DTAFileSAS7BDAT")
        },
        logical(1)
      )
      if (!all(readable)) {
        offending <- vapply(
          self@files[!readable],
          function(file_info) {
            paste(tryCatch(file_info@filename, error = function(e) "<unnamed>"),
              collapse = ", "
            )
          },
          character(1)
        )
        cli_abort(c(
          "A tabular dataset can only hold file handlers that can be read.",
          x = "Handler{?s} {.field {offending}} {?is/are} not tabular.",
          i = "Use a {.cls DTAFileCSV}, {.cls DTAFileTSV}, {.cls DTAFileSAS7BDAT} or {.cls DTAFileXPT} here, or declare the dataset as {.code type: file} if its files are not parsed."
        ))
      }
    }

    # A table may be materialised (an Arrow Table) or lazy (a Dataset, a query
    # over one, or a batch reader). The lazy forms exist so a file larger than
    # memory can be validated by scanning it, which an in-memory Table forbids
    # by construction. Everything downstream either scans batches or converts,
    # so both are usable; what is rejected is a plain data frame or a list,
    # which would silently skip Arrow entirely.
    if (length(self@tables) > 0) {
      acceptable <- vapply(
        self@tables,
        function(x) {
          inherits(x, "Table") ||
            inherits(x, "Dataset") ||
            inherits(x, "arrow_dplyr_query") ||
            inherits(x, "RecordBatchReader")
        },
        logical(1)
      )
      if (!all(acceptable)) {
        cli_abort(
          "All elements of 'tables' must be an Arrow {.cls Table}, {.cls Dataset}, {.cls arrow_dplyr_query} or {.cls RecordBatchReader}."
        )
      }
    }

    # if(length(self@tables) > 0 && !all(sapply(self@tables, function(x) inherits(x, "arrow::ArrowTabular")))) {
    #  cli_abort("All elements of 'tables' must be of class 'arrow::ArrowTabular'")
    # }

    # check if list holding the validation index and validation store are of the same length
    # if(length(self@validation_index) != length(self@validation_store)) {
    #  cli_abort("Properties 'validation_index' and 'validation_store' must be of the same length")
    # }

    # Deliberately NOT dir.exists(): the property remembers WHERE artifacts were
    # written, and the directory it names is temporary by default. An object
    # saved with saveRDS() and restored in a later session -- or simply after
    # tempdir() was cleaned -- then carries a path that no longer exists, and
    # requiring the directory here made EVERY subsequent modification of that
    # object abort (S7 revalidates on each property assignment), so it could no
    # longer be loaded into, cleared, or even checked with persist = FALSE.
    # check(persist = TRUE) creates the directory itself, which is the only
    # moment its existence actually matters.
    if (
      !is.null(self@validation_artifact_dir) &&
        (!is.character(self@validation_artifact_dir) ||
          length(self@validation_artifact_dir) != 1 ||
          is.na(self@validation_artifact_dir))
    ) {
      cli_abort("Property 'validation_artifact_dir' must be a single directory path or NULL")
    }

    # if tables are present, check if the column names of the tables match the column names in the specs if specs are present
    # if(length(self@tables) > 0 && !is.null(self@specs)) {
    #  spec_column_names <- sapply(self@specs@columns, function(x) x@name)
    #  for(table in self@tables) {
    #    table_column_names <- colnames(table)
    #    if(!all(spec_column_names %in% table_column_names)) {
    #      cli_abort("Column names in 'specs' do not match column names in 'tables'")
    #    }
    #  }
    # }

    # if list of tables is present then list of validation index and store cannot be larger than the list of tables
    if (length(self@tables) > 0 && (length(self@validation_index) > length(self@tables) || length(self@validation_store) > length(self@tables) || length(self@import_issues) > length(self@tables))) {
      cli_abort("Properties 'validation_index', 'validation_store' and 'import_issues' cannot be larger than the number of tables in 'tables'")
    }
  }
)


#' @title Get Column by ID Method
#' @description
#' Method to get a column format by its ID from the collection.
#' @return A DTAColumnSpec object corresponding to the specified ID.
#' @examples
#' ds <- create_example_DTADataSetTabular(2)
#' colspec(ds, "STUDYID")
#' @usage colspec(x, ...)
#' @name colspec
# colspec <- new_generic("colspec", "x") # was already initialized

#' @export
method(colspec, DTADataSetTabular) <- function(x, id) {
  return(colspec(x@specs, id))
}


#' @title Get DTAColumnSpecCollection (specs) from DTADataSetTabular Object
#' @description
#' Method to extract the full DTAColumnSpecCollection from a DTADataSetTabular object.
#' @param x An object of class DTADataSetTabular.
#' @param ... Additional arguments (not used).
#' @return A DTAColumnSpecCollection object.
#' @examples
#' ds <- create_example_DTADataSetTabular(2)
#' specs(ds)
#' @name specs-DTADataSetTabular
#' @export
specs <- new_generic("specs", "x")

#' @export
method(specs, DTADataSetTabular) <- function(x) {
  return(x@specs)
}


#' @title Get table from DTADataSetTabular Object
#' @description
#' Extract a table from the tables in a DTADataSetTabular object.
#' @param x An object of class DTADataSetTabular.
#' @param id Character or numeric. Name or index of the table to retrieve.
#' @param ... Not used by current methods; reserved for future extensions.
#' @return The table as stored: an Arrow Table, or, for a table loaded lazily,
#'   an Arrow Dataset, \code{arrow_dplyr_query} or RecordBatchReader.
#' @importFrom cli cli_abort
#' @examples
#' ds <- create_example_DTADataSetTabular(2)
#' get_table(ds, 1)
#' get_table(ds, "tab1")
#' @name get_table-DTADataSetTabular
#' @export
get_table <- new_generic("get_table", "x", function(x, id = 1, ...) {
  S7_dispatch()
})

#' @export
method(get_table, DTADataSetTabular) <- function(x, id = 1) {
  tables <- x@tables

  if (length(tables) == 0) {
    cli::cli_abort("No tables found in the container.")
  }

  if (is.character(id)) {
    # `!id %in% names(tables)` on a length-2 id is a length-2 `if` condition,
    # which R rejects with a generic error naming none of this.
    if (length(id) != 1 || is.na(id)) {
      cli::cli_abort("Argument 'id' must be a single table name or a single index.")
    }
    if (!id %in% names(tables)) {
      cli::cli_abort("No table named {.val {id}} found in the container.")
    }
    return(tables[[id]])
  }

  if (is.numeric(id)) {
    # A single, non-missing whole number. Without this, `[[` on a fractional
    # index truncates silently (id = 1.9 would return table 1), `id < 1 ||
    # id > length(tables)` on `id = NA` raises an opaque "missing value where
    # TRUE/FALSE needed", and a length-2 id raises a generic "length > 1"
    # condition error that names none of the above as the actual problem.
    if (length(id) != 1 || is.na(id) || id != trunc(id)) {
      cli::cli_abort("Argument 'id' must be a single, non-missing whole number.")
    }
    if (id < 1 || id > length(tables)) {
      cli::cli_abort("Index {id} is out of bounds.")
    }
    return(tables[[id]])
  }

  cli::cli_abort("Argument 'id' must be a character (name) or numeric (index).")
}


#' @title List of tables labels within DTADataSetTabular Object
#' @description
#' Method to get a all tables labels within a DTADataSetTabular Object.
#' @param object An object of class DTADataSetTabular
#' @param ... Additional arguments (not used).
#' @return A character vector with table names.
#' @examples
#' ds <- create_example_DTADataSetTabular(2)
#' labels(ds)
#' @name labels
#' @usage labels(object, ...)
#' @export
# `labels` already exists as a base R (S3) generic, so this extends it rather
# than replacing it -- exactly the pattern already used for `names`/`print`
# below and in DTAColumnSpecCollection-class.R. Unconditionally creating a
# brand-new S7 generic under this name would, once exported, mask
# base::labels() entirely for every class once the package is attached, and
# the new generic has no fallback method for anything but
# DTADataSetTabular -- `labels()` on an lm/dendrogram/etc. would then abort
# with "Can't find method" instead of falling back to base's own dispatch.
if (!exists("labels", mode = "function")) {
  labels <- new_generic("labels", "x")
}
#' @export
# Method formals must match base::labels' own formals -- function(object, ...)
# -- rather than the function(x) used for names()/print() below. Those two
# match base::names()/base::print() because those generics happen to declare
# their dispatch argument as `x`; base::labels() declares it as `object`.
# R CMD check's S3 generic/method consistency check compares the registered
# method's formals against the real base generic's formals (arg names and
# all), so mismatching here reintroduces the WARNING this fix removes. S7
# does not enforce or care about the argument name -- `method<-` merely calls
# registerS3method() for base S3 generics like this one -- so this is purely
# to satisfy R CMD check.
method(labels, DTADataSetTabular) <- function(object, ...) {
  return(names(object@tables))
}

#' @title Write DTA Table to File
#' @description
#' Write a named DTA table saved in a DTADataSetTabular object to a file.
#'
#' A table held lazily (streamed, or a query over a dataset) is read from its
#' files for this. When \code{check()} has judged it and a file has been
#' changed or removed since (its size or modification time differs), nothing is
#' written and the call stops with a \code{dta_delivery_changed} error; run
#' \code{check()} again. This is noticed for files on the local file system
#' only. When a file of such a table cannot be read because it is gone, on any
#' file system, the call stops with a \code{dta_file_not_found} error that names
#' it.
#' @importFrom dplyr arrange across everything
#' @importFrom magrittr %>%
#' @importFrom utils write.table
#' @importFrom hms as_hms
#' @importFrom R.utils gzip
#' @importFrom cli cli_alert_info cli_alert_success format_message cli_abort
#' @importFrom tools md5sum
#' @export
#' @param DTADataSetTabular An object of class DTADataSetTabular.
#' @param table Character. The name of the table within the DTADataSetTabular object to write.
#' @param filename Character. The name of the file to write to.
#' @param arrange_by Character vector. Columns to arrange the table by.
#'   \code{"all"} (default) arranges by all columns, \code{NULL} keeps the order
#'   of the rows. A factor column is sorted by its text, and text by its bytes,
#'   whatever the locale. A name that is not a column of the table is refused
#'   with a \code{dta_arrange_column_unknown} error.
#' @param arrange_desc Logical. Whether to arrange the table in descending order. Default is FALSE.
#' @param sep Character. The field separator string. Default is a tab
#'   (\code{"\\t"}).
#' @param na Character. The string to use for missing values in the data. Default is "".
#' @param row.names Logical. Write row names.
#' @param quote Logical. Quote character and factor fields. With the default
#'   \code{FALSE}, a table holding a value (or column name) that contains the
#'   separator, a line break or a leading quote character is refused rather than
#'   written as a file that cannot be read back; use \code{quote = TRUE}. A
#'   quoted value is written as it is, its line breaks included, with a double
#'   quote inside it written twice.
#' @param overwrite Logical. Whether to overwrite the file if it exists. Default
#'   is FALSE, so a call against an existing path aborts unless `overwrite =
#'   TRUE` is passed explicitly.
#' @param compression Character. Compression method, either "none" or "gzip". Default is "none".
#' @param get_md5sum Logical. Whether to compute the MD5 checksum of the file
#'   just written. When FALSE, no checksum is computed, the returned
#'   \code{md5sum} element is \code{NA}, and no sidecar file is written
#'   whatever \code{write_md5sum_to_file} says. Default is TRUE.
#' @param write_md5sum_to_file Logical. Whether the checksum and the file's
#'   row and column counts are also written to a sidecar metadata file beside
#'   the output. Only consulted when \code{get_md5sum = TRUE}. Default is TRUE.
#' @param quiet Logical. If TRUE, suppresses console output. Default is FALSE.
#' @param fileEncoding Character. The encoding of the file. Default
#'   \code{"UTF-8"}: the file holds UTF-8 bytes whatever the session's locale,
#'   which the readers expect. Any other encoding \code{\link[base]{iconv}}
#'   knows (\code{"latin1"}, \code{"UTF-16LE"}, say) is written by converting
#'   the finished UTF-8 file. A name with a \code{//} suffix such as
#'   \code{"latin1//TRANSLIT"} is refused: it would change text the encoding
#'   cannot hold without a word. Text the encoding cannot represent, an
#'   unknown name and such a suffix abort the write with a
#'   \code{dta_encoding_unwritable} error; the file the call was to replace
#'   is left unchanged, and no new one is written. An encoding that writes a
#'   byte order mark (\code{"UTF-16"}, \code{"UTF-32"}) writes it once, at the
#'   start of the file.
#' @param ... Additional arguments passed to write.table. Rows end with a
#'   carriage return and a line feed on Windows and with a line feed elsewhere;
#'   \code{eol} sets another end. \code{qmethod} is \code{"double"} unless
#'   given. Name both in full. \code{append = TRUE} is refused with a
#'   \code{dta_append_unsupported} error: the call writes a whole file.
#' @details
#' A column that holds a list or a struct in a cell (an Arrow list, binary or
#' struct column) cannot be written and is refused with a
#' \code{dta_list_column_unwritable} error.
#'
#' A typed table is refused with a \code{dta_import_values_lost} error when a
#' column in which typing it left values unread (they could not be read as
#' their declared type) is still in the table and still holds a missing value
#' (\code{NA} or blank text): such a value was typed as missing, so the file would not reproduce it and
#' would reach a different validation verdict. No file is written, and a file
#' the call was to replace is left unchanged. The record does not say which
#' missing value is which once a table has been edited, so a column that was
#' repaired but holds another blank is refused too: remove its missing values,
#' or correct the delivery and load it again. The message says how many values
#' were not read; where a table was typed more than once and it cannot tell
#' whether values were counted before, it says "At most". A CSV or TSV delivery
#' loaded with \code{stream = "always"} keeps the delivered text of such a
#' value, and that text is what is written.
#'
#' The record travels with the table as an attribute and names the columns, so
#' it stays when values are repaired in R and when the table is typed again;
#' loading the delivery again starts a new one. Until then
#' \code{\link{check}()} can go on reporting repaired values as import errors.
#' A column that is no longer in the table counts as renamed: the export is
#' refused while a column the table did not have when it was typed holds a
#' missing value. Building a new table from this one can lose the record or
#' part of it, and the refusal with it: for a data frame, for example with
#' \code{subset()}, \code{transform()}, \code{merge()}, \code{cbind()},
#' \code{dplyr::summarise()}, selecting columns with \code{[} or building one
#' anew from its columns; for an Arrow Table, with \code{dplyr::group_by()},
#' \code{dplyr::distinct()}, \code{dplyr::summarise()} or \code{names<-}.
#' \code{rbind()} keeps the record of its first table only. A renamed column is
#' not noticed when its new name is that of another column the table had, or
#' when its old name is given to another column.
#' @return Invisibly, a list with \code{tables} (the data as written),
#'   \code{table} (the table's name), \code{md5sum} (the checksum as a
#'   single string, or \code{NA_character_} when \code{get_md5sum = FALSE}),
#'   and \code{n_rows} and \code{n_cols} (the dimensions of the table
#'   written). Called mainly for the side effect of writing the file.
#' @examples
#' ds <- create_example_DTADataSetTabular(2)
#' out_file <- tempfile(fileext = ".tsv")
#' write_table_to_file(
#'   ds,
#'   table = "tab1",
#'   filename = out_file,
#'   sep = "\t",
#'   arrange_by = c("STUDYID", "VISIT")
#' )
#' unlink(out_file)
write_table_to_file <- function(
  DTADataSetTabular,
  table,
  filename,
  arrange_by = "all",
  arrange_desc = FALSE,
  sep = "\t",
  na = "",
  row.names = FALSE,
  overwrite = FALSE,
  quote = FALSE,
  compression = c("none", "gzip"),
  get_md5sum = TRUE,
  write_md5sum_to_file = TRUE,
  quiet = FALSE,
  fileEncoding = "UTF-8",
  ...
) {
  compression <- match.arg(compression)
  encoding <- dta_write_encoding(fileEncoding)
  dta_refuse_append(...)

  # Check if the table exists in the DTADataSetTabular
  if (!table %in% names(DTADataSetTabular@tables)) {
    cli::cli_abort(c(
      "Table name not found!",
      x = "Table with the name '{table}' not found in the DTADataSetTabular object.",
      i = "Use 'labels(<DTADataSetTabular>)' to print names of all tables in object."
    ))
  }

  table_data <- DTADataSetTabular@tables[[table]]
  # A lazy table is read from its files now: after check(), they have to be the
  # ones that were checked.
  table_data <- dta_restore_copy(table_data)
  dta_refuse_changed_delivery(table_data, DTADataSetTabular@validation_index[[table]]$source_signal)
  source_file <- dta_single_source_file(table_data)
  sources <- dta_lazy_sources(table_data)

  # Materialise explicitly, with the original column names preserved.
  # write.table()'s own `if (!is.data.frame(x) && !is.matrix(x)) x <-
  # data.frame(x)` would otherwise coerce an Arrow Table/arrow_dplyr_query by
  # calling base data.frame() on it directly, whose default check.names = TRUE
  # rewrites a non-syntactic column name ("Subject ID" -> "Subject.ID",
  # "2024 VAL" -> "X2024.VAL") -- so the written header would silently stop
  # matching the specs the dataset was validated against. Arrow's own
  # as.data.frame() method does not mangle names (it builds the frame via
  # `$to_data_frame()`, not via `data.frame()`), but check.names = FALSE is
  # passed anyway to say so explicitly. Once table_data is already a
  # data.frame, write.table()'s guard above is a no-op.
  #
  # A table held lazily is read here, every column of it: bytes that are not
  # valid in its encoding in a column no spec declares were never met by
  # check(), which reads only the columns it validates, and are met now.
  table_data <- dta_with_gone_file_refusal(
    dta_with_read_refusals(
      as.data.frame(table_data, check.names = FALSE),
      path = source_file
    ),
    sources
  )
  dta_refuse_lost_values(table_data)
  dta_refuse_list_columns(table_data)

  # Arranged once in memory: Arrow cannot sort every type it holds (a factor).
  if (!is.null(arrange_by)) {
    all_columns <- length(arrange_by) == 1 && identical(arrange_by, "all")
    if (!isTRUE(quiet)) {
      if (all_columns) {
        cli::cli_alert_info("Arrange table by all columns.")
      } else {
        cli::cli_alert_info("Arrange table by {arrange_by}.")
      }
    }
    table_data <- dta_arrange_for_export(
      table_data, if (all_columns) names(table_data) else arrange_by, arrange_desc
    )
  }

  # Unquoted output is only a table again if no cell or column name contains
  # the separator, a line break or a quote: write.table() writes them raw, and
  # the file then reads back with extra fields or rows -- or not at all -- while
  # the checksum sidecar vouches for it.
  if (identical(quote, FALSE)) {
    texts <- c(
      names(table_data),
      unlist(lapply(table_data, function(col) {
        if (is.character(col) || is.factor(col)) as.character(col)
      }), use.names = FALSE)
    )
    texts <- texts[!is.na(texts)]
    # A quote only breaks reading where it opens a field; mid-cell (`5" pipe`)
    # it is literal. An empty `sep` separates nothing, so it cannot be contained.
    breaks_file <- (nzchar(sep) & grepl(sep, texts, fixed = TRUE)) |
      grepl("[\r\n]|^\"", texts)
    if (any(breaks_file)) {
      example <- utils::head(texts[breaks_file], 1L)
      cli::cli_abort(c(
        "The table cannot be written without quoting.",
        "x" = "{sum(breaks_file)} value{?s} contain the separator, a line break or a leading quote character, e.g. {.val {example}}.",
        "i" = "Call {.fn write_table_to_file} with {.code quote = TRUE}."
      ))
    }
  }

  # Check if the file exists and handle overwrite
  if (file.exists(filename) && !overwrite) {
    cli::cli_abort(c(
      "{filename} already exists!",
      i = "Specify 'overwrite = TRUE' to overwrite the current file."
    ))
  }

  # Both branches write to a temporary file and only put it in place once the
  # whole table has been converted.
  #
  # write.table() truncates its destination and writes the header BEFORE it
  # converts the data columns, so writing straight to `filename` meant that a
  # conversion failing partway left a header-only file where a good export used
  # to be. That is worse than leaving no file at all: a header-only file still
  # reads as a table, with no rows, and a table with no rows breaks no
  # constraint and so validates perfectly clean.
  #
  # The temporary file is created beside the destination rather than in the
  # session's temporary directory, so the final step is a rename within one
  # filesystem rather than a copy across two.
  temp_file <- tempfile(tmpdir = dirname(filename), fileext = ".part")
  on.exit(unlink(temp_file), add = TRUE)

  # What goes to write.table() is the UTF-8 bytes of the table in any session;
  # `table_data` itself stays as it is, for the return value and the checksum.
  utf8_data <- dta_for_utf8_write(table_data)

  if (!isTRUE(quiet)) {
    if (compression == "gzip") {
      cli::cli_alert_info("Write table in gzip format to {filename}.")
    } else {
      cli::cli_alert_info("Write table to {filename}.")
    }
  }
  dta_write_delimited(
    sep = sep, na = na, row.names = row.names, quote = quote, ...,
    dta_data = utf8_data, dta_path = temp_file
  )
  if (!encoding$utf8) {
    dta_transcode_file(temp_file, encoding$name)
  }
  finished <- temp_file
  if (compression == "gzip") {
    # gzip() removes a file it is to overwrite before it compresses: it writes
    # beside the destination, and the rename below puts the finished file there.
    finished <- tempfile(tmpdir = dirname(filename), fileext = ".part")
    on.exit(unlink(finished), add = TRUE)
    R.utils::gzip(temp_file, destname = finished)
  }
  if (!file.rename(finished, filename)) {
    cli::cli_abort(c(
      "Could not move the finished export into place at {.path {filename}}.",
      i = "The previous contents of {.path {filename}}, if any, are unchanged."
    ))
  }

  # Print a success message
  if (!isTRUE(quiet)) {
    cli::cli_alert_success("File {filename} written successfully.")
  }

  # Calculate md5sum. write_metadata() returns a list (checksum, rows, cols);
  # only the checksum string is exposed as `md5sum`.
  if (get_md5sum) {
    meta <- write_metadata(
      filename,
      table_data,
      write_to_file = write_md5sum_to_file,
      quiet = quiet
    )
    md5sum <- meta$md5sum
    n_rows <- meta$n_rows
    n_cols <- meta$n_cols
  } else {
    md5sum <- NA_character_
    n_rows <- nrow(table_data)
    n_cols <- ncol(table_data)
  }

  invisible(list(
    tables = table_data,
    table = table,
    md5sum = md5sum,
    n_rows = n_rows,
    n_cols = n_cols
  ))
}

# write.table() takes `append` by its name, by the start of it, or as the first
# unnamed argument of `...`, and a closure with `append` first does the same.
# The file is staged, counted and checksummed as a whole, so there is nothing
# to append to: write.table() would write the staging file alone, and the
# rename would drop what the destination held.
dta_refuse_append <- function(...) {
  append <- (function(append = FALSE, ...) append)(...)
  if (!isFALSE(append)) {
    cli::cli_abort(
      c(
        "{.fn write_table_to_file} writes a whole file and cannot append to one.",
        "i" = "Write a second file instead."
      ),
      class = "dta_append_unsupported"
    )
  }
  invisible(NULL)
}

# write.table() into a binary connection: a text connection writes every "\n"
# inside a value as "\r\n" on Windows. Rows end as they did there, and a quote
# inside a value is doubled (RFC 4180), which the readers expect; write.table()'s
# own backslash escape is a file they cannot read.
# hms is imported (see the roxygen block above write_table_to_file()) so that
# its methods are there whenever DTAtools is loaded: without them an hms value,
# a time column of Parquet or Arrow data, is written and shown as its seconds.

# `...` carries the caller's arguments for write.table(), so this function's own
# come after it: there only the exact name matches, and no argument of the
# caller's, `path` or `x` say, can stand in for the table or the file written to.
dta_write_delimited <- function(..., dta_data, dta_path,
                                eol = if (.Platform$OS.type == "windows") "\r\n" else "\n",
                                qmethod = "double") {
  con <- file(dta_path, "wb")
  on.exit(close(con))
  utils::write.table(x = dta_data, ..., file = con, eol = eol, qmethod = qmethod)
}

# An error of the read becomes a `dta_file_not_found` one when a file of the
# table is not there, as its own file system tells it: a path on a subtree or a
# bucket means something only there, and the message of the error is in the
# system's language.
dta_with_gone_file_refusal <- function(expr, sources) {
  withCallingHandlers(
    expr,
    error = function(e) {
      gone <- tryCatch(
        lapply(sources, function(source) {
          info <- source$filesystem$GetFileInfo(source$files)
          missed <- source$files[vapply(info, function(i) i$type == arrow::FileType$NotFound, logical(1))]
          # A delivery in another encoding is read from a UTF-8 copy: what is
          # gone then is that copy, and the delivery is what names the data.
          plan <- if (length(missed) > 0) dta_source_plan(source)
          if (is.null(plan)) list(files = missed) else list(copies = plan$path)
        }),
        error = function(e2) NULL
      )
      files <- basename(as.character(unlist(lapply(gone, `[[`, "files"))))
      copies <- basename(as.character(unlist(lapply(gone, `[[`, "copies"))))
      if (length(files) + length(copies) > 0) {
        cli::cli_abort(
          c(
            if (length(files) > 0) "{cli::qty(files)}The file{?s} {.file {files}} this table reads {?is/are} not there.",
            if (length(copies) > 0) "The UTF-8 copy of {.file {copies}} that this table reads is not there.",
            "i" = if (length(copies) > 0) {
              "Load the delivery again."
            } else {
              "{cli::qty(files)}Put {?it/them} back, or load the delivery again."
            }
          ),
          class = "dta_file_not_found",
          parent = e
        )
      }
    }
  )
}

# A value the import could not read as its declared type is NA in the typed
# table, and writing it would turn a bad value into an empty cell. Typing
# records on the table where that happened (`dta_import_lost`); the record stays
# through edits, so it stops the export only while a column that may hold such a
# value still has a missing one: the recorded column, or, when that one is no
# longer there, any column the table did not have then, which is where a rename
# puts it.
dta_refuse_lost_values <- function(table) {
  lost <- attr(table, "dta_import_lost", exact = TRUE)
  known <- attr(lost, "known")
  candidates <- lapply(seq_len(NROW(lost)), function(i) {
    column <- lost$column[[i]]
    if (column %in% names(table)) column else setdiff(names(table), known[[lost$seen[[i]]]])
  })
  # Each column is looked at once, however many records point to it.
  looked <- unique(as.character(unlist(candidates)))
  blank <- vapply(looked, function(name) any(dta_is_blank_cell(table[[name]])), logical(1))
  holding <- lapply(candidates, function(x) x[blank[x]])
  affected <- lengths(holding) > 0
  if (!any(affected)) {
    return(invisible(NULL))
  }
  lost <- lost[affected, ]
  columns <- unique(unlist(holding))
  gone <- setdiff(unique(lost$column), names(table))
  n_lost <- dta_narrow_count(sum(lost$n))
  # Two records that point at one column (a renamed one, typed again under its
  # new name) may count the same values.
  bound <- if (any(lost$bound) || anyDuplicated(unlist(holding[affected])) > 0) "At most " else ""
  message <- c(
    "The table cannot be written: values may be lost.",
    "x" = "{bound}{n_lost} value{?s} could not be read as the declared type when the table was typed, e.g. {.val {lost$raw[[1]]}} in column {.field {lost$column[[1]]}}.",
    "x" = "{cli::qty(columns)}Column{?s} {.field {columns}} still {?has/have} missing values.",
    if (length(gone) > 0) {
      c("i" = "{cli::qty(gone)}{.field {gone}} {?is/are} no longer in the table: a column that is new since then may be {?it/them} under another name.")
    },
    "i" = "{cli::qty(columns)}Correct the delivery and load it again, or remove the missing values of {?that column/those columns}: fill them in, drop their rows or drop the column{?s}.",
    "i" = "Or load a CSV or TSV delivery with {.code stream = \"always\"}, which keeps such a value as text."
  )
  cli::cli_abort(message, class = "dta_import_values_lost")
}

# write.table() writes a cell of a list column, which is what Arrow's list and
# binary columns are in R, as "<int>" and the like, not as what it holds, and
# the text inside a struct column (a data.frame) without quotes. A POSIXlt
# column is a list too, and is written as its dates and times.
dta_refuse_list_columns <- function(table) {
  listed <- names(table)[vapply(table, function(x) is.list(x) && !inherits(x, "POSIXlt"), logical(1))]
  if (length(listed) > 0) {
    cli::cli_abort(
      c(
        "{cli::qty(listed)}Column{?s} {.field {listed}} cannot be written: a delimited file holds a value in a cell, not a list or a struct.",
        "i" = "{cli::qty(listed)}Drop {?it/them}, or turn {?it/them} into text first."
      ),
      class = "dta_list_column_unwritable"
    )
  }
  invisible(NULL)
}

# NA, or text that holds only blanks.
dta_is_blank_cell <- function(x) {
  if (is.character(x) || is.factor(x)) is.na(x) | trimws(x) %in% "" else is.na(x)
}

# The rows in the order of `columns`. A factor sorts by its text, as the same
# column held as text does, and text by its bytes whatever the session's locale.
dta_arrange_for_export <- function(table, columns, descending) {
  # Checked here: in the call below, a name the table does not have would be
  # looked up among the variables of R, and the rows left as they were.
  unknown <- setdiff(columns, names(table))
  if (length(unknown) > 0) {
    cli::cli_abort(
      "{cli::qty(unknown)}Cannot arrange by {.field {unknown}}: the table has no such column{?s}.",
      class = "dta_arrange_column_unknown"
    )
  }
  keys <- lapply(columns, function(column) {
    key <- rlang::sym(column)
    if (is.factor(table[[column]])) {
      key <- rlang::expr(as.character(!!key))
    }
    if (isTRUE(descending)) rlang::expr(dplyr::desc(!!key)) else key
  })
  dplyr::arrange(table, !!!keys, .locale = "C")
}

# write.table() translates each string to the session's native encoding, which
# in a C locale or under a Windows code page is not UTF-8 (the C locale writes
# "<U+00FC>" for a u-umlaut, a code page writes its own bytes, and the readers
# default to UTF-8). Strings marked as native are written byte for byte, so a
# copy of the table holding the UTF-8 bytes of every text -- values, factor
# levels, column names -- under that mark makes the file UTF-8 in any session.
# In a UTF-8 session the table is returned as it is.
# The encoding write_table_to_file() was asked for: its name, and whether it is
# UTF-8, which needs no conversion. A name iconv() does not know is refused here,
# before anything is arranged or written.
dta_write_encoding <- function(fileEncoding) {
  if (!is.character(fileEncoding) || length(fileEncoding) != 1L || is.na(fileEncoding) || !nzchar(fileEncoding)) {
    cli::cli_abort(
      c(
        "{.arg fileEncoding} must be the name of one encoding.",
        i = "Use {.val UTF-8}, or another name {.fn iconv} knows, such as {.val latin1}."
      ),
      class = "dta_encoding_unwritable"
    )
  }
  # A "//TRANSLIT" or "//IGNORE" suffix makes iconv() replace or drop what the
  # encoding cannot hold instead of failing, which is the silent change this
  # function refuses.
  if (grepl("//", fileEncoding, fixed = TRUE)) {
    cli::cli_abort(
      c(
        "{.arg fileEncoding} {.val {fileEncoding}} carries a {.val //} suffix.",
        i = "A suffix such as {.val //TRANSLIT} or {.val //IGNORE} would change text the encoding cannot hold without a word; name the encoding alone."
      ),
      class = "dta_encoding_unwritable"
    )
  }
  utf8 <- tolower(fileEncoding) %in% c("utf-8", "utf8")
  if (!utf8) {
    # toRaw = TRUE: a wide encoding (UTF-16, UTF-32) holds NUL bytes, which
    # iconv() refuses to return as a string.
    known <- tryCatch(
      !is.null(iconv("a", "UTF-8", fileEncoding, toRaw = TRUE)[[1L]]),
      error = function(e) FALSE, warning = function(w) FALSE
    )
    if (!known) {
      cli::cli_abort(
        c(
          "{.arg fileEncoding} {.val {fileEncoding}} is not an encoding this system knows.",
          i = "See {.fn iconvlist} for the names it does."
        ),
        class = "dta_encoding_unwritable"
      )
    }
  }
  list(name = fileEncoding, utf8 = utf8)
}

# Converts the UTF-8 file at `path` to the encoding `to`, in place, a block of
# whole lines at a time (a line break never occurs inside a UTF-8 character). A
# block holding text that `to` cannot represent aborts, naming the first such
# line; `path` is left as it was.
dta_transcode_file <- function(path, to, block_bytes = 4L * 1024L * 1024L) {
  out_path <- paste0(path, ".enc")
  on.exit(unlink(out_path), add = TRUE)
  src <- file(path, "rb")
  dst <- file(out_path, "wb")
  open_connections <- list(src, dst)
  on.exit(for (con in open_connections) try(close(con), silent = TRUE), add = TRUE, after = FALSE)
  # The bytes converted, or NULL where `to` cannot hold some of the text. The
  # bytes go in as one string: iconv() leaves a list of raw vectors unconverted.
  convert <- function(bytes) {
    text <- rawToChar(bytes)
    Encoding(text) <- "UTF-8"
    iconv(text, "UTF-8", to, toRaw = TRUE)[[1L]]
  }
  # An encoding such as "UTF-16" or "UTF-32" has iconv() put a byte order mark
  # in front of every conversion, which a block after the first must not carry.
  # Its length is what one letter costs more than the width of a letter.
  one <- iconv("a", "UTF-8", to, toRaw = TRUE)[[1L]]
  two <- iconv("aa", "UTF-8", to, toRaw = TRUE)[[1L]]
  bom <- one[seq_len(max(0L, 2L * length(one) - length(two)))]
  first_block <- TRUE
  carry <- raw(0)
  lines_before <- 0L
  repeat {
    chunk <- readBin(src, "raw", block_bytes)
    eof <- length(chunk) == 0L
    buf <- c(carry, chunk)
    breaks <- which(buf == as.raw(0x0a))
    cut <- if (eof) length(buf) else if (length(breaks) > 0L) breaks[[length(breaks)]] else 0L
    if (cut > 0L) {
      block <- buf[seq_len(cut)]
      converted <- convert(block)
      if (is.null(converted)) {
        line_ends <- which(block == as.raw(0x0a))
        starts <- c(1L, line_ends + 1L)
        stops <- c(line_ends, length(block))
        first_bad <- NA_integer_
        for (i in seq_along(starts)) {
          if (starts[[i]] <= stops[[i]] && is.null(convert(block[starts[[i]]:stops[[i]]]))) {
            first_bad <- i
            break
          }
        }
        cli::cli_abort(
          c(
            "The table holds text that {.val {to}} cannot represent.",
            x = "The first such text is on line {lines_before + first_bad} of the file, counting the header as line 1.",
            i = "Write the file as {.val UTF-8}, or change the text."
          ),
          class = "dta_encoding_unwritable"
        )
      }
      if (!first_block && length(bom) > 0L && identical(converted[seq_along(bom)], bom)) {
        converted <- converted[-seq_along(bom)]
      }
      first_block <- FALSE
      writeBin(converted, dst)
      lines_before <- lines_before + sum(block == as.raw(0x0a))
    }
    carry <- if (cut < length(buf)) buf[(cut + 1L):length(buf)] else raw(0)
    if (eof) {
      break
    }
  }
  close(src)
  close(dst)
  open_connections <- list()
  unlink(path)
  if (!file.rename(out_path, path)) {
    cli::cli_abort("Could not put the converted file in place at {.path {path}}.")
  }
  invisible(path)
}

dta_for_utf8_write <- function(x) {
  if (isTRUE(l10n_info()[["UTF-8"]])) {
    return(x)
  }
  native <- function(s) {
    s <- enc2utf8(s)
    Encoding(s) <- "unknown"
    s
  }
  x[] <- lapply(x, function(col) {
    if (is.character(col)) {
      native(col)
    } else if (is.factor(col)) {
      levels(col) <- native(levels(col))
      col
    } else {
      col
    }
  })
  names(x) <- native(names(x))
  x
}


#' @title Get column specs from DTADataSetTabular Object
#' @description
#' Method to get columns specifications from DTADataSetTabular
#' @param x An object of class DTADataSetTabular
#' @param ... Not used by current methods; reserved for future extensions.
#' @return A named list of \code{\link{DTAColumnSpec}} objects, one per
#'   declared column, named by column id.
#' @examples
#' ds <- create_example_DTADataSetTabular()
#' columns(ds)
#' @name columns
#' @export
columns <- new_generic("columns", "x")
#' @export
method(columns, DTADataSetTabular) <- function(x) {
  return(x@specs@columns)
}

#' @title Get Rules
#' @description
#' Method to get Rules from DTADataSet.
#' @return A list of DTARule objects, or NULL if no rules are defined.
#' @examples
#' ds <- create_example_DTADataSetTabular(2)
#' rules(ds)
#' @name rules
#' @export
method(rules, DTADataSetTabular) <- function(x, ...) {
  return(x@specs@rules)
}


#' @title Create Example DTADataSetTabular
#' @description
#' Creates and returns an example DTADataSetTabular object.
#' @importFrom cli cli_abort
#' @param index Integer. Index of the example to create.
#'
#' @return An example DTADataSetTabular object.
#' @examples
#' create_example_DTADataSetTabular()
#' @export
create_example_DTADataSetTabular <- function(index = 1) {
  # Create sample tables
  table1 <- arrow_table(data.frame(
    STUDYID = c("STUDY001", "STUDY001", "STUDY001"),
    SUBJID = c("001", "002", "003"),
    VISIT = c("SCREENING", "BASELINE", "WEEK_4"),
    AGE = c(25, 34, 29)
  ))

  table2 <- arrow_table(data.frame(
    STUDYID = c("STUDY001", "STUDY001", "STUDY001"),
    SUBJID = c("001", "002", "003"),
    PARAM = c("HEIGHT", "WEIGHT", "BMI"),
    AVAL = c(175.2, 68.5, 22.3)
  ))

  switch(index,
    `1` = {
      DTADataSetTabular(
        id = "example_container_specs_without_data",
        specs = create_example_DTAColumnSpecCollection(1),
      )
    },
    `2` = {
      DTADataSetTabular(
        id = "demographics",
        name = "Demographics",
        specs = create_example_DTAColumnSpecCollection(1),
        tables = list("tab1" = table1)
      )
    },
    `3` = {
      DTADataSetTabular(
        id = "vitals",
        name = "Vital signs",
        specs = create_example_DTAColumnSpecCollection(2),
        tables = list("tab2" = table2)
      )
    },
    cli::cli_abort("No example available for the provided index.")
  )
}

#' @importFrom cli cli_alert_info cli_alert cli_text
#' @importFrom stringr str_c str_glue
#' @name print
#' @export
method(print, DTADataSetTabular) <- function(x, ...) dta_print_tabular(x)

# The body of print() for a tabular dataset; the matrix method prints it first.
dta_print_tabular <- function(x, class_label = "DTADataSetTabular", columns_word = "columns") {
  cli::cli_div(theme = list(span.emph = list(color = "orange")))
  cli_text("<{.emph {class_label}}> : {.field {x@id}}")

  print_info(x)

  if (!is.null(x@specs)) {
    cli_alert_info("Specs:")
    cli_alert("{columns_word} ({length(x@specs@columns)}): {column_preview(x@specs)}")
    cli_alert("rules ({length(x@specs@rules)}): {rule_preview(x@specs)}")
  } else {
    cli_alert_info("Specs: none")
  }

  n_targets <- length(x@tables)

  if (n_targets > 0) {
    table_names <- names(x@tables)

    if (n_targets > 5) {
      shown_names <- c(table_names[1:4], "...", table_names[n_targets])
    } else {
      shown_names <- table_names
    }

    # The names are INTERPOLATED, never pasted into the markup: cli parses
    # `{...}` in the string it is handed, so a table called `a{b}` (from a
    # delivered `a{b}.csv`) took print() down with "Could not evaluate cli `{}`
    # expression". Braces inside an interpolated value are escaped by cli
    # itself. cli_vec() only restores the separators the paste produced -- cli
    # would otherwise write "a, b and c" where this has always written
    # "a, b, c".
    shown <- cli::cli_vec(
      shown_names,
      list("vec-sep" = ", ", "vec-last" = ", ")
    )
    cli_alert_info("Tables ({n_targets}): {.field {shown}}")
  } else {
    cli_alert_info("Tables: {.emph none}")
  }

  invisible(x)
}


#' @importFrom cli cli_alert_info cli_alert
#' @importFrom stringr str_c str_glue
#' @name print_short_info
#' @export
method(print_short_info, DTADataSetTabular) <- function(x, ...) {
  # super(print_short_info, x)
  method(print_short_info, DTADataSet)(x)
  if (!is.null(x@specs)) {
    cli_alert(
      "Specs: {length(x@specs@columns)} columns, {length(x@specs@rules)}, rules"
    )
  } else {
    cli_alert("Specs: none")
  }

  n_targets <- length(x@tables)

  if (n_targets > 0) {
    cli_alert("Tables: ({n_targets})")
  } else {
    cli_alert("Tables: {.emph none}")
  }

  return(invisible(x))
}


#' @title Load a file into a DTADataSetTabular
#' @description
#' Load the content of the file into dataset
#' @section Arguments for a tabular dataset:
#'   \describe{
#'     \item{file}{file to be loaded}
#'     \item{handler_index}{Single character or numeric index selecting the file
#'       handler within the dataset. Defaults to \code{1}.}
#'     \item{name}{Name the table is stored under. Defaults to the file's base
#'       name with any compression suffix and then the extension removed, so
#'       \code{x.csv} and \code{x.csv.gz} name the same table and a compressed
#'       redelivery replaces the earlier one instead of adding a second.
#'       Loading under a name that is already bound drops that table's
#'       validation state, so no report shows the replaced table's verdict.}
#'     \item{stream}{whether to keep the file lazy rather than reading it into
#'       memory. See \code{\link{load_file}}. A SAS dataset or transport file
#'       (\code{\link{DTAFileSAS7BDAT}}, \code{\link{DTAFileXPT}}) cannot be
#'       streamed: \code{"auto"} reads it into memory with a message, and
#'       \code{"always"} is refused.}
#'   }
#' @return object of class DTADataSetTabular with loaded data
#' @examples
#' file_handler <- DTAFileCSV(filename = "clinical_data.csv")
#' ds <- DTADataSetTabular(
#'   id = "demo",
#'   specs = create_example_DTAColumnSpecCollection(1),
#'   files = list(file_handler)
#' )
#' file <- system.file("extdata", "clinical_data.csv", package = "DTAtools")
#' ds <- load_file(ds, file = file, handler_index = 1)
#' names(tables(ds))
#'
#' # The same file kept lazy: nothing is read until check() scans it.
#' ds_lazy <- load_file(
#'   ds,
#'   file = file, handler_index = 1, stream = "always"
#' )
#' names(tables(ds_lazy))
#' @usage load_file(x, ...)
#' @rdname load_file
#' @export
method(load_file, DTADataSetTabular) <- function(
  x,
  file,
  # Defaulted to 1, as the documentation has always promised and as the file
  # dataset's method already does. Without the default a caller who omitted it
  # hit R's own "argument is missing" from inside the guard below.
  handler_index = 1,
  # See dta_default_table_name() for why the compression suffix goes first.
  name = dta_default_table_name(file),
  stream = getOption("DTAtools.stream", "auto")
) {
  # Shared with the file dataset's method rather than restated. The guard this
  # replaces was `handler_index < 1 || handler_index > length(x@files)`, run on
  # a value that could be NULL, NA, length > 1 or character -- so `"1"` reached
  # files() as a NAME and aborted with "The following datasets not found: 1",
  # even though a character index is documented as accepted.
  handler_index <- dta_resolve_file_handler_index(handler_index, x@files)

  handler <- files(x, handler_index)

  # Validated here, before `name` (whose default is derived from `file`) is
  # first forced by the replacement guard below: a non-scalar `file` would
  # otherwise reach that `if` as a length > 1 condition and die with R's own
  # message instead of this package's.
  file <- dta_assert_single_file_path(file, "load_file")
  if (!is.character(name) || length(name) != 1 || is.na(name) || !nzchar(name)) {
    cli::cli_abort(
      "{.fn load_file} requires {.arg name} to be a single non-missing, non-empty string."
    )
  }
  dta_assert_not_container(x, handler, file)

  dta_load_tabular(x, file, handler, name, stream, handler_index = handler_index)
}

# The compression suffix is stripped BEFORE the extension, so `x.csv` and
# `x.csv.gz` name the same table. Stripping only the last extension made a
# gzipped redelivery land under `x.csv` -- a second table beside `x`, with the
# first one's data and verdict left standing next to it.
#' @keywords internal
dta_default_table_name <- function(file) {
  tools::file_path_sans_ext(dta_strip_compression_extension(basename(file)))
}

# Whether `load_file()` keeps the file lazy. One function, because the matrix
# method must know BEFORE it reads whether the table is coerced here (eager) or
# per batch by check() (lazy), and the two must never disagree.
#' @keywords internal
dta_load_is_lazy <- function(stream, file, handler) {
  lazy <- dta_resolve_stream_mode(stream, file)

  # A SAS dataset has no lazy reader. "auto" is a guess about size, not an
  # instruction, so it falls back to reading into memory -- and says so, because
  # that is the one case where the guess was "too big". An explicit
  # `stream = "always"` is an instruction, and still reaches open_file(), whose
  # base method refuses it.
  if (
    lazy &&
      inherits(handler, "DTAtools::DTAFileSAS7BDAT") &&
      !(isTRUE(stream) || identical(stream, "always"))
  ) {
    cli::cli_inform(
      "Reading {.path {file}} into memory: a SAS dataset cannot be streamed.",
      class = "dta_sas7bdat_in_memory"
    )
    lazy <- FALSE
  }
  lazy
}

# The body of load_file() after its guards, shared by the tabular and the matrix
# method. `column_names` (verbatim names for the file's columns; the header line
# is skipped) and `coerce_specs` (what an eager table is typed by) are what a
# matrix changes; the defaults are tabular behaviour.
#' @keywords internal
dta_load_tabular <- function(x, file, handler, name, stream, column_names = NULL, coerce_specs = x@specs,
                             lazy = dta_load_is_lazy(stream, file, handler),
                             handler_index = NA_integer_) {
  # How it arrived: on its own, and for which file entry (what the per-entry
  # file count is judged by). load_delivery() overwrites this with its chain.
  rec <- list(
    file = basename(file), container = character(), via = "file",
    handler = as.integer(handler_index)
  )

  # Whatever is bound under this name now is about to be replaced, so any
  # verdict recorded against it describes data that is no longer here. Left
  # behind, validation_status() keeps reporting the replaced table's result
  # under the new table's name until the next check() happens to run -- the file
  # dataset's method already clears its counterpart on replacement, and this
  # mirrors it. Import issues are re-derived below on both branches.
  if (name %in% names(x@tables)) {
    x@validation_index[[name]] <- NULL
    x@validation_store[[name]] <- NULL
  }

  # This is where a dataset's specs and its file handler meet, so it is the only
  # place that can tell the reader what the columns are: `read_file()` dispatches
  # on the handler alone and a bare `DTAFile` has no specification to consult.
  #
  # The specs are needed in *both* halves of the read, for damage that happens at
  # different times:
  #
  # * At parse time, because the reader infers a column's type from its contents
  #   before any code here sees the data. A column of quoted subject ids reads as
  #   an integer and "007" arrives as 7, with the leading zeros already gone --
  #   which no later guard can undo. Passing the specs pins the columns declared
  #   as text to text.
  # * At coercion time, because inference also runs the other way: one
  #   unparseable cell turns a whole declared-numeric column into text. Applying
  #   the declared type makes the column a number, that one cell NA, and that one
  #   cell an import error.

  if (lazy) {
    # Lazy: the table is a scan plan, not data. The second half of the read --
    # coercion, and the import issues it finds -- cannot happen here, because
    # there are no rows yet. It happens per batch inside check(), which is the
    # only thing that ever pulls rows through. So import_issues stays empty
    # until check() has run; the issues are the same ones, found later.
    x@tables[[name]] <- dta_open_delivery(handler, file, specs = x@specs, column_names = column_names)
    x@import_issues[[name]] <- NULL

    return(dta_set_provenance(x, name, rec))
  }

  # An eager read inflates the whole stream into memory (or, for SAS, into a
  # full-size temporary file first), and the "auto" size guess is a typical ratio,
  # not a bound -- so a gzip file is judged by what it inflates to here, for
  # every caller of load_file(), not only for load_delivery(). A transport file
  # checks its own member size (dta_read_xpt()).
  if (!inherits(handler, "DTAtools::DTAFileXPT")) {
    dta_check_inflated_size(file)
  }

  coerced <- dta_coerce_table_to_specs(
    handler |> read_file(file, specs = x@specs, column_names = column_names),
    coerce_specs
  )

  x@tables[[name]] <- coerced$table

  # Canonical copy on the dataset, keyed by table name. The same frame also
  # rides on the table itself, so a change in the issues changes the table hash
  # and check() cannot skip revalidation with a stale result.
  if (nrow(coerced$issues) > 0) {
    x@import_issues[[name]] <- coerced$issues
  } else {
    x@import_issues[[name]] <- NULL
  }

  dta_set_provenance(x, name, rec)
}

# How a lazily held delivery was opened: the attribute on the `Dataset` that
# lets check() open it again. Not the key of a transcoded one
# (dta_dataset_transcode_key), which says that the scan reads a converted copy.
#' @keywords internal
dta_dataset_open_key <- "dta_dataset_open"

# The same record by path, for a dataset that lost its attribute:
# arrow::open_dataset(list(a, b)) builds the datasets of a union anew, and
# nothing on them says which opening of its file each came from. So every way a
# file was opened in this session is kept: the plan and the column names, once
# for each handler and header.
# ponytail: grows by one small entry per such opening until the session ends.
#' @keywords internal
`__DTAtools_opened_files__` <- new.env(parent = emptyenv())

# The delivery each converted copy was made from, by the name of the copy. The
# transcode cache forgets a copy when the delivery is loaded again, and a union
# built over it would then name a file the user never saw.
#' @keywords internal
`__DTAtools_converted_copies__` <- new.env(parent = emptyenv())

#' @keywords internal
dta_remember_copy <- function(dataset) {
  plan <- attr(dataset, dta_dataset_transcode_key, exact = TRUE)
  if (!is.null(plan)) {
    for (copy in basename(dataset$files)) {
      assign(copy, plan$path, envir = `__DTAtools_converted_copies__`)
    }
  }
  dataset
}

# Opens a delivery lazily and records how. The names and the lines to skip of a
# `Dataset` are fixed when it is opened, from the header the file has then; a
# file replaced by one with other columns would be read under the old names.
# The fingerprint is taken before the header is read, so a file rewritten in
# between counts as changed. A transcoded dataset carries its own plan.
#' @keywords internal
dta_open_delivery <- function(handler, file, specs, column_names = NULL) {
  path <- normalizePath(file, winslash = "/", mustWork = FALSE)
  fingerprint <- dta_source_fingerprint(path)
  dataset <- open_file(handler, file, specs = specs, column_names = column_names)
  if (is.null(attr(dataset, dta_dataset_transcode_key, exact = TRUE))) {
    plan <- list(
      path = path, fingerprint = fingerprint,
      handler = handler, specs = specs, column_names = column_names
    )
    attr(dataset, dta_dataset_open_key) <- plan
    header <- names(dataset$schema)
    openings <- `__DTAtools_opened_files__`[[path]]
    openings[[dta_hash_object(list(dta_checked_parts(handler), column_names, header))]] <-
      list(plan = plan, header = header)
    assign(path, openings, envir = `__DTAtools_opened_files__`)
  }
  dta_remember_copy(dataset)
}

# The ways `source` may have been opened, each a list(plan, header): the one it
# is stamped with, or every one on record for its file.
#' @keywords internal
dta_openings_of <- function(source) {
  plan <- attr(source, dta_dataset_open_key, exact = TRUE)
  if (!is.null(plan)) {
    return(list(list(plan = plan, header = names(source$schema))))
  }
  files <- tryCatch(source$files, error = function(e) character(0))
  if (length(files) != 1) {
    return(list())
  }
  `__DTAtools_opened_files__`[[normalizePath(files, winslash = "/", mustWork = FALSE)]]
}

# Whether the file has another header now than when it was opened so. One that
# cannot be opened any more has; one that is gone is left to
# dta_missing_table_files().
#' @keywords internal
dta_header_moved <- function(opening) {
  plan <- opening$plan
  if (!file.exists(plan$path) || identical(dta_source_fingerprint(plan$path), plan$fingerprint)) {
    return(FALSE)
  }
  now <- tryCatch(
    names(open_file(plan$handler, plan$path, specs = plan$specs, column_names = plan$column_names)$schema),
    error = function(e) NULL
  )
  !identical(now, opening$header)
}

# `table`, or the dataset opened anew when its delivery was changed since it was
# opened. A file that is gone is left to dta_missing_table_files().
#' @keywords internal
dta_follow_delivery <- function(table) {
  plan <- attr(table, dta_dataset_open_key, exact = TRUE)
  if (is.null(plan)) {
    return(dta_remember_copy(dta_refresh_transcoded_dataset(table)))
  }
  if (!file.exists(plan$path) || identical(dta_source_fingerprint(plan$path), plan$fingerprint)) {
    return(table)
  }
  dta_open_delivery(plan$handler, plan$path, specs = plan$specs, column_names = plan$column_names)
}

# The delivered files a query or a union may read under a header they no longer
# have, each named by what helps. Neither can follow its delivery: a query is
# made of the column names it was built over, and which opening of a file is in
# a union is not known, so any that is out of date refuses it. Such an opening
# stays on record for the session; the file in another folder has none. A plain
# dataset is dealt with by dta_follow_delivery().
#' @keywords internal
dta_header_changed_files <- function(table) {
  if (inherits(table, "Dataset") && !inherits(table, "UnionDataset")) {
    return(character(0))
  }
  changed <- Filter(function(source) {
    any(vapply(dta_openings_of(source), dta_header_moved, logical(1)))
  }, dta_lazy_sources(table))
  remedy <- vapply(changed, function(source) {
    if (is.null(attr(source, dta_dataset_open_key, exact = TRUE))) {
      "load it from another folder, or in a new R session, and build the query or union again"
    } else {
      "load it again and build the query again"
    }
  }, character(1))
  stats::setNames(vapply(changed, function(source) dta_delivered_files(source)[[1]], character(1)), remedy)
}

# Whether the Arrow object is only a shell: what it points to does not survive
# saveRDS()/readRDS(), and any use of it stops with Arrow's own error.
#' @keywords internal
dta_table_is_detached <- function(table) {
  if (inherits(table, "arrow_dplyr_query")) {
    query <- unclass(table)
    parts <- list(query$.data, query$join$right_data, query$union_all$right_data)
    return(any(vapply(parts, dta_table_is_detached, logical(1))))
  }
  inherits(table, "ArrowObject") &&
    # A pointer comes back from serialisation as a null one.
    identical(table$pointer(), unserialize(serialize(table$pointer(), NULL)))
}

#' @keywords internal
dta_assert_table_attached <- function(table, name = NULL) {
  if (!dta_table_is_detached(table)) {
    return(invisible(NULL))
  }
  what <- if (is.null(name)) "The table" else paste0("Table '", name, "'")
  cli::cli_abort(
    c(
      "{what} can no longer be read: its data is not part of an object restored with {.fn readRDS}.",
      i = "Load it again with {.fn load_file} or {.fn load_delivery}."
    ),
    class = "dta_table_detached"
  )
}

# What identifies `table` as it is now: dta_table_change_signal(), or for a
# detached table the stamp it carries. A digest taken here is stamped on the
# table, so asking for the status does not serialise it every time.
#' @keywords internal
dta_table_signal_now <- function(table) {
  if (dta_table_is_detached(table)) {
    return(dta_table_hash_stamp(table))
  }
  signal <- dta_table_change_signal(table)
  if (inherits(table, "Table") && is.null(dta_table_hash_stamp(table))) {
    dta_stamp_table_hash(table, signal)
  }
  signal
}

# Whether the verdict recorded in `entry` is about `table` and the specs as they
# are now. A table without a signal of its own (a query, a reader, a dataset in
# memory or on another file system) has to be the very object that was checked,
# which the entry holds for this comparison, over unchanged local files.
#' @keywords internal
dta_verdict_is_current <- function(table, entry, specs_hash) {
  if (!identical(entry$specs_hash, specs_hash)) {
    return(FALSE)
  }
  recorded <- entry$source_signal
  same_object <- is.null(entry$table_hash) && identical(entry$checked_table, table)
  if (dta_table_is_lazy(table) && dta_table_is_detached(table)) {
    return(
      (same_object || !is.null(entry$table_hash)) &&
        identical(dta_files_signal(names(recorded)), recorded)
    )
  }
  now <- dta_table_signal_now(table)
  if (is.null(now)) {
    return(same_object && identical(dta_table_source_signal(table), recorded))
  }
  identical(entry$table_hash, now)
}

# The status row of a verdict that no longer applies: no `ok` and no counts,
# only when and in which run it was reached.
#' @keywords internal
dta_outdated_validation_row <- function(table_name, entry, target_type = "table") {
  entry[c("n_columnspec_errors", "n_rule_errors", "n_import_errors")] <- NA_integer_
  dta_validation_result_to_row(
    table_name = table_name, status = "outdated", index_entry = entry,
    target_type = target_type, ok = NA
  )
}

# The files a lazily held table plans to scan that are no longer there.
#
# An Arrow `Dataset`, which is what `load_file(stream = "always")` produces, and
# a query over one: their backing files are knowable without consuming them (the
# file list is read from the plan, not from disk). A materialised Table has no
# files; a reader is left to the scanner, which is where any other failure has
# always surfaced.
#
# `dta_dataset_source_files()`, not `$files`, for the same reason the change
# signal uses it: a dataset over a non-UTF-8 delivery scans a transcoded COPY,
# and the copy is neither what the user delivered nor what they can act on. Read
# from `$files` this reported an absent delivery by a `tempdir()` path the user
# never chose, and reported an absent COPY -- which is the session's own
# housekeeping, not a delivery failure -- as though the data had gone. The
# missing copy of a dataset is instead re-made by
# `dta_follow_delivery()`, which runs immediately before this in
# `check()`; a query or a union keeps its copy, so that one counts. Another
# file system is asked about its own paths, which `file.exists()` does not know.
#
# Returns `character(0)` -- "nothing missing, carry on" -- for every other
# holding and whenever the file list cannot be read at all. An unfamiliar
# holding is a reason to fall back to scanning, not a reason to fail.
#' @keywords internal
dta_missing_table_files <- function(table) {
  files <- dta_local_source_files(table)
  elsewhere <- lapply(dta_lazy_sources(table), function(source) {
    fs <- source$filesystem
    if (is.null(fs) || inherits(fs, "LocalFileSystem")) {
      return(character(0))
    }
    info <- tryCatch(fs$GetFileInfo(source$files), error = function(e) list())
    source$files[vapply(info, function(i) i$type == arrow::FileType$NotFound, logical(1))]
  })
  c(files[!file.exists(files)], unlist(elsewhere))
}

# Whether a tabular dataset holds a number of files outside the bounds its
# handlers declare. A tabular dataset keeps no file list of its own; each
# `load_file()` binds one table, so the supplied count is `length(ds@tables)`.
# NULL when there is nothing to judge (no handlers, no tables, not tabular) or
# the count is within bounds; otherwise a list describing the mismatch.
#
# The declared counts belong to the file ENTRIES. With two or more entries, and
# the entry of every table known (load_file() and load_delivery() record it in
# the table's provenance, `handler`), each entry is judged against its own
# bounds, so one entry's surplus cannot hide another entry's missing file; the
# numeric fields of the result stay dataset-wide (tables supplied, the sums of
# the minimums and of the maximums) and the message names every entry that is
# out of bounds. A table put into `@tables` directly has no such record: its
# presence puts the dataset back on the one dataset-wide total.
#' @keywords internal
dta_tabular_file_count_finding <- function(ds) {
  if (!inherits(ds, "DTAtools::DTADataSetTabular") ||
    length(ds@files) == 0 ||
    length(ds@tables) == 0) {
    return(NULL)
  }

  n <- length(ds@tables)
  # A bound that is missing, NaN or not a single number is no bound on that side
  # (min -> 0, max -> Inf). `if (NA)` would otherwise abort the whole DTA check.
  as_bound <- function(v, none) if (length(v) != 1 || !is.numeric(v) || is.na(v)) none else v
  lo <- as_bound(min_number_of_files(ds), 0)
  hi <- as_bound(max_number_of_files(ds), Inf)

  fmt <- function(v) format(v, scientific = FALSE)
  wanted <- function(lo, hi) {
    if (lo == hi) {
      fmt(lo)
    } else if (is.infinite(hi)) {
      paste0("at least ", fmt(lo))
    } else {
      paste0("between ", fmt(lo), " and ", fmt(hi))
    }
  }

  entry_of <- dta_tabular_table_entries(ds)
  if (length(ds@files) > 1L && !anyNA(entry_of)) {
    out_of_bounds <- character()
    for (k in seq_along(ds@files)) {
      h <- ds@files[[k]]
      bounds <- dta_entry_count_bounds(h)
      lo_k <- as_bound(bounds$lo, 0)
      hi_k <- as_bound(bounds$hi, Inf)
      n_k <- sum(entry_of == k)
      if (n_k < lo_k || n_k > hi_k) {
        out_of_bounds <- c(out_of_bounds, paste0(
          "entry '", paste(h@filename, collapse = " | "), "' expects ",
          wanted(lo_k, hi_k), " file(s), got ", fmt(n_k)
        ))
      }
    }
    if (length(out_of_bounds) == 0) {
      return(NULL)
    }
    message <- paste0("Dataset '", ds@id, "': ", paste(out_of_bounds, collapse = "; "), ".")
  } else {
    if (n >= lo && n <= hi) {
      return(NULL)
    }
    message <- paste0(
      "Dataset '", ds@id, "' expects ", wanted(lo, hi), " file(s), got ", fmt(n), "."
    )
  }

  list(
    dataset = ds@id,
    n_supplied = n,
    min = lo,
    max = hi,
    message = message
  )
}

# The file entry (an index into `ds@files`) each table was loaded for, in table
# order, as the table's provenance records it; NA where there is no record, or
# where the recorded entry no longer exists or no longer takes the recorded file
# name (entries removed or reordered after loading leave indices that point
# elsewhere, and a record is believed only while it is still true), and where
# another entry of the same kind takes the file too.
#' @keywords internal
dta_tabular_table_entries <- function(ds) {
  prov <- dta_provenance(ds)
  vapply(names(ds@tables), function(nm) {
    rec <- prov[[nm]]
    k <- if (is.list(rec)) rec[["handler"]] else NULL
    file <- if (is.list(rec)) rec[["file"]] else NULL
    if (!is.numeric(k) || length(k) != 1L || is.na(k) || k < 1 || k > length(ds@files) ||
      !is.character(file) || length(file) != 1L || is.na(file)) {
      return(NA_integer_)
    }
    if (!isTRUE(any(matches_filename(ds@files[[k]], file)))) {
      return(NA_integer_)
    }
    # A file that another entry of the same kind (literal or pattern) takes as
    # well is not attributable: load_delivery() hands it to the first of them,
    # which says nothing of which entry its deliverer meant. (A literal entry
    # that takes the file wins over a pattern entry, as routing documents.)
    same_kind <- isTRUE(ds@files[[k]]@pattern)
    for (j in setdiff(seq_along(ds@files), k)) {
      other <- ds@files[[j]]
      if (identical(isTRUE(other@pattern), same_kind) && isTRUE(any(matches_filename(other, file)))) {
        return(NA_integer_)
      }
    }
    as.integer(k)
  }, integer(1), USE.NAMES = FALSE)
}

# The status row of a table checked against zero column specs. There is nothing
# to check it against, so it is neither valid nor invalid.
#
# `ok = NA`, never FALSE, is what keeps this from reading as a data failure:
# n_valid counts `ok == TRUE` and n_invalid counts `ok == FALSE` (see
# dta_results_from_status() in R/validationReporting.R), both with
# na.rm = TRUE, so an NA row is excluded from both tallies rather than counted
# as either. That is the whole point -- a dataset with no column specification
# must report as INCOMPLETE, not as a clean "VALIDATION PASSED", which is
# exactly what it did before: zero specs meant zero errors on every axis.
#' @keywords internal
dta_unspecified_validation_row <- function(table_name, target_type = "table") {
  # Delegates to the shared row builder rather than restating the schema. There
  # were already three copies of this column set in the package; a fourth here
  # would mean an eleventh status column has to be added in four places, and
  # missing one makes rbind() inside validation_status() abort the first time a
  # dataset holds one specified and one unspecified table.
  #
  # `ok = NA` is passed explicitly because the builder's default is
  # isTRUE(entry$ok), which would flatten NA to FALSE -- see the comment there
  # for why NA rather than FALSE is the correct verdict for "unspecified".
  dta_validation_result_to_row(
    table_name = table_name,
    status = "unspecified",
    target_type = target_type,
    ok = NA,
    index_entry = list(
      ok = NA,
      validated_at = NA_character_,
      run_id = NA_character_,
      validation_run = NA_character_,
      n_columnspec_errors = NA_integer_,
      n_rule_errors = NA_integer_,
      n_import_errors = NA_integer_
    )
  )
}

# ---- hooks of check() ---------------------------------------------------------
#
# Three points where a subclass changes what check() does without a copy of it.
# A tabular dataset returns today's value from each; DTADataSetMatrix overrides
# them (R/DTADataSetMatrix-class.R).

# The column specs `table` is validated against.
#' @keywords internal
dta_table_specs <- S7::new_generic("dta_table_specs", "x", function(x, table, ...) S7_dispatch())
method(dta_table_specs, DTADataSetTabular) <- function(x, table, ...) x@specs

# What decides that a recorded verdict is out of date as far as the specs go:
# everything but the labels and descriptions, which no check reads.
#' @keywords internal
dta_specs_fingerprint <- S7::new_generic("dta_specs_fingerprint", "x", function(x, ...) S7_dispatch())
method(dta_specs_fingerprint, DTADataSetTabular) <- function(x, ...) list(x@specs)

# The hash of it. Taking the specs of 1000 columns apart takes 0.35 s, and
# validation_status() asks every time, so the last few are remembered.
# identical() on the very same object costs nothing.
#' @keywords internal
`__DTAtools_specs_hashes__` <- new.env(parent = emptyenv())

#' @keywords internal
dta_specs_hash <- function(x) {
  specs <- dta_specs_fingerprint(x)
  recent <- `__DTAtools_specs_hashes__`$recent
  for (known in recent) {
    if (identical(known$specs, specs)) {
      return(known$hash)
    }
  }
  hash <- dta_hash_object(dta_checked_parts(specs))
  assign(
    "recent", c(list(list(specs = specs, hash = hash)), recent)[seq_len(min(20, length(recent) + 1))],
    envir = `__DTAtools_specs_hashes__`
  )
  hash
}

# An S7 object as the plain list of its properties, at every depth, without
# `label` and `description`.
#' @keywords internal
dta_checked_parts <- function(x) {
  if (inherits(x, "S7_object")) {
    # A specification holds no function and no environment; S7 adds its class
    # as one of them, which is not the same after readRDS().
    parts <- Filter(function(p) !is.function(p) && !is.environment(p), attributes(x))
    kept <- setdiff(names(parts), c("label", "description"))
    return(lapply(parts[sort(kept, method = "radix")], dta_checked_parts))
  }
  if (is.list(x)) {
    x[] <- lapply(x, dta_checked_parts)
  }
  x
}

# NULL, or list(failure, structure): `failure` is a message that makes the table
# this table's failure (and nothing is validated), `structure` what the engine
# is handed as `structure =`.
#' @keywords internal
dta_table_structure <- S7::new_generic("dta_table_structure", "x", function(x, name, table, ...) S7_dispatch())
method(dta_table_structure, DTADataSetTabular) <- function(x, name, table, ...) NULL

#' @title Validation Status for DTADataSetTabular
#' @description Returns a compact status table for validated tables.
#' @param x A \code{DTADataSetTabular} or \code{DTADataSetFile} object.
#' @param ... Additional arguments:
#'   \describe{
#'     \item{tables}{NULL (default), character table names, or numeric table indices.}
#'   }
#' @return A data.frame with one row per table (per file, for a
#'   \code{DTADataSetFile}) and the columns \code{table}, \code{target_type}
#'   (\code{"table"} or \code{"file"}), \code{status}, \code{ok},
#'   \code{validated_at}, \code{run_id}, \code{validation_run},
#'   \code{n_columnspec_errors}, \code{n_rule_errors} and
#'   \code{n_import_errors}. \code{status} is \code{"validated"},
#'   \code{"not_validated"}, \code{"outdated"} or, for a table checked against
#'   no column specification, \code{"unspecified"}; \code{ok} is \code{NA} for
#'   the last three. \code{"outdated"} means that the data or the
#'   specification (column specs and rules) changed after the check: the
#'   verdict no longer applies, so the counts are \code{NA} too, while
#'   \code{validated_at}, \code{run_id} and \code{validation_run} still name
#'   the check it came from. \code{\link{check}()} validates the table again.
#'   Labels and descriptions are not part of what is checked. A file is compared
#'   by its size and modification time. A \code{DTADataSetFile} lists every
#'   target \code{check()} would judge: each delivered file, each required entry
#'   without a file, and each entry with too few or too many. A dataset with no
#'   tables (no targets) yields a zero-row data.frame with the same columns.
#' @examples
#' ds <- check(create_example_DTADataSetTabular(2))
#' validation_status(ds)
#' @usage validation_status(x, ...)
#' @name validation_status
#' @export
validation_status <- S7::new_generic("validation_status", "x")

#' @export
S7::method(validation_status, DTADataSetTabular) <- function(x, tables = NULL) {
  target_tables <- dta_table_id_to_names(x, tables)
  specs_hash <- dta_specs_hash(x)

  rows <- lapply(target_tables, function(table_name) {
    entry <- x@validation_index[[table_name]]
    # Checked against no columns, while the specs declare some now.
    was_unspecified <- identical(entry$status, "unspecified") && length(x@specs@columns) > 0
    if (is.null(entry) || was_unspecified) {
      # Delegates to the shared row builder rather than a fourth inline copy of
      # this column set -- see dta_unspecified_validation_row(), which the call
      # below mirrors exactly (only the status string differs). `ok = NA` is
      # passed explicitly for the same reason it is there: the builder's
      # default is isTRUE(index_entry$ok), which would flatten this NA to
      # FALSE and misreport "never checked" as "failed".
      return(dta_validation_result_to_row(
        table_name = table_name,
        status = "not_validated",
        target_type = "table",
        ok = NA,
        index_entry = list(
          ok = NA,
          validated_at = NA_character_,
          run_id = NA_character_,
          validation_run = NA_character_,
          n_columnspec_errors = NA_integer_,
          n_rule_errors = NA_integer_,
          n_import_errors = NA_integer_
        )
      ))
    }

    # A table checked while `specs@columns` was empty is tagged in its index
    # entry rather than routed through dta_validation_result_to_row(): that
    # helper forces `ok = isTRUE(index_entry$ok)`, which would turn the
    # deliberate `NA` back into `FALSE` and misreport "incomplete" as
    # "failed".
    if (identical(entry$status, "unspecified")) {
      return(dta_unspecified_validation_row(table_name = table_name, target_type = "table"))
    }

    if (!dta_verdict_is_current(x@tables[[table_name]], entry, specs_hash)) {
      return(dta_outdated_validation_row(table_name, entry))
    }

    dta_validation_result_to_row(
      table_name = table_name,
      status = "validated",
      index_entry = entry
    )
  })

  # rbind() of an empty list is NULL, and check(DTA) calls nrow() on whatever
  # this returns -- so a dataset with no tables bound yet has to answer with an
  # empty FRAME carrying the real columns, not with nothing at all. The file
  # dataset's method has always done this; the tabular one used to abort long
  # before reaching here, taking the whole DTA's report down with it.
  if (length(rows) == 0) {
    return(dta_file_empty_status_row(character(0), target_type = "table"))
  }

  do.call(rbind, rows)
}


#' @title Retrieve Validation Errors for One Table
#' @description
#' Returns detailed validation output for one table, either from in-memory
#' store or from persisted artifact.
#' @param x A \code{DTADataSetTabular} or \code{DTADataSetFile} object.
#' @param ... Additional arguments:
#'   \describe{
#'     \item{table}{Character or numeric table identifier.}
#'     \item{source}{Character. One of \code{"auto"}, \code{"memory"}, or \code{"artifact"}.}
#'   }
#' @return A list with detailed validation output, of class
#'   \code{dta_validation_details}. Use \code{as.data.frame()} on it to get one
#'   row per reported error.
#' @examples
#' ds <- check(create_example_DTADataSetTabular(2))
#' validation_errors(ds, table = "tab1")
#' @usage validation_errors(x, ...)
#' @name validation_errors
#' @export
validation_errors <- S7::new_generic("validation_errors", "x")

#' @export
S7::method(validation_errors, DTADataSetTabular) <- function(
  x,
  table,
  source = c("auto", "memory", "artifact")
) {
  source <- match.arg(source)
  table_name <- dta_one_table(dta_table_id_to_names(x, table))

  if (source %in% c("auto", "memory")) {
    in_memory <- x@validation_store[[table_name]]
    if (!is.null(in_memory)) {
      return(dta_as_validation_details(dta_assert_current_details(
        in_memory, sprintf("The validation result held for table '%s'", table_name)
      )))
    }
  }
  if (source == "memory") {
    dta_abort_not_in_memory(table_name)
  }

  entry <- x@validation_index[[table_name]]
  if (is.null(entry) || is.null(entry$artifact_path)) {
    cli::cli_abort(
      "No validation artifact available for table '{table_name}'. Run check() first with persist = TRUE."
    )
  }

  if (!file.exists(entry$artifact_path)) {
    cli::cli_abort(
      "Validation artifact for table '{table_name}' does not exist at '{entry$artifact_path}'."
    )
  }

  # Tagged on read, so memory and artifact results stay identical.
  dta_as_validation_details(dta_assert_current_details(
    readRDS(entry$artifact_path),
    sprintf("The validation artifact for table '%s'", table_name)
  ))
}


#' @title Clear Validation State
#' @description Clears in-memory validation state for one or all tables.
#' @param x A \code{DTADataSetTabular} object.
#' @param ... Additional arguments:
#'   \describe{
#'     \item{tables}{NULL (default), character table names, or numeric table indices.}
#'     \item{remove_artifacts}{Logical. If \'TRUE\', delete artifact files for selected tables.}
#'   }
#' @return Invisibly returns \code{x}.
#' @usage clear_validation(x, ...)
#' @name clear_validation
#' @export
clear_validation <- S7::new_generic("clear_validation", "x")

#' @export
S7::method(clear_validation, DTADataSetTabular) <- function(
  x,
  tables = NULL,
  remove_artifacts = FALSE
) {
  target_tables <- dta_table_id_to_names(x, tables)

  for (table_name in target_tables) {
    entry <- x@validation_index[[table_name]]

    if (remove_artifacts && !is.null(entry) && !is.null(entry$artifact_path)) {
      if (file.exists(entry$artifact_path)) {
        unlink(entry$artifact_path)
      }
    }

    x@validation_index[[table_name]] <- NULL
    x@validation_store[[table_name]] <- NULL
    x@import_issues[[table_name]] <- NULL
  }

  invisible(x)
}


#' @title Invalidate Validation Due to Spec Changes
#' @description
#' Marks validation as outdated for specified tables when specs are changed.
#' It is not called automatically: call it yourself after changing \code{@specs}
#' so the next \code{check()} revalidates.
#' @param x A \code{DTADataSetTabular} object.
#' @param tables NULL (default) to invalidate all tables, or character/numeric
#'   table identifiers.
#' @return Invisibly returns \code{x}.
#' @keywords internal
invalidate_by_spec_change <- function(x, tables = NULL) {
  target_tables <- dta_table_id_to_names(x, tables)

  for (table_name in target_tables) {
    entry <- x@validation_index[[table_name]]
    if (!is.null(entry)) {
      # Mark specs_hash as NULL to force re-validation on next check() call
      entry$specs_hash <- NULL
      x@validation_index[[table_name]] <- entry
    }
    # Import issues were derived under the old specs; drop them with the rest.
    x@import_issues[[table_name]] <- NULL
  }

  invisible(x)
}


#' @title Check DTADataSetTabular Tables
#' @description
#' Validates all tables or a specific table within a DTADataSetTabular object,
#' prints a validation summary to the console, and updates the object's
#' validation state.
#' @section Arguments for a tabular dataset:
#'   \describe{
#'     \item{tables}{NULL (default), character table names, or numeric table
#'       indices. If NULL and `tab` is also NULL, checks all tables.}
#'     \item{tab}{Character table name or numeric table index (optional). If
#'       provided, checks only this single table. Cannot be used together
#'       with `tables`.}
#'     \item{force}{Logical. If TRUE, forces re-validation even if unchanged.
#'       Default is FALSE: a table is skipped, and its recorded verdict kept,
#'       while neither its data nor its column specs and rules changed, unless
#'       the recorded detail was cut by a smaller \code{max_errors}.}
#'     \item{persist}{Logical. If TRUE (default), persists validation
#'       artifacts to disk.}
#'     \item{artifact_dir}{Character or NULL. Optional output directory for
#'       persisted validation artifacts.}
#'     \item{quiet}{Logical. If TRUE, suppresses console output. Default is FALSE.}
#'     \item{batch_rows}{Integer. The most rows in a batch of a table that was
#'       loaded with \code{stream = "always"}. Ignored for a table held in
#'       memory. Defaults to
#'       \code{getOption("DTAtools.stream_batch_rows", 131072L)}. On a delimited
#'       file a batch is one Arrow read block of about
#'       \code{getOption("DTAtools.stream_block_size")} bytes (8 MiB by
#'       default, as set when the file was loaded), and \code{batch_rows} only
#'       \emph{caps} a batch that is already larger. Neither bounds the scan's
#'       memory: Arrow reads ahead of the check, and by its default pauses only
#'       once about 1 GiB is queued.}
#'     \item{max_errors}{Integer, \code{Inf}, or NULL to hold everything in
#'       memory. Cap on the number of per-cell errors whose detail is held in
#'       RAM while scanning. Defaults to
#'       \code{getOption("DTAtools.max_errors", 10000L)}; the default is finite
#'       because retention is one row per bad cell, so an unbounded cap
#'       exhausts memory on a large dirty file exactly as holding the data
#'       would. The reported \emph{counts} and the verdict are exact either
#'       way -- the cap decides how much detail is kept, never what the answer
#'       is -- and rows past the cap spill to a session-temporary store that
#'       \code{\link{collect_full_errors}()} reassembles. It applies to a table
#'       held in memory as well, where it bounds retained detail only: there is
#'       no spill there, so the dropped rows are recovered only by checking
#'       again with a larger cap, which reads the table again even when it is
#'       unchanged. A table constructed in R and checked straight
#'       away, whose complete detail is wanted, should therefore pass
#'       \code{max_errors = Inf} -- it is already in memory, so the cap buys
#'       nothing and costs the detail.}
#'     \item{fail_fast}{Logical, default FALSE. Stop at the first batch that
#'       shows any problem instead of scanning to the end. On a table large
#'       enough to take hours, this answers \emph{is this valid?} without paying
#'       for a full pass -- the difference between seconds and hours when the
#'       data fails early. The report is then explicitly incomplete: it carries a
#'       \code{partial_scan} attribute, only rules that actually failed are
#'       listed, and axes that could not be settled report NA rather than TRUE,
#'       because a rule that has not failed yet has not passed. Ignored for a
#'       table held in memory.}
#'     \item{on_missing_column}{One of \code{"scan"} (default) or
#'       \code{"stop"}. A column the specs require but the table lacks is
#'       decidable from the column names alone. \code{"scan"} preserves existing
#'       behaviour and reports the absence once per row -- which on a 60 GB table
#'       means reading all of it to restate one fact hundreds of millions of
#'       times. \code{"stop"} reports it structurally and reads nothing; the
#'       result carries a \code{structural_only} attribute so no reader mistakes
#'       it for a verdict on the rows. Falls back to scanning when the columns
#'       cannot be determined without consuming the table.
#'       Unlike \code{fail_fast} and \code{use_threads}, this is \emph{not}
#'       ignored for a table held in memory: the column names are known there
#'       too, so the gate applies to every holding.}
#'     \item{use_threads}{Logical, default TRUE. Whether Arrow's Scanner uses
#'       multiple threads for I/O and decompression while scanning. Arrow
#'       buffers batches ahead of R in its own C++ pool, outside the R heap and
#'       invisible to \code{gc()}. Ignored for a table held in memory.}
#'   }
#' @return Invisibly returns the updated \code{DTADataSetTabular} object `x`,
#'   with \code{validation_index}/\code{validation_store} updated and a
#'   \code{"last_validation_summary"} attribute set. Use
#'   \code{validation_status()} on the returned object to obtain the
#'   validation summary data.frame.
#' @importFrom cli cli_h3 cli_alert_info cli_alert_success cli_alert_danger
#' @examples
#' ds <- create_example_DTADataSetTabular(2)
#' # Check all tables
#' ds <- check(ds)
#' # Check specific table
#' ds <- check(ds, tables = "tab1")
#' @usage check(x, ...)
#' @name check
#' @export
S7::method(check, DTADataSetTabular) <- function(
  x,
  tables = NULL,
  tab = NULL,
  force = FALSE,
  persist = TRUE,
  artifact_dir = NULL,
  quiet = FALSE,
  validation_run = NULL,
  batch_rows = getOption("DTAtools.stream_batch_rows", 131072L),
  max_errors = getOption("DTAtools.max_errors", 10000L),
  fail_fast = FALSE,
  on_missing_column = c("scan", "stop"),
  use_threads = TRUE,
  # Accepted and ignored: check(DTA) hands both dataset methods the effective
  # container glob of each file entry (entry index -> glob), and only a file
  # dataset has a missing target to name it in.
  .container_globs = NULL
) {
  # Matched here rather than only downstream so a typo is reported once, before
  # any table is touched, instead of after the first one has been scanned.
  on_missing_column <- match.arg(on_missing_column, c("scan", "stop"))

  # Handle single table vs multiple tables
  if (!is.null(tab) && !is.null(tables)) {
    cli::cli_abort("Cannot specify both 'tab' and 'tables' parameters. Use 'tab' for single table, 'tables' for multiple.")
  }

  # If single table is specified, use it; otherwise use tables parameter
  if (!is.null(tab)) {
    target_table_indices <- dta_table_id_to_names(x, tab)
    tables_to_check <- target_table_indices
    single_table_mode <- TRUE
  } else {
    tables_to_check <- tables
    single_table_mode <- FALSE
  }

  # Validate structure (from parent class)
  x <- S7::method(check, DTADataSet)(
    x,
    force = force,
    persist = persist,
    artifact_dir = artifact_dir,
    quiet = quiet,
    validation_run = validation_run
  )

  if (is.null(validation_run)) {
    validation_run <- dta_new_validation_run_id()
  }

  # Table-specific validation logic (override parent)
  target_tables <- dta_table_id_to_names(x, tables_to_check)
  specs_hash <- dta_specs_hash(x)
  output_rows <- list()

  # A dataset with no table bound is the ordinary state of a specification
  # whose data has not been delivered yet. It has to REPORT that -- and let
  # check(DTA) count it as work that did not happen -- rather than abort, which
  # is what it did before: one undelivered dataset took down the check(),
  # results() and messages() of every other dataset in the same DTA. The
  # summary attribute is a zero-row FRAME, never NULL, so nrow()/rbind() on it
  # keep working.
  if (length(target_tables) == 0) {
    if (!isTRUE(quiet)) {
      cli::cli_alert_warning(
        "Dataset {.field {x@id}} has no tables loaded; nothing was checked."
      )
    }

    attr(x, "last_validation_summary") <- dta_file_empty_status_row(
      character(0),
      target_type = "table"
    )

    return(invisible(x))
  }

  if (persist) {
    if (is.null(artifact_dir)) {
      artifact_dir <- if (!is.null(x@validation_artifact_dir)) {
        x@validation_artifact_dir
      } else {
        dta_default_validation_artifact_dir(x)
      }
    }
    dir.create(artifact_dir, recursive = TRUE, showWarnings = FALSE)
    x@validation_artifact_dir <- artifact_dir
  }

  for (idx in seq_along(target_tables)) {
    table_name <- target_tables[idx]
    current_table <- x@tables[[table_name]]

    # A dataset whose specs declare zero columns has nothing to check a table
    # against -- `dta_validate_any_table()` would run and report a hollow
    # pass, the exact "VALIDATION PASSED certificate covering ZERO checks"
    # this branch exists to prevent. `ok = NA`, not `FALSE`: this is not a
    # data failure, it is the absence of a specification, and `n_valid`/
    # `n_invalid` (both computed with `na.rm = TRUE`) must skip this row
    # rather than count it as either a pass or a fail. The dataset instead
    # reports as incomplete. Checked ahead of the `force`/`unchanged` skip
    # logic below because there is no validation run to skip -- there was
    # never one to begin with.
    if (length(x@specs@columns) == 0) {
      if (!isTRUE(quiet)) {
        cli::cli_alert_warning(
          "Dataset {.field {x@id}} declares no columns in its specs; table {.field {table_name}} was not checked."
        )
      }

      x@validation_index[[table_name]] <- list(status = "unspecified")

      output_rows[[length(output_rows) + 1]] <- dta_unspecified_validation_row(
        table_name = table_name,
        target_type = "table"
      )
      next
    }

    # Deliberately NOT as.data.frame() here. A lazy table is lazy precisely
    # because materialising it is not affordable, and hashing it to decide
    # whether to skip it would spend more than validating it costs.
    table_hash <- dta_table_signal_now(current_table)

    previous <- x@validation_index[[table_name]]

    # A RecordBatchReader is consumed by its first scan. Re-validating one
    # yields zero batches, and a zero-batch stream is indistinguishable from
    # clean data -- so the second check() would silently overwrite a real
    # verdict with a hollow ok = TRUE. Refusing is the only honest answer.
    if (inherits(current_table, "RecordBatchReader") && !is.null(previous)) {
      cli::cli_abort(c(
        "Table {.field {table_name}} is held as a {.cls RecordBatchReader}, which its previous validation consumed.",
        i = "Re-load the table (or hold it as an Arrow Table or Dataset) to check it again; a reader can be scanned exactly once."
      ))
    }

    # A NULL signal means identity could not be established, so the table is
    # assumed changed. Without the explicit NULL guard two unidentifiable
    # tables would compare equal and the second would be skipped.
    #
    # `!isTRUE(previous$partial)` closes a second gap: a run that stopped early
    # (fail_fast) or never read a row (on_missing_column = "stop") records real
    # counts, but they are the counts of a PARTIAL scan, not the whole table.
    # Without this, a later plain check() would see an unchanged table hash and
    # skip outright -- reporting status "skipped" with those partial counts
    # presented as if they were the final totals. A partial result therefore
    # never satisfies the skip, so the next check() always rescans in full.
    #
    # Nor does a result whose detail an earlier, smaller `max_errors` cut: the
    # counts are exact, so they say whether the cap was reached on an axis.
    max_errors_now <- if (is.null(max_errors)) Inf else max_errors
    wants_more_detail <- isTRUE(max_errors_now > previous$max_errors) && isTRUE(
      max(previous$n_columnspec_errors, previous$n_import_errors) > previous$max_errors
    )
    unchanged <- !is.null(previous) &&
      !is.null(table_hash) &&
      dta_verdict_is_current(current_table, previous, specs_hash) &&
      !isTRUE(previous$partial) &&
      !wants_more_detail

    if (!force && unchanged) {
      previous$validation_run <- validation_run
      x@validation_index[[table_name]] <- previous

      output_rows[[length(output_rows) + 1]] <- dta_validation_result_to_row(
        table_name = table_name,
        status = "skipped",
        index_entry = previous,
        target_type = "table"
      )
      next
    }

    # From here on the table is read.
    dta_assert_table_attached(current_table, table_name)

    # A lazy table is a scan plan made from the header its file had when it was
    # opened, so a file replaced since would be read under the old names: its
    # columns swapped, or missing ones taken for present. For a non-UTF-8
    # delivery it is moreover a plan over a UTF-8 COPY
    # of it, and a copy does not follow what it was copied from. The change
    # signal above is keyed on the delivery (see `dta_dataset_source_files()`),
    # so an edited file opens the skip gate exactly as it should -- and then the
    # scan below read the STALE copy and reported the old data's verdict as a
    # fresh one, clean row count and all. Re-opening here makes the plan follow
    # the delivery again.
    #
    # After the skip gate rather than before it, so that an unchanged table --
    # the common case, and the one the gate exists for -- never pays even the
    # fingerprint check. An unchanged delivery that does reach this returns the
    # same object, so the cost on the rescan path is two `file.info()` fields.
    #
    # The signal is taken again only when the object really was replaced: it
    # carries the schema, and a re-delivery is free to have a different one.
    # Recording the stale schema's signal would leave a hash that never recurs,
    # and the table would be rescanned on every check() thereafter.
    # A file that cannot be opened again is this table's failure, for the reason
    # given below for one that is gone.
    reopen_failure <- NULL
    refreshed <- tryCatch(dta_follow_delivery(current_table), error = function(e) {
      reopen_failure <<- dta_condition_text(e)
      current_table
    })
    if (!identical(refreshed, current_table)) {
      current_table <- refreshed
      x@tables[[table_name]] <- refreshed
      table_hash <- dta_table_change_signal(current_table)
    }
    # Taken before the scan, so a file rewritten while it runs counts as changed.
    source_signal <- dta_table_source_signal(current_table)

    # A lazy table is a scan plan over files, not data, and the plan holds only
    # while those files are there. Scanning one whose file has since been
    # deleted or moved raises an Arrow IOError from deep inside the scanner,
    # which took the whole check() down -- so one cleaned-up delivery destroyed
    # the verdicts of every other table in the dataset. The absence is reported
    # as THIS table's failure instead, in the same file-presence shape a file
    # dataset uses for an undelivered target. The skip gate above has already
    # run. A dataset on the local file system whose files are gone keeps a
    # stable change signal (NA size, NA mtime), so a repeated check() skips it,
    # as it would an undelivered file target. A dataset on another file system,
    # a query or a union has no signal: it is checked, and the absence reported,
    # every time.
    absent_files <- dta_missing_table_files(current_table)
    # Of a converted copy that is gone, the delivery is what the user knows.
    from <- vapply(basename(absent_files), function(copy) {
      `__DTAtools_converted_copies__`[[copy]] %||% NA_character_
    }, character(1))
    gone_copies <- from[!is.na(from) & file.exists(from)]
    absent_files <- ifelse(is.na(from), absent_files, from)[is.na(from) | !file.exists(from)]
    # A query stays on the converted copy it was made over: judging that copy
    # would pass the new delivery without reading it.
    outdated_copies <- dta_outdated_copy_files(current_table)
    outdated_files <- c(
      stats::setNames(
        outdated_copies,
        rep("load it again and build the query or union again", length(outdated_copies))
      ),
      dta_header_changed_files(current_table)
    )

    # What a matrix adds to a table (its header findings, the row bounds) is
    # derived from state recorded at load time, so it can have gone stale. That
    # is this table's failure, reported exactly as an absent file is, and never
    # an abort: check(DTA) runs its datasets unguarded.
    table_structure <- dta_table_structure(x, table_name, current_table)

    failure_message <- if (length(absent_files) > 0) {
      sprintf(
        "Table '%s' cannot be read: file '%s' not found.",
        table_name, absent_files[[1]]
      )
    } else if (length(gone_copies) > 0) {
      sprintf(
        paste0(
          "Table '%s' cannot be read: the converted copy of file '%s' it was built over is gone; ",
          "load the file again and build the query or union again."
        ),
        table_name, gone_copies[[1]]
      )
    } else if (length(outdated_files) > 0) {
      sprintf(
        "Table '%s' cannot be read: file '%s' changed after it was loaded; %s.",
        table_name, outdated_files[[1]], names(outdated_files)[[1]]
      )
    } else if (!is.null(table_structure$failure) || is.null(reopen_failure)) {
      table_structure$failure
    } else {
      sprintf(
        "Table '%s' cannot be read: its file changed after it was loaded and cannot be opened again: %s",
        table_name, reopen_failure
      )
    }

    if (!is.null(failure_message)) {
      absence <- list(ok = FALSE, message = failure_message)
      details <- dta_file_validation_details(absence)

      if (!isTRUE(quiet)) {
        # Interpolated: both the table name and the path are arbitrary text and
        # a `{` in either would be parsed as a cli expression.
        absence_message <- absence$message
        cli::cli_alert_danger("{absence_message}")
      }

      validated_at <- Sys.time()
      index_entry <- list(
        validated_at = validated_at,
        ok = FALSE,
        table_hash = table_hash,
        source_signal = source_signal,
        specs_hash = specs_hash,
        n_columnspec_errors = details$n_columnspec_errors,
        n_rule_errors = details$n_rule_errors,
        n_import_errors = details$n_import_errors,
        run_id = format(validated_at, "%Y%m%dT%H%M%OS3"),
        validation_run = validation_run,
        # Nothing was read, so there is nothing to persist -- exactly as the
        # file dataset does for a target that never arrived.
        artifact_path = NULL,
        checked_table = if (is.null(table_hash)) current_table,
        partial = FALSE
      )

      x@validation_index[[table_name]] <- index_entry
      x@validation_store[[table_name]] <- details
      # Derived from a table that could not be read, so whatever was recorded
      # at load time no longer describes anything.
      x@import_issues[[table_name]] <- NULL

      if (single_table_mode) {
        attr(x, "last_validation_details") <- dta_as_validation_details(details)
      }

      output_rows[[length(output_rows) + 1]] <- dta_validation_result_to_row(
        table_name = table_name,
        status = "validated",
        index_entry = index_entry,
        target_type = "table"
      )
      next
    }

    # Output table name/index under investigation
    if (!isTRUE(quiet)) {
      cli::cli_text()
      # The table name is INTERPOLATED, never pasted into the format string:
      # cli parses `{...}` in what it is handed, so a table called `a{b}` (from
      # a delivered `a{b}.csv`) aborted the entire run with "Could not evaluate
      # cli `{}` expression". Braces inside an interpolated value are escaped
      # by cli itself.
      if (single_table_mode) {
        cli::cli_rule("Validating table: {table_name}")
      } else {
        n_target_tables <- length(target_tables)
        cli::cli_rule("Table {idx} of {n_target_tables}: {table_name}")
      }
    }

    details <- dta_validate_any_table(
      dta_table_specs(x, current_table),
      current_table,
      verbose = !isTRUE(quiet),
      batch_rows = batch_rows,
      max_errors = max_errors,
      use_threads = use_threads,
      fail_fast = fail_fast,
      on_missing_column = on_missing_column,
      structure = table_structure$structure
    )

    # A materialised table has its import issues recorded already, at import
    # time (load_file() / the constructor). A lazy table does not -- its
    # load_file() branch documents that they are "found later" by check(), but
    # until this is written that promise was never kept and @import_issues
    # stayed empty forever, which is what left the Shiny app (which reads
    # ds@import_issues) showing nothing for a streamed table with bad cells.
    # `details$import_errors` is in the same row/column/raw/declared_type/
    # reason shape dta_coerce_table_to_specs() produces for the eager path, so
    # it drops in as the same kind of value.
    #
    # `import_typing_errors` is preferred over `import_errors` where the
    # streaming result carries it: that field is the import-TYPING axis alone,
    # which is exactly what the eager path records at load time, whereas
    # `import_errors` merges typing with everything else the scan folded into
    # the import axis. Taking the merged frame put a different KIND of value in
    # @import_issues depending on how the table happened to be held. The
    # fallback serves a result that carries no import_typing_errors (a
    # structural failure).
    #
    # The field's PRESENCE decides, not its contents. Testing the value for
    # NULL could not tell an empty typing axis from a result written before the
    # field existed, and fell back to the merged frame for both -- so a streamed
    # table whose only import errors were rule-time ones recorded those rows
    # here while the same file loaded eagerly recorded none. The streaming path
    # now always carries the field, so its absence means exactly one thing.
    if (dta_table_is_lazy(current_table)) {
      import_issues <- if ("import_typing_errors" %in% names(details)) {
        details$import_typing_errors
      } else {
        details$import_errors
      }

      x@import_issues[[table_name]] <- if (
        is.data.frame(import_issues) && nrow(import_issues) > 0
      ) {
        import_issues
      } else {
        NULL
      }
    }

    artifact_path <- NULL
    validated_at <- Sys.time()
    run_id <- format(validated_at, "%Y%m%dT%H%M%OS3")

    if (persist) {
      safe_table <- gsub("[^A-Za-z0-9_-]", "_", table_name)
      table_dir <- file.path(artifact_dir, safe_table)
      dir.create(table_dir, recursive = TRUE, showWarnings = FALSE)
      artifact_path <- file.path(table_dir, paste0(run_id, ".rds"))
      saveRDS(details, artifact_path)
    }

    index_entry <- list(
      validated_at = validated_at,
      ok = isTRUE(details$ok),
      table_hash = table_hash,
      source_signal = source_signal,
      specs_hash = specs_hash,
      n_columnspec_errors = details$n_columnspec_errors,
      n_rule_errors = details$n_rule_errors,
      n_import_errors = details$n_import_errors,
      # The rows the verdict is about. A table with none is valid, deliberately,
      # but no value check ran on it; the summary below says so, and has to be
      # able to when this entry is reused by a later check() that skips the
      # table.
      n_rows = dta_validated_row_count(current_table, details),
      run_id = run_id,
      validation_run = validation_run,
      artifact_path = artifact_path,
      # The object itself where nothing else identifies it; see
      # dta_verdict_is_current().
      checked_table = if (is.null(table_hash)) current_table,
      # What the skip gate compares a later cap with.
      max_errors = max_errors_now,
      # Whether this result came from a fail_fast run that stopped at the first
      # problem, or an on_missing_column = "stop" run that read no rows at all.
      # Read by the skip gate above: a partial result must never be mistaken
      # for a complete one on the next check().
      partial = isTRUE(attr(details, "partial_scan")) || isTRUE(attr(details, "structural_only"))
    )

    x@validation_index[[table_name]] <- index_entry
    x@validation_store[[table_name]] <- details

    # Attach details for single table mode.
    #
    # Tagged on the way out. `dta_validate_any_table()` returns a tagged result
    # for a lazy table and an untagged one for a materialised table, so without
    # this the attribute's class would depend on how the table happened to be
    # held -- and `as.data.frame()` would work on one and fail on the other.
    if (single_table_mode) {
      attr(x, "last_validation_details") <- dta_as_validation_details(details)
    }

    output_rows[[length(output_rows) + 1]] <- dta_validation_result_to_row(
      table_name = table_name,
      status = "validated",
      index_entry = index_entry,
      target_type = "table"
    )
  }

  summary_df <- do.call(rbind, output_rows)
  attr(x, "last_validation_summary") <- summary_df

  # Summary output
  val_status <- validation_status(x, tables = tables_to_check)

  if (!isTRUE(quiet)) {
    if (nrow(val_status) > 0) {
      n_valid <- sum(val_status$ok == TRUE, na.rm = TRUE)
      n_invalid <- sum(val_status$ok == FALSE, na.rm = TRUE)
      n_total <- nrow(val_status)

      if (!single_table_mode) {
        cli::cli_text()
      }

      table_word <- if (n_total == 1) "table" else "tables"

      if (n_invalid > 0) {
        cli::cli_alert_danger("{n_valid} of {n_total} {table_word} valid")
        if (!isTRUE(dta_check_state$nested)) {
          cli::cli_alert_info("Run {.fn explain_messages} on the checked object to see what failed and why.")
        }
      } else if (n_valid < n_total) {
        # No table failed, but not every table was actually checked either --
        # e.g. a table validated against zero column specs, status
        # "unspecified", `ok = NA`. `n_valid == n_total` is required for a
        # clean pass; falling into the success branch here is precisely the
        # "VALIDATION PASSED certificate covering ZERO checks" this status
        # exists to prevent.
        n_unchecked <- n_total - n_valid
        cli::cli_alert_warning(
          "{n_valid} of {n_total} {table_word} valid; {n_unchecked} not checked"
        )
      } else {
        # Every table is valid. A table with a header and no rows is valid too,
        # on purpose -- an analysis that yielded nothing is a legitimate result
        # -- but nothing was looked at in it: every value check is `not_checked`
        # and every rule passes vacuously. "Passed validation" certified that.
        n_empty <- sum(vapply(
          val_status$table,
          function(t) {
            entry <- x@validation_index[[t]]
            isTRUE(entry$ok) && isTRUE(entry$n_rows == 0)
          },
          logical(1)
        ))
        n_filled <- n_total - n_empty
        if (n_empty == 0) {
          cli::cli_alert_success("{n_total} {table_word} passed validation")
        } else if (n_filled == 0) {
          cli::cli_alert_warning(
            "{n_total} {table_word} checked, with 0 rows: no value check was run"
          )
        } else {
          cli::cli_alert_warning(
            "{n_filled} of {n_total} {table_word} passed validation; {n_empty} had 0 rows, so no value check was run on {?it/them}"
          )
        }
      }
    }
  }

  # Return the updated dataset so validation state is not lost
  invisible(x)
}

#' @title Rows a Validation Run Looked At
#' @description
#' The number of rows the verdict recorded for a table is about: the table's own
#' count when it is held in memory, the scan's count when it was streamed.
#' @param table The table that was validated.
#' @param details The validation details the run returned.
#' @return A single number, or `NA_real_` when it cannot be told.
#' @keywords internal
dta_validated_row_count <- function(table, details) {
  n <- if (dta_table_is_lazy(table)) {
    attr(details, "n_rows_scanned")
  } else {
    tryCatch(nrow(table), error = function(e) NULL)
  }
  if (is.numeric(n) && length(n) == 1 && !is.na(n)) as.numeric(n) else NA_real_
}
