#' @title DTA Class
#' @description This class helps checking validity of data tables against transmission
#'  specifications in data transfer agreements (DTA). Also it provides a way to
#'  generate DTA/DTS documents from specifications.
#' @import S7
#' @importFrom cli cli_h1
#'
#' @param datasets A list of DTADataSet objects, keyed by their \code{id}. An
#'   unnamed list is keyed automatically; a named one must use each dataset's
#'   \code{id} as its name. Ids must be unique -- \code{check()} looks datasets
#'   up by id, so a repeated id would validate one entry twice and the other
#'   never.
#' @param metadata A DTAMetaData object.
#' @param containers A list of \code{\link{DTAContainer}} objects, the delivery
#'   archives the agreement names. An unnamed list is keyed automatically by
#'   the containers' ids. A file entry's \code{container} refers to one by id;
#'   a reference that equals a container's file name is rewritten to its id.
#'   At most one container may be the default.
#' @param ... If metadata is not set, additional arguments are passed to
#'   DTAMetaData(...). With \code{metadata} given they would be read by nothing,
#'   so any of them is refused (\code{dta_unused_arguments}).
#' @return An object of class DTA.
#'
#' @examples
#'
#' # Create sample tables
#' table1 <- data.frame(STUDYID = c("1234", "1234", "1234"), VISIT = c("V03", "V03", "EOT"))
#' table2 <- data.frame(STUDYID = c("1234", "1234", "1234"), VISIT = c("EOT", "V05", "EOT"))
#'
#' # List of tables
#' tables <- list(table1 = table1, table2 = table2)
#'
#' # Create the DTADataSet object
#' data_obj <- DTADataSetTabular(
#'   id = "example",
#'   specs = create_example_DTAColumnSpecCollection(1),
#'   tables = tables
#' )
#'
#' DTA(
#'   datasets = list(example = data_obj),
#'   metadata = create_example_DTAMetaData()
#' )
#' @export
DTA <- S7::new_class(
  "DTA",
  constructor = function(
    datasets = NULL,
    metadata = NULL,
    containers = NULL,
    ...
  ) {
    if (is.null(datasets)) {
      datasets <- list()
    }
    if (inherits(datasets, "DTAtools::DTADataSet")) {
      datasets <- list(datasets)
      names(datasets) <- datasets[[1]]@id
    }
    if (is.list(datasets) && !is.null(datasets) && is.null(names(datasets))) {
      names(datasets) <- vapply(datasets, function(x) x@id, character(1))
    }

    if (is.null(metadata)) {
      metadata <- DTAMetaData(...)
    } else if (...length() > 0L) {
      # They used to be dropped, so a misspelt `containers` was lost without a word.
      given <- ...names() %||% rep("", ...length())
      given[!nzchar(given)] <- "(unnamed)"
      cli_abort(
        c(
          "Unused argument{?s}: {.val {given}}.",
          "i" = "With {.arg metadata} given, only {.arg datasets} and {.arg containers} are read."
        ),
        class = "dta_unused_arguments"
      )
    }

    if (is.null(containers)) {
      containers <- list()
    }
    if (inherits(containers, "DTAtools::DTAContainer")) {
      containers <- list(containers)
    }
    if (is.list(containers) && is.null(names(containers)) && length(containers) > 0L &&
      all(vapply(containers, inherits, logical(1), "DTAtools::DTAContainer"))) {
      names(containers) <- vapply(containers, function(cn) cn@id, character(1))
    }
    datasets <- dta_normalise_container_refs(datasets, containers)

    new_object(
      S7_object(),
      datasets = datasets,
      metadata = metadata,
      containers = containers
    )
  },
  properties = list(
    datasets = class_list,
    metadata = class_DTAMetaData,
    containers = S7::new_property(class_list, default = list())
  ),
  validator = function(self) {
    # The container rules come BEFORE the early return below: a DTA with no
    # datasets can still carry (and must still get right) its containers.
    problem <- dta_containers_problem(self@containers)
    if (!is.null(problem)) {
      cli_abort("{problem}", class = "dta_container_invalid")
    }

    ds <- self@datasets
    # An empty or NULL @datasets is a legitimate DTA with nothing bound yet
    # (see dta_from_list() and the Shiny app's "remove last dataset" flow) --
    # there is nothing to name, so there is nothing to check here.
    if (length(ds) == 0) {
      return(NULL)
    }

    nms <- names(ds)
    # `is.null(nms)` is checked before `is.na()`/`nzchar()` run over it: both
    # return a zero-length result on NULL rather than erroring, which would
    # silently skip the very case -- a datasets list assembled with no names
    # at all -- this exists to catch.
    if (is.null(nms) || any(is.na(nms) | !nzchar(nms))) {
      cli_abort(
        "Every entry in @datasets must have a non-empty name; check() reads and
        writes @datasets[[name]], so an unnamed, empty or NA name is
        indistinguishable from one that collides with another entry."
      )
    }

    dupes <- unique(nms[duplicated(nms)])
    if (length(dupes) > 0) {
      # Interpolated, not pasted: a dataset name is arbitrary text, and a
      # literal "{" in it would otherwise be parsed as a cli expression -- see
      # the same reasoning in print(DTA) and method(datasets, DTA) below.
      cli_abort(
        "@datasets has duplicate name{?s}: {.val {dupes}}. check() reads and
        writes @datasets[[name]], so a repeated name is validated twice under
        one entry and never under the other."
      )
    }

    # The key IS the id. results() reports a dataset under its @id while
    # messages(), check() and the exports report it under its key, so a key that
    # differs from the id splits one dataset into two names across reports.
    is_dataset <- vapply(ds, inherits, logical(1), "DTAtools::DTADataSet")
    if (!all(is_dataset)) {
      cli_abort(
        c(
          "Every entry in @datasets must be a DTADataSet.",
          x = "{cli::qty(sum(!is_dataset))}Entr{?y/ies} {.val {nms[!is_dataset]}} {?is/are} not."
        ),
        class = "dta_invalid_dataset_entry"
      )
    }
    ids <- vapply(ds, function(d) d@id, character(1))
    mismatch <- !is.na(ids) & ids != nms
    if (any(mismatch)) {
      cli_abort(c(
        "Every entry in @datasets must be keyed by its dataset's id.",
        x = "{cli::qty(sum(mismatch))}Key{?s} {.val {nms[mismatch]}} hold{?s/} dataset{?s} with id{?s} {.val {ids[mismatch]}}."
      ))
    }

    # Every reference resolves: "none" and a file name always do (an unknown
    # file name is an implied container), an id must name a defined container.
    msg <- dta_unresolved_container_message(ds, self@containers)
    if (!is.null(msg)) {
      cli_abort("{msg}", class = "dta_container_unknown")
    }
  }
)

# NULL when `containers` (the @containers list) is well formed, else one
# sentence: every element a DTAContainer, named by its id, ids and file names
# unique, at most one default.
dta_containers_problem <- function(containers) {
  if (length(containers) == 0L) {
    return(NULL)
  }
  is_cn <- vapply(containers, inherits, logical(1), "DTAtools::DTAContainer")
  if (!all(is_cn)) {
    return("Every entry in @containers must be a DTAContainer.")
  }
  ids <- vapply(containers, function(cn) cn@id, character(1))
  nms <- names(containers)
  if (is.null(nms) || any(is.na(nms) | !nzchar(nms)) || !identical(unname(nms), unname(ids))) {
    return("Every entry in @containers must be named by its container's id.")
  }
  quoted <- function(v) paste0("'", unique(v[duplicated(v)]), "'", collapse = ", ")
  if (anyDuplicated(ids)) {
    return(sprintf("@containers has duplicate id(s): %s.", quoted(ids)))
  }
  fn <- vapply(containers, function(cn) cn@filename, character(1))
  if (anyDuplicated(fn)) {
    return(sprintf("@containers has duplicate file name(s): %s.", quoted(fn)))
  }
  if (sum(vapply(containers, function(cn) isTRUE(cn@default), logical(1))) > 1L) {
    return("At most one container may be the default.")
  }
  NULL
}

# The sentence for the first file entry that refers to a container id nobody
# defines, else NULL. "none" and dotted references (a file name: an explicit
# container's or an implied one) always resolve, so only a plain id is looked
# up. This runs on every `@<-` of a DTA: raw attr() reads, no resolving.
dta_unresolved_container_message <- function(datasets, containers) {
  for (d in datasets) {
    fl <- attr(d, "files", exact = TRUE)
    for (i in seq_along(fl)) {
      ref <- attr(fl[[i]], "container", exact = TRUE)
      # S7 1.0.0 stores a NULL property as a symbol, not as no attribute.
      if (is.null(ref) || is.symbol(ref) || identical(ref, "none") || grepl(".", ref, fixed = TRUE) ||
        !is.null(containers[[ref]])) {
        next
      }
      return(sprintf(
        "File entry %d of dataset '%s' refers to container '%s', which this document does not define. (A dataset on its own does not carry its document's containers: pass the DTA.)",
        i, d@id, ref
      ))
    }
  }
  NULL
}

# A reference that equals an explicit container's file name becomes its id, so
# renaming that container's file later cannot silently split the entries off.
# Entries and datasets are rebuilt only when something changes.
dta_normalise_container_refs <- function(datasets, containers) {
  if (length(containers) == 0L || !is.list(datasets)) {
    return(datasets)
  }
  by_file <- list()
  for (cn in containers) {
    if (inherits(cn, "DTAtools::DTAContainer")) by_file[[cn@filename]] <- cn@id
  }
  if (length(by_file) == 0L) {
    return(datasets)
  }
  for (k in seq_along(datasets)) {
    d <- datasets[[k]]
    if (!inherits(d, "DTAtools::DTADataSet")) next
    fl <- d@files
    changed <- FALSE
    for (i in seq_along(fl)) {
      ref <- dta_handler_container(fl[[i]])
      if (!is.null(ref) && !is.null(by_file[[ref]])) {
        fl[[i]]@container <- by_file[[ref]]
        changed <- TRUE
      }
    }
    if (changed) {
      d@files <- fl
      datasets[[k]] <- d
    }
  }
  datasets
}


#' @title Get Metadata
#' @description
#' Method to get Metadata from a DTA object.
#' @param x An object of class DTA
#' @param ... Not used by current methods; reserved for future extensions.
#' @return A \code{DTAMetaData} object
#' @examples
#' dta_obj <- create_example_DTA()
#' metadata(dta_obj)
#' @name metadata
#' @export
metadata <- new_generic("metadata", "x")
#' @export
method(metadata, DTA) <- function(x) {
  return(x@metadata)
}


#' @title Get datasets
#' @description
#' Method to get one or more datasets from a DTA object.
#' @importFrom cli cli_alert_info cli_abort
#' @param x An object of class DTA.
#' @param ... Additional named arguments:
#'   \describe{
#'     \item{name}{Optional single character or single integer. If NULL
#'       (the default), returns a list of all datasets. If character, returns
#'       the dataset with that \code{id} (its key in the DTA). If integer,
#'       returns the dataset at that index.}
#'   }
#' @return Either a list of DTADataSet objects or a single DTADataSet.
#' @examples
#' x <- create_example_DTA()
#' datasets(x)
#' datasets(x, "vitals")
#' datasets(x, 1)
#' @name datasets
#' @usage datasets(x, ...)
#' @export
# `inherits = FALSE` scopes this lookup to this package's namespace; without
# it, an attached package exporting a plain `datasets` function would make
# this guard skip creating the generic. See `R/00_helpers.R` for the full
# account.
if (!exists("datasets", mode = "function", inherits = FALSE)) {
  datasets <- new_generic("datasets", "x")
}

#' @export
method(datasets, DTA) <- function(x, name = NULL) {
  if (
    !is.null(name) &&
      (!(is.character(name) || is.numeric(name)) ||
        length(name) == 0 ||
        anyNA(name) ||
        (is.numeric(name) && length(name) != 1))
  ) {
    cli_abort(
      "'name' must be a single character vector, single numeric index or NULL."
    )
  }
  all_datasets <- x@datasets

  if (is.null(name)) {
    return(all_datasets)
  }

  if (is.numeric(name)) {
    dta_dataset_index(name, length(all_datasets), "Numeric 'name' index out of bounds.")
    return(all_datasets[[name]])
  }

  missing <- setdiff(name, names(all_datasets))
  if (length(missing) > 0) {
    cli_abort("The following dataset{?s} not found: {.field {missing}}")
  }
  if (length(name) != 1) {
    cli_abort(
      "'name' must be a single character vector, single numeric index or NULL."
    )
  }

  return(all_datasets[[name]])
}

#' @title Extract single dataset with [[
#' @description
#' Extract a single \code{DTADataSet} from a \code{DTA} object using
#' double-bracket notation.
#' @param x An object of class \code{DTA}.
#' @param i A single character name or single numeric index.
#' @return A single \code{DTADataSet} object.
#' @examples
#' dta <- create_example_DTA()
#' dta[[1]]
#' dta[["demographics"]]
#' @usage NULL
#' @name double-bracket
#' @aliases [[
#' @export
method(`[[`, DTA) <- function(x, i) {
  if (!is.character(i) && !is.numeric(i)) {
    cli_abort("'i' must be a character name or numeric index.")
  }
  if (length(i) != 1) {
    cli_abort("'i' must be a single value. Use '[' to extract multiple datasets.")
  }
  datasets(x, i)
}

#' @title Extract multiple datasets with [
#' @description
#' Extract one or more \code{DTADataSet} objects from a \code{DTA} object using
#' single-bracket notation. Always returns a named list.
#' @param x An object of class \code{DTA}.
#' @param i A character vector of names or a numeric index vector.
#' @return A named list of \code{DTADataSet} objects.
#' @examples
#' dta <- create_example_DTA()
#' dta[c(1, 2)]
#' dta[c("demographics", "vitals")]
#' @usage NULL
#' @name single-bracket
#' @aliases [
#' @export
method(`[`, DTA) <- function(x, i) {
  if (!is.character(i) && !is.numeric(i)) {
    cli_abort("'i' must be a character vector of names or a numeric index vector.")
  }
  if (is.numeric(i)) {
    dta_dataset_index(i, length(x@datasets), "Numeric index out of bounds.")
    return(x@datasets[i])
  }
  missing_names <- setdiff(i, names(x@datasets))
  if (length(missing_names) > 0) {
    cli_abort("The following dataset{?s} not found: {.field {missing_names}}")
  }
  x@datasets[i]
}

#' @title Load a file into a DTA or DTADataSet object
#' @description
#' S7 generic. Dispatches to the appropriate method based on the class of \code{x}.
#' Use the \code{DTA} method to load a file into a named dataset within a full
#' DTA object; use the \code{DTADataSetTabular} method to load directly into a
#' standalone dataset.
#'
#' @section Reading into memory, or scanning in batches:
#' The \code{stream} argument decides how the file is held once loaded.
#'
#' \describe{
#'   \item{\code{"never"}}{Read the whole file into memory as an Arrow
#'     \code{Table}. Fastest to validate repeatedly, and the only option that
#'     reports import errors at load time -- but it needs the file to fit in
#'     memory, several times over once strings are materialised.}
#'   \item{\code{"always"}}{Keep the file lazy as an Arrow \code{Dataset}.
#'     Loading reads it once (a matrix file twice), to count its rows and check its quoting, without
#'     holding it, and \code{\link{check}()} scans it in batches, so a file far
#'     larger than memory can be validated.}
#'   \item{\code{"auto"} (default)}{\code{"never"} for a file at or below
#'     \code{getOption("DTAtools.stream_threshold")} bytes (512 MB by default),
#'     \code{"always"} above it.}
#' }
#'
#' \code{TRUE} and \code{FALSE} are accepted as aliases for \code{"always"} and
#' \code{"never"}. The session-wide default is
#' \code{getOption("DTAtools.stream")}.
#'
#' Both paths find the same errors and produce the same verdict. They differ in
#' \emph{when}: the in-memory path computes import errors during
#' \code{load_file()}, while the streaming path finds them per batch during
#' \code{\link{check}()}. So after a streaming load, the dataset's
#' \code{@import_issues} is empty until \code{check()} has run.
#'
#' For a gzip-compressed input (\code{.csv.gz}) the size on disk is multiplied
#' by a fixed expansion estimate (4x) before the comparison, so a compressed
#' table large enough to matter streams by default. Either explicit
#' \code{stream} value still overrides the guess.
#'
#' A SAS dataset (\code{\link{DTAFileSAS7BDAT}}) or SAS transport file
#' (\code{\link{DTAFileXPT}}) has no lazy reader. With
#' \code{"auto"} it is read into memory whatever its size, and a message of class
#' \code{dta_sas7bdat_in_memory} says so when the size alone would have streamed
#' it; \code{"always"} (or \code{TRUE}) is refused, naming
#' \code{stream = "never"}. To load a \code{.zip} or a SAS transport library,
#' use \code{\link{load_delivery}()}.
#'
#' @section Options a streamed load is subject to:
#' \describe{
#'   \item{\code{DTAtools.stream_threshold}}{The size, in bytes, above which
#'     \code{stream = "auto"} keeps a file lazy. 512 MB by default.}
#'   \item{\code{DTAtools.stream_block_size}}{Bytes per Arrow read block on a
#'     delimited file, 8 MiB by default. It is read when the file is opened, so
#'     set it before \code{load_file()}: changing it afterwards has no effect on
#'     a table already loaded. (One exception: a lazy table is opened again,
#'     with the value then set, after its file changed or its converted copy was
#'     removed.) It sets the
#'     size of a batch; it does not bound a scan's memory, since Arrow reads
#'     ahead of the check.}
#'   \item{\code{DTAtools.transcode_block_bytes}}{Bytes per pass when a file
#'     whose declared \code{encoding} is not UTF-8 is converted, at load time,
#'     to the UTF-8 copy the scan will read (see
#'     \code{\link{DTAFileTabular}()}). 4 MiB by default; it bounds the
#'     converter's buffer and does not change the copy.}
#'   \item{\code{DTAtools.stream_arrow_numeric}}{\code{TRUE} by default. A
#'     diagnostic switch over how a streamed batch's declared-numeric columns
#'     are parsed; see \code{\link{check}()}.}
#'   \item{\code{DTAtools.stream_arrow_numeric_min_rows}}{20,000 by default.
#'     The smallest batch for which that Arrow parse is attempted; a smaller
#'     batch is typed in R, which is cheaper at that size. See
#'     \code{\link{check}()}.}
#' }
#'
#' @section A file whose bytes are not valid in its encoding:
#' A delimited file whose bytes are not valid in its declared
#' \code{encoding} (UTF-8 unless the handler says otherwise) is refused with a
#' condition of class \code{dta_encoding_invalid}; match on the class, not on
#' the message. Where Arrow made the refusal, its own message is the
#' condition's \code{parent}; for UTF-8 text it also gives the position of the
#' bytes: the column, counted from zero, and the line, the header included.
#'
#' Where it is raised depends on where the bytes are. \code{load_file()} raises
#' it when it reads the file into memory, when it opens a lazy table on a first
#' block that holds them, and when the header does (a matrix dataset's too).
#' \code{\link{check}()} and \code{\link{validate_file_stream}()} raise it when
#' their scan of a lazy table reaches them further down. That scan reads only
#' the columns the validation uses, so bytes in a column nothing declares are
#' not met by it (the column is reported as undeclared, so the verdict is not
#' clean either way). Reading such a table afterwards raises the same class:
#' \code{\link{write_table_to_file}()} reads every column, and
#' \code{\link{inspect}()}, \code{\link{explain_messages}()} and
#' \code{\link{write_validation_report}()} read back the rows their messages
#' are about, and stop rather than leave that detail out. \code{\link{tables}()}
#' and \code{get_table()} return the lazy table as it is, so converting it is
#' the caller's own read and meets Arrow's own error.
#'
#' @section Delimited text that is refused:
#' A delimited file is scanned whole before either reader sees it, and these are
#' refused, each with a condition of its own class:
#' \describe{
#'   \item{\code{dta_quote_malformed}}{A quoted value that is never closed, or
#'     one whose closing quote is followed by more text (\verb{"5" pipe}; a
#'     quote inside a quoted value is written twice). A quote inside an unquoted
#'     value (\verb{5" pipe}) is text.}
#'   \item{\code{dta_nul_byte}}{A \code{0x00} byte.}
#'   \item{\code{dta_archive_truncated}}{A gzip file that is cut short, damaged,
#'     or followed by further bytes.}
#'   \item{\code{dta_block_size_unusable}}{A file with a CR LF inside a quoted
#'     value for which no read block size from
#'     \code{DTAtools.stream_block_size} to 4095 bytes above it keeps every such
#'     pair in one block; set the option to another size.}
#'   \item{\code{dta_header_too_large}, \code{dta_line_too_long}}{A first line,
#'     or a later one, longer than 64 MiB and than twice the read block. A file
#'     converted to UTF-8 is first refused with
#'     \code{dta_transcode_line_too_long} when a line is longer than 64
#'     conversion blocks.}
#' }
#' The scan also counts the rows. A read that returns fewer of them --- in
#' \code{load_file()}, \code{\link{check}()}, an export or
#' \code{\link{inspect}()} --- is refused with \code{dta_read_incomplete} and
#' leaves no verdict.
#'
#' A quoted value may hold the delimiter and line breaks. Two stray quotes, one
#' opening a value and a later one ending its line or field, are such a value:
#' the lines between them are part of it, and no reader can tell that they were
#' meant to be rows. A gzip file cut exactly between two of its members reads
#' as a complete, shorter file.
#'
#' @section A file that cannot be read:
#' A file that does not exist is refused with a condition of class
#' \code{dta_file_not_found}; a delimited file whose first lines hold no usable
#' header (a binary file, an empty one, a row of the wrong width among the first
#' rows, repeated names) with \code{dta_header_unreadable}, which a \code{0x00}
#' byte or a malformed quote in the first line carries as well; and a compressed
#' archive that ends before its data does with \code{dta_archive_truncated}, by
#' \code{load_file()} on both routes. A header Arrow refused is quoted in the
#' message, and a cut archive carries the reader's condition as \code{parent}.
#' Match on the class, not on the message. A row of the wrong width further down
#' a file is refused without a class of its own. A lazy table whose file was
#' delivered again and cannot be opened any more, cut short for instance, fails
#' that table in \code{\link{check}()}, with the reason in its message.
#'
#' @param x A \code{DTA}, \code{DTADataSetTabular} or \code{DTADataSetFile}
#'   object.
#' @param ... Arguments of the individual methods; see the "Arguments for"
#'   sections below.
#' @return The updated object.
#' @seealso \code{\link{check}()}, whose \code{batch_rows} and \code{max_errors}
#'   arguments tune the scan of a streamed table. On a delimited file a batch is
#'   one Arrow read block of about
#'   \code{getOption("DTAtools.stream_block_size")} bytes (8 MiB by default),
#'   as the option stood when the file was opened;
#'   \code{batch_rows} only caps a batch that is already larger. Neither bounds
#'   the scan's memory: Arrow reads ahead of the check, and by its default
#'   pauses only once about 1 GiB is queued.
#' @name load_file
#' @export
load_file <- new_generic("load_file", "x")


#' @title Load file into DTA object
#' @description
#' Reads a file into one dataset contained in a \code{DTA} object by dataset
#' name or index.
#' @section Arguments for a DTA:
#'   \describe{
#'     \item{dataset}{Single character dataset name or numeric dataset index.}
#'     \item{file}{Path to the input file to be read.}
#'     \item{handler_index}{Single character or numeric index selecting the file
#'       handler within the dataset. Defaults to \code{1}.}
#'     \item{name}{Optional name under which the loaded item is stored. When
#'       omitted, each dataset type applies its own default: a tabular dataset
#'       names the table after the file with any compression suffix and then
#'       its extension stripped (so \code{x.csv} and \code{x.csv.gz} name the
#'       same table), a file dataset keeps the full file name, which is the key
#'       it reports under.}
#'     \item{stream}{One of \code{"auto"} (the default), \code{"always"} or
#'       \code{"never"}, or a single logical. Decides whether the table is read
#'       into memory or kept lazy and scanned in batches -- see the generic's
#'       documentation above.}
#'   }
#' @return The updated \code{DTA} object.
#' @usage load_file(x, ...)
#' @name load_file
#' @export
method(load_file, DTA) <- function(
  x,
  dataset,
  file,
  handler_index = 1,
  # Deliberately NOT defaulted here. The two dataset types key their bound items
  # differently -- a tabular dataset by the table name, with the extension
  # stripped; a file dataset by the delivered file name, extension kept, which
  # is what dta_file_target_keys() produces and what every report for that class
  # uses. A default chosen at this level is necessarily wrong for one of them,
  # and picking the tabular shape made a file dataset re-deliver as an APPEND
  # rather than a replace: the key never matched an existing entry, so
  # @file_paths grew on every load.
  name = NULL,
  stream = getOption("DTAtools.stream", "auto"),
  ...
) {
  dataset_object <- datasets(x, dataset)

  args <- list(
    dataset_object,
    handler_index = handler_index,
    file = file,
    stream = stream,
    ...
  )
  # Forwarded only when the caller actually chose one, so each method's own
  # default stays reachable.
  if (!is.null(name)) {
    args$name <- name
  }

  dataset_object <- do.call(load_file, args)

  # Written back under the key it was read from (name or index alike), never
  # under the object's own id: the two are kept equal by the validator, but a
  # write-back keyed on the object could only ever disagree by adding an entry.
  x@datasets[[dataset]] <- dataset_object

  x
}


# ---- validation summary lines -----------------------------------------------
#
# The two lines `check()` prints to close a run: one per dataset, and one for
# the DTA as a whole. Extracted from the print blocks so that every combination
# of counts is testable directly -- including combinations no fixture can
# currently produce, which is exactly where both of the defects below lived.
#
# The shared rule is that a target carrying no verdict is never silently folded
# into either outcome. It is not a pass, and it is not a failure; it is work
# that did not happen, and it has to be said out loud in both directions.

# Agreement for a count and the noun it governs. Used rather than cli's `{?s}`
# because these builders return plain strings for testing, and cli's
# pluralisation only resolves inside its own interpolation.
#' @keywords internal
dta_count_noun <- function(n, singular, plural) {
  paste0(n, " ", if (n == 1) singular else plural)
}

#' @title Per-Dataset Validation Summary Line
#' @description
#' Decides the line `check()` prints to close one dataset: its severity and its
#' text.
#'
#' Three shapes, in priority order. A failure is the headline whenever there is
#' one; a run where nothing failed but something was never judged is incomplete
#' rather than clean; and only a run that judged every target and found no fault
#' reports success.
#'
#' Two defects this encodes against. The success branch used to be reached
#' whenever `n_invalid == 0`, without consulting `n_unchecked` -- which was
#' already computed two lines above it for the rollup that does consult it -- so
#' a dataset whose targets carried no verdict at all printed a green
#' "0 tables validated: all valid", directly contradicting the dataset's own
#' "0 of 1 table valid; 1 not checked" on the line above. And unchecked targets
#' are now reported ALONGSIDE failures rather than behind them: the failure
#' branch won outright, so a dataset with one invalid and one unjudged target
#' mentioned only the failure, and fixing that failure flipped the run straight
#' to incomplete with nothing having warned that anything was outstanding.
#' @param n_targets Integer. Targets in the dataset.
#' @param n_validated Integer. Targets actually validated in this run.
#' @param n_valid Integer. Targets judged a pass.
#' @param n_invalid Integer. Targets judged a failure.
#' @param n_unchecked Integer. Targets carrying no verdict either way.
#' @param n_optional Integer. 1 when the dataset holds nothing and every one of
#'   its file entries is optional, 0 otherwise.
#' @param n_undelivered Integer. 1 when the dataset holds no target at all, 0
#'   otherwise. A dataset with nothing bound has no target to be unchecked, so
#'   `n_unchecked` is zero for it and every branch below would read it as a
#'   clean run over an empty world -- the same "certificate covering zero
#'   checks" the unchecked tally exists to prevent, one level up.
#' @param n_count_errors Integer. 1 when the dataset's supplied file count lies
#'   outside the bounds its handlers declare. Named in the line (never a green
#'   "all valid" over it), alongside any failure or unchecked targets.
#' @param n_empty Integer. Tables that were valid while holding no rows. Named
#'   in the line of an otherwise clean dataset, because no value check was run on
#'   them.
#' @return A list of `severity` (`"danger"`, `"warning"` or `"success"`) and
#'   `text`.
#' @keywords internal
dta_dataset_summary_message <- function(n_targets,
                                        n_validated,
                                        n_valid,
                                        n_invalid,
                                        n_unchecked,
                                        n_undelivered = 0,
                                        n_count_errors = 0L,
                                        n_empty = 0L,
                                        n_optional = 0L) {
  unchecked_tail <- if (n_unchecked > 0) {
    paste0("; ", dta_count_noun(n_unchecked, "target", "targets"), " not checked")
  } else {
    ""
  }
  # A file count outside the declared bounds fails the dataset on its own, so a
  # line that reports the tables as valid must still say it.
  count_tail <- if (n_count_errors > 0) "; file count outside the declared bounds" else ""

  if (n_invalid > 0) {
    return(list(
      severity = "danger",
      text = paste0(
        dta_count_noun(n_validated, "table", "tables"), " validated: ",
        n_valid, " valid, ", n_invalid, " INVALID", unchecked_tail, count_tail
      )
    ))
  }

  # Said in its own words rather than as "0 of 0 tables valid", which reads
  # like a verdict on data that exists.
  if (n_undelivered > 0) {
    return(list(
      severity = "warning",
      text = "0 tables validated: no tables loaded"
    ))
  }

  # Optional and not delivered: no objection, but no "all valid" either.
  if (n_optional > 0) {
    return(list(
      severity = "success",
      text = "nothing delivered, and every file entry is optional"
    ))
  }

  if (n_unchecked > 0) {
    # The noun agrees with `n_targets`, which governs it. Deriving it from
    # `n_validated` -- as the neighbouring branches do, correctly, for their own
    # sentences -- reads "1 of 3 table valid" here, because `n_validated` is
    # exactly the count that is zero when nothing was checked.
    return(list(
      severity = "warning",
      text = paste0(
        n_valid, " of ", dta_count_noun(n_targets, "table", "tables"),
        " valid", unchecked_tail, count_tail
      )
    ))
  }

  # A table with a header and no rows is valid, deliberately, but no value check
  # was run on it; "all valid" alone would certify more than was looked at.
  empty_tail <- if (n_empty > 0) {
    paste0("; ", n_empty, " with 0 rows, on which no value check was run")
  } else {
    ""
  }

  list(
    severity = if (n_count_errors > 0) "danger" else "success",
    text = paste0(
      dta_count_noun(n_validated, "table", "tables"), " validated: all valid",
      empty_tail, count_tail
    )
  )
}

#' @title Overall Validation Summary Line
#' @description
#' Decides the closing line for the whole DTA.
#'
#' Same rule as the per-dataset line: a failure is the headline, but unchecked
#' targets are named alongside it rather than hidden behind it. Without that, a
#' DTA holding one failing dataset and one that checked nothing reported only
#' "Validation FAILED", and repairing the failure turned the run into
#' "Validation INCOMPLETE" for a reason that had been true, and silent, all
#' along.
#' @param total_invalid Integer. Targets judged a failure, across all datasets.
#' @param total_import_errors Integer. Values that could not be represented in
#'   their declared type, including the metadata axis.
#' @param total_unchecked Integer. Targets carrying no verdict either way,
#'   datasets holding no target at all included.
#' @param total_undelivered Integer. How many of `total_unchecked` are whole
#'   datasets with nothing bound. Named separately in the line because "1 target
#'   was not checked" says nothing about which target, and there is none.
#' @param total_count_errors Integer. Datasets whose supplied file count lies
#'   outside the bounds their handlers declare. Fails the run on its own.
#' @param total_container_errors Integer. Files that arrived loose or inside
#'   another container than the one their entry requires. Fails the run.
#' @param total_container_unverified Integer. Files whose packaging was never
#'   seen (loaded on their own, or without a record). Leaves the run
#'   incomplete.
#' @param total_empty Integer. Tables that were valid while holding no rows.
#' @param total_optional Integer. Datasets for which nothing was delivered and
#'   nothing had to be.
#' @param total_other Integer. Datasets this run was not asked to check for
#'   which no current verdict is recorded. They leave the severity alone, but
#'   "all datasets" is then not what passed.
#' @param total_outdated Integer. Datasets this run was not asked to check in
#'   which a recorded verdict is outdated: what it said is not known to hold, a
#'   failure least of all, so the run is incomplete.
#' @return A list of `severity` (`"danger"`, `"warning"` or `"success"`) and
#'   `text`.
#' @keywords internal
dta_overall_summary_message <- function(total_invalid,
                                        total_import_errors,
                                        total_unchecked,
                                        total_undelivered = 0,
                                        total_count_errors = 0L,
                                        total_container_errors = 0L,
                                        total_container_unverified = 0L,
                                        total_empty = 0L,
                                        total_optional = 0L,
                                        total_other = 0L,
                                        total_outdated = 0L) {
  unchecked_tail <- if (total_unchecked > 0) {
    paste0("; ", dta_count_noun(total_unchecked, "target", "targets"), " not checked")
  } else {
    ""
  }
  count_phrase <- paste0(
    dta_count_noun(total_count_errors, "dataset", "datasets"),
    " with a file count outside the declared bounds"
  )
  # Named alongside the other failures, not dropped behind them.
  count_tail <- if (total_count_errors > 0) paste0("; ", count_phrase) else ""
  container_phrase <- paste0(
    dta_count_noun(total_container_errors, "file", "files"),
    " not inside the required container"
  )
  container_tail <- if (total_container_errors > 0) paste0("; ", container_phrase) else ""
  # A failed run still says what packaging was never seen.
  container_unv_tail <- if (total_container_unverified > 0) {
    paste0(
      "; ", dta_count_noun(total_container_unverified, "file", "files"),
      " whose packaging is not verified"
    )
  } else {
    ""
  }
  container_tail <- paste0(container_tail, container_unv_tail)

  if (total_invalid > 0) {
    return(list(
      severity = "danger",
      text = paste0(
        "Validation FAILED: ",
        dta_count_noun(total_invalid, "table", "tables"),
        " with validation errors", count_tail, container_tail, unchecked_tail
      )
    ))
  }

  if (total_import_errors > 0) {
    return(list(
      severity = "danger",
      text = paste0(
        "Validation FAILED: ",
        dta_count_noun(total_import_errors, "value", "values"),
        " could not be imported in the declared type", count_tail, container_tail, unchecked_tail
      )
    ))
  }

  if (total_count_errors > 0) {
    return(list(
      severity = "danger",
      text = paste0("Validation FAILED: ", count_phrase, container_tail, unchecked_tail)
    ))
  }

  if (total_container_errors > 0) {
    return(list(
      severity = "danger",
      text = paste0("Validation FAILED: ", container_phrase, container_unv_tail, unchecked_tail)
    ))
  }

  if (total_unchecked > 0 || total_container_unverified > 0 || total_outdated > 0) {
    undelivered_tail <- if (total_undelivered > 0) {
      paste0(
        " (", dta_count_noun(total_undelivered, "dataset", "datasets"),
        " with no tables loaded)"
      )
    } else {
      ""
    }

    parts <- c(
      if (total_unchecked > 0) {
        paste0(
          dta_count_noun(total_unchecked, "target", "targets"), " ",
          if (total_unchecked == 1) "was" else "were", " not checked",
          undelivered_tail
        )
      },
      if (total_container_unverified > 0) {
        paste0(
          dta_count_noun(total_container_unverified, "file", "files"),
          " whose packaging is not verified"
        )
      },
      if (total_outdated > 0) {
        paste0(
          dta_count_noun(total_outdated, "other dataset", "other datasets"),
          " changed after the last check"
        )
      }
    )
    return(list(
      severity = "warning",
      text = paste0("Validation INCOMPLETE: ", paste(parts, collapse = "; "))
    ))
  }

  # A table with a header and no rows is valid, deliberately, but no value check
  # was run on it; a certificate that says nothing of that overstates it.
  empty_tail <- if (total_empty > 0) {
    paste0(
      "; ", dta_count_noun(total_empty, "table", "tables"),
      " with 0 rows, on which no value check was run"
    )
  } else {
    ""
  }
  optional_tail <- if (total_optional > 0) {
    paste0(
      "; ", dta_count_noun(total_optional, "dataset", "datasets"),
      " with nothing delivered, which is optional"
    )
  } else {
    ""
  }
  other_tail <- if (total_other > 0) {
    paste0("; ", dta_count_noun(total_other, "other dataset has", "other datasets have"), " no current verdict")
  } else {
    ""
  }
  list(
    severity = "success",
    text = paste0(
      "Validation PASSED: All ", if (total_other > 0) "checked ", "datasets are valid",
      empty_tail, optional_tail, other_tail
    )
  )
}

# Whether `ds` holds nothing and need not: every one of its file entries has a
# minimum of 0. A dataset without entries states no such thing.
#' @keywords internal
dta_nothing_due <- function(ds) {
  held <- if (inherits(ds, "DTAtools::DTADataSetFile")) ds@file_paths else ds@tables
  length(held) == 0 && length(ds@files) > 0 &&
    all(vapply(ds@files, function(h) isTRUE(h@min_number_of_files == 0), logical(1)))
}

# What is on record for a dataset that a check of others leaves alone: its
# failed targets (import errors fail one), whether a verdict in it is outdated,
# and whether it has a current verdict on everything it holds.
#' @keywords internal
dta_recorded_verdict <- function(ds) {
  if (!inherits(ds, "DTAtools::DTADataSet")) {
    return(list(outdated = FALSE, n_invalid = 0, judged = FALSE))
  }
  status <- validation_status(ds)
  list(
    outdated = any(status$status == "outdated"),
    n_invalid = sum(status$ok == FALSE, na.rm = TRUE),
    judged = dta_nothing_due(ds) || (nrow(status) > 0 && !anyNA(status$ok))
  )
}

# How many tables of the dataset `ds` were validated as valid while holding no
# rows, according to the verdicts recorded for them.
#' @keywords internal
dta_count_empty_validated_tables <- function(ds) {
  index <- tryCatch(ds@validation_index, error = function(e) NULL)
  if (!is.list(index)) {
    return(0L)
  }
  sum(vapply(
    index,
    function(entry) isTRUE(entry$ok) && isTRUE(entry$n_rows == 0),
    logical(1)
  ))
}

# Renders whichever line the builders above returned. One place that maps a
# severity onto a cli alert, so the two call sites cannot drift on which
# severity prints which symbol.
#
# The argument is NOT named `message`: that shadows `base::message()`, and a
# later edit adding a diagnostic call inside this function would silently
# resolve it to the list instead.
#
# Both unknown-severity paths abort rather than falling through. `switch()`
# without a default arm returns NULL invisibly for an unmatched string, so a
# severity added to a builder but not here would make that summary line vanish
# silently -- a verdict line missing or wrong where the builders above decide
# what it must say.
#' @keywords internal
dta_emit_summary_message <- function(summary_message) {
  severity <- summary_message$severity

  if (!is.character(severity) || length(severity) != 1 || is.na(severity)) {
    cli::cli_abort("A validation summary message must carry exactly one severity.")
  }

  switch(severity,
    danger = cli::cli_alert_danger(summary_message$text),
    warning = cli::cli_alert_warning(summary_message$text),
    success = cli::cli_alert_success(summary_message$text),
    cli::cli_abort("Unknown validation summary severity {.val {severity}}.")
  )
  invisible(NULL)
}

#' @title Check DTA Object
#' @description
#' Validates all datasets within a \code{DTA} object, or a specific dataset.
#' Provides comprehensive validation summary across all datasets.
#'
#' @section Options that tune a scan:
#' Four options change how a streamed table is read. None of them changes what
#' is reported: a table that can be read gets the same verdict, the same counts
#' and the same error detail whatever they are set to. A row longer than the
#' read block can stop the read.
#'
#' A lazily held table is checked when DTAtools opened it (\code{load_file()},
#' \code{open_file()}, \code{validate_file_stream()}) or when it reads Parquet,
#' Arrow IPC or data in memory. A scan of a delimited or JSON file opened with
#' \pkg{arrow} directly is refused with \code{dta_dataset_not_counted}: a
#' partial read of it cannot be told from a complete one. So is a query over a
#' scan of such a file, or a union of such scans, over loaded files too. Where a
#' file in it is gone, can no longer be opened or has another header by then, or
#' is in another encoding and was changed, that table fails instead, with a
#' message that names the file. An \code{arrow::RecordBatchReader} cannot
#' be told apart, so what it delivers is checked as it comes.
#'
#' \describe{
#'   \item{\code{DTAtools.stream_block_size}}{Bytes per Arrow read block on a
#'     delimited file, 8 MiB by default. It is read when the file is opened:
#'     set it before \code{\link{load_file}()}, since changing it afterwards
#'     has no effect on a table already loaded (see there for the one
#'     exception). It sets the size of a batch;
#'     \code{batch_rows} only \emph{caps} a batch that is already larger.
#'     It does not bound how far Arrow reads ahead of the check. The default is
#'     eight times Arrow's own 1 MiB: on eight threads and a 204 MB file
#'     Arrow's memory pool peaked 48 MB higher, and the batches became large
#'     enough for the Arrow numeric parse below to engage. Rows per batch is
#'     about the block divided by the width of a row, so a file much wider than
#'     420 bytes a row wants more.}
#'   \item{\code{DTAtools.stream_arrow_numeric}}{\code{TRUE} by default.
#'     Whether a batch whose declared-numeric columns are entirely composed of
#'     values Arrow and R are known to parse identically is converted inside
#'     Arrow rather than in R. It is a diagnostic switch: set it to
#'     \code{FALSE} to send every column down the R path and confirm that a
#'     surprising number came from the data rather than from the fast path. A
#'     column with one unconvertible value takes the R path regardless, which
#'     is where the value is recorded as an import error.}
#'   \item{\code{DTAtools.stream_arrow_numeric_min_rows}}{20,000 by default.
#'     The Arrow parse is attempted only for a batch of at least this many
#'     rows: every Arrow call costs the same whatever the batch holds, so on a
#'     batch of a few thousand rows the R parse is cheaper. Measured on a
#'     1e6 x 20 file, the Arrow path was 34\% slower at 1 MiB blocks, 18\%
#'     faster at 8 MiB (about 50,000 rows a batch) and 26\% faster at 32 MiB.
#'     The 8 MiB default block clears the threshold on a file of ordinary
#'     width, so the parse engages; it stands down on a narrow batch, which is
#'     what a lowered \code{DTAtools.stream_block_size} or a very wide row
#'     produces.}
#'   \item{\code{DTAtools.transcode_block_bytes}}{Bytes per pass when a file
#'     whose declared \code{encoding} is not UTF-8 is converted to the UTF-8
#'     copy a lazy scan reads (see \code{\link{DTAFileTabular}()}), 4 MiB by
#'     default. It bounds the converter's buffer; the copy is identical
#'     whatever it is set to.}
#' }
#'
#' @section Arguments for a DTA:
#'   \describe{
#'     \item{datasets}{Optional. A character vector of dataset names or numeric
#'       indices to validate. If NULL (default), validates all datasets.}
#'     \item{force}{Logical. If TRUE, forces re-validation even if unchanged.
#'       Default is FALSE: a table is skipped, and its recorded verdict kept,
#'       while neither its data nor its column specs and rules changed, unless
#'       the recorded detail was cut by a smaller \code{max_errors}.}
#'     \item{persist}{Logical. If TRUE (default), persists validation artifacts
#'       to disk.}
#'     \item{artifact_dir}{Character or NULL. Directory for persisted artifacts.
#'       If NULL, uses default validation artifact directory per dataset.}
#'     \item{quiet}{Logical. If TRUE, suppresses console output. Default is FALSE.}
#'     \item{validation_run}{Character or NULL (default). The identifier recorded
#'       as \code{validation_run} for every target of this call, including the
#'       ones skipped as unchanged (see \code{\link{results}()}); a table with
#'       status \code{"unspecified"} records none. NULL generates one. The
#'       dataset methods take the argument too.}
#'     \item{batch_rows}{Integer. The most rows in a batch of a table that was
#'       loaded with \code{stream = "always"} (see \code{\link{load_file}}).
#'       Ignored for tables held in memory. Defaults to
#'       \code{getOption("DTAtools.stream_batch_rows", 131072L)}. On a delimited
#'       file a batch is one Arrow read block of about
#'       \code{getOption("DTAtools.stream_block_size")} bytes (8 MiB by
#'       default, as set when the file was loaded), and \code{batch_rows} only
#'       caps a batch that is already larger. Neither bounds how far Arrow
#'       reads ahead of the check. \code{batch_rows} does bind at the top end:
#'       with a large enough block (32 MiB on the file of
#'       \code{benchmarks/bench_block_size.R} in the source repository, about
#'       214 bytes a row) the largest batches are cut at the row cap.}
#'     \item{max_errors}{Integer, \code{Inf}, or NULL to hold everything in
#'       memory. Cap on the number of per-cell errors whose detail is held in
#'       RAM while scanning. Defaults to
#'       \code{getOption("DTAtools.max_errors", 10000L)}; the default is finite
#'       because retention is one row per bad cell, so an unbounded cap
#'       exhausts memory on a large dirty file exactly as holding the data
#'       would. Rows past the cap spill to a session-temporary store and
#'       \code{\link{collect_full_errors}()} reassembles the complete detail;
#'       counts and the verdict are exact either way -- the cap decides how
#'       much detail is kept, never what the answer is. It applies to a table
#'       held in memory as well, where it bounds retained detail only: there is
#'       no spill there, so the dropped rows are recovered only by checking
#'       again with a larger cap, which reads the table again even when it is
#'       unchanged. A table constructed in R and checked straight
#'       away, whose complete detail is wanted, should therefore pass
#'       \code{max_errors = Inf} -- it is already in memory, so the cap buys
#'       nothing and costs the detail.}
#'     \item{fail_fast}{Logical, default FALSE. Stop at the first batch that
#'       shows any problem instead of scanning to the end. Forwarded to every
#'       dataset; see \code{\link{check}()} on a \code{DTADataSetTabular} for
#'       what a partial report does and does not say. Ignored for tables held
#'       in memory.}
#'     \item{on_missing_column}{One of \code{"scan"} (default) or
#'       \code{"stop"}. Whether a column the specs require but the table lacks
#'       is reported once per row (by reading the whole table) or structurally,
#'       reading nothing. Forwarded to every dataset, and unlike the two
#'       arguments around it, it applies to tables held in memory as well.}
#'     \item{use_threads}{Logical, default TRUE. Whether Arrow's Scanner uses
#'       multiple threads while scanning. Ignored for tables held in memory.}
#'     \item{benchmark}{Logical. If TRUE, measures runtime and memory for this
#'       call and attaches the result as the \code{"benchmark"} attribute.
#'       Defaults to \code{getOption("DTAtools.benchmark", FALSE)}. Opt-in
#'       because measuring accurately resets R's \code{gc()} peak counters; see
#'       \code{\link{validation_benchmark}} for the metrics shape and caveats.}
#'   }
#' @importFrom cli cli_h2 cli_alert_info cli_alert_success cli_alert_danger cli_alert_warning cli_abort
#' @return Invisibly returns the updated \code{DTA} object \code{x} with all
#'   validated datasets having their \code{validation_index} and
#'   \code{validation_store} populated. Attributes are attached:
#'   \describe{
#'     \item{\code{"last_validation_summary"}}{data.frame with one row per
#'       dataset and columns dataset, n_targets, n_validated, n_valid,
#'       n_invalid, n_skipped, n_unchecked, n_undelivered, n_file_count_errors,
#'       n_import_errors.
#'       \code{n_undelivered} is 1 for a dataset that holds no target at all -
#'       it has no unchecked target to count, yet nothing about it was
#'       checked - unless each of its file entries is optional (a minimum of 0
#'       files), when nothing was due. \code{n_file_count_errors} is 1 for a dataset whose supplied
#'       file count is outside its declared bounds; it sits before
#'       \code{n_import_errors} in the frame.}
#'     \item{\code{"last_file_count_findings"}}{data.frame with columns dataset,
#'       n_supplied, min, max, message; one row per dataset whose file count is
#'       outside its declared bounds, zero rows when none. A check of a subset of
#'       datasets replaces the rows of the datasets it checked; a row of another
#'       dataset is kept while that dataset still exists and still holds a file
#'       count outside its bounds (it is judged again, not copied).}
#'     \item{\code{"last_container_findings"}}{data.frame from
#'       \code{\link{container_findings}()}, covering ALL datasets also when
#'       only some were checked: one row per file not known to be inside its
#'       container (\code{outside}, \code{unverified} or \code{unrecorded}),
#'       zero rows when none.}
#'     \item{\code{"last_metadata_summary"}}{one-row data.frame for the metadata
#'       axis, with columns scope, status, import_valid, n_import_errors, fields,
#'       ok. Metadata belongs to the \code{DTA} itself rather than to any
#'       dataset, so it is reported as its own DTA-level result and never as a
#'       row of the per-dataset summary.}
#'     \item{\code{"last_validation_ok"}}{single logical, \code{TRUE} only when
#'       no checked dataset is invalid, no table has an import error, the
#'       metadata imported cleanly, no target -- e.g. a table checked against
#'       zero column specs -- was left unchecked, every checked dataset had
#'       something to check or only optional file entries, no tabular dataset
#'       holds a number of files outside the bounds its handlers declare, no
#'       file is \code{outside} its container and none is \code{unverified} or
#'       \code{unrecorded} (see \code{\link{container_findings}()}). When only
#'       some datasets are checked, a failure on record for another one, as
#'       \code{\link{validation_status}()} reports it now, makes it
#'       \code{FALSE} too, and so does an outdated verdict; another dataset that
#'       was never checked does not, and the console line says how many there
#'       are. The attribute states what
#'       the call found: it does not follow a table or specification changed
#'       afterwards, \code{validation_status()} does.}
#'     \item{\code{"benchmark"}}{Present only when \code{benchmark = TRUE}. A
#'       one-row data.frame of runtime/memory metrics; see
#'       \code{\link{validation_benchmark}}. \code{rows} is \code{NA} at this
#'       level: there is no cheap, trustworthy row total across every dataset,
#'       and guessing would be worse than reporting unknown.}
#'   }
#' @details
#' \code{check()} validates two things: every requested dataset, and the DTA's
#' own metadata. A metadata value that could only reach its declared type by
#' discarding part of what was written (see \code{metadata_import_errors()})
#' fails the run on the import axis, exactly as a table value would - otherwise
#' the "Validation PASSED" banner would print over a data transfer agreement
#' whose dates no longer say what was agreed.
#'
#' A target with an unspecified (\code{NA}) verdict -- e.g. a table checked
#' against a spec that declares zero columns -- is neither valid nor invalid,
#' so it cannot be counted by summing \code{n_invalid}. Left unaccounted for,
#' the same "Validation PASSED" banner would print over a run that checked
#' nothing at all; such targets are instead tallied as \code{n_unchecked} and
#' surfaced as "Validation INCOMPLETE". A dataset that holds nothing is
#' incomplete as well, unless each of its file entries is optional
#' (\code{min_number_of_files = 0}): it then raises no objection, and the console
#' says that nothing was delivered.
#'
#' The number of files supplied to a tabular dataset (its number of tables) is
#' compared with the bounds its file handlers declare. Where every table
#' records the file entry it was loaded for (\code{load_file()} and
#' \code{load_delivery()} do) and the dataset has two or more entries, each
#' entry is judged against its own bounds, so one entry's surplus cannot hide
#' another entry's missing file; the finding names every entry out of bounds,
#' while its numbers stay dataset-wide. Otherwise (a table assigned to the
#' dataset directly has no such record) the bounds are the dataset-wide SUM of
#' the handlers' minima and maxima (a handler without a maximum makes the
#' maximum unbounded). A missing bound counts as no
#' bound on that side. A count outside them signals a warning of class
#' \code{dta_file_count_mismatch}, fails the run (\code{last_validation_ok} is
#' \code{FALSE}) and is listed in the \code{"last_file_count_findings"}
#' attribute. This applies only to a DTA-level check, not to a dataset checked
#' alone, and a dataset with no handlers or no tables is not judged.
#'
#' Packaging is a verdict of its own, apart from content. A file that arrived
#' loose or inside another container than its entry requires
#' (\code{outside}) fails the run ("Validation FAILED") and signals a warning
#' of class \code{dta_container_mismatch}; a file that was loaded on its own
#' or without a record of how it arrived (\code{unverified},
#' \code{unrecorded}) leaves it incomplete ("Validation INCOMPLETE"), and the
#' warning is signalled for it too. The content of each file is validated
#' either way, so \code{validation_status()} of the dataset is unaffected.
#' @examples
#' dta <- create_example_DTA()
#' # Check all datasets
#' check(dta)
#' # Check specific dataset by name
#' check(dta, datasets = "demographics")
#' # Check by index
#' check(dta, datasets = 1)
#' @usage check(x, ...)
#' @name check
#' @export
method(check, DTA) <- function(
  x,
  datasets = NULL,
  force = FALSE,
  persist = TRUE,
  artifact_dir = NULL,
  quiet = FALSE,
  validation_run = NULL,
  batch_rows = getOption("DTAtools.stream_batch_rows", 131072L),
  max_errors = getOption("DTAtools.max_errors", 10000L),
  # Forwarded to every dataset, exactly like batch_rows/max_errors. They were
  # missing here, so the only way to reach the scan controls -- including
  # on_missing_column = "stop", the one that turns a 60 GB read into a header
  # comparison -- was to take each dataset out of the DTA and check it alone.
  fail_fast = FALSE,
  on_missing_column = c("scan", "stop"),
  use_threads = TRUE,
  benchmark = getOption("DTAtools.benchmark", FALSE)
) {
  # Matched once, here, so a typo is reported before any dataset is touched
  # rather than after the first one has been scanned.
  on_missing_column <- match.arg(on_missing_column, c("scan", "stop"))

  if (is.null(x@datasets) || length(x@datasets) == 0) {
    cli_abort("DTA object has no datasets to check.")
  }

  # The datasets print their own "run explain_messages()" hint; inside a DTA
  # check only the final summary should.
  dta_check_state$nested <- TRUE
  on.exit(dta_check_state$nested <- FALSE, add = TRUE)

  state <- dta_benchmark_begin(benchmark)
  # The reset cannot live only inside dta_benchmark_end(): several branches
  # below (a bad `datasets` index, an unknown dataset name, ...) cli_abort()
  # before end() is ever reached, which would otherwise leave the nesting
  # guard stuck TRUE and silently kill benchmarking for the rest of the
  # session. Registering the reset here, in this call's own frame, fires on
  # any exit -- normal or error -- while the matching reset still inside
  # dta_benchmark_end() keeps that helper safe to call directly.
  if (!is.null(state)) {
    on.exit(dta_benchmark_env$active <- FALSE, add = TRUE)
  }

  # Determine which datasets to validate
  target_datasets <- if (is.null(datasets)) {
    names(x@datasets)
  } else {
    if (is.numeric(datasets)) {
      dta_dataset_index(datasets, length(x@datasets), "Dataset index out of bounds.")
      # A dataset named twice is validated once, not reported twice.
      names(x@datasets)[unique(datasets)]
    } else if (is.character(datasets)) {
      missing <- setdiff(datasets, names(x@datasets))
      if (length(missing) > 0) {
        cli_abort("The following dataset{?s} not found: {.field {missing}}")
      }
      unique(datasets)
    } else {
      cli_abort("'datasets' must be NULL, a character vector, or a numeric vector.")
    }
  }

  n_datasets <- length(target_datasets)
  dataset_word <- if (n_datasets == 1) "Dataset" else "Datasets"
  if (!isTRUE(quiet)) {
    cli::cli_alert_info("Validating {n_datasets} {dataset_word}")
  }

  if (is.null(validation_run)) {
    validation_run <- dta_new_validation_run_id()
  }

  summary_rows <- list()
  count_findings <- list()
  # Tables of the datasets THIS run checked that were valid with no rows.
  n_empty_tables <- 0L
  # Datasets of this run that hold nothing and need not.
  n_optional_datasets <- 0L

  for (ds_name in target_datasets) {
    ds <- x@datasets[[ds_name]]

    # Aborts whether or not the run is quiet. `quiet` governs how much is
    # PRINTED, never what is checked: skipping the entry under quiet = TRUE
    # left it out of the rollup entirely, so a DTA holding a non-dataset
    # (anything a hand-edited document or a bad deserialisation can produce)
    # reported last_validation_ok = TRUE -- a pass over an object nothing had
    # looked at.
    #
    # The name is interpolated rather than pasted in: it is arbitrary text, and
    # a `{` in it would be parsed as a cli expression.
    if (!inherits(ds, "DTAtools::DTADataSet")) {
      cli::cli_abort("Dataset {.field {ds_name}} is not a DTADataSet object.")
    }

    if (!isTRUE(quiet)) {
      cli::cli_h1("Dataset: {ds_name}")
    }

    # Check the dataset. `check()` returns a (possibly new) validated copy of
    # `ds` since S7 objects use copy-on-modify semantics, so the result must
    # be captured and written back into `x@datasets` - otherwise the
    # validation state (and any failures) are silently discarded and the
    # subsequent summary is computed from the stale, unvalidated object.
    # Where each entry must arrive (entry index -> glob, "" for none), resolved
    # here because only the DTA knows its containers.
    container_globs <- vapply(ds@files, function(h) {
      g <- dta_effective_container(x, h)$filename
      if (is.null(g)) "" else g
    }, character(1))
    names(container_globs) <- as.character(seq_along(container_globs))
    ds <- check(
      ds,
      tables = NULL,
      .container_globs = container_globs,
      force = force,
      persist = persist,
      artifact_dir = artifact_dir,
      quiet = quiet,
      validation_run = validation_run,
      # Only meaningful for a table that was loaded lazily; both dataset
      # methods accept them so this call does not have to know which it has.
      batch_rows = batch_rows,
      max_errors = max_errors,
      fail_fast = fail_fast,
      on_missing_column = on_missing_column,
      use_threads = use_threads
    )
    x@datasets[[ds_name]] <- ds

    # File count against the handlers' declared bounds. Only meaningful here:
    # a dataset checked alone never reaches this code. Signalled as a warning
    # (also under quiet, which governs printing only); the loop carries on.
    finding <- dta_tabular_file_count_finding(ds)
    if (!is.null(finding)) {
      count_findings[[length(count_findings) + 1]] <- finding
      msg <- finding$message
      if (!isTRUE(quiet)) {
        cli::cli_alert_danger("{msg}")
      }
      cli::cli_warn(
        c("File count does not match the specification.", x = "{msg}"),
        class = c("dta_file_count_mismatch", "dta_validation_finding")
      )
    }

    # Get validation summary for this dataset
    val_status <- validation_status(ds)
    n_targets <- nrow(val_status)
    n_validated <- sum(val_status$status == "validated", na.rm = TRUE)
    n_valid <- sum(val_status$ok == TRUE, na.rm = TRUE)
    n_invalid <- sum(val_status$ok == FALSE, na.rm = TRUE)
    n_skipped <- sum(val_status$status == "skipped", na.rm = TRUE)
    n_import_errors <- sum(val_status$n_import_errors, na.rm = TRUE)
    # A target with `ok = NA` -- "unspecified" (zero column specs) or
    # "not_validated" (never reached) -- is neither a pass nor a fail, so it is
    # invisible to n_valid/n_invalid above. Without tallying it separately, a
    # dataset made entirely of such targets reports n_valid == n_invalid == 0,
    # which the overall rollup below would read as nothing wrong: a validation
    # certificate covering zero checks. "skipped" targets are NOT counted here
    # -- they carry the real `ok` value from the run they were skipped against
    # (see dta_validation_result_to_row()), so they already sit inside
    # n_valid/n_invalid.
    n_unchecked <- n_targets - n_valid - n_invalid
    # A dataset holding NOTHING has no target to be unchecked: every count
    # above is zero, and zero unchecked targets is exactly what a clean run
    # looks like. So the dataset itself is counted as the outstanding item --
    # otherwise a DTA whose data has not been delivered at all printed
    # "Validation PASSED: All datasets are valid" over a run that read no file.
    # Unless nothing had to be delivered: every file entry is optional.
    n_optional <- as.integer(n_targets == 0 && dta_nothing_due(ds))
    n_optional_datasets <- n_optional_datasets + n_optional
    n_undelivered <- as.integer(n_targets == 0) - n_optional
    n_empty <- dta_count_empty_validated_tables(ds)
    n_empty_tables <- n_empty_tables + n_empty

    summary_rows[[length(summary_rows) + 1]] <- data.frame(
      dataset = ds_name,
      n_targets = n_targets,
      n_validated = n_validated,
      n_valid = n_valid,
      n_invalid = n_invalid,
      n_skipped = n_skipped,
      n_unchecked = n_unchecked,
      n_undelivered = n_undelivered,
      n_file_count_errors = as.integer(!is.null(finding)),
      n_import_errors = n_import_errors,
      stringsAsFactors = FALSE
    )

    # Print summary for this dataset
    if (!isTRUE(quiet)) {
      dta_emit_summary_message(dta_dataset_summary_message(
        n_targets = n_targets,
        n_validated = n_validated,
        n_valid = n_valid,
        n_invalid = n_invalid,
        n_unchecked = n_unchecked,
        n_undelivered = n_undelivered,
        n_count_errors = as.integer(!is.null(finding)),
        n_empty = n_empty,
        n_optional = n_optional
      ))
    }
  }

  summary_df <- do.call(rbind, summary_rows)
  rownames(summary_df) <- NULL

  # Packaging is judged for ALL datasets, also on a subset check: a finding of
  # a dataset this run did not check is still true of the document.
  cf <- container_findings(x)
  attr(x, "last_container_findings") <- cf
  n_out <- sum(cf$status == "outside")
  n_unv <- sum(cf$status %in% c("unverified", "unrecorded"))
  if (nrow(cf) > 0) {
    if (!isTRUE(quiet)) {
      cli::cli_h1("Containers")
      for (i in seq_len(nrow(cf))) {
        msg <- cf$message[[i]]
        if (cf$status[[i]] == "outside") cli::cli_alert_danger("{msg}") else cli::cli_alert_warning("{msg}")
      }
    }
    cli::cli_warn(
      c(
        "Files are not verified inside their container.",
        stats::setNames(.cli_escape(cf$message), rep("x", nrow(cf)))
      ),
      class = c("dta_container_mismatch", "dta_validation_finding")
    )
  }

  # Metadata axis. The DTA has exactly two parts, `datasets` and `metadata`, and
  # only the first was ever checked, so a corrupted transfer date could sit in an
  # agreement while the run reported PASSED. Metadata is reported as a DTA-level
  # result rather than as an extra row of `summary_df`: every column there counts
  # tables inside one dataset, so a metadata row would have to fake five of them,
  # and the per-row aggregations below (and `results()`, which rebuilds its frame
  # by iterating `x@datasets`) would then be mixing a non-dataset row into
  # per-dataset totals.
  metadata_errors <- metadata_import_errors(x@metadata)
  n_metadata_import_errors <- nrow(metadata_errors)
  metadata_ok <- n_metadata_import_errors == 0

  metadata_summary <- data.frame(
    scope = "metadata",
    status = if (metadata_ok) "validated" else "failed",
    import_valid = metadata_ok,
    n_import_errors = as.integer(n_metadata_import_errors),
    fields = if (metadata_ok) {
      NA_character_
    } else {
      paste(unique(metadata_errors$column), collapse = ", ")
    },
    ok = metadata_ok,
    stringsAsFactors = FALSE
  )

  if (!isTRUE(quiet) && !metadata_ok) {
    cli::cli_h1("Metadata")
    value_word <- if (n_metadata_import_errors == 1) "value" else "values"
    cli_alert_danger(
      paste0(n_metadata_import_errors, " metadata ", value_word, " could not be imported in the declared type")
    )
    for (msg in dta_metadata_import_error_messages(metadata_errors)) {
      # Interpolate `msg` as a variable: the raw metadata value is arbitrary text
      # and a literal "{" in it would otherwise be parsed as a cli/glue field.
      cli::cli_alert("  {msg}")
    }
  }

  # Overall summary
  # A dataset this run did not check keeps the verdict it has on record: a
  # failure is still in the object this run returns, so the object does not
  # pass, nor does it when a verdict on record is outdated. A dataset without
  # one is not judged here, as its file count is not.
  others <- lapply(
    x@datasets[setdiff(names(x@datasets), target_datasets)],
    dta_recorded_verdict
  )
  other_sum <- function(what) sum(vapply(others, function(o) as.numeric(o[[what]]), numeric(1)))
  total_invalid <- sum(summary_df$n_invalid, na.rm = TRUE) + other_sum("n_invalid")
  # A table with import errors is not `ok` (dta_details_ok()). Metadata import
  # errors count on the same axis and fail the run although no table's `ok`
  # covers them.
  total_import_errors <- sum(summary_df$n_import_errors, na.rm = TRUE) +
    n_metadata_import_errors
  # A target with `ok = NA` was never actually judged pass or fail -- see
  # `n_unchecked` above. Left out of `overall_ok`, a DTA whose datasets declare
  # zero-column specs would satisfy `total_invalid == 0 && total_import_errors
  # == 0` and print "Validation PASSED" over a run that checked nothing.
  # A dataset with nothing bound is folded in here rather than tallied on an
  # axis of its own: from the DTA's point of view it is the same kind of
  # outstanding work as a target that carried no verdict, and it has to keep
  # `overall_ok` FALSE for the same reason.
  total_undelivered <- sum(summary_df$n_undelivered, na.rm = TRUE)
  total_unchecked <- sum(summary_df$n_unchecked, na.rm = TRUE) + total_undelivered
  # Findings of datasets this run did NOT check stay in force: a subset check
  # judges only its own datasets, so rebuilding the attribute from this run
  # alone would silently un-fail every other dataset (and the report, which
  # reads the attribute, would drop them from its Failed count). Re-checked
  # datasets are replaced by this run's rows; a finding whose dataset has since
  # been removed is dropped rather than reported as a ghost. The others are
  # judged again rather than copied -- the finding depends on nothing but the
  # dataset as it is now -- so one whose tables were fixed since is not kept.
  prior_findings <- attr(x, "last_file_count_findings", exact = TRUE)
  kept_findings <- NULL
  if (is.data.frame(prior_findings) && "dataset" %in% names(prior_findings)) {
    still <- setdiff(
      intersect(unique(as.character(prior_findings$dataset)), names(x@datasets)),
      target_datasets
    )
    rows <- Filter(Negate(is.null), lapply(still, function(d) {
      dta_tabular_file_count_finding(x@datasets[[d]])
    }))
    if (length(rows)) {
      kept_findings <- do.call(rbind, lapply(rows, function(f) {
        data.frame(
          dataset = as.character(f$dataset), n_supplied = as.integer(f$n_supplied),
          min = as.numeric(f$min), max = as.numeric(f$max),
          message = f$message, stringsAsFactors = FALSE
        )
      }))
    }
  }
  total_count_errors <- sum(summary_df$n_file_count_errors, na.rm = TRUE) +
    if (is.null(kept_findings)) 0L else nrow(kept_findings)
  total_outdated <- other_sum("outdated")
  overall_ok <- total_invalid == 0 && total_import_errors == 0 &&
    total_unchecked == 0 && total_outdated == 0 && total_count_errors == 0 && n_out == 0 && n_unv == 0

  if (!isTRUE(quiet)) {
    cli::cli_rule("Validation Summary")
    dta_emit_summary_message(dta_overall_summary_message(
      total_invalid = total_invalid,
      total_import_errors = total_import_errors,
      total_unchecked = total_unchecked,
      total_undelivered = total_undelivered,
      total_count_errors = total_count_errors,
      total_container_errors = n_out,
      total_container_unverified = n_unv,
      total_empty = n_empty_tables,
      total_optional = n_optional_datasets,
      total_other = length(others) - other_sum("judged"),
      total_outdated = total_outdated
    ))
    failed_before <- names(others)[vapply(others, function(o) o$n_invalid > 0, logical(1))]
    if (length(failed_before) > 0) {
      cli::cli_alert_info(
        "Not checked in this run, counted with the failures on record: {.field {failed_before}}."
      )
    }
    if (total_invalid > 0 || total_import_errors > 0) {
      cli::cli_alert_info("Run {.fn explain_messages} on the checked object to see what failed and why.")
    }
  }

  attr(x, "last_validation_summary") <- summary_df
  attr(x, "last_metadata_summary") <- metadata_summary
  attr(x, "last_validation_ok") <- overall_ok
  new_findings <- if (length(count_findings) == 0) {
    data.frame(
      dataset = character(0), n_supplied = integer(0),
      min = numeric(0), max = numeric(0), message = character(0),
      stringsAsFactors = FALSE
    )
  } else {
    do.call(rbind, lapply(count_findings, function(f) {
      data.frame(
        dataset = as.character(f$dataset),
        n_supplied = as.integer(f$n_supplied),
        min = as.numeric(f$min), max = as.numeric(f$max),
        message = f$message,
        stringsAsFactors = FALSE
      )
    }))
  }
  merged_findings <- rbind(kept_findings, new_findings)
  rownames(merged_findings) <- NULL
  attr(x, "last_file_count_findings") <- merged_findings

  # rows = NA_real_: there is no cheap, trustworthy row total across every
  # dataset at this level, and a guess would be worse than reporting unknown.
  metrics <- dta_benchmark_end(state, rows = NA_real_)
  attr(x, "benchmark") <- metrics
  if (!isTRUE(quiet)) {
    dta_benchmark_report(metrics)
  }

  invisible(x)
}


#' @title Print a DTAtools Object
#' @description
#' Prints a readable summary of any DTAtools object. A method is defined for
#' every class the package exports, so \code{print()} works on a whole
#' agreement, on a dataset, on a file handler, on a column specification and on
#' a rule.
#'
#' What is shown depends on the class. A \code{\link{DTA}} prints its metadata
#' heading and one line per dataset; a \code{\link{DTADataSetTabular}} prints
#' its name, file handlers and tables; a \code{\link{DTAFile}} handler prints
#' the filename or pattern and how many files it expects; a
#' \code{\link{DTAColumnSpec}} prints its declared type, format and permitted
#' values; a \code{\link{DTARule}} prints its type and the columns it
#' constrains.
#'
#' \code{\link{print_info}()} gives a fuller, multi-line form of the same
#' object and \code{\link{print_short_info}()} a one-line form.
#' @param x A DTAtools object.
#' @param ... Additional arguments (not used).
#' @return Invisibly, \code{x}.
#' @importFrom cli cli_alert_info cli_h1 cli_alert cli_text cli_div
#' @examples
#' # A whole agreement, and a dataset inside it.
#' print(create_example_DTA())
#' print(create_example_DTADataSetTabular())
#'
#' # Column specifications, singly and as a collection.
#' print(create_example_DTAColumnSpec())
#' print(create_example_DTAColumnSpecCollection())
#' print(DTAColumnSpecStructureSAS(type = "Char", format = "$12.", length = 12))
#'
#' # File handlers, including one for a deliverable that is never parsed.
#' print(create_example_DTAFileCSV())
#' print(create_example_DTAFileTSV())
#' print(DTAFileDelim("readings.psv", sep = "|"))
#' print(DTAFileAny(filename = "study_report.pdf", extensions = "pdf"))
#'
#' # Metadata, and one rule of each kind.
#' print(create_example_DTAMetaData())
#' print(create_example_DTARuleColCondition())
#' print(create_example_DTARuleColRange())
#' print(create_example_DTARuleColUnique())
#' @seealso \code{\link{print_info}()}, \code{\link{print_short_info}()}
#' @name print
#' @export
method(print, DTA) <- function(x, ...) {
  cli_div(theme = list(span.emph = list(color = "orange")))
  cli_text("<{.emph DTA}>")
  print_short_info(x@metadata)

  n_ds <- length(x@datasets)

  if (!is.null(x@datasets) && n_ds > 0) {
    ds_names <- names(x@datasets)

    if (n_ds > 10) {
      shown_names <- c(ds_names[1:9], "...", ds_names[n_ds])
    } else {
      shown_names <- ds_names
    }

    # The names are INTERPOLATED, never pasted into the markup: cli parses
    # `{...}` in the string it is handed, so a dataset called `a{b}` took
    # print() down with "Could not evaluate cli `{}` expression". Braces
    # inside an interpolated value are escaped by cli itself. cli_vec() only
    # restores the separators the paste produced -- see print(DTADataSetTabular)
    # for the same pattern.
    shown <- cli::cli_vec(
      shown_names,
      list("vec-sep" = ", ", "vec-last" = ", ")
    )
    cli_alert_info("Datasets ({n_ds}): {.field {shown}}")
  } else {
    cli_alert_info("Datasets: {.emph none}")
  }

  # The containers in effect (an entry must arrive inside them): defined ones
  # in the order the document lists them, then implied ones.
  ca <- container_assignments(x)
  ca <- ca[!is.na(ca$container), , drop = FALSE]
  if (nrow(ca) > 0L) {
    keys <- unique(ca$container)
    defined <- names(dta_containers(x))
    keys <- c(defined[defined %in% keys], keys[!keys %in% defined])
    labels <- vapply(keys, function(k) {
      rows <- ca[ca$container == k, , drop = FALSE]
      paste0(rows$filename[[1L]], if (any(rows$default)) " (all other files)" else "")
    }, character(1))
    shown_cn <- cli::cli_vec(unname(labels), list("vec-sep" = ", ", "vec-sep2" = ", ", "vec-last" = ", "))
    cli_alert_info("Containers: {.field {shown_cn}}")
  }

  invisible(x)
}

#' @title Create Example DTA Object
#' @description
#' Creates an example DTA object for demonstration purposes.
#' @param index Index of the example to create. Only \code{1} is currently
#'   available; any other value is an error.
#' @importFrom cli cli_abort
#' @return An object of class DTA with example data
#' @examples
#' example_dta <- create_example_DTA()
#' print(example_dta)
#' @export
create_example_DTA <- function(index = 1) {
  # Not switch(): a numeric `index` selects by POSITION there, and an index
  # past the last alternative returns NULL instead of reaching the abort.
  if (!identical(as.numeric(index), 1)) {
    cli_abort("No example found with index {index}.")
  }
  DTA(
    datasets = list(
      create_example_DTADataSetTabular(2),
      create_example_DTADataSetTabular(3)
    ),
    metadata = create_example_DTAMetaData()
  )
}


#' @title Read DTA from YAML
#' @description
#' Constructs a DTA object from a YAML file specification.
#' @param file Path to the YAML file containing DTA specification
#' @importFrom yaml read_yaml
#' @importFrom cli cli_abort cli_alert_warning
#' @return An object of class DTA
#' @examples
#' file <- system.file("extdata", "clinical_dta.yaml", package = "DTAtools")
#' dta <- read_dta_from_yaml(file)
#' @export
read_dta_from_yaml <- function(file) {
  if (!file.exists(file)) {
    cli_abort("YAML file does not exist: {.file {file}}", class = "dta_file_not_found")
  }

  # Lint the file first (path form, so an unquoted `version:` is seen), so the
  # caller gets every problem at once instead of the first constructor error.
  dta_lint_enforce(lint_dta(file))

  yaml_data <- yaml::read_yaml(file)

  # Metadata is optional: a DTA may carry datasets without a metadata section
  # (see dta_from_list()). Do not abort here on a missing 'metadata' element.
  dta_from_list_build(yaml_data)
}


#' @title Read DTA from List
#' @description
#' Constructs a DTA object from a list.
#'
#' A document has the keys \code{metadata}, \code{containers} and
#' \code{datasets}, read by exact name; any other is an error. A single dataset,
#' or a list of datasets, is not a document: \code{\link{dta_dataset_from_list}()}
#' and \code{\link{read_dataset_from_yaml}()} read those.
#' @param x list
#' @importFrom cli cli_abort cli_alert_warning
#' @return An object of class DTA
#' @examples
#' file <- system.file("extdata", "clinical_dta.yaml", package = "DTAtools")
#' yaml_data <- yaml::read_yaml(file)
#' dta <- dta_from_list(yaml_data)
#'
#' @export
dta_from_list <- function(x) {
  if (!is.list(x)) {
    cli_abort("x is not a list")
  }

  dta_lint_enforce(lint_dta(x))
  dta_from_list_build(x)
}

# The construction half of dta_from_list(); callers have linted already.
dta_from_list_build <- function(x) {
  # A document has three keys. A bare dataset, bare columns or a list of
  # datasets passes the lint, each being something it reads, and would build an
  # empty document here without this check.
  keys <- names(x) %||% rep("", length(x))
  unknown <- unique(keys[!keys %in% c("metadata", "containers", "datasets")])
  if (length(unknown) > 0L) {
    shown <- ifelse(nzchar(unknown), unknown, "(no name)")
    cli_abort(
      c(
        "A DTA document has {.field metadata}, {.field containers} and {.field datasets}, not {.val {shown}}.",
        "i" = "{.fun read_dataset_from_yaml} and {.fun dta_dataset_from_list} read one dataset, or a list of them."
      ),
      class = "dta_document_unknown_key",
      keys = unknown
    )
  }

  # `[[` throughout: `$` would let a key that merely starts with a name answer
  # for it.
  datasets <- x[["datasets"]]
  if (is.null(datasets)) {
    cli_alert_warning("No 'datasets' section found in list")
  }

  # Metadata is OPTIONAL: a DTA may carry datasets without any metadata. When the
  # 'metadata' section is absent, build an empty DTAMetaData rather than aborting.
  md <- x[["metadata"]]
  if (is.null(md)) {
    cli_alert_warning("No 'metadata' section found; creating a DTA without metadata")
    metadata <- DTAMetaData()
  } else {
    # Validate metadata structure
    if (is.null(md[["title"]])) {
      cli_abort("Metadata section must contain 'title' field")
    }

    if (is.null(md[["version"]])) {
      cli_abort("Metadata section must contain 'version' field")
    }

    # Create metadata object
    # Named before do.call(): an unknown key makes R print its whole value into
    # the "unused argument" error, which never returns for a YAML alias bomb.
    unknown_md <- setdiff(names(md), names(formals(DTAMetaData)))
    if (length(unknown_md) > 0L) {
      cli_abort(
        "Unknown metadata field{?s}: {.val {unknown_md}}.",
        class = "dta_metadata_unknown_field"
      )
    }
    metadata <- do.call(DTAMetaData, md)
  }

  # Create dataset objects. A zero-length `datasets` -- absent, NULL, or an
  # explicit `datasets: []` -- must short-circuit here rather than reach
  # dta_dataset_from_list(): that function tells "one dataset" from "several"
  # apart by inspecting `x[[1]]$name`, and `x[[1]]` on a zero-length list
  # aborts with a raw base "subscript out of bounds" instead of the intended
  # "no datasets" outcome. This is exactly the document produced by removing
  # a DTA's last dataset and serialising it back to YAML.
  datasets_list <- if (length(datasets) == 0) {
    list()
  } else {
    dta_dataset_from_list(datasets)
  }

  DTA(
    datasets = datasets_list,
    metadata = metadata,
    containers = dta_containers_from_list(x[["containers"]])
  )
}

# The `containers:` section of a document as a list of DTAContainer. Field names
# are checked before do.call() (an unknown one would print its whole value in
# R's "unused argument" error); every value reaches DTAContainer() as data.
dta_containers_from_list <- function(x) {
  if (is.null(x) || length(x) == 0L) {
    return(list())
  }
  if (!is.list(x) || !is.null(names(x))) {
    cli_abort(
      "The 'containers' section must be a list of mappings.",
      class = "dta_container_invalid"
    )
  }
  allowed <- c("id", "filename", "description", "default")
  lapply(seq_along(x), function(i) {
    el <- x[[i]]
    if (!is.list(el) || is.null(names(el))) {
      cli_abort("Container {i} must be a mapping.", class = "dta_container_invalid")
    }
    dta_abort_duplicate_keys(names(el), paste("Container", i))
    unknown <- setdiff(names(el), allowed)
    if (length(unknown) > 0L) {
      msg <- sprintf(
        "Unknown field(s) in container %d: %s.", i,
        paste0("'", unknown, "'", collapse = ", ")
      )
      cli_abort("{msg}", class = "dta_container_invalid")
    }
    given <- names(el)[!vapply(el, is.null, logical(1))]
    absent <- setdiff(c("id", "filename"), given)
    if (length(absent) > 0L) {
      msg <- sprintf(
        "Container %d needs %s.", i,
        paste0("'", absent, "'", collapse = " and ")
      )
      cli_abort("{msg}", class = "dta_container_invalid")
    }
    do.call(DTAContainer, el)
  })
}

# A numeric dataset selector: whole, not missing, within 1..n. A fraction used to
# be truncated by `[[` (`dta[1.5]` was dataset 1) and `NA` ended in base R's own
# error, so every selector goes through here.
dta_dataset_index <- function(i, n, out_of_bounds) {
  if (anyNA(i) || any(i != round(i))) {
    cli::cli_abort(
      "A dataset index must be a whole number, not {.val {i}}.",
      class = "dta_dataset_index"
    )
  }
  if (any(i < 1) || any(i > n)) {
    cli::cli_abort(out_of_bounds, class = "dta_dataset_index")
  }
  invisible(i)
}
