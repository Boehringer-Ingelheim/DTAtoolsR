#' Null-Coalescing Operator
#'
#' `%||%` is used throughout the package but only became part of base R in
#' 4.4.0, while `DESCRIPTION` declares `R (>= 4.2.0)`. Importing it from
#' `rlang` keeps the package working on the older R versions it claims to
#' support.
#'
#' @importFrom rlang %||%
#' @name null-default
#' @noRd
NULL

class_null <- S7::new_S3_class("NULL")
class_Date_or_null <- S7::class_Date | class_null
class_DTAColumnSpec <- S7::new_class("DTAColumnSpec")
class_DTAColumnSpecCollection <- S7::new_class(
  "DTAColumnSpecCollection"
)
class_DTAColumnSpecStructure <- S7::new_class(
  "DTAColumnSpecStructure"
)
class_DTAColumnSpecStructure_or_null <- class_DTAColumnSpecStructure |
  class_null
class_DTADataSet <- S7::new_class("DTADataSet")
class_DTAMetaData <- S7::new_class("DTAMetaData")
class_list_or_null <- S7::class_list | class_null
class_character_or_null <- S7::class_character | class_null
class_numeric_or_null <- S7::class_numeric | class_null
class_character_or_numeric_or_null <- S7::class_character |
  S7::class_numeric |
  class_null
class_logical_or_null <- S7::class_logical | class_null
class_character_or_list <- S7::class_character |
  S7::class_list
class_character_or_list_or_null <- S7::class_character |
  S7::class_list |
  class_null
class_character_or_numeric_or_null_or_list <- S7::class_character |
  S7::class_numeric |
  class_null |
  S7::class_list

`__extract_prefix_and_rest__` <- function(x) {
  if (is.null(x)) {
    return(list(prefix = NULL, rest = NULL))
  }
  # One value. A YAML list was read as its first member, so `type: [SAS Char,
  # SAS Num]` checked a text column; an empty one ended in base R's subscript
  # error.
  if (!is.atomic(x) || length(x) != 1L || is.na(x)) {
    cli::cli_abort(
      c(
        "A column's 'type' and 'format' are one piece of text each, such as {.val SAS Char}.",
        "x" = "It was given {if (length(x) == 1L) 'a missing value' else paste(length(x), 'values')}."
      ),
      class = "dta_spec_invalid_type_text"
    )
  }
  parts <- stringr::str_split(x, "\\s+", n = 2)[[1]]
  prefix <- parts[1]
  rest <- if (length(parts) > 1) parts[2] else NULL
  if (is.null(prefix) || prefix == "") {
    cli_abort("No prefix could be extracted from '{x}'.")
  }
  list(prefix = prefix, rest = rest)
}

# Narrow an error count back to integer, but only when it fits.
#
# Error counts are accumulated as doubles. Both the schema and the import axis
# produce one error per bad cell, and counting -- unlike retention -- is
# deliberately uncapped, so a large dirty file runs the total past
# `.Machine$integer.max`. Integer accumulation there does not raise an error: it
# yields `NA` with a warning, and the `NA` then propagates into the pass/fail
# verdict, so the files too broken to count were the ones that stopped being
# judged. Doubles represent whole numbers exactly to 2^53.
#
# Integer is still what every consumer of `details` has always seen, so counts
# are narrowed back on the way out. A count that genuinely exceeds the integer
# range stays a double rather than becoming `NA`.
#
# The range test is two-sided even though counts are never negative: a one-sided
# `n <= .Machine$integer.max` is true of every negative number, so it would hand
# `as.integer()` exactly the values it cannot represent.
dta_narrow_count <- function(n) {
  if (length(n) == 1 && !is.na(n) && abs(n) <= .Machine$integer.max) {
    return(as.integer(n))
  }
  n
}

#' @title Render a Count (or Row Number) for a Message
#' @description
#' Counts and row numbers are deliberately kept as doubles past
#' `.Machine$integer.max` (see `dta_narrow_count()`), but `sprintf("%d", ...)`
#' does not render such a double -- it errors -- and `as.character()`/`paste()`
#' render it in scientific notation (`3e+09`). Both failure modes surfaced at
#' exactly the scale the doubles exist for: a message assembled after a
#' multi-hour scan either crashed or reported unreadable evidence. This is the
#' one renderer every message builder shares: plain digits at any magnitude,
#' identical to `%d` for values that fit an integer.
#' @param n A numeric vector of whole numbers.
#' @return A character vector of the numbers in plain (non-scientific) digits.
#' @keywords internal
dta_format_count <- function(n) {
  format(n, scientific = FALSE, trim = TRUE, big.mark = "")
}

#' @title Render a Group-Label Value
#' @description
#' Group-condition messages render each grouping column's value with
#' `as.character()`, e.g. `"AGE=1000000"`. For a numeric column that used to
#' show `"1e+06"` where its integer twin showed `"1000000"` -- and which one
#' you got depended on the int-vs-double narrowing decision, which
#' legitimately differs between the streamed (per-batch) and eager
#' (whole-table) paths. `digits = 15` mirrors `as.character()`'s precision,
#' so the rendering matches `as.character()` wherever that form is
#' non-scientific; a value whose `as.character()` form IS scientific (very
#' small or very large magnitudes) expands to plain digits instead, which can
#' be long for extreme values -- identical on both paths either way.
#' @param x A single group-column value.
#' @return A length-1 character string.
#' @keywords internal
dta_group_label_value <- function(x) {
  if (is.numeric(x)) {
    return(format(x, digits = 15L, scientific = FALSE, trim = TRUE, big.mark = ""))
  }
  as.character(x)
}

#' @title Narrow Reported Row Numbers Back to Integer
#' @description
#' The streaming driver turns a batch-local row number into a global one by
#' adding the number of rows already consumed. That offset is a double, for the
#' reason given above `dta_narrow_count()`: an integer offset silently becomes
#' `NA` past `.Machine$integer.max`, and every reported row number goes with it,
#' on exactly the files the streaming path exists to handle.
#'
#' Adding a double to an integer vector widens the whole vector, so without this
#' the reported `row` column would change type for every file, however small.
#' Integer is what every consumer of the error frames has always seen, so the
#' vector is narrowed back whenever it still fits.
#'
#' The range test is two-sided, mirroring `dta_narrow_count()`: a one-sided
#' `v <= .Machine$integer.max` is true of every negative number, so it would
#' hand `as.integer()` precisely the values it cannot represent. `NA` passes the
#' test because `as.integer(NA)` is `NA_integer_` and loses nothing; a row
#' number genuinely beyond the integer range stays a double rather than becoming
#' `NA`.
#'
#' @param v A numeric vector of row numbers.
#' @return `v` as an integer vector when every value fits the integer range, and
#'   `v` unchanged otherwise.
#' @keywords internal
dta_narrow_rows <- function(v) {
  if (all(is.na(v) | abs(v) <= .Machine$integer.max)) {
    return(as.integer(v))
  }
  v
}

`__DTAtools_supported_backends__` <- c("SAS", "R")
`__DTAtools_supported_dataset_types__` <- c("tabular", "file", "matrix")
`__DTAtools_stream_modes__` <- c("auto", "always", "never")

# The one table of declared types. Every code path that asks what KIND of column
# a declared type is (text, number, integer, logical or temporal) goes through
# it, so a backend's vocabulary lives here and in its class file, nowhere else.
# The names are the canonical spellings, in the order a picker shows them.
`__DTAtools_type_families__` <- list(
  SAS = c(
    Char = "text", Num = "number", Int = "integer",
    Date = "temporal", Time = "temporal", DateTime = "temporal"
  ),
  R = c(
    character = "text", numeric = "number", integer = "integer", logical = "logical",
    Date = "temporal", POSIXct = "temporal", hms = "temporal"
  )
)

#' @title Family of a Declared Type
#' @description
#' The kind of column a declared type is, whichever backend spelled it: `"text"`,
#' `"number"`, `"integer"`, `"logical"` or `"temporal"`. `SAS Char` and
#' `R character` are both `"text"`; `SAS Time` and `R hms` are both `"temporal"`.
#' @param backend A backend name, `"SAS"` or `"R"`.
#' @param type A canonical type name of that backend.
#' @return A family, or `NA_character_` for an unknown backend or type, `NULL` or
#'   anything that is not one string.
#' @keywords internal
dta_family_of <- function(backend, type) {
  is_one_string <- function(x) is.character(x) && length(x) == 1L && !is.na(x)
  if (!is_one_string(backend) || !is_one_string(type)) {
    return(NA_character_)
  }
  families <- `__DTAtools_type_families__`[[backend]]
  if (is.null(families) || !type %in% names(families)) {
    return(NA_character_)
  }
  unname(families[[type]])
}

#' @title Family of a Column Structure
#' @description
#' [dta_family_of()] applied to a `DTAColumnSpecStructure`.
#' @param structure A `DTAColumnSpecStructure`, or `NULL` (a column with no
#'   declared type).
#' @return A family, or `NA_character_` when there is no structure or no type.
#' @keywords internal
dta_type_family <- function(structure) {
  if (is.null(structure)) {
    return(NA_character_)
  }
  dta_family_of(structure@backend, structure@type)
}

#' @title Declared Types of a Backend
#' @description
#' The canonical type names of a backend, in the order a picker shows them.
#' @param backend A backend name, `"SAS"` or `"R"`.
#' @return A character vector, empty for an unknown backend.
#' @keywords internal
dta_backend_types <- function(backend) {
  if (!is.character(backend) || length(backend) != 1L || is.na(backend)) {
    return(character(0))
  }
  names(`__DTAtools_type_families__`[[backend]]) %||% character(0)
}

# The size above which `stream = "auto"` keeps a file lazy rather than reading
# it into memory. 512 MB is chosen to sit well below the point where an R
# session on a typical analyst machine starts to struggle: an Arrow table is
# several times its on-disk size once strings are materialised, so a 512 MB CSV
# is already a multi-gigabyte object.
`__DTAtools_stream_threshold_default__` <- 512 * 1024^2

# What a gzip-compressed delimited file typically expands to. Text tables
# compress well, so comparing the on-disk size of a .gz against the threshold
# made "auto" read multi-gigabyte tables into memory -- the inversion of its
# purpose, on exactly the inputs large enough to be shipped compressed. A
# fixed factor rather than gzip's ISIZE trailer, because ISIZE is the size
# modulo 2^32 and lies for members past 4 GB -- the very files that matter
# here.
`__DTAtools_gz_expansion_ratio__` <- 4

# The CSV read block, in bytes. This is the unit a delimited scan is actually
# batched in -- see dta_stream_block_size(). Eight times Arrow's own 1 MiB
# default, which on the benchmark file added about 48 MB to Arrow's pool peak;
# the reasoning is in benchmarks/bench_block_size.R and summarised below.
`__DTAtools_stream_block_size_default__` <- 8388608L

#' @title The Read Block a Delimited Scan Is Batched In
#' @description
#' Arrow splits a delimited file into fixed-size READ BLOCKS and hands one
#' record batch per block to the scanner. `batch_rows`
#' (`Scanner$create(batch_size = )`) only ever *slices* a batch that is already
#' larger, so on a delimited file it is a ceiling and not a target: measured on
#' a 4.4 MB, 46,000-row CSV, a 1 MiB block gave 5 batches of about 10,485 rows
#' for `batch_rows` of 131,072 and of 1,000,000 alike, while
#' `batch_rows = 10,000` did cut them down to 9. An 8 MiB block gave one batch
#' of all 46,000 rows.
#'
#' Neither the block size nor `batch_rows` bounds how far Arrow reads ahead of
#' the check: by its default it pauses only once about 1 GiB is queued.
#'
#' @section Why 8 MiB rather than Arrow's 1 MiB:
#' What a larger block added to Arrow's memory pool was measured by
#' `benchmarks/bench_block_size.R`, whose every replicate is kept in
#' `benchmarks/block_size.csv` so that the figures below can be checked: on a
#' 204 MB, 1e6 x 20 CSV (214 bytes a row) across eight CPU threads, the pool
#' peaked at 230 MB with a 1 MiB block and 277 MB with an 8 MiB one, 48 MB
#' more.
#'
#' That figure is reproducible in a way the timings are not: across three
#' replicates the pool peak varied by at most 4.4 MB, and at five of the seven
#' block sizes not at all. The marginal cost was 2.9 to 5.0 MB per MiB between
#' 1 and 4 MiB, then 9.2, 8.6, 8.9 and 8.6 MB per MiB over the steps from 4 to
#' 64 MiB.
#'
#' What the 48 MB buys is two things. Batches grow, 4,897 rows at 1 MiB against
#' 39,185 at 8 MiB, so there are far fewer R-level round trips per row; and
#' because a batch now exceeds `DTAtools.stream_arrow_numeric_min_rows`
#' (20,000), the Arrow numeric parse engages where it previously could not.
#' The second is the reason the default is 8 and not 4 MiB: at 4 MiB the
#' largest full batch on that file held 19,594 rows -- not the smallest, the
#' largest -- so no batch clears the gate and the parse never fires anywhere in
#' the scan. That threshold is a step rather than a slope, and 8 MiB is the
#' first block over it.
#'
#' Time is the weaker half of the case and is reported as such. Median over
#' three replicates: 19.5 s at 1 MiB, 14.7 s at 8 MiB, 12.9 s at 16 MiB, with
#' ranges (12.7-15.6 s and 10.7-13.2 s for the latter two) that overlap. 16 MiB
#' had the lower median and is a fair override where there is memory to spare; it
#' is not the default because its pool peak on that file was 69 MB above that
#' of 8 MiB, and how that difference changes with the machine was not measured.
#' Past 16 MiB the timings show no further gain: 32 MiB yields as many batches as
#' 16 MiB (thirteen), the `batch_rows` cap of 131,072 having begun to bind, and
#' 64 MiB costs 487 MB more than 8 MiB, and its median time, 12.8 s, is within
#' noise of the 12.9 s at 16 MiB.
#'
#' One caveat, since the block is in bytes and the numeric gate is in rows:
#' rows per batch is about the block size divided by the width of a row, so
#' 8 MiB clears 20,000 rows only for files up to roughly 420 bytes a row. A
#' much wider file gets smaller batches and less of the benefit. Raise the
#' option for those.
#'
#' @return A single positive integer number of bytes, from
#'   `getOption("DTAtools.stream_block_size")`, defaulting to 8 MiB.
#' @keywords internal
dta_stream_block_size <- function() {
  value <- getOption(
    "DTAtools.stream_block_size",
    `__DTAtools_stream_block_size_default__`
  )

  # `largest` is a variable rather than `{.Machine$integer.max}` inline: cli
  # >= 3.4 reads a `{}` expression starting with a dot as a style name.
  largest <- .Machine$integer.max

  if (
    !is.numeric(value) ||
      length(value) != 1 ||
      is.na(value) ||
      value < 1 ||
      value > largest
  ) {
    cli_abort(c(
      "{.code options(DTAtools.stream_block_size = )} must be a single number of bytes between 1 and {largest}.",
      "x" = "It is currently {.val {value}}."
    ))
  }

  as.integer(value)
}

# How many BYTES `dta_transcode_to_utf8()` converts per pass. The block bounds
# memory rather than tuning speed: 4 MiB of source text, its decoded UTF-8 form
# and the raw vector written back are all held at once, which is the same order
# as the scan's read block and small enough that the copy of a
# 100 GB file never grows the R session.
#
# Bytes rather than lines because the converter cuts the stream at the last
# newline BYTE of each block and carries the remainder forward, so that a CR --
# whether it belongs to a CRLF pair or stands alone inside a quoted value --
# reaches the copy exactly as it was delivered. `readLines()` folds both, which
# made a quoted line break one character shorter when streamed than in memory.
`__DTAtools_transcode_block_bytes_default__` <- 4194304L

#' @title The Block a Non-UTF-8 File Is Transcoded In
#' @description
#' The number of bytes [dta_transcode_to_utf8()] reads, converts and writes at
#' a time. Exposed as an option only so that a test can force many blocks out
#' of a small file; there is no reason to change it in production, and raising
#' it buys nothing but resident memory.
#'
#' A block is never cut in the middle of a line: the converter trims each block
#' back to its last newline byte and carries the remainder into the next one, so
#' this bounds the buffer rather than choosing where the text is split. A line
#' longer than the block is therefore still converted correctly -- the buffer
#' simply grows until a newline arrives.
#' @return A single positive integer number of bytes, from
#'   `getOption("DTAtools.transcode_block_bytes")`, defaulting to 4 MiB.
#' @keywords internal
dta_transcode_block_bytes <- function() {
  value <- getOption(
    "DTAtools.transcode_block_bytes",
    `__DTAtools_transcode_block_bytes_default__`
  )

  # `largest` is a variable rather than `{.Machine$integer.max}` inline: cli
  # >= 3.4 reads a `{}` expression starting with a dot as a style name.
  largest <- .Machine$integer.max

  if (
    !is.numeric(value) ||
      length(value) != 1 ||
      is.na(value) ||
      value < 1 ||
      value > largest
  ) {
    cli_abort(c(
      "{.code options(DTAtools.transcode_block_bytes = )} must be a single number of bytes between 1 and {largest}.",
      "x" = "It is currently {.val {value}}."
    ))
  }

  as.integer(value)
}

# Session cache of UTF-8 copies made by `dta_transcode_to_utf8()`, keyed by the
# source file's identity and declared encoding.
#
# `parent = emptyenv()`, so a name this cache does not hold cannot be found by
# inheriting up the environment chain and mistaken for a cached copy.
#
# Each entry is a list of `source` (the normalised path of the delivered file)
# and `copy` (the path of the UTF-8 copy). The source is carried in the VALUE as
# well as hashed into the key, because the key is a digest and cannot be read
# backwards: without it, a re-delivery could not be recognised as superseding
# the copy of an earlier one, and a session that re-received the same 60 GB file
# ten times would hold ten copies of it under `tempdir()`. Writing an entry for
# a path therefore unlinks and drops every earlier entry for that same path --
# see `dta_transcode_cache_evict()`.
#
# The cache lives for the session, and so do the copies: they are written under
# `tempdir()`, which R removes on exit. Two `load_file()` calls on the same
# unchanged file therefore transcode once, and a session that never touches a
# non-UTF-8 file never writes anything.
`__DTAtools_transcode_cache__` <- new.env(parent = emptyenv())

#' @title Decide Whether to Stream a File
#' @description
#' Turns the user-facing `stream` argument into the single yes/no the readers
#' need. `"auto"` is the only mode that looks at the file at all; the other two
#' are the user overriding the guess in either direction.
#'
#' `TRUE` and `FALSE` are accepted as aliases for `"always"` and `"never"`,
#' because a logical is the first thing most callers will try.
#'
#' @param stream One of `"auto"`, `"always"`, `"never"`, or a single logical.
#'   Defaults to `getOption("DTAtools.stream")`, itself defaulting to `"auto"`.
#' @param file Path to the file about to be read. Only consulted for `"auto"`.
#' @return A single `TRUE` (keep it lazy) or `FALSE` (read it into memory).
#' @details
#' The `"auto"` threshold is `getOption("DTAtools.stream_threshold")`, in bytes.
#'
#' For a gzip-compressed file the on-disk size is multiplied by a fixed
#' expansion estimate (4x) before the comparison, so a compressed table large
#' enough to blow up an R session streams by default. The estimate is coarse
#' on purpose -- gzip's own ISIZE trailer is the size modulo 2^32 and lies for
#' members past 4 GB -- and either `stream` override still wins.
#' @keywords internal
dta_resolve_stream_mode <- function(
  stream = getOption("DTAtools.stream", "auto"),
  file = NULL
) {
  # A logical is what most people reach for first, so it is accepted rather than
  # rejected on a technicality. NA is not: it is not a decision.
  if (is.logical(stream)) {
    if (length(stream) != 1 || is.na(stream)) {
      cli_abort(
        "{.arg stream} must be a single non-missing value, not {.val {stream}}."
      )
    }
    return(stream)
  }

  if (!is.character(stream) || length(stream) != 1 || is.na(stream)) {
    cli_abort(
      "{.arg stream} must be one of {.val {`__DTAtools_stream_modes__`}}, or a single logical."
    )
  }

  if (!stream %in% `__DTAtools_stream_modes__`) {
    cli_abort(
      "{.arg stream} must be one of {.val {`__DTAtools_stream_modes__`}}, not {.val {stream}}."
    )
  }

  if (identical(stream, "always")) {
    return(TRUE)
  }
  if (identical(stream, "never")) {
    return(FALSE)
  }

  # "auto" from here. A file that cannot be sized cannot be judged too big, so
  # the safe answer is the historical one: read it into memory.
  if (is.null(file) || length(file) != 1 || is.na(file) || !file.exists(file)) {
    return(FALSE)
  }

  threshold <- getOption(
    "DTAtools.stream_threshold",
    `__DTAtools_stream_threshold_default__`
  )
  # "1e9" compared as text and NA answered NA, so neither decided anything.
  if (!is.numeric(threshold) || length(threshold) != 1L || is.na(threshold) || threshold < 0) {
    cli_abort(
      "Option {.code DTAtools.stream_threshold} must be a single number of bytes, not {.val {threshold}}.",
      class = "dta_stream_threshold_invalid"
    )
  }

  size <- file.size(file)
  if (is.na(size)) {
    return(FALSE)
  }

  # Compare an ESTIMATE of the materialised size, not the bytes on disk: a
  # compressed file is several times smaller on disk than in memory, so the
  # raw comparison under-triggered for exactly the large inputs "auto" exists
  # to protect.
  if (tolower(tools::file_ext(file)) %in% dta_compression_extensions()) {
    size <- size * `__DTAtools_gz_expansion_ratio__`
  }

  size > threshold
}
# All file types this package's `DTAFileFactory()` knows how to construct a
# handler for. This list is deliberately just the union -- it does not by
# itself keep `type: any` out of a tabular dataset or `type: csv` out of a
# file dataset; that per-dataset-type enforcement lives in the dataset
# validators, e.g. `DTADataSetTabular`'s, which requires every handler to
# inherit from `DTAtools::DTAFileTabular` rather than checking against a type
# string here.
`__DTAtools_supported_file_types__` <- c("any", "csv", "tsv", "sas7bdat", "xpt")

#' @title Validate an Object Against Its Specification
#' @description
#' Validates a DTA object and records the verdict on it. This is the package's
#' central verb: it reads each target, evaluates every column specification and
#' every rule the specification declares, and returns the object with its
#' validation state filled in.
#'
#' Methods exist for \code{\link{DTA}} (validates every dataset it holds, and
#' the agreement's own metadata), \code{\link{DTADataSetTabular}} (validates
#' the tables against their column specs and rules),
#' \code{\link{DTADataSetFile}} (checks that the delivered files exist, are
#' readable and are not empty) and \code{\link{DTADataSet}} (the base method,
#' which only aborts: a subclass is required). Each method accepts its own set of named
#' arguments through \code{...}; they are documented per method below.
#'
#' The verdict is not the return value. Read it with
#' \code{\link{validation_status}()}, \code{\link{results}()},
#' \code{\link{messages}()} or \code{\link{inspect}()}, or write it out with
#' \code{\link{write_validation_report}()}.
#'
#' @section A table whose bytes are not valid in its encoding:
#' A table loaded lazily (\code{stream = "always"}, or \code{"auto"} on a file
#' large enough to stream) is read for the first time by the scan, so bytes
#' that are not valid in its file's declared encoding can be met there, further
#' down than the first block \code{load_file()} read. \code{check()} then
#' stops with a condition of class \code{dta_encoding_invalid}, the class
#' \code{\link{load_file}()} raises for the same bytes met earlier and
#' documents, together with what the scan leaves unread. It returns no object,
#' so no table of that call is given a verdict.
#' @param x An object to check: a \code{\link{DTA}}, or any
#'   \code{\link{DTADataSet}} subclass.
#' @param ... Arguments of the individual methods; see the "Arguments for"
#'   sections below.
#' @return The validated object, invisibly, with its validation state updated
#'   and a \code{"last_validation_summary"} attribute attached. The exact shape
#'   is documented per method below.
#' @seealso \code{\link{validation_status}()}, \code{\link{results}()},
#'   \code{\link{messages}()}, \code{\link{inspect}()},
#'   \code{\link{validation_errors}()} and
#'   \code{\link{write_validation_report}()} for reading a result;
#'   \code{\link{clear_validation}()} for discarding one.
#' @name check
#' @export
# The generic is defined in this file, rather than in an individual class file,
# because this file is collated first (see `Collate:`) and several class files need it
# to exist already when they register their methods.
#
# `inherits = FALSE` is load-bearing, not tidiness.
#
# Without it, exists() searches the whole SEARCH PATH, not just this package.
# Attach any package exporting a plain function called `check` -- devtools does
# -- and this guard finds THAT, decides the generic already exists, and creates
# nothing. Every later `method(check, <class>) <- ...` then tries to register a
# method on devtools::check and fails with:
#
#   `generic` is a function, but not an S3 generic function:
#   function (pkg = ".", document = NULL, build_args = NULL, ...)
#
# which is how `devtools::load_all()` came to fail while
# `pkgload::load_all()` in a clean session succeeded: the two differ only in
# whether devtools is on the search path.
#
# Scoped to this namespace, the guard asks the question it actually means --
# "has this package already defined check?" -- which is answered correctly
# whatever else happens to be attached.
if (!exists("check", mode = "function", inherits = FALSE)) {
  check <- S7::new_generic("check", "x")
}

#' Create a DTAColumnSpecStructure Object
#'
#' Constructs a DTAColumnSpecStructure object for a specified backend (\code{SAS}
#' or \code{R}), based on the provided type, format, and length. The function
#' validates that the
#' prefixes of type and format are supported and match, then dispatches to the appropriate
#' backend-specific constructor.
#'
#' @param type Character. The type specification, prefixed with its backend
#'   (\code{"SAS "} or \code{"R "}).
#' @param format Character. The format specification, prefixed with its backend
#'   like \code{type}.
#' @param length Integer or NULL. The length specification for the column (optional).
#'
#' @return An object of class \code{DTAColumnSpecStructureSAS} for the
#'   \code{SAS} backend, or \code{DTAColumnSpecStructureR} for the \code{R}
#'   backend.
#'
#' @details
#' The function checks that the prefixes of \code{type} and \code{format} are among the supported
#' backends and that they match. If both are provided and do not match, an error is thrown.
#' The backend is determined by the prefix of \code{type} or \code{format}.
#'
#' @examples
#' DTAColumnSpecStructureFactory(type = "SAS Char", format = "SAS $10.", length = 10)
#'
#' # The R backend: an R Date with no format gets the default one.
#' DTAColumnSpecStructureFactory(type = "R Date")
#'
#' @seealso \code{\link{DTAColumnSpecStructureSAS}},
#'   \code{\link{DTAColumnSpecStructureR}}
#' @export
DTAColumnSpecStructureFactory <- function(
  type = NULL,
  format = NULL,
  length = NULL
) {
  type_info <- `__extract_prefix_and_rest__`(type)
  format_info <- `__extract_prefix_and_rest__`(format)

  if (
    !is.null(type_info$prefix) &&
      !type_info$prefix %in% `__DTAtools_supported_backends__`
  ) {
    cli_abort(
      "'type' prefix '{type_info$prefix}'must be one of the supported backends: {str_flatten_comma(`__DTAtools_supported_backends__`)}"
    )
  }

  if (
    !is.null(format_info$prefix) &&
      !format_info$prefix %in% `__DTAtools_supported_backends__`
  ) {
    cli_abort(
      "'format' prefix '{format_info$prefix}' must be one of the supported backends: {str_flatten_comma(`__DTAtools_supported_backends__`)}"
    )
  }

  # If both type and format are provided, check backend support and that prefixes match
  if (
    !is.null(type_info$prefix) &&
      !is.null(format_info$prefix) &&
      type_info$prefix != format_info$prefix
  ) {
    cli_abort(
      "The 'type' and 'format' prefixes must be the same. Got '{type_info$prefix}' and '{format_info$prefix}'."
    )
  }

  backend <- if (!is.null(type_info$prefix)) {
    type_info$prefix
  } else {
    format_info$prefix
  }

  if (is.null(backend)) {
    cli_abort(
      c(
        "Cannot tell which backend the column structure belongs to.",
        "i" = "Give 'type' or 'format' a backend prefix, e.g. {.val SAS Char}; 'length' alone is not enough."
      ),
      class = "dta_spec_no_backend"
    )
  }

  # `type: SAS` names a backend and declares nothing: no type, and no format to
  # infer one from. A SAS structure cannot say how it validates without a type,
  # so such a column used to build, lint clean and then lose every one of its
  # value checks at check time. It is refused where it is written instead. (A
  # structure built directly with a length and no type is a different, designed
  # state -- see as_r_type() -- and is not reached from here.)
  if (identical(backend, "SAS") &&
    !.structure_value_is_set(type_info[["rest"]]) &&
    !.structure_value_is_set(format_info[["rest"]])) {
    cli_abort(
      c(
        "The SAS backend is named, but no type or format follows it.",
        i = "Write the type after the backend, e.g. {.val SAS Char}, or give a format such as {.val SAS $10.}."
      ),
      class = "dta_spec_bare_backend"
    )
  }

  switch(backend,
    SAS = DTAtools::DTAColumnSpecStructureSAS(
      type = type_info[["rest"]],
      format = format_info[["rest"]],
      length = length
    ),
    R = DTAtools::DTAColumnSpecStructureR(
      type = type_info[["rest"]],
      format = format_info[["rest"]],
      length = length
    ),
    cli::cli_abort("Backend '{backend}' not implemented.")
  )
}


#' @title Create a DTADataSet Object
#'
#' @description
#' Constructs a DTADataSetTabular, DTADataSetFile or DTADataSetMatrix object,
#' according to `type`.
#'
#' @param type Character. Dataset type, \code{"tabular"}, \code{"file"} or
#'   \code{"matrix"}.
#' @param columns A list with column specifications (optional). Not allowed for
#'   a \code{"matrix"}, whose row-label columns are given as \code{row_labels},
#'   and not allowed, unless empty, for a \code{"file"} dataset, which reads no
#'   rows: either is an error (classes \code{dta_matrix_columns_key} and
#'   \code{dta_file_columns_key}). A column accepts exactly the keys of
#'   \code{\link{DTAColumnSpec}}; any other key is an error of class
#'   \code{dta_column_unknown_field}, and a key is never completed from its first
#'   letters.
#' @param rules A list of rules specifications (optional). Not allowed, unless
#'   empty, for a \code{"file"} dataset (class \code{dta_file_rules_key}).
#' @param files Specification of the dataset's file handlers (optional). Either
#'   a single named list -- one handler, the shape a YAML \code{files:} mapping
#'   parses to -- or an unnamed list of such lists, one per handler, the shape a
#'   YAML \code{files:} sequence parses to. \code{NULL} or an empty list yields a
#'   dataset with no file handlers.
#' @param matrix A list with the settings of a matrix dataset (the YAML
#'   \code{matrix:} block), or a \code{DTAMatrixSpec}. Only for
#'   \code{type = "matrix"}.
#' @param row_labels A list with the column specifications of the row-label
#'   columns of a matrix dataset, matched to the file's leading columns by
#'   position. Besides the keys of a column specification an entry may carry
#'   \code{header}: the text the header line holds above the column (left out:
#'   the \code{id}; \code{""}: an empty field; \code{FALSE}: no field at all,
#'   first row label only). Only for \code{type = "matrix"}.
#' @param ... Further arguments passed on to the \code{DTADataSetTabular()},
#'   \code{DTADataSetFile()} or \code{DTADataSetMatrix()} constructor,
#'   according to \code{type}. Every argument name is read exactly as written:
#'   an abbreviation (\code{desc}, \code{ty}) or an unknown name is an error of
#'   class \code{dta_dataset_unknown_key}, which names it without its value.
#' @importFrom cli cli_abort
#' @return An object derived from class \code{DTADataSet} like \code{DTADataSetTabular},
#' depending on \code{type}.
#'
#' @examples
#' DTADataSetFactory(
#'   type = "file",
#'   id = "mydataset",
#'   files = list(type = "csv", filename = "clinical_data.csv")
#' )
#'
#' # Several file handlers: an unnamed list of handler specifications.
#' DTADataSetFactory(
#'   type = "file",
#'   id = "mydataset",
#'   files = list(
#'     list(type = "csv", filename = "clinical_data.csv"),
#'     list(type = "tsv", filename = "gf_data_small_smirna.tsv")
#'   )
#' )
#'
#' # A matrix dataset: row-label columns, then the settings of the matrix.
#' DTADataSetFactory(
#'   type = "matrix",
#'   id = "counts",
#'   files = list(type = "tsv", filename = "counts.tsv"),
#'   row_labels = list(list(id = "GENE", header = "", type = "SAS Char", nullable = FALSE)),
#'   matrix = list(
#'     columns = list(pattern = "^S[0-9]+$"),
#'     cells = list(type = "SAS Int", range = list(min = 0))
#'   )
#' )
#'
#' @seealso \code{\link{DTADataSet}}, \code{\link{DTADataSetTabular}},
#'   \code{\link{DTADataSetMatrix}}
#' @export
DTADataSetFactory <- function(
  type,
  columns = NULL,
  rules = NULL,
  files = NULL,
  matrix = NULL,
  row_labels = NULL,
  ...
) {
  # The names as written, before anything reads an argument: R completes `ty`
  # to `type` and `desc` to `description` without a word. `paths` and `tables`
  # are for R callers only; a specification cannot set them.
  unknown <- setdiff(dta_written_names(sys.call(), parent.frame()), c("", dta_dataset_keys(), "paths", "tables"))
  if (length(unknown) > 0L) dta_abort_unknown_dataset_keys(unknown, type = if (!missing(type)) type)
  if (!is.character(type) || length(type) != 1L || !type %in% `__DTAtools_supported_dataset_types__`) {
    cli_abort(
      "'type' prefix '{type}'must be one of the supported: {str_flatten_comma(`__DTAtools_supported_dataset_types__`)}"
    )
  }

  if (!identical(type, "matrix")) {
    if (!is.null(row_labels)) {
      cli_abort(
        c(
          "{.field row_labels} belongs to a {.val matrix} dataset, not to type {.val {type}}.",
          "i" = "Write {.field columns} for this type."
        ),
        class = "dta_row_labels_key"
      )
    }
    if (!is.null(matrix)) {
      cli_abort(
        "{.field matrix} belongs to a {.val matrix} dataset, not to type {.val {type}}.",
        class = "dta_matrix_key"
      )
    }
  } else if (!is.null(columns)) {
    cli_abort(
      c(
        "A {.val matrix} dataset has no {.field columns}.",
        "i" = "List the row-label columns under {.field row_labels}; the data columns are described by {.field matrix.columns} and {.field matrix.cells}."
      ),
      class = "dta_matrix_columns_key"
    )
  }

  if (identical(type, "file")) {
    # A file dataset reads no rows, so nothing it holds could be judged by
    # columns or rules. Dropping them without a word would let a specification
    # that declares constraints pass with none of them evaluated. An EMPTY list
    # declares nothing and drops nothing: a template that keeps its parent's
    # `rules: []` for a dataset it turns into a file one is not an error.
    if (length(columns) > 0L) {
      cli_abort(
        c(
          "A {.val file} dataset has no {.field columns}.",
          "i" = "It only checks that its files arrive; it reads no rows. Use {.code type: tabular} to describe what a file holds."
        ),
        class = "dta_file_columns_key"
      )
    }
    if (length(rules) > 0L) {
      cli_abort(
        c(
          "A {.val file} dataset has no {.field rules}.",
          "i" = "It only checks that its files arrive; it reads no rows. Use {.code type: tabular} to describe what a file holds."
        ),
        class = "dta_file_rules_key"
      )
    }
  }

  file_handlers <- dta_file_handlers_from_list(files)

  switch(type,
    "tabular" = {
      return(DTADataSetTabular(
        specs = specs_from_list(columns = columns, rules = rules),
        files = file_handlers,
        ...
      ))
    },
    "file" = {
      return(DTADataSetFile(
        files = file_handlers,
        ...
      ))
    },
    "matrix" = {
      return(DTADataSetMatrix(
        specs = dta_row_label_specs(row_labels, rules = rules),
        matrix = matrix,
        files = file_handlers,
        ...
      ))
    },
    cli_abort("Dataset type '{type}' not implemented.")
  )
}

#' @title The Key That Holds a Dataset's Column Specifications
#' @description
#' A `matrix` dataset writes its row-label columns under `row_labels:`; every
#' other dataset writes `columns:`. This is the one place that says so, for code
#' that reads or writes a dataset body.
#' @param body A dataset body as a list (a parsed YAML mapping), fully resolved.
#'   A body with no `type` (a child template's inline dataset, merged over its
#'   parent's by key) is decided by the keys present.
#' @return `"row_labels"` or `"columns"`.
#' @keywords internal
dta_dataset_spec_key <- function(body) {
  type <- body[["type"]]
  if (is.null(type)) {
    # A child template's inline dataset may omit `type` (merged over the
    # parent's by key, template_inherit.R:483): decide from the keys present.
    return(if (!is.null(body[["row_labels"]]) && is.null(body[["columns"]])) "row_labels" else "columns")
  }
  if (identical(type, "matrix")) "row_labels" else "columns"
}


#' @title Build the file handlers of a dataset from a list
#' @description
#' Turns the \code{files} element of a dataset specification into the list of
#' \code{DTAFile} objects a \code{DTADataSet} expects.
#'
#' A dataset may declare more than one file handler, so \code{files} is accepted
#' in both shapes YAML can produce: a mapping (one handler, a *named* list) or a
#' sequence of mappings (several handlers, an *unnamed* list). Names are what
#' separates the two -- \code{yaml::read_yaml()} names the elements of a mapping
#' and leaves those of a sequence unnamed -- so a handler whose own value is a
#' sequence (\code{info:}) is still read as the single mapping it is.
#'
#' @param files \code{NULL}, a named list (one handler), or an unnamed list of
#'   named lists (one per handler). A handler accepts \code{type} and the
#'   arguments of its type's constructor, read exactly as written: any other
#'   key, an abbreviated one included, or a value without a key is an error of
#'   class \code{dta_file_unknown_key}, a key written twice one of class
#'   \code{dta_duplicate_key}, and a missing or unsupported \code{type} one of
#'   class \code{dta_file_type_invalid}.
#' @importFrom cli cli_abort
#' @return A list of \code{DTAFile} objects, empty when \code{files} is
#'   \code{NULL} or empty.
#' @examples
#' dta_file_handlers_from_list(list(type = "csv", filename = "clinical_data.csv"))
#' dta_file_handlers_from_list(list(
#'   list(type = "csv", filename = "a.csv"),
#'   list(type = "tsv", filename = "b.tsv")
#' ))
#' dta_file_handlers_from_list(NULL)
#' @export
dta_file_handlers_from_list <- function(files) {
  if (is.null(files) || length(files) == 0) {
    return(list())
  }

  if (!is.list(files)) {
    cli_abort(
      "'files' must be a list describing one file handler, or a list of such lists."
    )
  }

  # A mapping (one handler) is FULLY named; a sequence (several) is fully
  # unnamed. Anything in between is neither -- a half-named list would otherwise
  # be forwarded whole to DTAFileFactory as if it were one handler, and fail
  # somewhere further in with a message about the wrong thing.
  nms <- names(files)
  fully_named <- !is.null(nms) && all(nzchar(nms))
  fully_unnamed <- is.null(nms) || !any(nzchar(nms))

  if (fully_named) {
    return(list(dta_file_handler_from_entry(files)))
  }

  if (!fully_unnamed) {
    cli_abort(
      "'files' must be either one named file handler or a list of file handlers, not a mix of named and unnamed entries."
    )
  }

  lapply(seq_along(files), function(i) {
    entry <- files[[i]]
    if (!is.list(entry) || is.null(names(entry))) {
      cli_abort(
        "File handler {i} must be a named list with at least a 'type' and a 'filename'."
      )
    }
    dta_file_handler_from_entry(entry)
  })
}


# One file entry as a handler. The keys are judged here, before do.call(): it
# completes `t` to `type`, reads a value without a name by position, and fails
# on a key written twice with a message about its own arguments.
#' @keywords internal
dta_file_handler_from_entry <- function(entry) {
  dta_check_file_keys(names(entry), entry[["type"]])
  do.call(DTAFileFactory, entry)
}


# The constructors DTAFileFactory() dispatches to, by `type`.
#' @keywords internal
dta_file_constructors <- function() {
  list(csv = DTAFileCSV, tsv = DTAFileTSV, any = DTAFileAny, sas7bdat = DTAFileSAS7BDAT, xpt = DTAFileXPT)
}


# The keys a file entry of `type` is written with: `type` and what its
# constructor takes. Without a supported type, the keys of every type.
#' @keywords internal
dta_file_entry_keys <- function(type = NULL) {
  ctors <- dta_file_constructors()
  if (is.character(type) && length(type) == 1L && type %in% names(ctors)) ctors <- ctors[type]
  unique(c("type", unlist(lapply(ctors, function(f) names(formals(f))), use.names = FALSE)))
}


# Refuses a key a file entry of `type` writes twice or does not have. Only the
# NAME of a key is ever printed, never its value.
#' @keywords internal
dta_check_file_keys <- function(given, type = NULL) {
  dta_abort_duplicate_keys(given, "A file entry")
  # A key this package read until 0.30: say what to do with it.
  if ("newlines_in_values" %in% given) {
    cli::cli_abort(
      c(
        "{.val newlines_in_values} is no longer needed: a quoted value may always hold a line break.",
        "i" = "Delete this line."
      ),
      class = "dta_file_unknown_key", keys = "newlines_in_values"
    )
  }
  accepted <- dta_file_entry_keys(type)
  unknown <- setdiff(given, accepted)
  if (length(unknown) == 0L) {
    return(invisible(NULL))
  }
  shown <- ifelse(nzchar(unknown), unknown, "(no name)")
  noun <- if (length(shown) == 1L) "key" else "keys"
  cli::cli_abort(
    c(
      "Unknown {noun} {.val {shown}} in a file entry.",
      i = "Such an entry accepts exactly {.val {accepted}}; a name is not completed from its first letters."
    ),
    class = "dta_file_unknown_key", keys = unknown
  )
}


# The keys a mapping writes more than once. R reads the first of them and drops
# the rest, or refuses a call with a message about its own arguments.
#' @keywords internal
dta_duplicated_keys <- function(given) {
  unique(given[duplicated(given) & nzchar(given)])
}


#' @keywords internal
dta_abort_duplicate_keys <- function(given, what) {
  twice <- dta_duplicated_keys(given)
  if (length(twice) > 0L) {
    cli::cli_abort("{what} writes {.val {twice}} more than once.", class = "dta_duplicate_key", keys = twice)
  }
}


#' @title Create a DTAFile Object
#'
#' @description
#' Constructs the DTAFile handler of one file type.
#'
#' `type` names a file type: one of the readable formats a tabular dataset needs
#' (`csv`, `tsv`, `sas7bdat`, `xpt`) or `any`, the reader-less
#' handler a \code{\link{DTADataSetFile}} uses for a deliverable that is never
#' parsed. Which of those a given dataset will accept is enforced by the dataset
#' itself -- \code{\link{DTADataSetTabular}} requires every handler to be
#' readable -- so this factory builds what it is asked for and the dataset has
#' the final say.
#'
#' @param type Character. File type, \code{"csv"}, \code{"tsv"},
#'   \code{"sas7bdat"}, \code{"xpt"} or \code{"any"}. A missing or unsupported
#'   one is an error of class \code{dta_file_type_invalid}.
#' @param ... Additional arguments passed to the specific backend constructor.
#'   For `type = "any"` this includes the optional `extensions` restriction; see
#'   \code{\link{DTAFileAny}}. Every argument name, \code{type} included, is
#'   read exactly as written: an abbreviation (\code{typ}, \code{file}), a name
#'   the file type does not take or one written twice is an error of class
#'   \code{dta_file_unknown_key} or \code{dta_duplicate_key}.
#'
#' @return An object derived from class \code{DTAFile}, depending on the file type.
#'
#' @examples
#' DTAFileFactory(type = "csv", filename = "clinical_data.csv")
#'
#' # A SAS dataset, read through the haven package.
#' DTAFileFactory(type = "sas7bdat", filename = "ae.sas7bdat")
#'
#' # A SAS transport file, said to arrive inside a zip archive.
#' DTAFileFactory(type = "xpt", filename = "ae.xpt", container = "sdtm.zip")
#'
#' # A deliverable that is never parsed, restricted to two endings.
#' DTAFileFactory(
#'   type = "any",
#'   filename = ".*",
#'   pattern = TRUE,
#'   extensions = c("pdf", "zip")
#' )
#'
#' @seealso \code{\link{DTAFile}}, \code{\link{DTAFileAny}},
#'   \code{\link{DTAFileSAS7BDAT}}, \code{\link{DTAFileXPT}}
#' @export
DTAFileFactory <- function(
  type,
  ...
) {
  # The names as written, before `type` is read: R completes `typ` to `type`,
  # and a constructor completes `file` to `filename`. "" is a positional call.
  given <- dta_written_names(sys.call(), parent.frame())
  dta_check_file_keys(given[nzchar(given)], if (!missing(type)) type)

  if (missing(type) || !is.character(type) || length(type) != 1L || is.na(type) || !nzchar(type)) {
    cli_abort("'type' must be a non-empty string.", class = "dta_file_type_invalid")
  }

  if (!type %in% `__DTAtools_supported_file_types__`) {
    cli_abort(
      c(
        "'type' '{type}' must be one of the supported file types: {str_flatten_comma(`__DTAtools_supported_file_types__`)}",
        if (identical(type, "zip")) {
          c("i" = "To say a file arrives inside a .zip, add {.code container: <name>.zip} to its entry.")
        }
      ),
      class = "dta_file_type_invalid"
    )
  }

  switch(type,
    csv = DTAFileCSV(
      ...
    ),
    tsv = DTAFileTSV(
      ...
    ),
    any = DTAFileAny(
      ...
    ),
    sas7bdat = DTAFileSAS7BDAT(
      ...
    ),
    xpt = DTAFileXPT(
      ...
    ),
    cli_abort("Filetype '{type}' not implemented.")
  )
}

# ---- bounded regex matching ---------------------------------------------------

# A pattern a specification supplies (a file entry with `pattern: true`, a
# container glob turned into a regex) is run by ICU, whose backtracking engine
# has NO time or stack limit unless one is asked for: `^(a+)+$` against a short
# name that ends in `!` keeps the R process busy for as long as the name is
# long. This is the one place those patterns are matched, with both limits on.
# A pattern that hits a limit matches nothing and says so in a warning of class
# `dta_regex_limit`; any other failure (an invalid pattern) still errors as it
# did before. The limits are ICU's own units (about a millisecond per step):
# an ordinary file-name pattern takes a few hundred steps.
dta_regex_time_limit <- 1000L
dta_regex_stack_limit <- 1e6
# Each name that trips a limit costs the full time limit, so a vector of hostile
# names is cut off after this many trips; the names not yet tried stay FALSE.
dta_regex_max_trips <- 5L

dta_str_detect <- function(string, pattern, expand_date_tokens = TRUE) {
  if (length(pattern) != 1L) {
    # stringr recycles a single string over several patterns; keep that.
    n <- if (length(string) == 0L || length(pattern) == 0L) 0L else max(length(string), length(pattern))
    string <- rep_len(string, n)
    pattern <- rep_len(pattern, n)
    return(vapply(
      seq_len(n),
      function(i) dta_str_detect(string[i], pattern[i], expand_date_tokens = expand_date_tokens),
      logical(1)
    ))
  }
  if (isTRUE(expand_date_tokens)) {
    pattern <- dta_expand_date_pattern_tokens(pattern)
  }
  rx <- stringr::regex(pattern, time_limit = dta_regex_time_limit, stack_limit = dta_regex_stack_limit)
  # ICU names its limit errors by code, which is not translated.
  is_limit <- function(e) grepl("U_REGEX_(TIME_OUT|STACK_OVERFLOW)", conditionMessage(e))
  tryCatch(
    stringr::str_detect(string, rx),
    error = function(e) {
      if (!is_limit(e)) {
        stop(e)
      }
      trips <- 0L
      out <- rep(FALSE, length(string))
      if (length(string) > 1L) {
        # One string that trips the limit must not hide the others.
        for (i in seq_along(string)) {
          hit <- tryCatch(stringr::str_detect(string[i], rx), error = function(e2) {
            if (!is_limit(e2)) stop(e2)
            NULL
          })
          if (is.null(hit)) {
            trips <- trips + 1L
            if (trips >= dta_regex_max_trips) break
          } else {
            out[i] <- hit
          }
        }
      }
      cli::cli_warn(
        "The pattern {.val {pattern}} took too long to match and was treated as not matching.",
        class = "dta_regex_limit"
      )
      out
    }
  )
}

# ---- the `pattern` of a column or of a rule -----------------------------------

# Matched by PCRE, with a match and a heap limit of the package's own in front of
# the pattern. PCRE answers FALSE and warns for a value it gave up on, and for
# text that is not valid UTF-8, so a value that warns is NA: not checked, never a
# miss. The warning's text is translated, so any warning counts, and a chunk that
# warned is run again in halves to find the values.
dta_pcre_limits <- "(*LIMIT_MATCH=1000000)(*LIMIT_HEAP=100000)"
dta_regex_chunk <- 256L

dta_pcre_grepl <- function(pattern, x) {
  grepl(pattern, x, perl = TRUE)
}

# The values of one column that reached the limit so far. After
# `dta_regex_max_trips` of them the rest of the column is not looked at, in this
# batch or in a later one: each of them costs the whole limit.
dta_pattern_state <- function() {
  list2env(list(tripped = character(0)), parent = emptyenv())
}

# One logical per element of `text`, NA where it was not checked. `text` holds no
# NA and `pattern` has its date masks expanded already.
dta_spec_pattern_match <- function(text, pattern, state = dta_pattern_state()) {
  # A missing pattern decides nothing; pasted onto the limits it would read "NA".
  if (is.na(pattern) || length(state$tripped) >= dta_regex_max_trips) {
    return(rep(NA, length(text)))
  }
  u <- unique(text)
  hit <- rep(NA, length(u))
  stopped <- NA_integer_

  # R matches in UTF-8 as soon as one value is not ASCII, and bytewise as soon as
  # one is marked as bytes. A chunk holds only some of the values, so it is told
  # the first and never mixes in the second. A pattern with a character beyond
  # Latin-1 compiles in UTF-8 only, whatever the values are.
  bytes <- Encoding(u) == "bytes"
  utf8 <- any(grepl("[^\\x01-\\x7f]", u[!bytes], perl = TRUE, useBytes = TRUE)) ||
    (!dta_pattern_compiles(pattern) && dta_pattern_compiles(paste0("(*UTF)", pattern)))
  rx_text <- paste0(dta_pcre_limits, if (utf8) "(*UTF)", pattern)
  rx_bytes <- paste0(dta_pcre_limits, pattern)

  # NULL when the values warned and there is more than one place to look.
  run <- function(i) {
    warned <- list()
    rx <- if (bytes[i[1L]]) rx_bytes else rx_text
    res <- tryCatch(
      withCallingHandlers(dta_pcre_grepl(rx, u[i]), warning = function(w) {
        warned[[length(warned) + 1L]] <<- w
        invokeRestart("muffleWarning")
      }),
      error = function(e) e
    )
    if (inherits(res, "error")) {
      # An invalid pattern: what grepl() said about it is for the caller.
      for (w in warned) warning(w)
      stop(res)
    }
    list(hit = res, warned = length(warned) > 0L)
  }

  walk <- function(i) {
    if (length(i) == 0L || !is.na(stopped)) {
      return(invisible())
    }
    res <- run(i)
    if (!res$warned) {
      hit[i] <<- res$hit
    } else if (length(i) > 1L) {
      # A value given up on comes back FALSE, so a TRUE is settled.
      hit[i[res$hit]] <<- TRUE
      i <- i[!res$hit]
      # Text that is not valid UTF-8 always warns, so it stays NA unasked:
      # halving down to each such value would cost a call per value.
      i <- i[validUTF8(enc2utf8(u[i])) | Encoding(u[i]) == "bytes"]
      half <- seq_len(length(i) %/% 2L)
      walk(i[half])
      walk(i[setdiff(seq_along(i), half)])
    } else if (validUTF8(enc2utf8(u[i]))) {
      # Invalid text costs nothing and is not counted against the column.
      state$tripped <- c(state$tripped, u[i])
      if (length(state$tripped) >= dta_regex_max_trips) stopped <<- i
    }
  }

  todo <- which(!u %in% state$tripped)
  turn <- cumsum(c(TRUE, diff(bytes[todo]) != 0L))[seq_along(todo)]
  for (span in split(todo, turn)) {
    for (chunk in split(span, (seq_along(span) - 1L) %/% dta_regex_chunk)) {
      walk(chunk)
    }
  }

  idx <- match(text, u)
  out <- hit[idx]
  if (!is.na(stopped)) {
    out[seq_along(out) > match(stopped, idx)] <- NA
  }
  out
}

# Whether PCRE compiles `pattern`, asked where a pattern is written so an invalid
# one is not first met by the check() that reaches it.
dta_pattern_compiles <- function(pattern) {
  tryCatch(
    {
      suppressWarnings(grepl(pattern, "", perl = TRUE))
      TRUE
    },
    error = function(e) FALSE
  )
}

# A limit a pattern sets for itself comes after ours and wins, so it is refused.
dta_pattern_sets_limit <- function(pattern) {
  grepl("(*LIMIT_", toupper(pattern), fixed = TRUE)
}

# ---- where the package's own temporary copies go -------------------------------

# The directory for the large copies the package writes while it works on a
# file: the UTF-8 copy of a non-UTF-8 delimited file and the spill of row errors
# past the in-memory cap. `tempdir()` unless `DTAtools.temp_dir` names an
# existing directory. A host that serves several sessions from one process
# (the Shiny app) points it, for the duration of one call, at a directory it
# can delete when the session starts over or the retention window ends; a copy
# in `tempdir()` lives as long as the R process.
dta_temp_dir <- function() {
  d <- getOption("DTAtools.temp_dir")
  if (is.character(d) && length(d) == 1L && !is.na(d) && nzchar(d) && dir.exists(d)) d else tempdir()
}

# ---- 64-bit integers ----------------------------------------------------------

# A `bit64::integer64` keeps its bits in a double, and bit64 converts the other
# side of a mixed operation to a 64-bit integer first: `1.5 > as.integer64(1)`
# is FALSE, `Inf` becomes NA, and `c(0, as.integer64(1))` is 0 and 4.9e-324. So
# no comparison of a number is left to it (dta_compare(), dta_in()), and no
# specification or rule holds one (dta_without_int64()).

# A 64-bit integer of at most 2^53 in magnitude is the double it equals. A larger
# one equals no double and stays as it is; a list of values holding one becomes
# one 64-bit vector, so that neither as.numeric() nor unlist() can read its bits.
# A named list maps columns or operators to values and is only walked through.
dta_without_int64 <- function(x) {
  # A list of components to is.list(), which the walk below must not enter.
  if (inherits(x, "POSIXlt")) {
    return(as.POSIXct(x))
  }
  if (is.list(x) && !is.object(x)) {
    x[] <- lapply(x, dta_without_int64)
    big <- vapply(x, inherits, logical(1), "integer64")
    if (!any(big) || !is.null(names(x)) || !all(lengths(x) == 1L)) {
      return(x)
    }
    whole <- function(v) {
      inherits(v, "integer64") || (is.atomic(v) && is.na(v) && !is.nan(v)) ||
        (is.numeric(v) && is.finite(v) && v == trunc(v) && abs(v) < 2^63)
    }
    if (all(vapply(x, whole, logical(1)))) {
      return(do.call(c, unname(lapply(x, bit64::as.integer64))))
    }
    # A fraction or text among them leaves only text to hold them all;
    # dta_exact_number() reads a whole number past 2^53 back from it.
    return(lapply(x, function(v) if (is.numeric(v)) dta_numeric_text(v) else v))
  }
  if (!inherits(x, "integer64")) {
    return(x)
  }
  limit <- bit64::as.integer64(2^53)
  if (all(x >= -limit & x <= limit, na.rm = TRUE)) as.double(x) else x
}

# The members of a list, however deeply nested and without names, as a column's
# permitted values and a rule read a nested sequence. A NULL stays a member.
dta_flat_members <- function(x) {
  if (is.null(x)) {
    return(list(NULL))
  }
  # A list to is.list(), but its components are no members.
  if (inherits(x, "POSIXlt")) {
    x <- as.POSIXct(x)
  }
  x <- unname(x)
  if (is.list(x)) as.list(unlist(lapply(x, dta_flat_members), recursive = FALSE)) else as.list(x)
}

# `x op y` for numbers, exact when one side is a 64-bit integer and the other is
# not. Anything else (text, dates, two 64-bit integers) goes to `op` as it is.
dta_compare <- function(x, op, y) {
  op <- match.fun(op)
  x64 <- inherits(x, "integer64")
  y64 <- inherits(y, "integer64")
  if (x64 == y64 || !is.numeric(if (x64) y else x)) {
    return(op(x, y))
  }
  n <- if (length(x) && length(y)) max(length(x), length(y)) else 0L
  x <- x[rep_len(seq_along(x), n)]
  y <- y[rep_len(seq_along(y), n)]
  op(if (x64) dta_int64_order(x, y) else -dta_int64_order(y, x), 0L)
}

# -1, 0 or 1 as the 64-bit integers `i` are below, equal to or above the numbers
# `d` of the same length; NA where either is missing.
dta_int64_order <- function(i, d) {
  d <- as.double(d)
  whole <- floor(d)
  order <- ifelse(d > 0, -1L, 1L) # a number outside the 64-bit range, Inf too
  inside <- which(abs(whole) < 2^63)
  cut <- bit64::as.integer64(whole[inside])
  at <- i[inside]
  order[inside] <- ifelse(at > cut, 1L, ifelse(at < cut | d[inside] > whole[inside], -1L, 0L))
  order[is.na(i) | is.na(d)] <- NA_integer_
  order
}

# `x %in% table`, exact when one side holds 64-bit integers and the other
# numbers. match() compares a 64-bit integer by its text, under which 100000 is
# not in c(1e+05).
dta_in <- function(x, table) {
  if (!dta_holds_int64(x) && !dta_holds_int64(table)) {
    return(x %in% table)
  }
  dta_int64_key(x) %in% dta_int64_key(table)
}

# Whether a value, or a member of a list, is a 64-bit integer.
dta_holds_int64 <- function(x) {
  inherits(x, "integer64") || (is.list(x) && any(vapply(x, dta_holds_int64, logical(1))))
}

# Whether a value, or a member of a list, is TRUE or FALSE.
dta_holds_logical <- function(x) {
  any(vapply(as.list(x), function(m) isTRUE(m) || isFALSE(m), logical(1)))
}

# The text two equal numbers share, one of them a 64-bit integer. A list member
# by member: unlist() would read a 64-bit integer's bits.
dta_int64_key <- function(v) {
  if (is.list(v)) {
    return(unlist(lapply(v, dta_int64_key), use.names = FALSE))
  }
  if (inherits(v, "integer64") || is.character(v) || is.factor(v)) {
    return(as.character(v))
  }
  v <- as.double(v)
  whole <- which(v == trunc(v) & abs(v) < 2^63)
  key <- sprintf("%.17g", v) # no 64-bit integer is written as the others are
  key[whole] <- as.character(bit64::as.integer64(v[whole]))
  key[is.na(v)] <- NA_character_
  key
}

# One number written as text, exactly: a whole number past 2^53 that a double
# does not hold becomes a 64-bit integer. Text that is no number stays text, and
# anything that is not text is returned as it is.
dta_exact_number <- function(v) dta_exact_numbers(list(v))[[1L]]

# dta_exact_number() of each member of a list, the texts read in one pass: the
# exact reader costs too much to be asked once for every member.
dta_exact_numbers <- function(values) {
  out <- lapply(as.list(values), function(v) if (is.factor(v)) as.character(v) else v)
  at <- which(vapply(out, function(v) is.character(v) && length(v) == 1L, logical(1)))
  number <- dta_cell_number(as.character(unlist(out[at], use.names = FALSE)))
  at <- at[!is.na(number)]
  number <- number[!is.na(number)]
  text <- as.character(unlist(out[at], use.names = FALSE))
  out[at] <- as.list(number)
  whole <- sub("^[+]", "", sub("[.]0*$", "", trimws(text)))
  int64 <- which(dta_inexact_whole(text) & abs(number) < 2^63 & grepl("^-?[0-9]+$", whole))
  out[at[int64]] <- lapply(whole[int64], bit64::as.integer64)
  out
}

# TRUE for a number of 2^53 or more, written as text, that a double does not
# hold as written: whole digits that differ from the double's, or another
# spelling (a fraction, an exponent) with more than the 15 digits a double
# keeps, so that 1.0e+30 stays a number. Hexadecimal is never taken. From 2^63
# on there is no 64-bit integer to compare as, and the package itself writes a
# double with up to 17 digits (2^70 as 1180591620717411300000): only more than
# that is another number.
dta_inexact_whole <- function(v) {
  number <- dta_nearest_double(v)
  out <- logical(length(v))
  # Vectorised: a rule can list thousands of them.
  big <- which(is.finite(number) & abs(number) >= 2^53)
  if (length(big) == 0L) {
    return(out)
  }
  size <- abs(number[big])
  held <- sprintf("%.0f", size)
  text <- sub("^[+-]?0*(?=[0-9])", "", trimws(as.character(v[big])), perl = TRUE)
  digits <- sub("0+$", "", sub("^0+", "", sub(".", "", sub("[eE].*", "", text), fixed = TRUE)))
  out[big] <- ifelse(
    size < 2^63 & grepl("^[0-9]+([.]0*)?$", text),
    sub("[.].*", "", text) != held,
    # only zeros may be dropped: 9007199254740992.5 is not the held number
    sub("[.]0*$", "", text) != held &
      (grepl("[xX]", text) |
        (nchar(digits) > ifelse(size >= 2^63, 17L, 15L) & digits != sub("0+$", "", held)))
  )
  out
}

# Those among `values`. No value read from a file can be compared with one, so
# a numeric column refuses them.
dta_inexact_numbers <- function(values) {
  text <- lapply(as.list(values), function(m) if (is.character(m) || is.factor(m)) as.character(m))
  text <- as.character(unlist(text, use.names = FALSE))
  text[dta_inexact_whole(text)]
}

# A rule's operand can be a whole number past 2^53 that the cells cannot be
# compared with: a double cell of that size was rounded on reading, and against
# a 64-bit cell, which is exact, an operand spelt with a fraction, an exponent
# or in hexadecimal is not, since it stayed a double. The rule is then not run,
# rather than passed or failed on a guess. Asked of the cells.
dta_refuse_rounded_cells <- function(x, value) {
  refuse <- function(text) cli::cli_abort(text, class = "dta_rule_not_applicable")
  # The cells first: reading a long operand costs far more.
  if (inherits(x, "integer64")) {
    if (!any(abs(x) >= bit64::as.integer64("9007199254740992"), na.rm = TRUE)) {
      return(invisible())
    }
    lost <- dta_inexact_numbers(value)
    int64 <- vapply(dta_exact_numbers(lost), inherits, logical(1), "integer64")
    lost <- lost[!int64 & abs(dta_nearest_double(lost)) < 2^63]
    if (length(lost) > 0L) {
      refuse("The rule writes a whole number past 9007199254740992 with a fraction, an exponent or in hexadecimal, which is read as another number. Write it in plain digits.")
    }
  } else if (is.numeric(x) && any(is.finite(x) & abs(x) >= 2^53) &&
    (dta_holds_int64(value) || length(dta_inexact_numbers(value)) > 0L)) {
    refuse("A value of the column is 9007199254740992 or more and was read rounded, so it cannot be compared with the rule's whole number. Declare the column as text to compare it as written.")
  }
}
