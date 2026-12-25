#' @title DTAFileSAS7BDAT Class Constructor
#'
#' @description
#' Defines the S7 class \code{DTAFileSAS7BDAT}, which extends
#' \code{\link{DTAFile}} to describe a SAS dataset (a \code{.sas7bdat} file) that
#' is read as input data and validated against a specification, the way a CSV
#' file is. It is declared in YAML as \code{type: sas7bdat}.
#'
#' The file is decoded by the \pkg{haven} package (ReadStat). A compressed
#' delivery (\code{ae.sas7bdat.gz}) needs no separate decompression step; see
#' the section \dQuote{Held in memory} for the temporary file this creates.
#'
#' It descends from \code{\link{DTAFile}}, not from \code{\link{DTAFileTabular}}:
#' a SAS dataset carries its own column names and types, so it has no separator,
#' header flag, quote character, missing-value marker, newline setting or
#' encoding to declare. The encoding is the one the file itself records.
#' \code{\link{DTADataSetTabular}} accepts this handler alongside the delimited
#' ones.
#'
#' @section What is read, and how:
#' \itemize{
#'   \item Values are taken as stored. A numeric column stays numeric (a SAS
#'     missing value, including the special \code{.A}-\code{.Z} ones, becomes
#'     \code{NA}) and a character column stays text.
#'   \item An empty character value is missing, because SAS has no other way to
#'     write a missing text value. Trailing blanks are not part of a SAS value
#'     and are dropped; leading blanks, leading zeros, non-ASCII characters and
#'     the literal text \code{"NA"} are kept as they are, so \code{"NA"} is a
#'     value here, unlike in a CSV file.
#'   \item Column names are exactly as stored, including their case. They are not
#'     cleaned, and a file with duplicate names is refused.
#'   \item Labels, display formats and every other SAS attribute are dropped.
#'   \item A column that SAS stores as a date, datetime or time (it carries a
#'     SAS date, datetime or time \emph{format}) is read as text, as the declared
#'     SAS format would show it, e.g. \code{15AUG2025} under \code{DATE9.}, so it
#'     can be checked like any other formatted text. Without a declaration for
#'     the column, or when the declaration names another kind of column or no
#'     format, it is ISO 8601 text (\code{2025-08-15},
#'     \code{2025-08-15T14:30:00}, \code{14:30:00}). When the column is declared
#'     \code{Num}, \code{Int} or \code{Char} it stays the SAS number: days (dates)
#'     or seconds (datetimes, times) counted from 1960-01-01, not 1970-01-01.
#'   \item The same column declared with an \code{R} type is read as text under
#'     the R backend's rules: \code{R Date}, \code{R POSIXct} and \code{R hms}
#'     show the value as the declared (or default) date/time format, e.g.
#'     \code{2025-08-15} under \code{\%Y-\%m-\%d} (a datetime is shown in UTC),
#'     but only when the declaration matches the kind of column SAS stored (a
#'     date for \code{R Date}, a datetime for \code{R POSIXct}, a time for
#'     \code{R hms}); any other combination is ISO 8601 text, which then fails
#'     the format. \code{R character}, \code{R numeric}, \code{R integer} and
#'     \code{R logical} keep the SAS number, as \code{Char}, \code{Num} and
#'     \code{Int} do.
#'   \item What a column holds is decided by the name of its stored format,
#'     whatever its width and letter case, not by the part of the value the
#'     format shows: \code{MONYY7.} and \code{YEAR4.} are date formats, and
#'     \code{DTDATE9.} and \code{DATEAMPM22.} datetime formats. The section
#'     \dQuote{Recognised SAS formats} lists the names.
#'   \item A SAS date stored without a date format, or under any other format (a
#'     user-defined one, say), is just a number to the reader, and stays one;
#'     declaring it \code{SAS Date} then fails with a type error.
#'   \item A value is checked as stored, not as displayed: a number under a
#'     \code{w.d} display format is not rounded first.
#' }
#' A type that does not match the declaration is a column-specification error
#' (the file delivered a number where the specification wants text, a fraction
#' where it wants \code{SAS Int}, or a date where it wants a datetime), where the
#' same mismatch in a CSV file is an import error. The exception is text in a
#' column declared \code{SAS Num} or \code{SAS Int}: it is parsed as a CSV value
#' is, and a value that does not parse is an import error. A column declared
#' \code{SAS Int} is held as an Arrow double, not an integer, so a whole number
#' passes and a fraction, or a value outside the 32-bit integer range, is a
#' \code{type} column-specification error. Do not declare a \code{length} on a
#' SAS date, datetime or time column: it is checked against the text above, not
#' against the 8 bytes SAS stores.
#'
#' @section Recognised SAS formats:
#' An \code{x} stands for the separator letter of the format name: none or one
#' of \code{B}, \code{C}, \code{D}, \code{N}, \code{P} and \code{S}.
#' \describe{
#'   \item{Date}{\code{DATE}, \code{DAY}, \code{DDMMYYx}, \code{DOWNAME},
#'     \code{HDATE}, \code{HEBDATE}, \code{JNENGO}, \code{JNENGOW},
#'     \code{JULDAY}, \code{JULIAN}, \code{MINGUO}, \code{MMDDYYx},
#'     \code{MMYYx}, \code{MONNAME}, \code{MONTH}, \code{MONYY},
#'     \code{NENGO}, \code{PDJULG}, \code{PDJULI}, \code{QTR}, \code{QTRR},
#'     \code{WEEKDATE}, \code{WEEKDATX}, \code{WEEKDAY}, \code{WEEKU},
#'     \code{WEEKV}, \code{WEEKW}, \code{WORDDATE}, \code{WORDDATX},
#'     \code{YEAR}, \code{YYMMx}, \code{YYMMDDx}, \code{YYMON},
#'     \code{YYQx}, \code{YYQZ}, \code{YYQRx}, \code{YYWEEKU},
#'     \code{YYWEEKV}, \code{YYWEEKW}, \code{B8601DA}, \code{E8601DA},
#'     \code{IS8601DA}, every name that starts with \code{NLDATE}, and the
#'     language formats \code{EURDFDD}, \code{EURDFDE}, \code{EURDFDN},
#'     \code{EURDFDWN}, \code{EURDFMN}, \code{EURDFMY}, \code{EURDFWDX} and
#'     \code{EURDFWKX}.}
#'   \item{Datetime}{\code{DATETIME}, \code{DATEAMPM}, \code{MDYAMPM},
#'     \code{DTDATE}, \code{DTMONYY}, \code{DTWEEKV}, \code{DTWKDATX},
#'     \code{DTYEAR}, \code{DTYYQC}, \code{JNENGOT}, \code{JNENGOTW},
#'     \code{DN}, \code{DT}, \code{DX}, \code{DZ} and \code{LX} after \code{B8601}, \code{E8601} or \code{IS8601}, every
#'     name that starts with \code{NLDATM}, and the language format
#'     \code{EURDFDT}.}
#'   \item{Time}{\code{TIME}, \code{TIMEAMPM}, \code{TOD}, \code{HHMM},
#'     \code{HOUR}, \code{MMSS}, \code{TM}, \code{TX}, \code{TZ} and
#'     \code{LZ} after \code{B8601}, \code{E8601} or \code{IS8601},
#'     \code{NLTIME}, \code{NLTIMEL}, \code{NLTIMEM}, \code{NLTIMES} and
#'     \code{NLTIMAP}.}
#' }
#' In a language format any three letters may stand for \code{EUR}, as the
#' language prefixes of SAS do (\code{DEU}, \code{FRA}, \code{ITA}).
#' SAS writes both times and datetimes with \code{TOD}, \code{TIMEAMPM},
#' \code{NLTIME} and \code{NLTIMAP}: such a column is read as times when all its
#' values are shorter than one day, and as datetimes otherwise, so a duration of a
#' day or more needs another format, such as \code{TIME}.
#'
#' @section Held in memory:
#' A SAS dataset is always read into memory; there is no lazy reader.
#' \code{\link{load_file}()} with \code{stream = "auto"} reads it whatever its
#' size, and when the size alone would have streamed it, says so with a message
#' of class \code{dta_sas7bdat_in_memory};
#' \code{stream = "always"} and \code{\link{open_file}()} are refused. Expect a
#' peak of about three times the size of the data, and more for a file SAS wrote
#' compressed, which can be far larger in memory than on disk. A file near the
#' app's upload limit can exhaust a worker. A \code{.sas7bdat.gz} needs no
#' separate decompression step, but it is unpacked to a temporary file in
#' \code{tempdir()} of the full uncompressed size, which is removed once it is
#' read. Catalog files (\code{.sas7bcat}) are not read; ship them as a
#' \code{type: file} deliverable.
#'
#' @param filename Character vector of file names or regular expression patterns
#'   to match files.
#' @param pattern Logical; if \code{TRUE}, \code{filename} is treated as a regex
#'   pattern. Default is \code{FALSE}.
#' @param pattern_description Character or \code{NULL}; human-readable
#'   description of the \code{filename} pattern.
#' @param number_of_files Numeric or \code{NULL}; the exact number of files
#'   expected. Must be a single value -- a length-2 vector is an error, not a
#'   range. Default is \code{1}. To express a range, set
#'   \code{min_number_of_files}/\code{max_number_of_files} instead; supplying
#'   \code{number_of_files} alongside either of them is an error.
#' @param min_number_of_files Numeric or \code{NULL}; minimum number of files
#'   expected.
#' @param max_number_of_files Numeric or \code{NULL}; maximum number of files
#'   expected.
#' @param info Character, list or \code{NULL}; free-text description of the
#'   file.
#' @param container Character or \code{NULL}; where this file must arrive: a
#'   container id defined in the document's \code{containers} (\code{"sdtm"}),
#'   the name of a \code{.zip} archive or \code{.xpt} SAS transport file
#'   (\code{"sdtm_*.zip"}; \code{*} matches any text and \code{?} one
#'   character, the name is matched as a whole, independently of
#'   \code{pattern}), or \code{"none"} (no container needed, even when the
#'   document has a default container). \code{NULL} (the default) means the
#'   document's default container if it has one, otherwise the file may
#'   arrive loose or inside any container. An id resolves only inside a
#'   \code{\link{DTA}}.
#'
#' @name DTAFileSAS7BDAT-class
#' @return An object of class \code{DTAFileSAS7BDAT}.
#'
#' @seealso \code{\link{DTAFile}}, \code{\link{DTADataSetTabular}},
#'   \code{\link{DTAFileFactory}}
#' @include DTAFile-class.R
#' @examples
#' handler <- DTAFileSAS7BDAT(filename = "ae.sas7bdat")
#' matches_filename(handler, "ae.sas7bdat")
#'
#' # A compressed delivery matches the name it carries underneath.
#' matches_filename(handler, "ae.sas7bdat.gz")
#'
#' # Reading a SAS dataset (the example file ships with haven).
#' sas_file <- system.file("examples", "iris.sas7bdat", package = "haven")
#' iris_handler <- DTAFileSAS7BDAT(filename = "iris.sas7bdat")
#' dim(read_file(iris_handler, sas_file))
#' @export
DTAFileSAS7BDAT <- S7::new_class(
  "DTAFileSAS7BDAT",
  parent = DTAFile,
  constructor = function(
    filename,
    pattern = FALSE,
    pattern_description = NULL,
    number_of_files = NULL,
    min_number_of_files = NULL,
    max_number_of_files = NULL,
    info = NULL,
    container = NULL
  ) {
    new_object(
      DTAFile(
        filename = filename,
        number_of_files = number_of_files,
        min_number_of_files = min_number_of_files,
        max_number_of_files = max_number_of_files,
        info = info,
        pattern = pattern,
        pattern_description = pattern_description,
        container = container
      )
    )
  }
)


#' @title Read File for DTAFileSAS7BDAT Objects
##' @name read_file_execution
#' @description
#' Reads a SAS dataset with \pkg{haven} and returns it as an Arrow Table, after
#' normalising it as described in \code{\link{DTAFileSAS7BDAT}}.
#' @return An Arrow Table with the dataset's contents.
#' @usage read_file_execution(x, ...)
method(read_file_execution, DTAFileSAS7BDAT) <- function(x, ...) {
  args <- dta_reader_args(...)
  dta_refuse_column_names(args)
  dta_read_sas7bdat(args$file, specs = args$specs)
}


#' @title Read a SAS Dataset into an Arrow Table
#' @description
#' Reads `path` with [haven::read_sas()] and hands the result to
#' [dta_sas7bdat_normalise()]. A gzip-compressed file is unpacked to a temporary
#' file in `tempdir()` first, which is removed once read.
#'
#' ReadStat prints its own failure text to standard output, which is captured
#' here so a refused file produces one condition and no stray console output.
#' @param path Path to a `.sas7bdat` or `.sas7bdat.gz` file.
#' @param specs A `DTAColumnSpecCollection`, or `NULL`.
#' @return An Arrow Table.
#' @section Errors:
#' A file that cannot be decoded -- empty, truncated, encrypted, not a SAS
#' dataset at all, or with a duplicate column name -- aborts with class `dta_sas7bdat_read_error` and the offending
#' `path` on the condition; haven's own message is shown as the reason, never
#' matched.
#' @keywords internal
dta_read_sas7bdat <- function(path, specs = NULL) {
  input <- path
  on.exit(if (!identical(input, path)) unlink(input))
  df <- tryCatch(
    {
      input <- dta_sas_haven_file(path, ".sas7bdat")
      utils::capture.output(
        df <- haven::read_sas(input, .name_repair = "check_unique")
      )
      df
    },
    error = function(e) {
      # No `parent`: it would print haven's text a second time, with the full
      # server path. The bullet carries that text, path reduced to the base name.
      shown <- basename(path)
      reason <- dta_zip_reason(e, input, shown) # every spelling of the path haven saw
      cli::cli_abort(
        c(
          "Cannot read {.file {shown}} as a SAS dataset.",
          "x" = "{reason}",
          "i" = "A duplicate column name, or an empty, truncated or encrypted file, or one that is not a {.file .sas7bdat}, is the usual cause."
        ),
        class = "dta_sas7bdat_read_error",
        path = path
      )
    }
  )

  # The file names its encoding and haven converts from it, but a header that
  # names the wrong one hands over bytes that are not UTF-8, and those would
  # be reported later as wrong values (or crash a check) far from the cause.
  dta_sas_refuse_invalid_utf8(
    df, path, "Cannot read {.file {shown}} as a SAS dataset.",
    "The file's header names a character encoding its text does not use; ask for the dataset to be written again with its encoding set correctly (UTF-8 is safest).",
    class = "dta_sas7bdat_read_error"
  )

  df <- dta_sas7bdat_normalise(df, specs)
  arrow::as_arrow_table(as.data.frame(df))
}

# The file haven is given. haven 2.6.0 reads no compressed file, and believes
# the observation count of a version 8 transport file outright: a count below the
# rows stored cuts rows off, one above them turns the padding into rows. So a
# gzip delivery is inflated, and with `forget_count` the V8 count is set to 0,
# which means unknown (the reader counts the rows itself, see
# dta_xpt_expected_rows()), into a temporary file every haven version reads
# alike. Returns `path` itself when neither applies; otherwise the caller
# unlinks the result.
dta_sas_haven_file <- function(path, ext, forget_count = FALSE) {
  compressed <- tolower(tools::file_ext(path)) %in% dta_compression_extensions()
  if (!compressed && !forget_count) {
    return(path)
  }
  out <- tempfile("dta-sas-", fileext = ext)
  done <- FALSE
  con <- gzfile(path, "rb") # reads a plain file as it is
  oc <- file(out, "wb")
  on.exit({
    close(con)
    close(oc)
    if (!done) unlink(out)
  })
  damaged <- function() cli::cli_abort("The compressed file is truncated or damaged.")
  marker <- charToRaw("HEADER RECORD*******OBSV8   HEADER RECORD!!!!!!!")
  n <- 0
  repeat {
    # A chunk is a whole number of 80-byte records, so none straddles two.
    b <- dta_read_stream(con, `__DTAtools_container_chunk__`)
    if (is.null(b)) damaged()
    if (!length(b)) break
    if (forget_count) {
      at <- grepRaw(marker, b, fixed = TRUE, all = TRUE)
      at <- at[(at - 1) %% 80 == 0]
      if (length(at)) {
        # Bytes 49-63 of the record. Not blanks: haven 2.6.0 refuses those.
        b[at[1] + 48:62] <- charToRaw(sprintf("%15d", 0L))
        forget_count <- FALSE
      }
    }
    writeBin(b, oc)
    n <- n + length(b)
  }
  if (compressed && dta_gzip_file(path) && !dta_gzip_trailer_ok(path, n)) damaged()
  # A full disk only warns, and a short copy of text rows would be read with the
  # missing ones restored as blank.
  flush(oc)
  if (!isTRUE(file.size(out) == n)) {
    cli::cli_abort("The temporary copy could not be written in full; check the free space in {.code tempdir()}.")
  }
  done <- TRUE
  out
}


# Refuses a freshly read SAS data frame whose variable names or text values are
# not valid UTF-8, naming the first column and row but never printing the bad
# bytes. `heading` is a cli template interpolating `shown` (the base name).
dta_sas_refuse_invalid_utf8 <- function(df, path, heading, hint, class) {
  shown <- basename(path)
  bad_names <- which(!validUTF8(names(df)))
  if (length(bad_names)) {
    at <- bad_names[[1]]
    cli::cli_abort(
      c(heading, "x" = "Variable number {at} has a name that is not valid UTF-8 text.", "i" = "{hint}"),
      class = class, path = path
    )
  }
  for (col in names(df)) {
    x <- df[[col]]
    if (!is.character(x)) next
    row <- which(!validUTF8(x) & !is.na(x))
    if (length(row)) {
      row <- row[[1]]
      cli::cli_abort(
        c(heading, "x" = "Column {.field {col}} holds text that is not valid UTF-8, first in row {row}.", "i" = "{hint}"),
        class = class, path = path
      )
    }
  }
  invisible(df)
}


# SAS counts from 1960-01-01, R from 1970-01-01: the two epochs are 3653 days
# apart (3650, plus the leap days of 1960, 1964 and 1968).
`__DTAtools_sas_epoch_days__` <- 3653

# The names of the SAS date, datetime and time formats, by what the value under
# them holds (the categories Date, Date and Time, Time and ISO 8601 of "SAS 9.4
# Formats and Informats: Reference", and the "Dictionary of Formats for NLS" of
# "SAS 9.4 National Language Support (NLS): Reference Guide"). Whole names: a user-defined
# format may start with one of them (DTYPE., DATEFLAG.).
`__DTAtools_sas_temporal_formats__` <- c(
  DateTime = paste0(
    "^(DATETIME|DATEAMPM|MDYAMPM|DT(DATE|MONYY|WEEKV|WKDATX|YEAR|YYQC)|JNENGOTW?",
    "|(B|E|IS)8601(DN|DT|DX|DZ|LX)|NLDATM[A-Z0-9]*|[A-Z]{3}DFDT)$"
  ),
  Date = paste0(
    "^(DATE|DAY|DOWNAME|JULDAY|JULIAN|HDATE|HEBDATE|JNENGOW?|MINGUO|MONNAME|MONTH|MONYY|NENGO|PDJUL[GI]|QTRR?",
    "|(DDMMYY|MMDDYY|MMYY|YYMM|YYMMDD|YYQ|YYQR)[BCDNPS]?|WEEK(DATE|DATX|DAY|U|V|W)",
    "|WORDDAT[EX]|YEAR|YYMON|YYQZ|YYWEEK[UVW]|(B|E|IS)8601DA|NLDATE[A-Z0-9]*",
    "|[A-Z]{3}DF(DD|DE|DN|DWN|MN|MY|WDX|WKX))$"
  ),
  Time = "^(TIME|TIMEAMPM|TOD|HHMM|HOUR|MMSS|(B|E|IS)8601(TM|TX|TZ|LZ)|NLTIM(AP|E[LMS]?))$"
)
# Those of the time formats that SAS documents for datetime values as well.
`__DTAtools_sas_time_or_datetime__` <- c("TOD", "TIMEAMPM", "NLTIME", "NLTIMAP")

# The SAS format stored for a column, from the attributes haven gives it, or NULL.
# Before 2.6.0 it is the attribute `format.sas`; since then it is the property
# `format` of the S7 object in the attribute `haven_meta` (haven::meta()).
dta_sas_stored_format <- function(attrs) {
  meta <- attrs[["haven_meta"]]
  if (is.null(meta)) attrs[["format.sas"]] else S7::prop(meta, "format")
}

# What a numeric column holds, "Date", "DateTime" or "Time", or NULL for a plain
# number. The stored format decides, not the class haven gives: versions before
# 2.6.0 take DATEAMPM for a date format and miss most others, and 2.6.0 takes
# any name starting with DT or YY for one. The class counts only for a column
# that carries no format. `n` is the column as SAS numbers.
dta_sas_temporal_kind <- function(format, class_kind, n) {
  if (!is.character(format) || length(format) != 1 || is.na(format) || !nzchar(format)) {
    return(class_kind)
  }
  name <- sub("[0-9]*([.][0-9]*)?$", "", toupper(trimws(format)))
  kind <- names(which(vapply(`__DTAtools_sas_temporal_formats__`, grepl, logical(1), x = name)))
  if (!length(kind)) {
    return(NULL)
  }
  # These show a time or the time part of a datetime. A time of day is under
  # 86400 seconds; a datetime is that small on 1960-01-01 only.
  if (name %in% `__DTAtools_sas_time_or_datetime__` && any(abs(n) >= 86400, na.rm = TRUE)) "DateTime" else kind
}

#' @title Normalise a Freshly Read SAS Dataset
#' @description
#' Pure (no I/O) clean-up of the data frame haven returns, so the rest of the
#' package sees the same shapes it sees from a CSV file:
#'
#' * every attribute except `class`, `tzone`, `units` and `levels` is dropped
#'   (labels, SAS formats, display widths);
#' * an empty character value becomes `NA`;
#' * a column whose stored format (kept by haven as an attribute) is a SAS date,
#'   datetime or time format (listed in [DTAFileSAS7BDAT]) -- or, when it carries none, that
#'   haven delivers as `Date`, `POSIXct` or `hms` -- is taken back to its SAS
#'   number and then, by what `specs` declares for the column, rendered as the declared format's display text, kept as the SAS number, or rendered
#'   as ISO 8601 text -- see [DTAFileSAS7BDAT]. A column declared with an `R`
#'   type is decided first, by its family ([dta_type_family()]): `R Date`,
#'   `R POSIXct` and `R hms` render the typed values with
#'   [dta_r_render_temporal()] under the stored format when the declaration
#'   matches the column's kind (Date, DateTime, Time) and otherwise as ISO text;
#'   any other `R` type keeps the SAS number. The SAS branches are unchanged.
#' @param df A data frame (haven returns a tibble).
#' @param specs A `DTAColumnSpecCollection`, or `NULL`.
#' @return A data frame with the same columns.
#' @keywords internal
dta_sas7bdat_normalise <- function(df, specs = NULL) {
  keep <- c("class", "tzone", "units", "levels")
  temporal_types <- c("Date", "DateTime", "Time")

  for (column in names(df)) {
    x <- df[[column]]

    attrs <- attributes(x)
    stored_format <- dta_sas_stored_format(attrs)
    attributes(x) <- attrs[intersect(names(attrs), keep)]

    class_kind <- if (inherits(x, "POSIXct")) {
      "DateTime"
    } else if (inherits(x, "Date")) {
      "Date"
    } else if (inherits(x, "difftime")) {
      "Time"
    }
    kind <- NULL

    if (is.numeric(x) || !is.null(class_kind)) {
      n <- switch(class_kind %||% "none",
        Date = as.numeric(x) + `__DTAtools_sas_epoch_days__`,
        DateTime = as.numeric(x) + `__DTAtools_sas_epoch_days__` * 86400,
        Time = as.numeric(
          as.difftime(as.numeric(unclass(x)), units = attr(x, "units")),
          units = "secs"
        ),
        none = as.numeric(x)
      )
      kind <- dta_sas_temporal_kind(stored_format, class_kind, n)
      if (!identical(kind, class_kind)) {
        # haven's class is not what the column holds: the value it stands for.
        x <- switch(kind %||% "none",
          Date = structure(n - `__DTAtools_sas_epoch_days__`, class = "Date"),
          DateTime = .POSIXct(n - `__DTAtools_sas_epoch_days__` * 86400, tz = "UTC"),
          n # a time is rebuilt from `n` below; a number is `n`
        )
      }
    }

    if (!is.null(kind)) {
      structure <- dta_spec_column_structure(specs, column)
      type <- tryCatch(structure@type, error = function(e) NULL)
      format <- tryCatch(structure@format, error = function(e) NULL)
      has_type <- is.character(type) && length(type) == 1 && !is.na(type) && nzchar(type)
      has_format <- is.character(format) && length(format) == 1 && !is.na(format) && nzchar(format)

      # A declaration of the R backend is decided first, by family: the SAS
      # branches below would take `R Date` for a SAS Date and hand a declared
      # `R POSIXct` or `R hms` the raw SAS number.
      r_family <- if (identical(tryCatch(structure@backend, error = function(e) NULL), "R")) {
        dta_type_family(structure)
      } else {
        NA_character_
      }

      x <- if (identical(r_family, "temporal")) {
        # The declared type must be the kind of column SAS stored; any other
        # pairing is shown as ISO text, which the format then rejects.
        r_kind <- c(Date = "Date", POSIXct = "DateTime", hms = "Time")[[type]]
        # A time is rebuilt from the seconds already worked out above, so a
        # value haven holds in minutes or hours is not read in the wrong unit.
        text <- if (identical(r_kind, kind)) {
          tryCatch(
            dta_r_render_temporal(
              if (kind == "Time") as.difftime(n, units = "secs") else x,
              if (has_format) format else dta_r_default_format(type)
            ),
            error = function(e) NULL
          )
        }
        if (is.null(text)) dta_sas_render_temporal(n, kind, NULL) else text
      } else if (!is.na(r_family)) {
        n
      } else if (has_type && identical(type, kind) && has_format) {
        dta_sas_render_temporal(n, kind, format)
      } else if (has_type && !type %in% temporal_types) {
        n
      } else {
        dta_sas_render_temporal(n, kind, NULL)
      }
    } else if (is.character(x)) {
      x[!is.na(x) & x == ""] <- NA_character_
    }

    df[[column]] <- x
  }

  df
}
