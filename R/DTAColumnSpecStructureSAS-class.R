#' @keywords internal

`__dta_sas_type_aliases__` <- c(
  CHAR = "Char",
  NUM = "Num",
  INT = "Int",
  DATE = "Date",
  TIME = "Time",
  DATETIME = "DateTime"
)

`__dta_normalize_sas_type__` <- function(type) {
  if (is.null(type)) {
    return(NULL)
  }

  type_trimmed <- trimws(type)
  type_key <- toupper(type_trimmed)

  if (type_key %in% names(`__dta_sas_type_aliases__`)) {
    return(unname(`__dta_sas_type_aliases__`[[type_key]]))
  }

  type_trimmed
}

`__dta_sas_infer_type_from_format__` <- function(format) {
  if (is.null(format)) {
    return(NULL)
  }

  format_trimmed <- trimws(format)
  format_upper <- toupper(format_trimmed)

  if (grepl("^\\$[0-9]+\\.$", format_trimmed)) {
    return("Char")
  }
  if (grepl("^DATETIME[0-9]+\\.$", format_upper)) {
    return("DateTime")
  }
  if (grepl("^DATE[0-9]+\\.$", format_upper)) {
    return("Date")
  }
  if (grepl("^TIME[0-9]+\\.(?:[0-9]+)?$", format_upper)) {
    return("Time")
  }
  if (grepl("^[0-9]+\\.[0-9]+$", format_trimmed)) {
    return("Num")
  }
  # BESTw. is SAS's general numeric format: it shows decimals and exponents.
  if (grepl("^BEST[0-9]+\\.$", format_upper)) {
    return("Num")
  }
  if (grepl("^[0-9]+\\.$", format_trimmed)) {
    return("Int")
  }

  NULL
}

`__dta_sas_normalize_format__` <- function(format) {
  if (is.null(format)) {
    return(NULL)
  }

  format_trimmed <- trimws(format)

  # Accept common shorthand for SAS character format and normalize to canonical form.
  if (grepl("^\\$[0-9]+$", format_trimmed)) {
    return(paste0(format_trimmed, "."))
  }

  format_trimmed
}

`__dta_sas_format_is_valid_for_type__` <- function(type, format) {
  if (is.null(type) || is.null(format)) {
    return(TRUE)
  }

  format_trimmed <- trimws(format)
  format_upper <- toupper(format_trimmed)

  switch(type,
    "Char" = grepl("^\\$[0-9]+\\.$", format_trimmed),
    "Num" = grepl("^(?:[0-9]+\\.|[0-9]+\\.[0-9]+|BEST[0-9]+\\.)$", format_upper),
    "Int" = grepl("^(?:[0-9]+\\.|BEST[0-9]+\\.)$", format_upper),
    "Date" = grepl("^DATE[0-9]+\\.$", format_upper),
    "Time" = grepl("^TIME[0-9]+\\.(?:[0-9]+)?$", format_upper),
    "DateTime" = grepl("^DATETIME[0-9]+\\.$", format_upper),
    FALSE
  )
}

#' @title DTA Column Spec Structure SAS
#' @description
#' Class for column types for SAS structures.
#'
#' This class defines the structure of a column in a DTA dataset.
#'
#' The accepted types are \code{Char}, \code{Num}, \code{Int}, \code{Date},
#' \code{Time} and \code{DateTime}; they are matched case-insensitively and
#' stored in that spelling. The accepted formats are \code{$w.}, \code{w.},
#' \code{w.d}, \code{BESTw.}, \code{DATEw.}, \code{TIMEw.} (optionally
#' \code{TIMEw.d}) and \code{DATETIMEw.}, and a format must be compatible with
#' the type. When \code{type} is omitted it is inferred from the format
#' (\code{$w.} gives \code{Char}, \code{w.d} and \code{BESTw.} give
#' \code{Num}, \code{w.} gives \code{Int}, and the date and time formats give
#' their namesakes). A character format written \code{$w} is normalised to
#' \code{$w.}.
#' @import S7
#' @importFrom stringr str_glue
#' @return An object of class \code{DTAColumnSpecStructureSAS}.
#' @export
#'
#' @param type Character or NULL. The type of the column.
#' @param format Character or NULL. The format of the column.
#' @param length Numeric or NULL. The max character length.
#' @examples
#' DTAColumnSpecStructureSAS(type = "Char", format = "$12.", length = 12)
DTAColumnSpecStructureSAS <- S7::new_class(
  "DTAColumnSpecStructureSAS",
  parent = DTAColumnSpecStructure,
  constructor = function(
    type = NULL,
    format = NULL,
    length = NULL
  ) {
    type <- `__dta_normalize_sas_type__`(type)
    format <- `__dta_sas_normalize_format__`(format)

    inferred_type <- `__dta_sas_infer_type_from_format__`(format)

    if (is.null(type) && !is.null(inferred_type)) {
      type <- inferred_type
    }

    new_object(
      DTAColumnSpecStructure(
        type = type,
        format = format,
        length = length,
        backend = "SAS"
      )
    )
  },
  validator = function(self) {
    # A structure of this class stays a SAS one: with another backend its format
    # would be emitted under the wrong name, silently.
    if (!identical(self@backend, "SAS")) {
      return("'backend' must be \"SAS\" for a DTAColumnSpecStructureSAS; build a structure of the other backend with DTAColumnSpecStructureFactory().")
    }

    supported_types <- unname(`__dta_sas_type_aliases__`)

    if (!is.null(self@type) && (length(self@type) != 1L || !(self@type %in% supported_types))) {
      return(str_glue(
        "'type' must be one of: {paste(supported_types, collapse = ', ')}."
      ))
    }

    if (!is.null(self@format) && is.null(`__dta_sas_infer_type_from_format__`(self@format))) {
      return(str_glue(
        "Unsupported SAS format: '{self@format}'. Supported families are $w., w., w.d, BESTw., DATEw., TIMEw(.d), DATETIMEw."
      ))
    }

    if (!`__dta_sas_format_is_valid_for_type__`(self@type, self@format)) {
      return(str_glue(
        "'format' '{self@format}' is not compatible with type '{self@type}'."
      ))
    }
  }
)


#' @export
#' @name as.list
#' @usage NULL
method(as.list, DTAColumnSpecStructureSAS) <- function(x, ...) {
  out <- list()
  if (.structure_value_is_set(x@type)) {
    out$type <- .structure_backend_value(x@backend, x@type)
  }
  if (.structure_value_is_set(x@format)) {
    out$format <- .structure_backend_value(x@backend, x@format)
  }
  if (!is.null(x@length)) {
    out$length <- x@length
  }
  out
}

#' @name as_json_schema_type
#' @usage as_json_schema_type(x, ...)
#' @export
# `inherits = FALSE` scopes this lookup to this package's namespace; without
# it, an attached package exporting a plain function of the same name would
# make this guard skip creating the generic. See `R/00_helpers.R` for the
# full account.
if (!exists("as_json_schema_type", mode = "function", inherits = FALSE)) {
  as_json_schema_type <- new_generic("as_json_schema_type", "x")
}
method(as_json_schema_type, DTAColumnSpecStructureSAS) <- function(x) {
  switch(x@type,
    "Char" = "string",
    "Num" = "number",
    "Int" = "integer",
    "Date" = "string",
    "Time" = "string",
    "DateTime" = "string",
    "Bool" = "boolean",
    "string"
  ) # fallback
}


#' @title R Storage Type of a Declared Column Type
#' @description
#' The R storage type a declared column type maps to. This is the import-time
#' sibling of [as_json_schema_type()]: that generic says how a column is
#' *validated*, this one says how it is *stored* when the table is read.
#'
#' The two must agree, so every declared type whose JSON Schema type is
#' `"string"` maps to `"character"` here. `Date`, `Time` and `DateTime` are
#' validated as strings by their pattern and format, so they are stored as the
#' text that was read rather than parsed into `Date`/`POSIXct` -- parsing them
#' would re-render the value and validate something other than what the file
#' contained.
#'
#' `Char` maps to `"character"`, which is what stops the import layer from ever
#' touching a character column: a `SUBJECT_ID` of `"007"` must survive import
#' unchanged, and any numeric round trip would silently make it `7`.
#' @param x A `DTAColumnSpecStructure` object.
#' @return A length-1 character naming an R type: one of `"character"`,
#'   `"double"`, `"integer"` or `"logical"`. Defaults to `"character"` when the
#'   spec declares no type, so an unspecified column is never coerced.
#' @examples
#' as_r_type(DTAColumnSpecStructureSAS(type = "Num"))
#' as_r_type(DTAColumnSpecStructureSAS(type = "Char", format = "$12.", length = 12))
#' @param ... Not used by current methods; reserved for future extensions.
#' @name as_r_type
#' @usage as_r_type(x, ...)
#' @export
if (!exists("as_r_type", mode = "function", inherits = FALSE)) {
  as_r_type <- new_generic("as_r_type", "x")
}

#' @export
method(as_r_type, DTAColumnSpecStructureSAS) <- function(x) {
  # An unset type carries no instruction to convert anything, so it falls back
  # to the type that the coercion layer leaves alone.
  if (!.structure_value_is_set(x@type)) {
    return("character")
  }

  switch(x@type,
    "Char" = "character",
    "Num" = "double",
    "Int" = "integer",
    "Date" = "character",
    "Time" = "character",
    "DateTime" = "character",
    "Bool" = "logical",
    "character"
  ) # fallback
}


#' @name print
#' @export
if (!exists("print", mode = "function")) {
  print <- new_generic("print", "x")
}
#' @export
method(print, DTAColumnSpecStructureSAS) <- function(x, ...) {
  cli::cli_div(theme = list(span.emph = list(color = "orange")))
  cli_text("<{.emph DTAColumnSpecStructureSAS}>")
  print_info(x)
  invisible(x)
}

## SAS Formats
# Character formats in SAS always begin with a dollar sign ($) followed by a number indicating the width of the field.
# For example, $10. indicates a character format with a width of 10 characters.

# $w.
# Both. Basic character format of width w. As an informat,
# $w. reads up to w characters from raw text (trimming trailing blanks by
# default), and as an output format it displays character values left-aligned
# in a field of width w.
# This is the default format if a character variable has length w and no other
# format is assigned.

# Numeric Formats:
# w.
# Both. Basic numeric format with total width w and no decimal places. As
# output, it displays an integer with up to w
# digits (no decimal point). As input, w. can read an integer field of width w.
# Example: value 1234 with format 6. prints as 1234 (right-aligned in 6 spaces).

# w.d
# Both. General numeric format with w total width including d decimal places.
# Output: rounds and displays number with d digits after the decimal.
# Input: can read a number with d decimals (assuming an explicit decimal point
# in the raw data or a fixed decimal position).
# Example: 8.2 displays 123.456 as   123.46 (8 width, 2 decimals).

# BESTw.
# Output (default). The BEST format (with width w) is SAS's default for numeric
# output.
# It attempts to choose the most compact representation of the number within w
# columns,
# using scientific notation if necessary. It prints integers without a decimal
# and shows as many significant digits as will fit. E.g., BEST12. might display
# 123456789 as 123456789 but a
# very large number in scientific notation.

# Date Formats:
# DATEw.
# Generic SAS date format. Output: DATE7. or DATE9. prints dates as ddMONyy or
# ddMONyyyy
# (day, 3-letter month, year) depending on width. For example, a SAS date value
# for
# 2025-08-15 displays as 15AUG25 with DATE7. or 15AUG2025 with DATE9..
# Input: the same format will read strings like "15AUG25" into a date value.

# TIMEw.d
# Time-of-day format. Output: prints time values as h:mm:ss (with optional
# fractional seconds if d > 0); the hour is not zero-padded, so the leading
# blank of a field wider than the text is trimmed.
#  For example, a SAS time value of 3661 seconds with TIME8. displays
# "1:01:01". TIME5. would show
# "1:01" (hours:minutes). Input: can read times in hh:mm:ss form.

# DATETIMEw.
# Date-time format combining date and time. By default (e.g., DATETIME18.), it prints as ddMONyy:hh:mm:ss
#  (or with year as yyyy if width allows).
#  For example, a datetime value for 01-Oct-2025 14:30:00 with DATETIME18. -> 01OCT25:14:30:00 (with DATETIME20. -> 01OCT2025:14:30:00).
# These formats are useful for timestamp variables. (Corresponding informats like ANYDTDTM can read a wide range of datetime strings.)
