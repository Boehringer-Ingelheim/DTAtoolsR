#' @title DTA Column Spec Structure
#' @description
#' Class for column types.
#'
#' This class defines the structure of a column in a DTA dataset.
#' @import S7
#' @return An object of class \code{DTAColumnSpecStructure}.
#' @export
#'
#' @param type Character or NULL. The type of the column.
#' @param format Character, numeric or NULL. The format of the column.
#' @param length Numeric or NULL. The max character length.
#' @param backend Character. The backend system defining the type/format (e.g. \code{"SAS"}).
#' @examples
#' DTAColumnSpecStructure(type = "Char", format = "$12.", length = 12, backend = "SAS")
DTAColumnSpecStructure <- S7::new_class(
  "DTAColumnSpecStructure",
  constructor = function(
    type = NULL,
    format = NULL,
    length = NULL,
    backend = NULL
  ) {
    new_object(
      S7_object(),
      type = type,
      format = format,
      length = length,
      backend = backend
    )
  },
  properties = list(
    type = class_character_or_null,
    format = class_character_or_numeric_or_null,
    length = class_numeric_or_null,
    backend = class_character
  ),
  validator = function(self) {
    # One backend the package can check values with. An unknown one used to be
    # accepted and the column then reported as not checked; `NA` ended in base
    # R's "missing value where TRUE/FALSE needed".
    if (length(self@backend) != 1L || !self@backend %in% `__DTAtools_supported_backends__`) {
      return(paste0(
        "'backend' must be one of: ", paste(`__DTAtools_supported_backends__`, collapse = ", "), "."
      ))
    }
    # A character limit is a count. NA, NaN and Inf used to be accepted and then
    # never enforced, and a negative one failed every value.
    size <- self@length
    if (!is.null(size) &&
      (length(size) != 1L || !is.finite(size) || size < 1 || size != trunc(size))) {
      cli_abort(
        "'length' must be a single whole number of at least 1, not {.val {size}}.",
        class = "dta_spec_invalid_length"
      )
    }
    NULL
  }
)
#' Is a structure property set to something worth serializing?
#'
#' `NULL`, `NA` and blank strings all mean "not specified" and must not be
#' written out, because a backend-prefixed blank (e.g. `"SAS "`) re-parses to an
#' empty type/format that no backend validator accepts.
#' @param value A property value.
#' @return `TRUE` when the value carries information.
#' @keywords internal
.structure_value_is_set <- function(value) {
  if (is.null(value) || length(value) == 0) {
    return(FALSE)
  }
  value <- value[!is.na(value)]
  if (length(value) == 0) {
    return(FALSE)
  }
  any(nzchar(trimws(as.character(value))))
}

#' Prefix a structure property with its backend, e.g. `"Char"` -> `"SAS Char"`
#' @param backend Character. The backend name.
#' @param value The property value.
#' @return A character scalar.
#' @keywords internal
.structure_backend_value <- function(backend, value) {
  paste(backend, paste(as.character(value), collapse = " "))
}

#' @export
#' @name as.list
#' @usage NULL
method(as.list, DTAColumnSpecStructure) <- function(x, ...) {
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
method(as_json_schema_type, DTAColumnSpecStructure) <- function(x) {
  cli_abort("as_json_schema_type is not implemented at this level.")
}

#' @name as_json_schema
#' @usage as_json_schema(x, ...)
#' @export
if (!exists("as_json_schema", mode = "function", inherits = FALSE)) {
  as_json_schema <- new_generic("as_json_schema", "x")
}

method(as_json_schema, DTAColumnSpecStructure) <- function(x) {
  schema <- list()

  if (!is.null(x@type)) {
    schema$type <- as_json_schema_type(x)
  }
  if (!is.null(x@format)) {
    schema$format <- x@format
  }
  if (!is.null(x@length)) {
    schema$maxLength <- x@length
  }

  return(schema)
}


#' @name print_info
#' @usage print_info(x, ...)
#' @export
if (!exists("print_info", mode = "function", inherits = FALSE)) {
  print_info <- new_generic("print_info", "x")
}
#' @export
method(print_info, DTAColumnSpecStructure) <- function(x) {
  if (!is.null(x@type)) {
    cli_alert("type       : {x@type}")
  }
  if (!is.null(x@format)) {
    cli_alert("format     : {x@format}")
  }
  if (!is.null(x@length)) {
    cli_alert("length     : {x@length}")
  }
  if (!is.null(x@backend)) {
    cli_alert("backend    : {x@backend}")
  }
  invisible(x)
}


#' @name print
#' @export
if (!exists("print", mode = "function")) {
  print <- new_generic("print", "x")
}
#' @export
method(print, DTAColumnSpecStructure) <- function(x, ...) {
  cli::cli_div(theme = list(span.emph = list(color = "orange")))
  cli_text("<{.emph DTAColumnSpecStructure}>")
  print_info(x)
  invisible(x)
}
