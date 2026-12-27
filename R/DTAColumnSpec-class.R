# `values` (and `examples`) enumerate the permitted/example values of ONE
# column, which has one declared type, so the canonical representation is a
# single atomic vector rather than a list of scalars.
#
# This is what makes the pair write_columns_to_yaml() ->
# import_specs_from_yaml() return the object it was given: YAML has no
# list/vector distinction -- both write as the same sequence -- and
# yaml::read_yaml() simplifies a homogeneous sequence back to an atomic vector.
# Normalising on construction means every entry point (YAML, Word, direct call)
# produces the same representation, so whole-object equality holds.
#
# Flattening is deliberately not as.character(): a numeric code set stays
# numeric, and as_json_schema() re-coerces to the column's declared type anyway.
#
# c() rather than unlist(): unlist() drops the class attribute, so a list of
# Dates collapses to the underlying numbers and a date enum renders as "20454"
# instead of "2026-01-01". c() preserves Date and POSIXct. unlist() remains the
# fallback for a nested list, which c() would leave as a list.
#
# NOTE: this helper must stay ABOVE the DTAColumnSpec roxygen block. Placed
# between that block and the class definition, roxygen attaches the block --
# including @export -- to this internal function instead, and DTAColumnSpec
# silently stops being exported. load_all() ignores NAMESPACE, so the test
# suite cannot catch it; only R CMD check or a real install would.
#' @keywords internal
dta_normalise_spec_values <- function(values) {
  # Nothing declared, however it is written: `values: []` in YAML and
  # `character(0)` in R both mean there is no list of permitted values. An empty
  # vector used to survive and break the schema.
  if (length(values) == 0L) {
    return(NULL)
  }
  values <- dta_without_int64(values)
  if (!is.list(values)) {
    result <- values
  } else {
    # A number in a list that also holds text is written in plain notation: c()
    # would turn 100000 into "1e+05", which no data value is spelt as.
    if (any(vapply(values, is.character, logical(1)))) {
      values <- lapply(values, function(v) if (is.numeric(v)) dta_numeric_text(v) else v)
    }
    flattened <- do.call(c, values)
    result <- if (is.list(flattened)) {
      unlist(values, recursive = TRUE, use.names = FALSE)
    } else {
      unname(flattened)
    }
  }

  # YAML 1.1 reads an unquoted Y, N, yes or no as a logical, so
  # `values: [Y, N]` arrives here as TRUE/FALSE and would then fail the
  # property type with no hint as to why.
  # Tested on the elements as well: a mixed list such as `[Y, N, U]` is
  # list(TRUE, FALSE, "U"), and flattening it above has already turned the
  # logicals into the text "TRUE" and "FALSE".
  if (is.logical(result) || (is.list(values) && any(vapply(values, is.logical, logical(1))))) {
    cli_abort(
      c(
        "Permitted values or examples were read as logical, not as text.",
        "i" = "YAML reads an unquoted {.code Y}, {.code N}, {.code yes} or {.code no} as a logical; quote them: {.code values: [\"Y\", \"N\"]}.",
        "i" = "For an {.code R logical} column the values must be quoted as well: {.code values: [\"TRUE\", \"FALSE\"]}."
      ),
      class = "dta_spec_logical_values"
    )
  }
  result
}

# What every id has in common: a single, non-missing, non-empty string of valid
# text without control characters (U+0000-U+001F, U+007F-U+009F). Text that is
# not valid cannot be compared with a header, which the readers hand over as
# valid UTF-8. A control character could match a header that holds it, but
# nobody reviewing the agreement can see it, and a Word document drops those
# below U+0020, so it would name another column than the one checked. The five control characters that are ASCII whitespace (tab to
# carriage return) are left to the whitespace check of each kind of id.
# Returns NULL when it is one, else the reason (for validators).
dta_id_shape_problem <- function(id) {
  if (!is.character(id) || length(id) != 1L || is.na(id) || !nzchar(id)) {
    return("@id must be a single, non-missing, non-empty string.")
  }
  id <- enc2utf8(id)
  if (!validUTF8(id)) {
    return("@id is not valid text in its encoding.")
  }
  code <- utf8ToInt(id)
  if (any((code < 32L & !code %in% 9:13) | (code >= 127L & code <= 159L))) {
    return("@id cannot contain control characters.")
  }
  NULL
}

# One id per rule or matrix row label: a single, non-missing, non-empty string
# without whitespace. Returns NULL when valid, else the reason (for validators).
dta_id_problem <- function(id) {
  shape <- dta_id_shape_problem(id)
  if (!is.null(shape)) {
    return(shape)
  }
  if (grepl("\\s", id)) {
    return("@id cannot have whitespaces.")
  }
  NULL
}

# The field names a column entry carries in a specification or a template path
# (`columns.<id>.<field>`): the properties of DTAColumnSpec except `id`, the
# vocabulary key `values_from` a template reads, and `header`, a matrix row
# label's own key. Shared by lint (a column `X.<field>` beside a column `X`) and
# by the template path reader, so the two cannot disagree about what a field is.
dta_column_field_names <- function() {
  c(setdiff(names(formals(DTAColumnSpec)), "id"), "values_from", "header")
}

# One id per column. A column id is the exact text of a data header, so spaces
# and punctuation are part of the name ("Subject ID", "Dose mg/kg"). A plain
# space between other characters is the only whitespace allowed beyond what
# dta_id_problem() allows: the readers trim a header's edges
# (dta_clean_column_names()), so an id that starts or ends with a space could
# never match a header, and a tab or line break cannot be written in a header
# or a YAML key. Every id valid under dta_id_problem() is valid here.
# Returns NULL when valid, else the reason (for validators).
dta_column_id_problem <- function(id) {
  shape <- dta_id_shape_problem(id)
  if (!is.null(shape)) {
    return(shape)
  }
  if (grepl("\\s", gsub(" ", "", id, fixed = TRUE))) {
    return("@id cannot contain whitespace other than spaces between characters (no tabs or line breaks).")
  }
  if (startsWith(id, " ") || endsWith(id, " ")) {
    return("@id cannot start or end with a space.")
  }
  NULL
}

#' @title DTA Column Specification Class
#' @description
#' Specification of one column of a DTA dataset: its id, label, type and
#' format, whether it may be missing, and the values or pattern it must
#' satisfy.
#' @import S7
#' @export
#'
#' @param id Character. The id of the column: the exact text of its header in
#'   the data, so spaces and punctuation are allowed (\code{"Subject ID"},
#'   \code{"Dose mg/kg"}). It cannot start or end with a space, and it cannot
#'   contain whitespace other than spaces between characters (no tab or line
#'   break), control characters or bytes that are not valid text.
#' @param label Character or NULL. The label of the column.
#' @param type Character or NULL. The type of the column.
#' @param format Character or NULL. The format of the column.
#' @param length Numeric or NULL. The max character length.
#' @param nullable Logical or NULL. Whether the column may hold missing values;
#'   NULL behaves like \code{FALSE}.
#' @param pattern Character or NULL. The pattern of the column: a
#'   Perl-compatible regular expression, matched with a match limit (a value that
#'   reaches it is reported as not checked). A value passes when the pattern
#'   matches anywhere in it, so write \code{^} and \code{$} to match the whole
#'   value. It may contain a date mask such as
#'   \code{<<yyyy-MM-dd>>}, matching only a date or time written that way whose
#'   components are each in range: the day is not checked against the month and
#'   \code{yyyy} is 2000-2099 (see the \code{pattern} argument of
#'   \code{\link{DTAFile}} for the tokens); a malformed mask is refused here.
#' @param values Character or numeric vector, or NULL. The permitted values of
#'   the column. A list is accepted and flattened to a vector.
#' @param examples Character or numeric vector, or NULL. Example value(s) for
#'   the column. A list is accepted and flattened to a vector.
#' @param description Character or NULL. The description of the column.
#' @param colclass Character or NULL. The semantic category of the column; one
#'   of \code{"patient_info"}, \code{"measurement_patient"},
#'   \code{"measurement"}, \code{"visit_related"}, \code{"date_related"},
#'   \code{"study_info"}, \code{"wide_format"}, \code{"long_format"} or
#'   \code{"wide_and_long_format"}.
#' @return An object of class DTAColumnSpec.
#' @examples
#' col_format <- DTAColumnSpec(
#'   id = "STUDYID", type = "SAS Char", nullable = FALSE, values = "1234-1234"
#' )
DTAColumnSpec <- S7::new_class(
  "DTAColumnSpec",
  constructor = function(
    id,
    label = NULL,
    type = NULL,
    format = NULL,
    length = NULL,
    nullable = NULL,
    pattern = NULL,
    values = NULL,
    examples = NULL,
    description = NULL,
    colclass = NULL
  ) {
    structure <- NULL

    values <- dta_normalise_spec_values(values)
    examples <- dta_normalise_spec_values(examples)

    if (!is.null(type) || !is.null(format) || !is.null(length)) {
      structure <- DTAColumnSpecStructureFactory(
        type = type,
        format = format,
        length = length
      )
    }

    new_object(
      S7_object(),
      id = id,
      label = label,
      structure = structure,
      nullable = nullable,
      description = description,
      values = values,
      examples = examples,
      pattern = pattern,
      colclass = colclass
    )
  },
  properties = list(
    id = class_character,
    label = class_character_or_null,
    structure = class_DTAColumnSpecStructure_or_null,
    nullable = class_logical_or_null,
    description = class_character_or_null,
    values = class_character_or_numeric_or_null_or_list,
    examples = class_character_or_numeric_or_null_or_list,
    pattern = class_character_or_null,
    colclass = class_character_or_null
  ),
  validator = function(self) {
    id_problem <- dta_column_id_problem(self@id)
    if (!is.null(id_problem)) {
      cli_abort(id_problem, class = "dta_spec_invalid_id")
    }

    if (!is.null(self@nullable) && (length(self@nullable) != 1L || is.na(self@nullable))) {
      cli_abort(
        "{self@id}: 'nullable' must be a single TRUE or FALSE.",
        class = "dta_spec_invalid_nullable"
      )
    }

    # The evaluator skips a pattern on a boolean column, so it would be
    # accepted and then never enforced: refuse it instead.
    if (!is.null(self@pattern) &&
      !is.null(self@structure) &&
      identical(self@structure@backend, "R") &&
      identical(self@structure@type, "logical")) {
      cli_abort(
        "{self@id}: 'pattern' is not supported for an R logical column.",
        class = "dta_spec_logical_pattern"
      )
    }

    # One piece of text or nothing. A pattern of `NA` was accepted and then
    # never applied; a vector ended in base R's "condition has length > 1".
    for (field in c("label", "description", "pattern", "colclass")) {
      value <- S7::prop(self, field)
      if (!is.null(value) && (length(value) != 1L || is.na(value))) {
        cli_abort(
          "{self@id}: '{field}' must be one piece of text.",
          class = "dta_spec_invalid_text"
        )
      }
    }

    # `self@id` (and, below, `ex`/`self@pattern`) are INTERPOLATED as
    # variables, never pre-resolved with glue::glue() and handed to cli_abort()
    # as a finished string: cli parses `{...}` in the literal message it is
    # given, so a column id such as "A{B}" made glue::glue() splice the raw
    # text "A{B}" into the message BEFORE cli ever saw it, and cli then tried
    # to evaluate the stray `{B}` as an expression, aborting with "Could not
    # evaluate cli `{}` expression" instead of the intended validation
    # message. Braces inside a value cli itself interpolates are escaped by
    # cli, so the fix is to let cli do the interpolation.

    # if values are provided, there cannot be a pattern or examples
    if (!is.null(self@values)) {
      if (!is.null(self@pattern)) {
        cli_abort("{self@id}: 'pattern' cannot be set if 'values' are provided.")
      }
      if (!is.null(self@examples)) {
        cli_abort("{self@id}: 'examples' cannot be set if 'values' are provided.")
      }
    }

    # if a pattern is provided, there cannot be values and examples must conform with pattern provided
    if (!is.null(self@pattern)) {
      if (!is.null(self@values)) {
        cli_abort("{self@id}: 'values' cannot be set if pattern is provided.")
      }

      # The pattern must compile for the matcher that reads the data
      # (dta_spec_pattern_match()): an invalid one would otherwise abort the
      # whole check() much later, on the first column that reaches it.
      # A `<<yyyyMMdd>>` date mask is expanded where the pattern is used; the
      # messages below quote the pattern as written.
      problem <- dta_date_pattern_problem(self@pattern)
      if (!is.null(problem)) {
        cli_abort("{self@id}: {problem}", class = "dta_date_pattern_invalid")
      }
      expanded_pattern <- dta_expand_date_pattern_tokens(self@pattern)
      if (!is.na(self@pattern) && dta_pattern_sets_limit(expanded_pattern)) {
        cli_abort(
          "{self@id}: 'pattern' '{self@pattern}' sets a matching limit of its own, which is not allowed.",
          class = "dta_spec_invalid_pattern"
        )
      }
      if (!is.na(self@pattern) && !dta_pattern_compiles(expanded_pattern)) {
        cli_abort(
          "{self@id}: 'pattern' '{self@pattern}' is not a valid regular expression.",
          class = "dta_spec_invalid_pattern"
        )
      }

      if (!is.null(self@examples) && !is.na(self@pattern)) {
        for (ex in self@examples) {
          ex_text <- if (is.numeric(ex)) dta_numeric_text(ex) else as.character(ex)
          if (is.na(ex_text)) {
            next
          }
          matched <- dta_spec_pattern_match(ex_text, expanded_pattern)
          if (is.na(matched)) {
            # cli stops on text that is not valid UTF-8.
            shown <- iconv(enc2utf8(ex_text), "UTF-8", "UTF-8", sub = "byte")
            cli_abort(
              "{self@id}: example '{shown}' could not be checked against the pattern '{self@pattern}': the match limit was reached, or the value is not valid UTF-8.",
              class = "dta_spec_example_not_checked"
            )
          }
          if (!matched) {
            cli_abort(
              "{self@id}: example '{ex}' must conform to the pattern '{self@pattern}' provided."
            )
          }
        }
      }
    }

    if (!is.null(self@colclass)) {
      valid_colclasses <- c(
        "patient_info",
        "measurement_patient",
        "measurement",
        "visit_related",
        "date_related",
        "study_info",
        "wide_format",
        "long_format",
        "wide_and_long_format"
      )
      if (!(self@colclass %in% valid_colclasses)) {
        cli_abort(
          "'colclass' must be one of: {paste(valid_colclasses, collapse = ', ')}"
        )
      }
    }

    if (isTRUE(dta_type_family(self@structure) %in% c("number", "integer"))) {
      inexact <- dta_inexact_numbers(self@values)
      if (length(inexact) > 0L) {
        cli_abort(
          c(
            "{self@id}: {.val {inexact}} in 'values' is a whole number that a numeric value does not hold exactly.",
            i = "No value read from a file can be compared with it. Declare the column as text to compare it as written."
          ),
          class = "dta_spec_number_inexact"
        )
      }
    }

    # Declared values and examples must themselves fit the column's type,
    # length and format, or the spec contradicts itself. Last, so the cheaper
    # structural checks above report first.
    problems <- dta_spec_value_problems(self)
    if (length(problems) > 0) {
      cli_abort(
        c("{self@id}: declared values/examples do not fit the column.", .cli_escape(problems)),
        class = "dta_spec_value_mismatch"
      )
    }
  }
)


#' @title Get Arrow Type
#' @description
#' Returns the corresponding Arrow schema type for a given DTAColumnSpec
#' object based on its `type` property. The lookup depends on the structure's
#' backend: a SAS `Char`, `Num` and `Int` give `"utf8"`, `"double"` and
#' `"int32"`, and an R `character`, `numeric`, `integer` and `logical` give
#' `"utf8"`, `"double"`, `"int32"` and `"bool"`. The temporal types of either
#' backend (they are validated as text) have no Arrow type and give
#' `NA_character_`, as does any other backend.
#' @importFrom glue glue
#' @param x A DTAColumnSpec object.
#' @return A character string representing the Arrow schema type.
#' @examples
#' col <- DTAColumnSpec(id = "AGE", type = "SAS Char")
#' get_arrow_type(col)
#' get_arrow_type(DTAColumnSpec(id = "AGE", type = "R numeric"))
#' @export
get_arrow_type <- function(x) {
  if (!inherits(x, "DTAtools::DTAColumnSpec")) {
    cli::cli_abort("Input must be a DTAColumnSpec object.")
  }
  if (is.null(x@structure)) {
    cli::cli_abort("Structure is not set for {x@id}.")
  }
  type <- x@structure@type
  if (is.null(type)) {
    cli::cli_abort("Type is not set for {x@id}.")
  }
  switch(x@structure@backend,
    SAS = switch(type,
      "Char" = "utf8",
      "Num" = "double",
      "Int" = "int32",
      "Bool" = "bool",
      NA_character_
    ),
    R = switch(type,
      "character" = "utf8",
      "numeric" = "double",
      "integer" = "int32",
      "logical" = "bool",
      NA_character_
    ),
    NA_character_
  )
}


#' @title Create Example DTAColumnSpec
#' @description
#' Creates and returns an example DTAColumnSpec object.
#' @param index Numeric. Which example to return, 1 to 5.
#' @importFrom cli cli_abort
#' @return An example DTAColumnSpec object based on the provided index.
#' @examples
#' create_example_DTAColumnSpec()
#' @export
create_example_DTAColumnSpec <- function(index = 1) {
  if (length(index) != 1L) {
    cli::cli_abort(
      "{.arg index} must be a single value, not length {length(index)}.",
      class = "dta_example_index_invalid"
    )
  }
  switch(as.character(index),
    "1" = {
      DTAtools::DTAColumnSpec(
        id = "STUDYID",
        label = "Study Identifier",
        type = "SAS Char",
        nullable = FALSE,
        values = list("1234", "5678"),
        description = "Unique study identifier"
      )
    },
    "2" = {
      DTAtools::DTAColumnSpec(
        id = "VISIT",
        label = "Visit",
        type = "SAS Char",
        nullable = FALSE,
        values = list("V01", "EOT"),
        description = "Visit code"
      )
    },
    "3" = {
      DTAtools::DTAColumnSpec(
        id = "SUBJID",
        label = "Subject Identifier",
        type = "SAS Char",
        nullable = FALSE,
        values = list("001", "002"),
        description = "Unique subject identifier"
      )
    },
    "4" = {
      DTAtools::DTAColumnSpec(
        id = "AGE",
        label = "Age",
        type = "SAS Int",
        nullable = TRUE,
        pattern = "^[0-9]{1,3}$",
        description = "Age in years"
      )
    },
    "5" = {
      DTAtools::DTAColumnSpec(
        id = "AVAL",
        label = "Analysis Value",
        type = "SAS Int",
        nullable = FALSE,
        pattern = "^[0-9]+(\\.[0-9]{1,2})?$",
        description = "Analysis value"
      )
    },
    {
      cli_abort("Invalid index value for example DTAColumnSpec.")
    }
  )
}


#' @importFrom cli cli_alert_info cli_alert cli_text
#' @name print
#' @export
method(print, DTAColumnSpec) <- function(x, ...) {
  cli::cli_div(theme = list(span.emph = list(color = "orange")))
  cli_text("<{.emph DTAColumnSpec}> ")
  if (!is.null(x@id)) {
    cli_alert("id         : {.field {x@id}}")
  }
  if (!is.null(x@label)) {
    cli_alert("label      : {x@label}")
  }
  if (!is.null(x@structure)) {
    print_info(x@structure)
  }
  if (!is.null(x@nullable)) {
    cli_alert(
      "nullable   : {ifelse(x@nullable, cli::symbol$tick, cli::symbol$cross)}"
    )
  }
  if (!is.null(x@pattern)) {
    cli_alert("pattern    : {x@pattern}")
  }
  if (!is.null(x@values)) {
    cli_alert(
      "values     : {paste0(utils::capture.output(utils::str(x@values, give.attr = FALSE)), collapse = ' ')}"
    )
  }
  if (!is.null(x@examples)) {
    cli_alert(
      "examples   : {paste0(utils::capture.output(utils::str(x@examples, give.attr = FALSE)), collapse = ' ')}"
    )
  }
  if (!is.null(x@description)) {
    cli_alert("description: {x@description}")
  }
  invisible(x)
}

#' @title Convert a DTAtools Object to a List
#' @name as.list
#' @usage NULL
#' @description
#' Converts a DTAtools object to a plain named list, which is the form a
#' specification is written out in: \code{\link{write_columns_to_yaml}()} and
#' \code{\link{write_columns_to_json}()} both serialise the result of this
#' method, and \code{\link{specs_from_list}()} reads it back.
#'
#' There is a method for the column specifications, their parts, the rules and
#' the metadata, but none for a file handler, a dataset or a container.
#' Each returns that object's own properties; nested objects are converted
#' recursively, so \code{as.list()} on a
#' \code{\link{DTAColumnSpecCollection}} yields a list of column lists rather
#' than a list of S7 objects.
#'
#' On a \code{\link{DTAColumnSpecStructure}} unset properties are omitted
#' rather than written as an empty value; that matters for round-tripping, as a
#' bare backend prefix (\code{"SAS "}) would re-parse to an empty type and
#' fail the SAS validator on the next read. On a
#' \code{\link{DTAColumnSpec}} the entries for its own unset properties
#' (\code{label}, \code{nullable}, \code{description}, \code{values},
#' \code{examples}, \code{pattern}, \code{colclass}) are kept as
#' \code{NULL}, so a YAML dump shows them as \code{~}; only the structure
#' entries (\code{type}, \code{format}, \code{length}) are omitted when unset.
#' @param x A DTAtools object: a \code{\link{DTAColumnSpec}},
#'   \code{\link{DTAColumnSpecCollection}},
#'   \code{\link{DTAColumnSpecStructure}} (or its SAS or R subclass),
#'   \code{DTAMatrixSpec}, \code{DTAColumnSpecCell},
#'   \code{DTAColumnSpecRowLabel}, \code{\link{DTAMetaData}}, or any
#'   \code{\link{DTARule}} subclass.
#' @param ... Additional arguments (ignored).
#' @return A named list of the object's properties (unset structure
#'   properties omitted; unset \code{\link{DTAColumnSpec}} properties kept as
#'   \code{NULL}). For a \code{\link{DTAColumnSpecCollection}} the list holds one
#'   entry per column; for a \code{\link{DTAMetaData}} it holds every metadata
#'   field.
#' @section Dates in a DTAMetaData list:
#' Every \code{Date} in the result -- the top-level \code{date}, each
#' \code{version_history[[i]]$date}, and the transmission transfer dates -- is
#' rendered as an ISO \code{"YYYY-MM-DD"} string, so that a YAML dump can be
#' read straight back through \code{\link{DTAMetaData}()}.
#'
#' \code{@import_issues} is deliberately not exported: it records what was lost
#' while coercing the input, which is a property of one read rather than part
#' of the specification. \code{@template} is exported when non-empty, because
#' it is provenance that must survive a save and reload.
#' @examples
#' # A single column specification, and a whole collection.
#' as.list(create_example_DTAColumnSpec())
#' str(as.list(create_example_DTAColumnSpecCollection()), max.level = 2)
#'
#' # Metadata, including the ISO date rendering described above.
#' md <- as.list(create_example_DTAMetaData(2))
#' md$date
#'
#' # A rule.
#' as.list(create_example_DTARuleColUnique())
#' @seealso \code{\link{write_columns_to_yaml}()},
#'   \code{\link{write_columns_to_json}()}, \code{\link{specs_from_list}()}
#' @export
method(as.list, DTAColumnSpec) <- function(x, ...) {
  x1 <- list(
    id = x@id,
    label = x@label,
    nullable = x@nullable,
    description = x@description,
    values = x@values,
    examples = x@examples,
    pattern = x@pattern,
    colclass = x@colclass
  )

  x2 <- as.list(x@structure)

  c(x1, x2)
}

#' @param x A \code{\link{DTAColumnSpec}} or
#'   \code{\link{DTAColumnSpecStructure}} object.
#' @param ... Not used by current methods; reserved for future extensions.
#' @name as_json_schema_type
#' @title JSON Schema Type of a Column Specification
#' @description
#' The JSON Schema type a declared column type maps to -- the form the column
#' is \emph{validated} against. \code{\link{as_r_type}()} is its import-time
#' sibling, giving the R type the column is \emph{stored} as; the two are kept
#' consistent, so every declared type whose JSON Schema type is
#' \code{"string"} is stored as \code{"character"}.
#'
#' Called on a \code{\link{DTAColumnSpec}} it also accounts for nullability;
#' called on the underlying structure it reports the type alone. The base
#' \code{\link{DTAColumnSpecStructure}} method aborts, because a structure that
#' names no backend cannot say how it should be validated.
#'
#' A column declared with no \code{type}, \code{format} or \code{length} has no
#' \code{@structure} at all, so there is no backend to dispatch on. Such a
#' column is still checked on \code{values}/\code{pattern}/\code{nullable} (see
#' \code{\link{as_json_schema}()}), so "type" itself must never be the reason a
#' present value fails: every JSON base type \code{\link{dta_base_json_type}()}
#' can produce is returned, which is a no-op constraint for "type" while
#' leaving missingness governed by the same nullable rule as a typed column.
#' @return A character vector naming the JSON Schema type of the column, with
#'   \code{"null"} appended when the column is nullable.
#' @examples
#' as_json_schema_type(DTAColumnSpec(id = "AGE", type = "SAS Num"))
#'
#' # A nullable column admits the null type as well.
#' as_json_schema_type(
#'   DTAColumnSpec(id = "SITEID", type = "SAS Char", nullable = TRUE)
#' )
#' @seealso \code{\link{as_r_type}()}, \code{\link{as_json_schema}()}
#' @usage as_json_schema_type(x, ...)
#' @export
# `inherits = FALSE` scopes this lookup to this package's namespace; without
# it, an attached package exporting a plain function of the same name would
# make this guard skip creating the generic. See `R/00_helpers.R` for the
# full account.
if (!exists("as_json_schema_type", mode = "function", inherits = FALSE)) {
  as_json_schema_type <- new_generic("as_json_schema_type", "x")
}
#' @export
method(as_json_schema_type, DTAColumnSpec) <- function(x) {
  type <- if (is.null(x@structure)) {
    # Every base type dta_base_json_type() (R/columnSpecChecks.R) can return
    # for a value, derived from that function rather than duplicated here so
    # the two cannot drift apart. "type" is then unconstrained: whichever base
    # type a present value has, it is in this set.
    unique(vapply(
      list(character(1), integer(1), double(1), logical(1)),
      dta_base_json_type,
      character(1)
    ))
  } else {
    as_json_schema_type(x@structure)
  }

  if (!is.null(x@nullable) && x@nullable) {
    type <- c(type, "null")
  }

  type
}

#' @param x A `DTAColumnSpec` object.
#' @param ... Not used by current methods; reserved for future extensions.
#' @name as_json_schema_length
#' @rdname as_json_schema_length-DTAColumnSpec
#' @title as_json_schema_length
#' @description
#' Converts a DTAColumnSpec to a JSON Schema length.
#' @return The column's declared maximum length, as a number, or \code{NULL}
#'   when the specification declares none -- including a column with no
#'   \code{@structure} at all (no \code{type}, \code{format} or \code{length}),
#'   which has no length to read.
#' @examples
#' as_json_schema_length(DTAColumnSpec(id = "SUBJID", type = "SAS Char", length = 8))
#' @usage as_json_schema_length(x, ...)
#' @export
if (!exists("as_json_schema_length", mode = "function", inherits = FALSE)) {
  as_json_schema_length <- new_generic("as_json_schema_length", "x")
}
#' @export
method(as_json_schema_length, DTAColumnSpec) <- function(x) {
  if (is.null(x@structure)) {
    return(NULL)
  }
  x@structure@length
}


#' @param x A \code{\link{DTAColumnSpec}},
#'   \code{\link{DTAColumnSpecCollection}} or
#'   \code{\link{DTAColumnSpecStructure}} object.
#' @param ... For a \code{\link{DTAColumnSpecCollection}},
#'   \code{additional_columns}: \code{TRUE} or \code{FALSE} (the default),
#'   whether a row may hold columns the collection does not declare. The other
#'   methods take no further argument.
#' @name as_json_schema
#' @title JSON Schema for a Column Specification
#' @description
#' Renders a column specification as JSON Schema: the type, and the length,
#' pattern, permitted-value and format constraints the specification declares.
#' A SAS \code{format} is emitted as a \code{format} keyword and checked against
#' the data, except \code{BESTw.} (adaptive width, so it constrains nothing) and
#' a \code{$w.} that the declared \code{length} already covers. The
#' single-column methods return the schema fragment as a list; the
#' \code{\link{DTAColumnSpecCollection}} method assembles those fragments into
#' a whole schema and serialises it.
#'
#' The schema describes the contract for other tools to consume; it is not what
#' this package validates against. \code{\link{check}()} and
#' \code{\link{validate_table}()} evaluate each column's values directly rather
#' than serialising the table and running a JSON Schema engine over it. Nor is
#' it what \code{\link{write_columns_to_json}()} writes -- that serialises
#' \code{\link{as.list}()}, the specification itself, rather than a schema.
#' @return For a \code{\link{DTAColumnSpec}} or
#'   \code{\link{DTAColumnSpecStructure}}, a list holding that column's JSON
#'   Schema fragment. For a \code{\link{DTAColumnSpecCollection}}, the finished
#'   schema already serialised: a length-1 character vector of class
#'   \code{"json"}, describing an array whose \code{items} are objects with one
#'   property per column, all of them required. Another property is allowed only
#'   with \code{additional_columns = TRUE}. A collection without columns
#'   declares nothing, so its schema allows any property.
#'
#'   The default suits a tabular dataset, where \code{\link{check}()} reports a
#'   column that is not declared. The \code{specs} of a
#'   \code{\link{DTADataSetMatrix}} hold its row labels only; its data columns
#'   are declared by the dataset, which the collection does not know. Pass
#'   \code{additional_columns = TRUE} for it: the schema then describes the row
#'   labels and leaves the data columns unchecked. Without it the schema of
#'   row labels read from a specification refuses every data column, and a
#'   warning of class \code{dta_schema_data_columns_refused} says so.
#' @examples
#' as_json_schema(DTAColumnSpec(id = "AGE", type = "SAS Num"))
#'
#' # A whole collection serialises to a finished JSON Schema document.
#' schema <- as_json_schema(create_example_DTAColumnSpecCollection())
#' class(schema)
#' substr(schema, 1, 60)
#'
#' # The specs of a matrix dataset declare its row labels, not its data columns.
#' matrix_dta <- read_dta_from_yaml(
#'   system.file("extdata", "matrix_dta.yaml", package = "DTAtools")
#' )
#' as_json_schema(matrix_dta[["gene_counts"]]@specs, additional_columns = TRUE)
#' @seealso \code{\link{as_json_schema_type}()},
#'   \code{\link{write_columns_to_json}()}
#' @usage as_json_schema(x, ...)
#' @export
if (!exists("as_json_schema", mode = "function", inherits = FALSE)) {
  as_json_schema <- new_generic("as_json_schema", "x")
}
#' @export
method(as_json_schema, DTAColumnSpec) <- function(x) {
  schema <- list()

  schema$type <- as_json_schema_type(x)

  schema$maxLength <- as_json_schema_length(x)

  if (!is.null(x@values)) {
    values_raw <- x@values
    values_flat <- if (is.list(values_raw)) {
      unlist(values_raw, recursive = TRUE, use.names = FALSE)
    } else {
      values_raw
    }

    schema_types <- schema$type
    non_null_types <- unique(schema_types[schema_types != "null"])

    values <- if (length(non_null_types) > 1) {
      # No declared type (see as_json_schema_type()): there is no type to
      # coerce to, so the declared values are kept in their YAML
      # representation and the exported schema shows them as declared. The
      # enum check compares with `%in%`, which coerces both sides to a common
      # type, so a numeric `1` matches a column holding "1" and the reverse.
      values_flat
    } else {
      base_type <- non_null_types[1]
      # A 64-bit integer, built in R, stays one: as a double it is another
      # number. The validator refuses such a number written as text.
      if (base_type %in% c("integer", "number") && inherits(values_flat, "integer64")) {
        base_type <- "integer64"
      }
      switch(base_type,
        "integer" = as.integer(values_flat),
        "number" = dta_cell_number(values_flat),
        "boolean" = as.logical(values_flat),
        # A declared number is spelt in plain notation, as data spells it:
        # as.character() writes 100000 as "1e+05".
        "string" = if (is.numeric(values_flat)) dta_numeric_text(values_flat) else as.character(values_flat),
        values_flat
      )
    }

    if (!is.null(x@nullable)) {
      if (x@nullable) {
        if ("string" %in% schema$type) {
          # Before the text "" joins them: c() would spell 100000 as "1e+05".
          if (is.numeric(values)) values <- dta_numeric_text(values)
          if ("" %in% values) {
            values <- c(values, NA)
          } else {
            values <- c(values, NA, "")
          }
        } else if ("number" %in% schema$type) {
          values <- c(values, NA)
        } else if ("integer" %in% schema$type) {
          values <- c(values, NA_integer_)
        } else if ("boolean" %in% schema$type) {
          values <- c(values, NA)
        }
      }
    }

    if (length(values) > 1) {
      schema$enum <- values
    } else {
      schema$const <- values[[1]]
    }
  }

  if (!is.null(x@pattern) && !is.na(x@pattern)) {
    schema$pattern <- dta_expand_date_pattern_tokens(x@pattern)
  }

  schema$format <- dta_columnspec_emitted_format(x)

  return(schema)
}
