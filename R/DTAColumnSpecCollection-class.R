#' @title DTAColumnSpecCollection Class
#' @description
#' This class represents a collection of DTAColumnSpec objects with optional
#' rules.
#' @import S7
#' @importFrom cli cli_abort
#' @importFrom stringr str_flatten_comma
#' @param columns A named list of DTAColumnSpec objects. The names should correspond to the ids of the columns
#' @param rules A list of DTARule objects, or NULL.
#' @return An object of class DTAColumnSpecCollection.
#' @examples
#' col1 <- DTAColumnSpec(id = "STUDYID", type = "SAS Char", nullable = TRUE)
#' col2 <- DTAColumnSpec(id = "VISIT", type = "SAS Char", nullable = FALSE)
#' collection <- DTAColumnSpecCollection(columns = list(STUDYID = col1, VISIT = col2))
#' @export
DTAColumnSpecCollection <- S7::new_class(
  "DTAColumnSpecCollection",
  constructor = function(
    columns,
    rules = NULL
  ) {
    if (is.list(rules) && length(rules) == 0) {
      rules <- NULL
    }

    if (!is.list(columns)) {
      cli::cli_abort("'columns' must be a list.")
    }

    if (!all(sapply(columns, inherits, "DTAtools::DTAColumnSpec"))) {
      cli::cli_abort(
        "All elements in 'columns' must be of class 'DTAColumnSpec'"
      )
    }

    if (!is.null(rules) && !all(sapply(rules, inherits, "DTAtools::DTARule"))) {
      cli::cli_abort(
        "All elements in 'rules' must be of class 'DTARule'"
      )
    }

    if (is.null(names(columns))) {
      names(columns) <- sapply(columns, function(col) col@id)
    }

    new_object(
      S7_object(),
      columns = columns,
      rules = rules
    )
  },
  properties = list(
    columns = S7::class_list,
    rules = class_list_or_null
  ),
  validator = function(self) {
    # Every branch here must `return()`. A bare string is the value of an `if`
    # that nothing reads, so the check it looks like it performs does not
    # happen: the class check below used to fall through to `col@id` on a plain
    # list and surface "no applicable method for `@`" instead of its own
    # message.
    if (!all(sapply(self@columns, inherits, "DTAtools::DTAColumnSpec"))) {
      return("All elements in 'columns' must be of class 'DTAColumnSpec'")
    }

    columns_ids <- sapply(self@columns, function(col) col@id)

    # A duplicated id is a specification error, and a silent one: `colspec()`
    # looks a column up with `[[`, which returns the FIRST match, so the second
    # definition is invisible to every consumer that goes by id -- while the
    # column spec axis, which iterates the list, evaluates the same table column
    # twice against two possibly contradictory specs.
    duplicated_ids <- unique(columns_ids[duplicated(columns_ids)])
    if (length(duplicated_ids) > 0) {
      return(paste0(
        "Column 'id' must be unique. Duplicated: ",
        paste(duplicated_ids, collapse = ", ")
      ))
    }

    if (is.null(names(self@columns)) && length(self@columns) > 0) {
      return("'columns' must be named by the 'id' of each DTAColumnSpec.")
    }

    if (!all(names(self@columns) == columns_ids)) {
      return(paste0(
        "Names of 'columns' must match the 'id' of each DTAColumnSpec.\n",
        "  ids:   ", paste(columns_ids, collapse = ", "), "\n",
        "  names: ", paste(names(self@columns), collapse = ", ")
      ))
    }

    if (!is.null(self@rules) && !all(sapply(self@rules, inherits, "DTAtools::DTARule"))) {
      return("All elements in 'rules' must be of class 'DTARule'")
    }

    # Rules must fit the columns they name: one check function shared with
    # lint_dta(), so an inconsistent specification can never exist as an
    # object. Only errors block; warnings are lint_dta()'s to report.
    if (length(self@rules) > 0) {
      findings <- dta_specs_findings(self@columns, self@rules)
      errs <- findings[findings$severity == "error", , drop = FALSE]
      if (nrow(errs) > 0) {
        return(paste0(
          "The specification is inconsistent:\n",
          paste0("  (", errs$code, ") ", errs$message, collapse = "\n")
        ))
      }
    }

    NULL
  }
)


#' @title Preview Column IDs in a DTAColumnSpecCollection
#'
#' @description
#' Provides a preview of the column IDs contained within a \code{DTAColumnSpecCollection} object.
#' If the collection contains more than `n` columns, it returns the IDs of the first `n - 1`
#' columns, an ellipsis, and the last column's ID. If there are `n` or fewer columns, it returns
#' all column IDs. A collection with no columns is reported as `"not set"`.
#'
#' @param x A \code{DTAColumnSpecCollection} object.
#' @param ... Further arguments to the method: `n`, the most IDs to show
#'   (a single whole number of at least 2; default 8).
#'
#' @return A character string representing a preview of the column IDs.
#'
#' @seealso \code{\link{DTAColumnSpecCollection}}
#' @examples
#' x <- create_example_DTAColumnSpecCollection()
#' column_preview(x)
#' @export
column_preview <- new_generic("column_preview", "x")
method(column_preview, DTAColumnSpecCollection) <- function(x, n = 8) {
  # Below 2 the abbreviation `x@columns[1:(n - 1)]` indexes with 1:0 and
  # shows the first column anyway.
  if (length(n) != 1 || !is.numeric(n) || is.na(n) || n < 2 || n != trunc(n)) {
    cli::cli_abort("{.arg n} must be a single whole number of at least 2.")
  }
  ids <- vapply(x@columns, function(y) y@id, character(1), USE.NAMES = FALSE)
  if (length(ids) == 0) {
    return("not set")
  }
  if (length(ids) > n) {
    ids <- c(ids[seq_len(n - 1)], "...", ids[[length(ids)]])
  }
  str_flatten_comma(ids)
}


#' @title Preview Rules in a DTAColumnSpecCollection
#'
#' @description
#' Provides a preview of the rules contained within a \code{DTAColumnSpecCollection} object.
#' If the collection contains more than 5 rules, it returns the IDs of the first four rules,
#' an ellipsis, and the last rule's ID. If there are 5 or fewer rules, it
#' returns all rules' IDs. If the collection has no rules (\code{rules} is
#' \code{NULL}), it returns \code{"not set"}.
#'
#' @importFrom stringr str_flatten_comma
#'
#' @param x A \code{DTAColumnSpecCollection} object.
#' @param ... Not used by current methods; reserved for future extensions.
#'
#' @return A character string representing a preview of the rules
#'
#' @seealso \code{\link{DTAColumnSpecCollection}}
#' @examples
#' x <- create_example_DTAColumnSpecCollection()
#' rule_preview(x)
#' @export
rule_preview <- new_generic("rule_preview", "x")
method(rule_preview, DTAColumnSpecCollection) <- function(x) {
  if (!is.null(x@rules)) {
    rules <- x@rules
    if (length(rules) > 5) {
      rule_preview <- stringr::str_flatten_comma(
        c(
          map(rules[1:4], function(y) y@id),
          "...",
          rules[[length(rules)]]@id
        )
      )
    } else if (length(rules) <= 5) {
      rule_preview <- stringr::str_flatten_comma(map(rules, function(y) {
        y@id
      }))
    }
  } else {
    rule_preview <- "not set"
  }

  rule_preview
}

#' @importFrom cli cli_alert_info cli_alert cli_text cli_div
#' @importFrom purrr map
#' @name print
#' @export
method(print, DTAColumnSpecCollection) <- function(x, ...) {
  col_preview <- column_preview(x)
  rule_preview <- rule_preview(x)

  cli::cli_div(theme = list(span.emph = list(color = "orange")))
  cli::cli_text("<{.emph DTAColumnSpecCollection}>")

  cli::cli_alert_info("columns ({length(x@columns)}): {col_preview}")

  if (!is.null(x@rules) && length(x@rules) > 0) {
    cli::cli_alert_info("rules ({length(x@rules)}): {rule_preview}")
  } else {
    cli::cli_alert("rules: {cli::symbol$cross}")
  }
  invisible(x)
}


#' @title Get Names Method
#' @description
#' Method to get the names of columns in the collection.
#' @param x An object of class DTAColumnSpecCollection.
#' @return A character vector of column names.
#' @examples
#' collection <- create_example_DTAColumnSpecCollection()
#' names(collection)
#' @name names
#' @usage names(x)
#' @export
if (!exists("names", mode = "function")) {
  names <- new_generic("names", "x")
}
method(names, DTAColumnSpecCollection) <- function(x) {
  return(as.character(sapply(x@columns, function(col) col@id)))
}

#' @title Get Column by ID Method
#' @description
#' Method to get a column format by its ID from the collection.
#' @param x A \code{DTAColumnSpecCollection} or \code{DTADataSetTabular} object.
#' @param ... Additional named arguments:
#'   \describe{
#'     \item{id}{The column to retrieve: its ID (a single string) or its
#'       position (a single whole number). An ID or position that does not
#'       exist is an error of class `dta_colspec_not_found`.}
#'   }
#' @return A DTAColumnSpec object corresponding to the specified ID.
#' @examples
#' collection <- create_example_DTAColumnSpecCollection()
#' colspec(collection, "STUDYID")
#' @usage colspec(x, ...)
#' @name colspec
#' @export
# colspec <- new_generic("colspec", "x", function(x, ...) {
#   S7_dispatch()
# })
colspec <- new_generic("colspec", "x")

#' @export
method(colspec, DTAColumnSpecCollection) <- function(x, id) {
  columns <- x@columns
  # `[[` leaked a raw base subscript error for a position past the end,
  # silently truncated a fractional one, and returned NULL for an unknown
  # name -- which the caller then dereferenced with `@` far from the cause.
  if (is.character(id)) {
    if (length(id) != 1 || is.na(id) || !id %in% names(columns)) {
      cli::cli_abort(
        c(
          "No column {.val {id}} in the specification.",
          i = "Columns: {.val {names(columns)}}."
        ),
        class = "dta_colspec_not_found"
      )
    }
    return(columns[[id]])
  }
  if (is.numeric(id)) {
    if (length(id) != 1 || is.na(id) || id != trunc(id)) {
      cli::cli_abort(
        "Argument {.arg id} must be a single, non-missing whole number or a column name.",
        class = "dta_colspec_not_found"
      )
    }
    if (id < 1 || id > length(columns)) {
      cli::cli_abort(
        "Column position {id} is out of bounds: the specification has {length(columns)} column{?s}.",
        class = "dta_colspec_not_found"
      )
    }
    return(columns[[id]])
  }
  cli::cli_abort(
    "Argument {.arg id} must be a column name or a position.",
    class = "dta_colspec_not_found"
  )
}


#' @title Get Rules
#' @description
#' Method to get Rules from DTAColumnSpecCollection
#' @param x A \code{DTAColumnSpecCollection} or \code{DTADataSetTabular} object.
#' @param ... Not used by current methods; reserved for future extensions.
#' @return A list of DTARule objects, or NULL if no rules are defined.
#' @examples
#' collection <- create_example_DTAColumnSpecCollection()
#' rules(collection)
#' @name rules
#' @export
rules <- new_generic("rules", "x")

method(rules, DTAColumnSpecCollection) <- function(x, ...) {
  return(x@rules)
}

#' @title Create DTAColumnSpecCollection from YAML File
#' @description
#' This function parses a YAML file to extract column specifications and create a DTAColumnSpecCollection object.
#'
#' The top level holds \code{columns} and, optionally, \code{rules}. The other
#' keys of a tabular dataset are accepted and not read, so a standalone dataset
#' file can be given; any other key is an error of class
#' \code{dta_dataset_unknown_key} that names it.
#' @importFrom yaml read_yaml
#' @importFrom cli cli_abort cli_alert
#' @export
#'
#' @param file Character. Path to the YAML file containing specifications. A URL
#'   or a connection is read too.
#' @return An object of class DTAColumnSpecCollection.
#' @examples
#' # Sample YAML file content
#' yaml_content <- "
#' columns:
#'   - id: STUDYID
#'     label: Study Identifier
#'     type: SAS Char
#'     nullable: false
#'     values: '1234'
#'   - id: VISIT
#'     label: Visit
#'     type: SAS Char
#'     nullable: true
#'     values:
#'       - 'V03'
#'       - 'EOT'
#'       - 'V05'
#' "
#'
#' # Write the YAML content to a file
#' yaml_file <- tempfile(fileext = ".yaml")
#' writeLines(yaml_content, yaml_file)
#'
#' # Create the DTAColumnSpecCollection object
#' specs <- import_specs_from_yaml(yaml_file)
#' specs
import_specs_from_yaml <- function(file) {
  dta_require_spec_file(file, "YAML")
  yaml <- yaml::read_yaml(file)
  dta_check_specs_keys(yaml, "YAML")

  # `[[`, not `$`: `$` would read a key `columns_draft` as `columns`.
  columns <- yaml[["columns"]]
  rules <- yaml[["rules"]]

  # Every problem at once, before any constructor stops at the first.
  dta_lint_enforce(rbind(
    dta_lint_yaml_rewritten(file),
    lint_dta(list(columns = columns, rules = rules))
  ))

  if (is.null(rules)) {
    rules <- list()
    cli::cli_alert(
      "No 'rules' section found in YAML. Proceeding without rules."
    )
  }

  return(specs_from_list(columns, rules))
}

# What import_specs_from_yaml() and import_specs_from_json() accept at the top of
# a file: a `columns:` section, and beside it only the keys of a tabular dataset,
# each once. Both read `columns` and `rules` of a standalone dataset file and
# leave its other keys alone; a key no such file has (`rule:`) would be left alone
# too, and the rules under it lost.
dta_check_specs_keys <- function(x, format) {
  given <- if (is.list(x)) names(x)
  if (is.null(given) || is.null(x[["columns"]])) {
    cli::cli_abort("{format} file must contain a 'columns' section.")
  }
  dta_abort_duplicate_keys(given, paste("The", format, "file"))
  unknown <- setdiff(given, dta_dataset_keys("tabular"))
  if (length(unknown) > 0L) {
    shown <- ifelse(nzchar(unknown), unknown, "(no name)")
    cli::cli_abort(
      c(
        "The {format} file has {.val {shown}} at its top level, which no column specification has.",
        "i" = "{.field columns} and {.field rules} are read; the other keys of a tabular dataset are accepted and not read."
      ),
      class = "dta_dataset_unknown_key", keys = unknown
    )
  }
}

#' @title Create DTAColumnSpecCollection from Components
#' @description
#' Constructs a DTAColumnSpecCollection object from separate components: columns and rules.
#' The list of columns may be unnamed, or named; a name must then be the
#' column's `id`.
#'
#' @importFrom cli cli_abort
#' @param columns A list of column specification lists. Each must contain at
#'   least an `id`, and may carry only the keys of [DTAColumnSpec()] written
#'   exactly: any other key, an abbreviation such as `example` for `examples`
#'   included, is refused with a condition of class
#'   `dta_column_unknown_field` that names it and lists the keys a column
#'   accepts. `NULL` or an empty list yields a collection with no
#'   columns -- and a `DTADataSetTabular` built on such a collection no longer
#'   validates as a pass: `check()` records status `"unspecified"` (`ok = NA`)
#'   for any table checked against zero column specs, rather than reporting a
#'   clean pass over checks that never ran.
#' @param rules Optional list of rules.
#'
#' @return An object of class DTAColumnSpecCollection.
#' @export
#'
#' @examples
#' # Load example YAML file from package extdata
#' yaml_file <- system.file("extdata", "gf_dataset.yaml", package = "DTAtools")
#' input_list <- yaml::read_yaml(yaml_file)
#' specs <- specs_from_list(input_list$columns, input_list$rules)
#'
specs_from_list <- function(
  columns,
  rules = list()
) {
  # An absent `columns:` key means "no columns declared", not an error. The
  # serializer omits the key entirely for a dataset with none, so rejecting
  # NULL here made the package unable to read YAML it had itself just written --
  # reachable by deleting a dataset's last column, and by every newly added
  # dataset, which starts empty. The resulting empty collection is not a
  # silent pass: `check(DTADataSetTabular)` treats zero columns as status
  # `"unspecified"` (`ok = NA`), not a validated table.
  if (is.null(columns)) {
    columns <- list()
  }
  if (!is.list(columns)) {
    cli::cli_abort("`columns` must be a list.")
  }
  if (!is.null(rules) && !is.list(rules)) {
    cli::cli_abort("`rules` must be a list or null.")
  }

  dta_rules <- list()
  dta_columns <- list()

  if (length(rules) > 0) {
    dta_rules <- lapply(rules, dta_rule_from_list)
  }

  if (length(columns) > 0) {
    dta_columns <- lapply(columns, dta_column_spec_from_list)
    # On the values as written: the constructor has already turned a number in
    # a list that also holds text into text.
    Map(dta_warn_numeric_values_on_text_column, dta_columns, lapply(columns, `[[`, "values"))
  }

  return(DTAColumnSpecCollection(
    columns = dta_columns,
    rules = dta_rules
  ))
}

#' @title One Column Specification From a Mapping
#' @description
#' Builds a `DTAColumnSpec` from the mapping a YAML `columns:` (or a matrix's
#' `row_labels:`) entry is read as, after checking its keys by name.
#'
#' The keys are checked here, before `do.call()`, for two reasons. `do.call()`
#' matches names partially, so `example:` would reach `examples` and `desc:`
#' reach `description` without a word; an author who misspells a key must be
#' told, not read as having written another one. And an unknown key makes R put
#' the whole of the key's value into its own "unused argument" error, which
#' never returns for a YAML alias bomb: only the name of a key is ever printed
#' here, never its value.
#' @param x A mapping (a named list). A value that is not a list is left to
#'   `do.call()`, as it always was.
#' @return A `DTAColumnSpec`.
#' @keywords internal
dta_column_spec_from_list <- function(x) {
  if (is.list(x)) {
    dta_abort_duplicate_keys(names(x), "A column")
    allowed <- names(formals(DTAColumnSpec))
    given <- names(x) %||% rep("", length(x))
    unknown <- unique(given[!given %in% allowed])
    if (length(unknown) > 0L) {
      column <- x[["id"]]
      where <- if (is.character(column) && length(column) == 1L && !is.na(column)) {
        paste0("column ", encodeString(column, quote = "\""))
      } else {
        "a column"
      }
      shown <- ifelse(nzchar(unknown), unknown, "(no name)")
      # No cli pluralisation here: with several values in the message it
      # cannot tell which one counts.
      noun <- if (length(shown) == 1L) "field" else "fields"
      cli::cli_abort(
        c(
          "Unknown {noun} {.val {shown}} in {where}.",
          "i" = "A column accepts exactly {.val {allowed}}; a name is not completed from its first letters."
        ),
        class = "dta_column_unknown_field",
        keys = unknown
      )
    }
  }
  do.call(DTAColumnSpec, x)
}

# One rule from the mapping a `rules:` entry is read as. A key written twice is
# refused here: do.call() would fail with R's message about its own arguments.
dta_rule_from_list <- function(x) {
  dta_abort_duplicate_keys(names(x), "A rule")
  do.call(DTARuleFactory, x)
}

# A path that names no file is refused here, with the class the other readers
# use: left to the parser, yaml raises a translated connection error that does
# not name the path, and jsonlite reads the path itself as JSON text. What the
# parser reads without such a file passes: a connection, a URL it opens and,
# for JSON, the text itself.
dta_require_spec_file <- function(file, format) {
  # For JSON, character input holding a brace and a double quote, in one string
  # or across several lines, is taken for the specification itself and handed
  # to the parser, whatever stands before the brace (a byte-order mark, an
  # empty line, a comment). A path holding both is not checked here either.
  holds <- function(mark) any(grepl(mark, file, fixed = TRUE, useBytes = TRUE))
  json_text <- format == "JSON" && is.character(file) && holds("{") && holds("\"")
  if (inherits(file, "connection") || json_text) {
    return(invisible(NULL))
  }
  if (!is.character(file) || length(file) != 1L) {
    cli::cli_abort(
      "{.arg file} must be one {format} file path, URL or connection.",
      class = "dta_file_argument_invalid"
    )
  }
  url <- if (format == "JSON") "^https?://" else "^(file|https?|ftps?)://"
  if (!grepl(url, file) && !file.exists(file)) {
    cli::cli_abort("{format} file does not exist: {.file {file}}", class = "dta_file_not_found")
  }
  invisible(NULL)
}

#' @title Warn About Permitted Values YAML Read as Numbers
#' @description
#' YAML applies implicit typing to unquoted scalars, so `values: [1.10, 2.00]`
#' arrives as the numbers `1.1` and `2`. For a text column the permitted values
#' are compared as text, and `as.character(1.1)` is `"1.1"` -- so the data the
#' author meant to allow, `"1.10"`, fails the check with no hint as to why.
#'
#' The original spelling is gone by the time the parser hands the list over, so
#' this cannot be repaired here. It can only be pointed at.
#' @param spec A `DTAColumnSpec`.
#' @param written The `values` as the specification holds them: in a list that
#'   mixes numbers and text, `spec` holds the numbers as text already.
#' @return `invisible(NULL)`, called for the warning.
#' @keywords internal
dta_warn_numeric_values_on_text_column <- function(spec, written) {
  if (!any(rapply(as.list(written), is.numeric, how = "unlist"))) {
    return(invisible(NULL))
  }

  # A column with no declared type has no text type to warn about: its schema
  # admits every base type, "string" included, so the test below would fire
  # for any numeric `values` on it.
  if (is.null(spec@structure)) {
    return(invisible(NULL))
  }

  types <- tryCatch(as_json_schema_type(spec), error = function(e) NULL)
  if (!"string" %in% types) {
    return(invisible(NULL))
  }

  cli::cli_warn(c(
    "Column {.field {spec@id}} holds text, but permitted {.field values} of it \\
     were read as numbers.",
    x = "YAML reads an unquoted {.code 1.10} as the number {.val {1.1}}, so a \\
         value written {.val 1.10} in the data will not match.",
    i = "Quote them in the specification: {.code values: [\"1.10\", \"2.00\"]}."
  ))
  invisible(NULL)
}


# #' @title Convert YAML Spec File to JSON
# #' @description
# #' Converts a YAML specification file to a JSON file.
# #' @importFrom yaml read_yaml
# #' @importFrom jsonlite write_json
# #' @export
# #' @param yaml_file Character. Path to the YAML file.
# #' @param json_file Character. Path to the output JSON file.
# #' @param pretty Logical. Whether to pretty-print the JSON. Default is TRUE.
# #' @examples
# #' \dontrun{
# #'   convert_yaml_to_json(yaml_file, json_file)
# #' }
# #' @return NULL. Writes JSON to file.
# convert_yaml_to_json <- function(yaml_file, json_file, pretty = TRUE) {
#   yaml_content <- yaml::read_yaml(yaml_file)
#   jsonlite::write_json(
#     yaml_content,
#     path = json_file,
#     pretty = pretty,
#     auto_unbox = TRUE
#   )
# }

#' @title Create DTAColumnSpecCollection from JSON File
#' @description
#' Reads a JSON file written by \code{\link{write_columns_to_json}} and creates
#' the DTAColumnSpecCollection it describes, including its rules. The reader
#' of the YAML counterpart is \code{\link{import_specs_from_yaml}}.
#'
#' The top level holds \code{columns} and, optionally, \code{rules}. The other
#' keys of a tabular dataset are accepted and not read; any other key is an error
#' of class \code{dta_dataset_unknown_key} that names it, and a key written twice
#' one of class \code{dta_duplicate_key}. The text \code{"Inf"} or
#' \code{"-Inf"} as the \code{min} or \code{max} of a range rule is an open
#' side: JSON has no infinity, and that is how
#' \code{\link{write_columns_to_json}} writes one.
#'
#' An integer within the 64-bit range written in plain digits is read digit for
#' digit. A number that would have to be rounded is refused with class
#' `dta_spec_number_inexact`: a larger one, or one written with `.0`, that a
#' double does not hold; one of 2^53 or more written with a fraction or an
#' exponent in more than 15 significant digits (17 from 2^63 on) that differ
#' from the double's, unless they are the double's own 17 digits (which
#' [write_columns_to_json()] writes beside a number near the largest double);
#' one too large for a double, and one that is not zero but would be read as 0.
#' The same class refuses a list of `values` or `examples`, on a column not
#' declared as text, that writes an integer past 2^53 which no double holds
#' beside a number of more than 15 digits.
#' A text in which not every number can be checked, because a string or comment
#' in it is millions of characters long, is refused with class
#' `dta_spec_number_unchecked`.
#' @importFrom jsonlite parse_json
#' @export
#' @param file Character. Path to the JSON file containing specifications. An
#'   http(s) URL and a connection that is unopened or opened in binary mode are
#'   read too, and so is the JSON text itself, told from a path by holding an
#'   opening brace and a double quote.
#' @examples
#' specs <- create_example_DTAColumnSpecCollection()
#' json_file <- tempfile(fileext = ".json")
#' write_columns_to_json(specs, json_file)
#' back <- import_specs_from_json(json_file)
#' names(back@columns)
#' unlink(json_file)
#'
#' @return A DTAColumnSpecCollection object.
import_specs_from_json <- function(file) {
  dta_require_spec_file(file, "JSON")
  text <- dta_json_text(file)
  # An integer past 2^53 is another number as a double: read as its text.
  json <- jsonlite::parse_json(text, bigint_as_char = TRUE)
  dta_refuse_rounded_json(text)
  dta_check_specs_keys(json, "JSON")
  columns <- json[["columns"]]
  if (is.list(columns)) {
    columns <- Map(dta_json_numbers, columns, jsonlite::parse_json(text)[["columns"]])
  }
  rules <- json[["rules"]]
  if (is.list(rules)) {
    rules <- dta_json_open_sides(lapply(rules, dta_json_bounds))
  }
  specs_from_list(columns, rules)
}

# bigint_as_char makes text of an integer past 2^53, and c() then writes every
# other number of its list as text too, with 15 digits. So in a list that also
# holds numbers, such integers are numbers again where a double holds all of
# them, and otherwise the list is refused if a number of it would lose digits.
# A text column keeps the text: it compares what was written. `plain` is the
# same column read without bigint_as_char, where a quoted integer is still text
# and a bare one is not.
dta_json_numbers <- function(column, plain) {
  family <- tryCatch(
    dta_type_family(DTAColumnSpecStructureFactory(column[["type"]], column[["format"]])),
    error = function(e) NA_character_
  )
  if (identical(family, "text")) {
    return(column)
  }
  for (key in intersect(c("values", "examples"), names(column))) {
    values <- dta_flat_members(column[[key]])
    read <- dta_flat_members(plain[[key]])
    if (any(vapply(values, is.numeric, logical(1)))) {
      text <- vapply(values, is.character, logical(1))
      # The plain parse only tells a bare number from quoted digits: jsonlite's
      # reader is not the one that says which double a text is.
      given <- as.character(unlist(values[text]))
      bare <- vapply(read[text], is.numeric, logical(1))
      number <- dta_nearest_double(given)
      if (all(bare & sprintf("%.0f", number) == given)) {
        if (any(text)) {
          values[text] <- as.list(number)
          column[[key]] <- values
        }
      } else if (all(bare)) {
        # No double holds one of these integers, so the list stays text: then
        # no other number of it may need more than the 15 digits that keeps.
        numbers <- unlist(Filter(is.numeric, values))
        kept <- paste0("[", paste(dta_numeric_text(numbers), collapse = ","), "]")
        if (any(jsonlite::parse_json(kept, simplifyVector = TRUE) != numbers)) {
          cli::cli_abort(
            c(
              "Column {.val {column[['id']]}}: {.field {key}} holds a whole number that a numeric value does not hold, beside a number that would be cut to 15 digits.",
              i = "Where they are text, write them all in quotes."
            ),
            class = "dta_spec_number_inexact"
          )
        }
      }
    }
  }
  column
}

# JSON has no infinity, so write_columns_to_json() writes the open side of a range
# rule as the text "Inf" or "-Inf". A bound is always a number, so that text in
# the place of one can mean nothing else.
dta_json_open_sides <- function(rules) {
  lapply(rules, function(rule) {
    if (is.list(rule) && identical(rule[["type"]], "col_range")) {
      for (side in intersect(names(rule), c("min", "max"))) {
        if (identical(rule[[side]], "Inf")) rule[[side]] <- Inf
        if (identical(rule[[side]], "-Inf")) rule[[side]] <- -Inf
      }
    }
    rule
  })
}

# The members of an `in` or `not_in` list of the column `spec` for JSON, whose only
# missing member is `null`. What an NA of a specification built in R selects depends
# on its kind, on the other members and on the column: a logical one (YAML `.na`)
# in a list stands for the text "NA" on a text column, for a missing value on a
# numeric one, for nothing on a date. So the list is written in the form that
# selects the same values as `value` does, and refused when there is none.
dta_json_members <- function(value, spec) {
  members <- unname(as.list(value))
  missing <- vapply(members, function(m) is.atomic(m) && length(m) == 1L && is.na(m), logical(1))
  if (!any(missing)) {
    return(value)
  }
  others <- members[!missing]
  forms <- list(replace(members, missing, list(NULL)), others)
  if (dta_type_family(spec@structure) %in% c("text", NA)) {
    # Any other type would refuse the text "NA" when the file is read.
    forms <- c(forms, list(replace(members, missing, "NA"), c(others, list(NULL, "NA"))))
  }
  probes <- dta_member_probes(others, spec)
  selects <- function(v) {
    lapply(probes, function(x) {
      tryCatch(suppressWarnings(dta_condition_mask(spec@id, "in", v, x)), error = function(e) "refused")
    })
  }
  wanted <- selects(value)
  for (form in forms) {
    if (length(form) > 0L && identical(selects(form), wanted)) {
      return(form)
    }
  }
  cli::cli_abort(
    c(
      "Column {.field {spec@id}}: a condition's list holds an NA that JSON cannot write.",
      i = "It selects nothing, or what it selects depends on the data. Write {.code NULL} (YAML {.code ~}) or {.code NA_character_} for a missing value, {.code \"NA\"} for that text."
    ),
    class = "dta_json_export_error"
  )
}

# Values a column can hold that tell two member lists apart: a missing one, the
# text "NA", and each of `members` as that kind of column holds it. One vector for
# the declared type, one for every kind when none is declared.
dta_member_probes <- function(members, spec) {
  text <- unlist(lapply(members, function(m) if (is.numeric(m)) dta_numeric_text(m) else as.character(m)))
  text <- unique(c(NA, "NA", "TRUE", "FALSE", text))
  time <- function(format) as.POSIXct(text, format = format, tz = "UTC")
  number <- c(dta_cell_number(text), 0, 1)
  # A cell of 2^53 or more has the rule refused beside some operands: such cells
  # are a probe of their own, or one refusal would hide what the others select.
  big <- is.finite(number) & abs(number) >= 2^53
  probes <- list(
    text = text,
    number = number[!big],
    big = number[big],
    logical = c(NA, TRUE, FALSE),
    date = as.Date(text, format = "%Y-%m-%d"),
    datetime = c(time("%Y-%m-%d %H:%M:%S"), time("%Y-%m-%dT%H:%M:%S"), time("%Y-%m-%d")),
    time = structure(as.numeric(as.difftime(text, format = "%H:%M:%S", units = "secs")),
      units = "secs", class = c("hms", "difftime")
    )
  )
  kind <- switch(if (is.null(spec@structure)) "" else spec@structure@type,
    Char = ,
    character = "text",
    Num = ,
    numeric = ,
    Int = ,
    integer = c("number", "big"),
    logical = "logical",
    Date = "date",
    DateTime = ,
    POSIXct = "datetime",
    Time = ,
    hms = "time",
    names(probes)
  )
  probes[kind]
}

# The JSON text of `file`, read once: the text itself, or what a connection, URL
# or path holds, told apart as jsonlite::fromJSON() does.
dta_json_text <- function(file) {
  if (is.character(file) && length(file) == 1L && !jsonlite::validate(file)) {
    if (grepl("^https?://", file, useBytes = TRUE)) {
      file <- url(file, headers = c(Accept = "application/json, text/*, */*"))
    } else if (file.exists(file)) {
      file <- file(file)
    }
  }
  if (!inherits(file, "connection")) {
    return(paste(file, collapse = "\n"))
  }
  if (!isOpen(file)) {
    open(file, "rb")
    on.exit(close(file))
  }
  bytes <- raw()
  while (length(chunk <- readBin(file, raw(), 65536L)) > 0L) {
    bytes <- c(bytes, chunk)
  }
  text <- rawToChar(bytes)
  Encoding(text) <- "UTF-8"
  text
}

# The parser rounds, without a word, a number it does not read as a 64-bit
# integer. The numbers are taken from the text itself, past strings and comments,
# and one a double does not hold is refused.
dta_refuse_rounded_json <- function(text) {
  # A scan that hits PCRE's match limit only warns, and has seen part of the text.
  tokens <- tryCatch(
    regmatches(text, gregexpr(
      "\"(?:[^\"\\\\]++|\\\\.)*+\"|//[^\n]*+|/\\*[\\s\\S]*?\\*/|-?[0-9][0-9.eE+-]*+",
      text,
      perl = TRUE, useBytes = TRUE
    ))[[1]],
    warning = function(w) {
      cli::cli_abort(
        "The numbers of the JSON text could not all be checked: a string or comment in it is too long.",
        class = "dta_spec_number_unchecked"
      )
    }
  )
  numbers <- grep("^[-0-9]", tokens, value = TRUE, useBytes = TRUE)
  # Plain digits within the 64-bit range arrive as written (bigint_as_char).
  int64 <- grepl("^-?[0-9]+$", numbers) & !is.na(suppressWarnings(bit64::as.integer64(numbers)))
  numbers <- numbers[!int64]
  double <- dta_nearest_double(numbers)
  rounded <- ifelse(
    grepl("^-?[0-9]+([.]0*)?$", numbers),
    sub("[.].*", "", numbers) != sprintf("%.0f", double),
    # beside a number near the largest double the writer uses all 17 digits
    is.infinite(double) | (dta_inexact_whole(numbers) & numbers != sprintf("%.17g", double)) |
      (double == 0 & grepl("^[^eE]*[1-9]", numbers))
  )
  if (any(rounded)) {
    cli::cli_abort(
      c(
        "The JSON text writes {.val {unique(numbers[rounded])}}, which a numeric value does not hold as written.",
        i = "Write it in quotes where it is text."
      ),
      class = "dta_spec_number_inexact"
    )
  }
  invisible(NULL)
}

# A range bound is a number, so one read as text for its size is turned back
# into the number where a double holds it, and refused where it does not. Text
# that reads as infinite stays text: only "Inf" and "-Inf" open a side, in
# dta_json_open_sides().
dta_json_bounds <- function(rule) {
  if (!is.list(rule)) {
    cli::cli_abort("Each entry of {.field rules} in a JSON file must be an object.")
  }
  bound <- function(b) {
    number <- if (is.character(b) && length(b) == 1L) dta_nearest_double(b) else NA
    if (!isTRUE(is.finite(number) && abs(number) >= 2^53)) {
      return(b)
    }
    if (dta_inexact_whole(b)) {
      cli::cli_abort(
        "Rule {.val {rule$id}} has the bound {b}, a whole number that a numeric value does not hold exactly.",
        class = "dta_spec_number_inexact"
      )
    }
    number
  }
  for (key in intersect(c("min", "max"), names(rule))) {
    rule[[key]] <- bound(rule[[key]])
  }
  if (is.list(rule[["range"]])) {
    rule[["range"]] <- lapply(rule[["range"]], bound)
  }
  rule
}

# Whether the text of a Nullable cell is one of `words` (lower case), alone or
# with a remark. The forms that are read are listed here and every other one is
# refused, since a refusal is seen and a wrong "yes" is not. After the word:
# nothing, or one of ". ! )"; or a bracket, ", ; :", a full stop before white
# space or a dash before white space, and then a remark that
# * has two letters or digits together,
# * holds nothing but letters, digits, white space and plain punctuation: no
#   slash, bar, underscore, question mark, ellipsis, box or other symbol,
# * has no two dots together and no empty bracket pair,
# * names none of `words` or `others` as a word of its own ("N.A." and "No-go"
#   are none),
# * does not begin with "or" or "oder", does not say that the answer is still
#   open, and holds no text of an unfilled Word form field.
dta_word_nullable_word <- function(text, words, others) {
  space <- "[\\s\\p{Z}]"
  end <- "(?![\\p{L}\\p{N}_])"
  has <- function(expr, x) grepl(expr, x, ignore.case = TRUE, perl = TRUE)
  text <- gsub(paste0("^", space, "+|", space, "+$"), "", text, perl = TRUE)
  answer <- paste0(
    "^(?:", paste(words, collapse = "|"), ")",
    "(?:\\z|[.!)]\\z|", space, "*(?=[(\\[])|", space, "*[,;:]|\\.", space, "+|",
    space, "*[-\u2013\u2014]", space, "+)"
  )
  if (!has(answer, text)) {
    return(FALSE)
  }
  remark <- sub(answer, "", text, ignore.case = TRUE, perl = TRUE)
  if (!nzchar(remark)) {
    return(TRUE)
  }
  # What a remark may hold, not what it may not: a box or a blank still to be
  # filled in has too many spellings to list. Written as R escapes: a pattern
  # with \x{...} above 255 needs a UTF-8 subject.
  plain <- paste0(
    "^[\\p{L}\\p{M}\\p{N}\\s\\p{Z}.,;:!'\"()\\[\\]=<>+%&*#\\-",
    "\u00b0\u00ab\u00bb\u2013\u2014\u2018\u2019\u201a\u201c\u201d\u201e\u2264\u2265]+$"
  )
  choice <- paste0(
    "(?<![\\p{L}\\p{N}])(?:", paste(c(words, others), collapse = "|"), ")",
    "(?![\\p{L}\\p{N}]|[.\\-][\\p{L}\\p{N}])"
  )
  open <- paste0(
    "\\.\\.|\\(", space, "*\\)|\\[", space, "*\\]",
    "|^[(\\[\\s\\p{Z}]*(?:or|oder)", end,
    "|(?<![\\p{L}\\p{N}_])(?:t\\.?b\\.?[acd]",
    "|to", space, "+be", space, "+(?:confirmed|decided|determined|completed|defined|specified)",
    "|undecided|pending|not", space, "+(?:yet", space, "+)?decided",
    "|please", space, "+(?:select|choose|tick|delete|circle)|specify",
    "|(?:select|choose|tick|delete|circle)", space, "+one",
    "|delete", space, "+(?:as|if|where)",
    "|nein|ankreuzen|formcheckbox|formtext|formdropdown",
    "|choose", space, "+an", space, "+item|click", space, "+(?:or", space, "+tap", space, "+)?here)", end
  )
  has("[\\p{L}\\p{N}]{2}", remark) && has(plain, remark) && !has(choice, remark) && !has(open, remark)
}

#' @title Create DTAColumnSpecCollection from DTA Word Document
#' @description
#' Parses a table in a Word document into a DTAColumnSpecCollection. The table
#' layout is the one [export_specs_table()] writes, so a specification can be
#' exported to Word, reviewed there and read back. The table carries each
#' column's id, label, type, format, length, nullable, description, permitted
#' values and pattern. `examples` and `colclass` are not written to it, and
#' rules are not either.
#'
#' A column's permitted values and pattern travel in its Description cell, on
#' lines of their own: `#@values: "A"; "B"` and `#@pattern: ^[A-Z]{3}$`. A
#' value that holds the separator, or a quote or a space at either end, is
#' written in double quotes with any quote inside doubled (`"say ""hi"""`), and
#' read back as typed; `export_specs_table()` refuses a value with a line break,
#' which a one-line marker cannot carry. A permitted value that is a number is
#' written as the first of its roundings to 15, 16 and 17 significant digits
#' that reads back as exactly the same double (`0.1 + 0.2` as
#' `0.30000000000000004`, which is not the number `0.3`; not always the
#' shortest text that reads back), so the text is the number. A `SAS Num`
#' column reads a permitted value with R's `as.numeric()`, the reader of a data
#' file (a CSV or text file), so a number typed into the table and the same text
#' in a data file are the same number. A YAML specification is read by
#' `yaml::read_yaml()`, a JSON one by `jsonlite`, and a SAS7BDAT or XPT file
#' holds binary doubles, so against those the number read from the table can be
#' a neighbour of the one they hold: a specification exported to Word and read
#' back can give another verdict than the one it was made from. The reason is
#' R's parser, which is not correctly rounded. Measured on Windows,
#' `as.numeric()` reads about 1 in 4,000 ordinary decimals (1 in 3,300 to 1 in
#' 5,000 over eight seeded sweeps of 200,000 seven- and eight-digit decimals) as
#' the neighbour of the correctly rounded double, `8.590808`, `5.763849` and
#' `6.701349` among them, and some texts next to a power of two;
#' `yaml::read_yaml()` read all of those decimals correctly rounded. Other
#' platforms and architectures were not measured; R's parser is known to
#' misread some literals on macOS arm64 (test-evaluateRules.R supplies the
#' largest finite double read as `Inf`), which is why the tests build far-out
#' numbers with `exact_double()`/`qa_exact_double()`. That is a known
#' limit, to be removed by
#' a correctly rounded reader of data files, not of the table.
#'
#' The Nullable cell reads as yes when it is `Yes`, `Y` or `True`, and as no when
#' it is `No`, `N` or `False` (any case), alone or followed by a remark, as in
#' `Yes (see note)`, `Yes, if consented` or `No. Not applicable`. The word may
#' be closed by `.`, `!` or `)`. A remark stands in brackets or follows `,`,
#' `;`, `:`, a full stop and white space, or a hyphen or dash and white space;
#' white space alone does not set one off (`Yes mandatory` is refused). It is
#' ignored, but it is read for what would leave the answer open, and such a
#' cell is refused. A remark
#'
#' * has at least two letters or digits together;
#' * holds only letters, digits, white space and the punctuation
#'   `. , ; : ! ' " ( ) [ ] = < > + % & * # -`, the degree sign, typographic
#'   quotes and dashes, and the signs for "at most" and "at least". A slash, a
#'   bar, an underscore, a question mark, an ellipsis, a box or a tick is none
#'   of them;
#' * has no two dots together and no empty bracket pair;
#' * names no `Yes`, `Y`, `True`, `No`, `N` or `False` as a word of its own, so
#'   `Yes (if DTHFL = N)` is refused: write `Yes (if the death flag is not set)`;
#' * does not begin with `or` or `oder`;
#' * holds no `TBA`, `TBC`, `TBD`, `undecided`, `pending`, `not (yet) decided`,
#'   `to be confirmed` (`decided`, `determined`, `completed`, `defined`,
#'   `specified`), `specify`, `please select` (`choose`, `tick`, `delete`,
#'   `circle`), `select one` (`choose`, `tick`, `delete`, `circle`), `delete as`
#'   (`if`, `where`), `Nein` or `ankreuzen`, nor the placeholder of an unfilled
#'   Word form field. A check box or symbol inserted from a symbol font counts
#'   as a symbol.
#'
#' An empty cell leaves it unset; any other text aborts with a
#' `dta_word_import_error` naming the column. That includes `Y / N`, `Yes or
#' No`, `N/A`, `1`, and words that merely begin with a yes or a no word, such as
#' `N.A.`, `y-axis` or `Nothing`. A row
#' whose id cell is empty but that has other cells filled aborts the same way,
#' naming its position below the header row; a wholly empty row is skipped.
#' @importFrom docxtractr docx_extract_all_tbls
#' @importFrom purrr map set_names
#' @importFrom dplyr mutate filter
#' @export
#' @examples
#' specs <- DTAColumnSpecCollection(columns = list(
#'   ARM = DTAColumnSpec(
#'     id = "ARM", label = "Arm", type = "SAS Char", length = 8,
#'     nullable = FALSE, values = c("Placebo", "Active")
#'   ),
#'   VISIT = DTAColumnSpec(
#'     id = "VISIT", label = "Visit", type = "SAS Char", length = 20,
#'     nullable = TRUE, pattern = "^(Screening|Baseline|Week [0-9]+)$"
#'   )
#' ))
#' docx <- tempfile(fileext = ".docx")
#' export_specs_table(specs, file = docx, quiet = TRUE)
#' back <- columns_specs_from_word(docx)
#' back@columns$ARM@values
#' back@columns$VISIT@pattern
#' unlink(docx)
#' @param file Character. Path to the Word document.
#' @param table_position Integer. Index of the table to extract.
#' @param colnames Character vector naming the table's columns, in order. When
#'   left at its default and the table's header row is the one
#'   [export_specs_table()] writes (in either of its two layouts), columns are
#'   matched by their header instead, so the six-column layout without a
#'   Length column is read correctly too. Recognised names: `id`, `label`,
#'   `type`, `length`, `format`, `nullable`, `description`; `id` is required.
#'   An id keeps the plain spaces typed inside it (`STUDY ID` stays
#'   `STUDY ID`); its ends are trimmed and any other whitespace inside it (a
#'   line break, a tab) is dropped.
#'
#'   A description cell may carry markers on their own lines:
#'   \code{#@values: a;b;c} gives the permitted values (separated by
#'   \code{value_sep}) and \code{#@pattern: <regex>} gives a pattern. The
#'   marker lines are removed from the stored description; its other lines are
#'   kept.
#'   A value or a pattern in double quotes is taken as it stands between them,
#'   spaces included, with a doubled quote inside for one quote; unquoted, the
#'   spaces and one quote at either end are dropped. [export_specs_table()]
#'   writes the quotes where they are needed.
#' @param value_sep Character. Separator dividing the values. Default: ";"
#' @return A DTAColumnSpecCollection object without rules: a specification table
#'   holds none, so the rules of the collection it was written from are not in it.
columns_specs_from_word <- function(
  file,
  table_position = 1,
  colnames = c(
    "id",
    "label",
    "type",
    "length",
    "format",
    "nullable",
    "description"
  ),
  value_sep = ";"
) {
  doc <- docxtractr::read_docx(file)
  # A soft line break (Shift+Enter in Word, and what flextable writes for a
  # newline in a cell) is a <w:br/>, which docxtractr drops without a trace, so
  # "#@pattern: ^A$" followed by a second line would read as one run-on line.
  # Write each one as a text node holding a newline before extracting. A tab
  # inside a run (<w:tab/>, which is what flextable writes for a tab in a cell;
  # the tab stops of a paragraph's properties are not content) is dropped the
  # same way, and is read back as a tab.
  if (inherits(doc$docx, "xml_document")) {
    in_tables <- "//*[local-name()='tbl']//"
    breaks <- xml2::xml_find_all(doc$docx, paste0(in_tables, "*[local-name()='br']"))
    tabs <- xml2::xml_find_all(doc$docx, paste0(in_tables, "*[local-name()='r']/*[local-name()='tab']"))
    # A symbol inserted from a symbol font, a check box among them, is a
    # <w:sym/>, dropped too: it keeps its place as a noncharacter, which only
    # the Nullable cell keeps (below), so that a box beside "Yes" is not lost.
    syms <- xml2::xml_find_all(doc$docx, paste0(in_tables, "*[local-name()='r']/*[local-name()='sym']"))
    for (node in c(as.list(breaks), as.list(tabs), as.list(syms))) {
      text <- switch(xml2::xml_name(node),
        br = intToUtf8(10L),
        tab = intToUtf8(9L),
        intToUtf8(0xFDD0L)
      )
      xml2::xml_add_sibling(node, "w:t", text, .where = "after")
      xml2::xml_remove(node)
    }
  }
  tables <- docxtractr::docx_extract_all_tbls(doc, preserve = TRUE)
  if (
    length(table_position) != 1 || !is.numeric(table_position) ||
      is.na(table_position) || table_position != round(table_position) ||
      table_position < 1 || table_position > length(tables)
  ) {
    cli::cli_abort(
      c(
        "{.arg table_position} must be the index of a table in the document.",
        x = "The document holds {length(tables)} table{?s}."
      ),
      class = "dta_word_import_error"
    )
  }
  columns <- as.data.frame(tables[[table_position]], stringsAsFactors = FALSE)

  # The header row export_specs_table() writes, in either of its layouts.
  header_map <- c(
    "variable name" = "id",
    "variable label" = "label",
    "type" = "type",
    "length" = "length",
    "format" = "format",
    "nullable" = "nullable",
    "description" = "description"
  )
  header <- tolower(trimws(gsub("[^A-Za-z]+", " ", names(columns))))
  if (missing(colnames) && length(header) > 0 && all(header %in% names(header_map))) {
    colnames <- unname(header_map[header])
  }
  if (length(colnames) != ncol(columns)) {
    cli::cli_abort(
      c(
        "{.arg colnames} names {length(colnames)} column{?s}, but table {table_position} has {ncol(columns)}.",
        i = "Pass one name per table column, in order."
      ),
      class = "dta_word_import_error"
    )
  }
  if (!"id" %in% colnames) {
    cli::cli_abort("{.arg colnames} must include {.val id}.", class = "dta_word_import_error")
  }
  colnames(columns) <- colnames
  # A symbol-font character stays in the Nullable cell, where it decides
  # whether the cell is filled in; elsewhere it is left out, as it was.
  for (i in seq_along(columns)) {
    kept <- if (colnames[[i]] == "nullable") intToUtf8(0xFFFDL) else ""
    columns[[i]] <- gsub(intToUtf8(0xFDD0L), kept, columns[[i]], fixed = TRUE)
  }

  # docxtractr hands back an empty cell as either "" or NA.
  blank <- function(x) is.na(x) | !nzchar(trimws(x))
  cell <- function(row, name) {
    if (!name %in% names(row)) {
      return(NULL)
    }
    value <- as.character(row[[name]])
    if (length(value) != 1 || blank(value)) NULL else trimws(value)
  }

  # The rest of the line after a tag. Cut at a real line break: the earlier
  # character class `[^\\n]` excluded a backslash and the LETTER n, which cut a
  # pattern such as ^(Screening|Baseline)$ down to ^(Scree.
  tag_line <- function(desc, tag) {
    if (is.null(desc) || !grepl(tag, desc, fixed = TRUE)) {
      return(NULL)
    }
    rest <- substring(desc, regexpr(tag, desc, fixed = TRUE) + nchar(tag))
    line <- trimws(sub("[\r\n].*$", "", rest))
    if (nzchar(line)) line else NULL
  }
  backend_of <- function(x) {
    if (is.null(x)) {
      return(NULL)
    }
    first <- strsplit(x, "[[:space:]]+")[[1]][1]
    if (first %in% `__DTAtools_supported_backends__`) first else NULL
  }

  # A column id is the exact header text, so plain spaces are kept as typed
  # ("Subject ID", "Subject  ID"); the ends are trimmed, and any other
  # whitespace inside a cell (a line break, a tab, a thin or ideographic space:
  # a column id cannot hold them) is dropped, as all whitespace was before.
  # The plain spaces are set aside while the class removes the rest.
  ids <- gsub(" ", "\001", as.character(columns$id), fixed = TRUE)
  ids <- trimws(gsub("\001", " ", gsub("[[:space:]]+", "", ids), fixed = TRUE))
  keep <- which(!blank(ids))
  # A row with no id is dropped only when nothing else is written in it: a
  # filled row whose id cell was forgotten is not a blank row, and importing the
  # table without it would silently drop a column from the specification.
  for (i in setdiff(seq_along(ids), keep)) {
    if (any(!blank(unlist(columns[i, setdiff(names(columns), "id"), drop = FALSE], use.names = FALSE)))) {
      cli::cli_abort(
        c(
          "Row {i} below the header of table {table_position} has no id, but other cells of it are filled.",
          i = "Fill the {.field id} cell of the row, or empty the row."
        ),
        class = "dta_word_import_error"
      )
    }
  }
  column_list <- lapply(keep, function(i) {
    row <- as.list(columns[i, , drop = FALSE])
    description <- cell(row, "description")

    values_line <- tag_line(description, "#@values:")
    values <- if (is.null(values_line)) {
      NULL
    } else {
      dta_word_split_values(values_line, value_sep)
    }
    pattern_line <- tag_line(description, "#@pattern:")
    # Quoted like one permitted value; the line holds no line break, so a
    # separator of one leaves it whole.
    pattern <- if (is.null(pattern_line)) NULL else dta_word_split_values(pattern_line, "\n")
    if (!is.null(description)) {
      # Drop each tag line together with the line break before it.
      description <- trimws(gsub("[\r\n]*#@(values|pattern):[^\r\n]*", "", description))
      if (!nzchar(description)) description <- NULL
    }

    # export_specs_table() writes a format without its backend prefix ("$10.",
    # not "SAS $10."), because the structure stores it that way; the type cell
    # carries the prefix. Restore it from the type, so the table that function
    # writes can be read back.
    type <- cell(row, "type")
    format <- cell(row, "format")
    if (!is.null(format) && is.null(backend_of(format)) && !is.null(backend_of(type))) {
      format <- paste(backend_of(type), format)
    }

    length_cell <- cell(row, "length")
    length_value <- if (is.null(length_cell)) NULL else suppressWarnings(as.numeric(length_cell))
    if (!is.null(length_value) && is.na(length_value)) {
      cli::cli_abort(
        "The Length cell of column {.field {ids[[i]]}} is not a number: {.val {length_cell}}.",
        class = "dta_word_import_error"
      )
    }
    nullable_cell <- cell(row, "nullable")
    # A fixed list of yes words and of no words, each possibly followed by a
    # qualifier ("Yes (if consented)"); any other text is not guessed at,
    # "N/A", "Y/N" and "Y, N" included.
    yes <- c("yes", "y", "true")
    no <- c("no", "n", "false")
    nullable <- if (is.null(nullable_cell)) {
      NULL
    } else if (dta_word_nullable_word(nullable_cell, yes, no)) {
      TRUE
    } else if (dta_word_nullable_word(nullable_cell, no, yes)) {
      FALSE
    } else {
      cli::cli_abort(
        c(
          "The Nullable cell of column {.field {ids[[i]]}} is not a yes or a no: {.val {nullable_cell}}.",
          i = "Write Yes, Y or True, or No, N or False, or leave the cell empty. A remark may follow in brackets or after a comma, colon, full stop or dash, as in 'Yes (see note)', in words and plain punctuation: it must not name Yes, No, Y, N, True or False, and must hold no slash, blank line or box."
        ),
        class = "dta_word_import_error"
      )
    }

    DTAColumnSpec(
      id = ids[[i]],
      label = cell(row, "label"),
      type = type,
      format = format,
      length = length_value,
      nullable = nullable,
      values = values,
      pattern = pattern,
      description = description
    )
  })
  names(column_list) <- ids[keep]

  DTAColumnSpecCollection(columns = column_list)
}


#' @name as_json_schema
#' @importFrom jsonlite toJSON
#' @usage as_json_schema(x, ...)
#' @export
# `inherits = FALSE` scopes this lookup to this package's namespace; without
# it, an attached package exporting a plain function of the same name would
# make this guard skip creating the generic. See `R/00_helpers.R` for the
# full account.
if (!exists("as_json_schema", mode = "function", inherits = FALSE)) {
  as_json_schema <- new_generic("as_json_schema", "DTAColumnSpecCollection")
}
#' @export
method(as_json_schema, DTAColumnSpecCollection) <- function(x, additional_columns = FALSE) {
  if (!isTRUE(additional_columns) && !isFALSE(additional_columns)) {
    cli::cli_abort("{.arg additional_columns} must be {.code TRUE} or {.code FALSE}.")
  }
  if (!additional_columns && any(vapply(x@columns, S7::S7_inherits, logical(1), DTAColumnSpecRowLabel))) {
    cli::cli_warn(
      c(
        "These are the row labels of a matrix, so the schema refuses its data columns.",
        i = "Pass {.code additional_columns = TRUE} to leave them unchecked."
      ),
      class = "dta_schema_data_columns_refused"
    )
  }
  properties <- lapply(x@columns, as_json_schema)

  names(properties) <- names(x)

  if (length(names(x)) == 1) {
    required <- list(names(x))
  } else {
    required <- names(x)
  }

  schema <- list(
    type = "array",
    items = list(type = "object", properties = properties, required = required)
  )
  if (length(properties) > 0) {
    # The data columns of a matrix are declared by the dataset, not by its row
    # labels, so only the caller can have them admitted.
    schema$items$additionalProperties <- additional_columns
  }

  # `digits = NA` is jsonlite's "as many as a double holds" (15 significant
  # digits); its default of 4 decimal places turned a permitted value of
  # 37.12345 into 37.1235 in the schema other tools are told to enforce.
  json_schema <- jsonlite::toJSON(
    schema,
    auto_unbox = TRUE,
    na = "null",
    digits = dta_json_digits(schema)
  )

  # This previously compiled a JSON Schema validator here and discarded it --
  # a full schema compile on every call, for nothing. Validation no longer runs
  # through a JSON Schema validator at all (see R/columnSpecChecks.R); this
  # function's job is serialising a spec collection to JSON Schema for other
  # tools to consume, which is useful in its own right.
  return(json_schema)
}

#' @export
#' @name as.list
#' @usage NULL
method(as.list, DTAColumnSpecCollection) <- function(x, ...) {
  columns <- lapply(x@columns, function(column) {
    as.list(column)
  })

  numeric_columns <- names(Filter(function(s) dta_column_family(s) %in% c("number", "integer"), x@columns))
  rules <- lapply(x@rules, function(rule) {
    dta_rule_dates_written(as.list(rule), numeric_columns)
  })

  return(list(columns = columns, rules = rules))
}

# A date or time operand of a rule built in R, as a file can hold what the
# evaluation compares: the number stored behind it under a numeric column, its
# text under any other. A writer would put one of the two everywhere, or add a
# midnight. The column is the one the operand stands under, in each clause.
# An ordering operator takes a date-time with its offset from UTC. The equality
# operators keep its clock time alone (LIM-127), the text a text cell can equal.
dta_rule_dates_written <- function(rule, numeric_columns) {
  clause <- function(map) {
    Map(function(tests, column) {
      as_number <- column %in% numeric_columns
      if (!is.list(tests)) {
        return(dta_dates_written(tests, as_number))
      }
      for (i in seq_along(tests)) {
        ordering <- isTRUE(names(tests)[i] %in% dta_numeric_condition_operators())
        tests[i] <- list(dta_dates_written(tests[[i]], as_number, zoned = ordering))
      }
      tests
    }, map, names(map))
  }
  for (key in intersect(c("condition", "then"), names(rule))) {
    rule[[key]] <- clause(rule[[key]])
  }
  if (!is.null(rule[["conditions"]])) {
    rule[["conditions"]] <- lapply(rule[["conditions"]], clause)
  }
  rule
}

dta_dates_written <- function(x, as_number, zoned = FALSE) {
  if (inherits(x, c("Date", "POSIXt"))) {
    return(if (as_number) {
      as.numeric(x)
    } else if (zoned && inherits(x, "POSIXt")) {
      dta_zoned_text(x)
    } else {
      as.character(x)
    })
  }
  if (is.list(x)) {
    x[] <- lapply(x, dta_dates_written, as_number, zoned)
  }
  x
}

# A date-time as its clock time and offset from UTC ("2025-01-01 10:00:00+01:00"),
# which is the same instant wherever it is read (dta_zoned_bound()). A fraction
# of a second has the fewest digits that read back as the same number. An offset
# that is no whole number of minutes (local times before about 1900) has no such
# text, so that time is written in UTC.
dta_zoned_text <- function(x) {
  x <- as.POSIXct(x)
  out <- as.character(x)
  held <- is.finite(as.numeric(x))
  seconds <- as.numeric(x)[held]
  whole <- floor(seconds)
  shape <- "%Y-%m-%d %H:%M:%S"
  clock <- format(.POSIXct(whole, tz = attr(x, "tzone")[1L]), shape)
  offset <- as.numeric(as.POSIXct(clock, format = shape, tz = "UTC")) - whole
  offset[offset %% 60 != 0] <- 0
  fraction <- vapply(seq_along(whole), function(i) {
    for (digits in 0:15) {
      text <- sprintf("%.*f", digits, seconds[[i]] - whole[[i]])
      if (whole[[i]] + as.numeric(text) == seconds[[i]]) break
    }
    sub("^0", "", text)
  }, character(1))
  minutes <- abs(offset) / 60
  out[held] <- paste0(
    format(.POSIXct(whole + offset, tz = "UTC"), shape), fraction,
    ifelse(offset < 0, "-", "+"), sprintf("%02d:%02d", as.integer(minutes %/% 60), as.integer(minutes %% 60))
  )
  out
}


#' @title Create Example DTAColumnSpecCollection
#' @description
#' Creates and returns an example DTAColumnSpecCollection object.
#' @importFrom cli cli_abort
#' @param index Integer. Which example to return, 1 or 2.
#'
#' @return An example DTAColumnSpecCollection object.
#' @examples
#' create_example_DTAColumnSpecCollection()
#' @export
create_example_DTAColumnSpecCollection <- function(index = 1) {
  if (length(index) != 1L) {
    cli::cli_abort(
      "{.arg index} must be a single value, not length {length(index)}.",
      class = "dta_example_index_invalid"
    )
  }
  col1 <- create_example_DTAColumnSpec(1)
  col2 <- create_example_DTAColumnSpec(2)
  col3 <- create_example_DTAColumnSpec(3)
  col4 <- create_example_DTAColumnSpec(4)
  col5 <- create_example_DTAColumnSpec(5)

  switch(as.character(index),
    `1` = {
      example_rules <- list()
      DTAColumnSpecCollection(
        columns = setNames(
          list(col1, col2, col3, col4),
          c(col1@id, col2@id, col3@id, col4@id)
        ),
        rules = example_rules
      )
    },
    `2` = {
      example_rules <- list()
      DTAColumnSpecCollection(
        columns = setNames(
          list(col1, col2, col3, col5),
          c(col1@id, col2@id, col3@id, col5@id)
        ),
        rules = example_rules
      )
    },
    cli::cli_abort("No example available for the provided index.")
  )
}


# The magnitude above which a double's 15-digit text no longer reads back (it is
# above the largest double): 1.797693134862315e308, halfway between the 15-digit
# text and the double, written as a product so that no parser is involved.
dta_double_max_digits15 <- .Machine$double.xmax * (1 - 4e-16)

# The `digits` jsonlite is given for a specification: 15 significant digits
# (NA), or 17 when a number is above the magnitude whose 15-digit text overflows,
# where jsonlite's own text would read back as Inf. jsonlite takes one value for
# the whole file, so such a specification is written with 17 digits throughout.
dta_json_digits <- function(x) {
  big <- function(v) {
    if (is.list(v)) {
      any(vapply(v, big, logical(1)))
    } else {
      # abs() of a 64-bit integer compared with a double is NA.
      is.numeric(v) && !inherits(v, "integer64") && any(abs(v) > dta_double_max_digits15 & is.finite(v))
    }
  }
  if (big(x)) I(17) else NA
}

# How write_columns_to_yaml() writes a double: the shortest decimal text of at
# most 15 significant digits, spelled as a YAML float. yaml's own default stops
# at 7 significant digits (0.123456789012345 becomes 0.1234568), and raising its
# `precision` does not help: past the digits a double can hold it prints the
# binary expansion (1234567.89 becomes 1234567.889999999897555 at 15). 15 is the
# most digits that every decimal reads back from unchanged (DBL_DIG), so any
# bound a person typed survives. A whole number keeps a ".0", and an exponent a
# ".0" before the `e`, because the YAML reader takes "100" as an integer and
# "1e-07" as text. The non-finite values are spelled as yaml spells them. The
# few doubles above 1.797693134862315e308 (the largest is the largest finite
# double) are written with 17 digits: their 15-digit text is above the largest
# double, and reads back as NA.
dta_yaml_number <- function(x) {
  text <- vapply(x, function(v) {
    if (is.nan(v)) {
      return(".nan")
    }
    if (is.na(v)) {
      return(".na.real")
    }
    if (is.infinite(v)) {
      return(if (v > 0) ".inf" else "-.inf")
    }
    s <- format(v, digits = if (abs(v) > dta_double_max_digits15) 17 else 15, trim = TRUE)
    if (grepl("e", s, fixed = TRUE)) {
      sub("^([^.e]+)e", "\\1.0e", s)
    } else if (grepl(".", s, fixed = TRUE)) {
      s
    } else {
      paste0(s, ".0")
    }
  }, character(1))
  structure(text, class = "verbatim")
}

# A 64-bit integer a specification still holds is past 2^53
# (dta_without_int64()). YAML reads such a number as missing and jsonlite rounds
# it, so a specification file cannot carry it and none is written.
dta_refuse_unwritable <- function(spec) {
  if (dta_holds_int64(spec)) {
    cli::cli_abort(
      "The specification holds a 64-bit integer past 2^53, which a specification file cannot carry exactly.",
      class = "dta_spec_number_not_writable"
    )
  }
  invisible(spec)
}

#' @title Write DTAColumnSpecCollection to YAML File
#' @description
#' This function writes a DTAColumnSpecCollection object to a YAML file.
#'
#' A number is written with up to 15 significant digits, so a permitted value
#' or a range bound that has no more digits than that (`0.123456789012345`) is
#' read back unchanged. A number above `1.797693134862315e308` (the largest
#' finite double included) is written with 17 digits.
#'
#' A date or date-time in a rule built in R is written as text, and under a
#' numeric column as its number. For \code{greater}, \code{less},
#' \code{greater_equal}, \code{less_equal}, \code{min}, \code{max} and
#' \code{range} a date-time is written with its offset from UTC
#' (\code{2025-01-01 10:00:00+01:00}), so it is the same instant wherever the
#' file is read. For \code{equals}, \code{not_equals}, \code{in} and
#' \code{not_in} the text holds no time zone: in data that holds date-times it
#' is read back as a clock time in the time zone of the data, and where the data
#' states none, in that of the session. Give such a date-time in that time zone,
#' or the file means another instant.
#' @importFrom yaml write_yaml
#' @export
#'
#' @param columns An object of class DTAColumnSpecCollection.
#' @param file Character. Path to the YAML file to write the specifications to.
#' @return NULL. The function writes the DTAColumnSpecCollection to a YAML file.
#' @examples
#' columns <- create_example_DTAColumnSpecCollection()
#' out_file <- tempfile(fileext = ".yaml")
#' write_columns_to_yaml(columns, out_file)
#' unlink(out_file)
write_columns_to_yaml <- function(
  columns,
  file
) {
  spec <- as.list(columns)
  dta_refuse_unwritable(spec)
  yaml::write_yaml(
    spec,
    file,
    handlers = list(numeric = dta_yaml_number)
  )
}

#' @title Write DTAColumnSpecCollection to JSON File
#' @description
#' This function writes a DTAColumnSpecCollection object to a JSON file.
#'
#' A number is written with up to 15 significant digits, so a permitted value
#' or a range bound that has no more digits than that (`0.123456789012345`) is
#' read back unchanged. A specification holding a number above
#' `1.797693134862315e308` (the largest finite double included) is written with
#' 17 digits throughout.
#'
#' The open side of a range rule (\code{-Inf} or \code{Inf}) is written as the
#' text \code{"-Inf"} or \code{"Inf"}, and a member of a condition's \code{in} or
#' \code{not_in} list that matches a missing value as \code{null}. A logical
#' \code{NA} inside a list (YAML \code{.na}) does not match one on every column:
#' on a text column it is compared, and written, as the text \code{"NA"}; on a
#' logical, date or time column it matches nothing and is left out. A list
#' that JSON cannot write so that it selects the same values is an error of class
#' \code{dta_json_export_error}: one that matches nothing at all for that reason,
#' or one with an \code{NA} on a column without a type, where what it matches
#' depends on the data. Write \code{NULL} (YAML \code{~}) for a missing
#' value.
#'
#' A date or date-time in a rule built in R is written as text, and under a
#' numeric column as its number. For \code{greater}, \code{less},
#' \code{greater_equal}, \code{less_equal}, \code{min}, \code{max} and
#' \code{range} a date-time is written with its offset from UTC
#' (\code{2025-01-01 10:00:00+01:00}), so it is the same instant wherever the
#' file is read. For \code{equals}, \code{not_equals}, \code{in} and
#' \code{not_in} the text holds no time zone: in data that holds date-times it
#' is read back as a clock time in the time zone of the data, and where the data
#' states none, in that of the session. Give such a date-time in that time zone,
#' or the file means another instant.
#' @importFrom jsonlite write_json
#' @export
#'
#' @param columns An object of class DTAColumnSpecCollection.
#' @param file Character. Path to the JSON file to write the specifications to.
#' @param pretty Logical. Whether to pretty-print the JSON. Default is TRUE.
#' @return NULL. The function writes the DTAColumnSpecCollection to a JSON file;
#'   read it back with \code{\link{import_specs_from_json}}.
#' @examples
#' columns <- create_example_DTAColumnSpecCollection()
#' out_file <- tempfile(fileext = ".json")
#' write_columns_to_json(columns, out_file)
#' unlink(out_file)
write_columns_to_json <- function(
  columns,
  file,
  pretty = TRUE
) {
  # jsonlite writes an unset (NULL) property as `{}`, which reads back as an
  # empty list that the typed properties reject. Omit unset properties, as the
  # YAML output does; as.list() itself is left alone. A NULL member of a sequence
  # is no unset property: it is the missing value of `in: [x, ~]`, written `null`.
  # `column` is the key `x` stands under, which for a condition is its column.
  drop_unset <- function(x, column = "") {
    if (!is.list(x)) {
      return(x)
    }
    if (is.null(names(x))) {
      return(lapply(x, drop_unset))
    }
    x <- x[!vapply(x, is.null, logical(1))]
    for (op in intersect(names(x), c("in", "not_in"))) {
      x[[op]] <- dta_json_members(x[[op]], columns@columns[[column]])
    }
    x[] <- Map(drop_unset, x, names(x))
    x
  }
  spec <- drop_unset(as.list(columns))
  dta_refuse_unwritable(spec)
  jsonlite::write_json(
    spec,
    path = file,
    pretty = pretty,
    auto_unbox = TRUE,
    null = "null",
    digits = dta_json_digits(spec)
  )
}
