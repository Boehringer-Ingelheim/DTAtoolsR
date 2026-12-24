#' @title Generate table containing all DTA column specs
#' @description
#' This function takes a DTAColumnSpecCollection and generates a Word document containing a table with the DTA columns specs.
#' A permitted value that is a number is written as the first of its roundings
#' to 15, 16 and 17 significant digits that reads back as exactly the same
#' double (not always the shortest text that reads back), in plain digits up to
#' 25 characters, so the text is the number. [columns_specs_from_word()] reads it
#' with R's `as.numeric()`, the reader of a data file, so a number typed into the
#' table and the same text in a data file are the same number; see there for
#' what that reader gets wrong and for the readers of the other inputs. The
#' Length cell is written in plain digits (`1000`, not `1,000`).
#'
#' The table holds the columns only: the rules of the collection are not written,
#' and [columns_specs_from_word()] returns a collection without rules. Write the
#' specification with [write_columns_to_yaml()] or [write_columns_to_json()] to
#' keep them, or the whole agreement with [write_dta()], which lists them.
#'
#' The permitted values and the pattern stand in the Description cell, on lines
#' that start with `#@values:` and `#@pattern:`. A value or pattern that the
#' reader would otherwise change (a quote or a space at an end, a semicolon in a
#' value) is written in double quotes. One that holds a line break or a character
#' Word cannot hold, and a column with a value or a pattern whose own texts hold
#' `#@values:` or `#@pattern:`, is an error of class `dta_word_export_error`.
#' @importFrom yaml read_yaml
#' @importFrom dplyr any_of everything where
#' @importFrom cli cli_alert_success cli_abort
#' @importFrom magrittr %>%
#' @importFrom flextable flextable font bold bg width border_outer border_inner align padding valign save_as_docx
#' @param DTAColumnSpecCollection A DTAColumnSpecCollection object containing
#'   column specifications.
#' @param file Character. The name of the output Word file in which the DTA Spec Table shall be written. Default is "dta_spec_table.docx".
#' @param overwrite Logical. Whether to overwrite an existing `file`; if
#'   `FALSE` (the default) an existing file is an error.
#' @param colnames Character vector of column names for the table. Only two
#'   values are accepted, otherwise the function aborts: the default
#'   `c("Variable Name", "Variable Label", "Type", "Length", "Format",
#'   "Nullable", "Description")`, or the same without `"Length"`.
#' @param quiet Logical. If TRUE, suppresses console output. Default is FALSE.
#' @return Invisibly, the flextable that was saved to `file`.
#' @export
#' @examples
#' specs <- create_example_DTAColumnSpecCollection()
#' out <- tempfile(fileext = ".docx")
#' export_specs_table(specs, file = out, quiet = TRUE)
#' file.exists(out)
#' unlink(out)
export_specs_table <- function(
  DTAColumnSpecCollection,
  file = "dta_spec_table.docx",
  overwrite = FALSE,
  colnames = c(
    "Variable Name",
    "Variable Label",
    "Type",
    "Length",
    "Format",
    "Nullable",
    "Description"
  ),
  quiet = FALSE
) {
  if (!inherits(DTAColumnSpecCollection, "DTAtools::DTAColumnSpecCollection")) {
    cli::cli_abort("'DTAColumnSpecCollection' must be a DTAColumnSpecCollection object.")
  }

  specs <- DTAColumnSpecCollection@columns
  if (length(specs) == 0) {
    cli::cli_abort("'DTAColumnSpecCollection' has no columns to export.")
  }

  get_spec_type <- function(spec) {
    structure <- spec@structure
    if (is.null(structure) || is.null(structure@type)) {
      return(NA_character_)
    }
    if (!is.null(structure@backend) && nzchar(structure@backend)) {
      return(paste(structure@backend, structure@type))
    }
    structure@type
  }

  get_spec_format <- function(spec) {
    structure <- spec@structure
    if (is.null(structure) || is.null(structure@format)) {
      return(NA_character_)
    }
    # Carry the backend prefix, mirroring get_spec_type(), so the cell reads
    # back through DTAColumnSpecStructureFactory().
    if (!is.null(structure@backend) && nzchar(structure@backend)) {
      return(paste(structure@backend, structure@format))
    }
    as.character(structure@format)
  }

  get_spec_length <- function(spec) {
    structure <- spec@structure
    if (is.null(structure) || is.null(structure@length)) {
      return(NA_character_)
    }
    # Text, not a number: flextable writes the number 1000 as "1,000", which the
    # reader does not take for a length.
    dta_display_number(as.numeric(structure@length))
  }

  get_spec_description <- function(spec) {
    desc <- if (!is.null(spec@description)) spec@description else ""
    values <- spec@values
    pattern <- spec@pattern

    if (!is.null(values)) {
      value_line <- paste0(
        "\n#@values: ",
        paste(dta_word_quote_values(unlist(values), spec@id), collapse = "; ")
      )
      desc <- paste(desc, value_line, sep = "\n")
    }

    if (!is.null(pattern)) {
      pattern_line <- paste0("\n#@pattern: ", dta_word_quote_values(pattern, spec@id, what = "pattern"))
      desc <- paste(desc, pattern_line, sep = "\n")
    }

    # The reader finds a marker wherever it stands in the cell, so one inside
    # the column's own texts would be read as a constraint, or hide the real one.
    if (any(grepl("#@(values|pattern):", c(spec@description, unlist(values), pattern)))) {
      cli::cli_abort(
        c(
          "The description, a permitted value or the pattern of column {.field {spec@id}} holds {.val #@values:} or {.val #@pattern:}.",
          x = "These mark a column's constraints in its Description cell, so the cell could not be read back.",
          i = "Remove that text from the column."
        ),
        class = "dta_word_export_error"
      )
    }

    desc
  }

  df <- data.frame(
    `Variable Name` = sapply(specs, function(spec) spec@id),
    `Variable Label` = sapply(specs, function(spec) {
      if (is.null(spec@label)) NA_character_ else as.character(spec@label)
    }),
    `Type` = sapply(specs, get_spec_type),
    `Format` = sapply(specs, get_spec_format),
    `Length` = sapply(specs, get_spec_length),
    `Nullable` = sapply(specs, function(x) {
      if (is.null(x@nullable)) NA else ifelse(x@nullable, "Yes", "No")
    }),
    `Description` = sapply(specs, get_spec_description),
    check.names = FALSE
  )

  if (
    identical(
      as.character(colnames),
      c(
        "Variable Name",
        "Variable Label",
        "Type",
        "Format",
        "Nullable",
        "Description"
      )
    )
  ) {
    # Subset to the requested columns (as the 7-name branch does). Without this
    # the excluded "Length" column survived into the table and the j = 1..6
    # widths below were applied to a 7-column flextable.
    df <- df %>%
      dplyr::select(dplyr::any_of(colnames))

    ft <- flextable::flextable(df) %>%
      flextable::font(fontname = "Times New Roman", part = "all") %>%
      flextable::bold(part = "header") %>%
      flextable::bg(i = 1, j = NULL, bg = "grey", part = "header") %>%
      flextable::fontsize(size = 11, part = "all") %>%
      flextable::width(j = 1, width = 2.21 / 2.54) %>%
      flextable::width(j = 2, width = 2.28 / 2.54) %>%
      flextable::width(j = 3, width = 0.88 / 2.54) %>%
      flextable::width(j = 4, width = 0.89 / 2.54) %>%
      flextable::width(j = 5, width = 0.88 / 2.54) %>%
      flextable::width(j = 6, width = 9.75 / 2.5) %>%
      flextable::border_outer(part = "all") %>%
      flextable::border_inner(part = "all") %>%
      flextable::align(i = 1, j = NULL, align = "center", part = "header") %>%
      flextable::align(align = "left", part = "body") %>%
      flextable::padding(padding = 1, part = "all") %>%
      flextable::valign(part = "body", valign = "top")
  } else if (
    identical(
      as.character(colnames),
      c(
        "Variable Name",
        "Variable Label",
        "Type",
        "Length",
        "Format",
        "Nullable",
        "Description"
      )
    )
  ) {
    df <- df %>%
      dplyr::select(dplyr::any_of(colnames))

    ft <- flextable::flextable(df) %>%
      flextable::font(fontname = "Times New Roman", part = "all") %>%
      flextable::bold(part = "header") %>%
      flextable::bg(i = 1, j = NULL, bg = "grey", part = "header") %>%
      flextable::fontsize(size = 9, part = "all") %>%
      flextable::width(j = 1, width = 1.99 / 2.54) %>%
      flextable::width(j = 2, width = 2.5 / 2.54) %>%
      flextable::width(j = 3, width = 1 / 2.54) %>%
      flextable::width(j = 4, width = 0.75 / 2.54) %>%
      flextable::width(j = 5, width = 0.75 / 2.54) %>%
      flextable::width(j = 6, width = 0.75 / 2.54) %>%
      flextable::width(j = 7, width = 9.5 / 2.5) %>%
      flextable::border_outer(part = "all") %>%
      flextable::border_inner(part = "all") %>%
      flextable::align(i = 1, j = NULL, align = "left", part = "header") %>%
      flextable::align(align = "left", part = "body") %>%
      flextable::padding(padding = 1, part = "all") %>%
      flextable::valign(part = "body", valign = "top")
  } else {
    cli::cli_abort(c(
      "colnames not supported!",
      x = "Specify one of these two: ",
      i = 'c("Variable Name", "Variable Label", "Type",
      "Length", "Format", "Nullable", "Description")',
      i = 'c("Variable Name", "Variable Label",
      "Type", "Format", "Nullable", "Description")'
    ))
  }
  if (file.exists(file) && !overwrite) {
    cli::cli_abort(c(
      "File exists!",
      i = "Specify 'overwrite = TRUE' to overwrite the current file."
    ))
  } else {
    .dta_write_staged(file, function(stage) flextable::save_as_docx(ft, path = stage))
    if (!isTRUE(quiet)) {
      cli::cli_alert_success(
        "Table has been written to {file} successfully."
      )
    }
  }

  invisible(ft)
}

#' @title Generate table containing all potential values of a column
#' @description
#' This function takes all values defined in a column and writes a Word table
#' containing those values. Can be copied into the DTA
#' @importFrom yaml read_yaml
#' @importFrom magrittr %>%
#' @importFrom cli cli_alert_success cli_abort
#' @importFrom flextable flextable font bold bg italic border_outer border_inner align padding valign save_as_docx
#' @param DTAColumnSpecCollection A DTAColumnSpecCollection object containing
#'   column specifications.
#' @param file Character. The name of the word file, to which the table shall be written. Default is "column_value_table.docx".
#' @param id Character. The id of the column for which a table with all its values shall be generated.
#' @param quiet Logical. If TRUE, suppresses console output. Default is FALSE.
#' @param overwrite Logical. If FALSE (default), an existing `file` is not replaced and an error is raised.
#' @return Invisibly, the data.frame of values that was written to `file`.
#' @export
#' @examples
#' specs <- create_example_DTAColumnSpecCollection()
#' out <- tempfile(fileext = ".docx")
#' export_column_value_table(specs, file = out, id = "STUDYID", quiet = TRUE)
#' file.exists(out)
#' unlink(out)
export_column_value_table <- function(
  DTAColumnSpecCollection,
  file = "column_value_table.docx",
  id,
  quiet = FALSE,
  overwrite = FALSE
) {
  if (!inherits(DTAColumnSpecCollection, "DTAtools::DTAColumnSpecCollection")) {
    cli::cli_abort("'DTAColumnSpecCollection' must be a DTAColumnSpecCollection object.")
  }

  # get values from column within DTAColumnSpecCollection
  specs <- DTAColumnSpecCollection@columns[[id]]

  if (is.null(specs)) {
    cli::cli_abort("No column named {.val {id}} found in the column spec collection.")
  }

  if (length(specs@values) == 0) {
    cli::cli_abort(
      "Column {.val {id}} has no {.field values} defined; there is nothing to export."
    )
  }

  if (file.exists(file) && !overwrite) {
    cli::cli_abort(c(
      "File exists!",
      i = "Specify 'overwrite = TRUE' to overwrite the current file."
    ))
  }

  df <- data.frame(id = specs@values)
  colnames(df) <- id

  # Add a table with the specified format
  ft <- flextable::flextable(df) %>%
    flextable::font(fontname = "Times New Roman", part = "all") %>%
    flextable::italic(part = "all") %>%
    flextable::bold(part = "header") %>%
    flextable::bg(i = 1, j = NULL, bg = "grey", part = "header") %>%
    flextable::fontsize(size = 11, part = "all") %>%
    flextable::border_outer(part = "all") %>%
    flextable::border_inner(part = "all") %>%
    flextable::align(align = "left", part = "all") %>%
    flextable::padding(padding = 5, part = "all") %>%
    flextable::valign(part = "body", valign = "top")
  .dta_write_staged(file, function(stage) flextable::save_as_docx(ft, path = stage))

  if (!isTRUE(quiet)) {
    cli::cli_alert_success(
      "Table has been written to {.file {file}} successfully."
    )
  }
  invisible(df)
}

#' Write Metadata to File
#' @description Writes metadata (MD5 checksum, number of rows and columns) to a separate `.md5` sidecar file.
#' @param file Path to the input data file.
#' @param table A data.frame that was written to the file.
#' @param write_to_file Logical. Whether to write information to an additional file.
#' @param quiet Logical. If TRUE, suppresses console output. Default is FALSE.
#' @return Invisibly returns a list with `md5sum`, `n_rows`, and `n_cols`.
#' @importFrom cli cli_alert_info cli_abort
#' @importFrom tools md5sum
#' @keywords internal
write_metadata <- function(file, table, write_to_file, quiet = FALSE) {
  if (!file.exists(file)) {
    cli::cli_abort("File does not exist: {file}")
  }

  # Calculate metadata
  checksum <- unname(tools::md5sum(file))
  n_rows <- nrow(table)
  n_cols <- ncol(table)

  if (!isTRUE(quiet)) {
    cli::cli_alert_info("md5sum: {checksum}")
    cli::cli_alert_info("Number of Columns: {n_cols}")
    cli::cli_alert_info("Number of Rows: {n_rows}")
  }

  if (write_to_file) {
    # Format metadata lines
    metadata_lines <- c(
      paste0("md5sum: ", checksum),
      paste0("Number of Columns: ", n_cols),
      paste0("Number of Rows: ", n_rows)
    )

    # Define metadata file path
    metadata_file <- paste0(file, ".md5")

    # Write metadata to separate file
    writeLines(metadata_lines, metadata_file, useBytes = TRUE)

    if (!isTRUE(quiet)) {
      cli::cli_alert_info("Metadata written to {.file {metadata_file}}")
    }
  }

  invisible(list(
    md5sum = checksum,
    n_rows = n_rows,
    n_cols = n_cols
  ))
}


# The permitted values of a column travel in a Word cell as `#@values: a; b; c`.
# A value that holds the separator, or that the reader would strip of a pair of
# quotes or trim (a quote or a space at either end), is written in double quotes
# with a quote inside doubled, so what is read back is what was written. A line
# break cannot sit on a tag line at all, and a control character other than the
# tab (a form feed, say), or U+FFFE or U+FFFF, cannot be written into a Word
# document: all are refused. A number is written by dta_display_number().
# A pattern (`what = "pattern"`) is quoted the same way, but is alone on its line,
# so a semicolon in it separates nothing.
dta_word_quote_values <- function(values, id, what = "permitted value") {
  values <- if (is.numeric(values)) dta_display_number(values) else as.character(values)
  if (any(grepl("[\r\n]", values))) {
    cli::cli_abort(
      c(
        "A {what} of column {.field {id}} holds a line break.",
        x = "A Word cell carries the {what}s of a column on one line, so it cannot be written and read back.",
        i = "Remove the line break from the {what}."
      ),
      class = "dta_word_export_error"
    )
  }
  # The two noncharacters go in as the characters themselves, which makes the
  # pattern UTF-8: "\x{FFFE}" is refused by PCRE when every string is ASCII.
  unwritable <- paste0("[\\x01-\\x08\\x0b\\x0c\\x0e-\\x1f", intToUtf8(c(0xFFFEL, 0xFFFFL)), "]")
  control <- regmatches(values, regexpr(unwritable, values, perl = TRUE))
  if (length(control) > 0L) {
    code <- sprintf("U+%04X", utf8ToInt(control[[1L]]))
    cli::cli_abort(
      c(
        "A {what} of column {.field {id}} holds the character {code}, which a Word document cannot hold.",
        x = "The {what} could not be written and read back.",
        i = "Remove that character from the {what}."
      ),
      class = "dta_word_export_error"
    )
  }
  # What the reader makes of the value when it is not quoted (see
  # dta_word_split_values()): white space of every kind dropped before it, the
  # usual blanks after it, one quote at either end.
  plain <- gsub("^[\"']|[\"']$", "", trimws(sub("^[[:space:]]+", "", values)))
  needs_quotes <- !nzchar(values) | values != plain |
    (what != "pattern" & grepl(";", values, fixed = TRUE))
  values[needs_quotes] <- paste0("\"", gsub("\"", "\"\"", values[needs_quotes], fixed = TRUE), "\"")
  values
}

# The inverse of dta_word_quote_values(), for the text after `#@values:`. A token
# that opens with a double quote runs to its closing quote, which must be
# followed by the separator or the end; it is kept as typed, a doubled quote
# being one quote. Any other token is trimmed and loses one pair of surrounding
# quotes, as it always did. Like strsplit(), a separator at the very end adds no
# empty token.
dta_word_split_values <- function(line, sep = ";") {
  plain <- function(text) gsub("^[\"']|[\"']$", "", trimws(text))
  pieces <- strsplit(line, sep, fixed = TRUE)[[1]]
  lead <- sub("^[[:space:]]+", "", pieces)
  tokens <- plain(lead)
  # Without a double quote there is nothing to read as quoted.
  opens <- which(startsWith(lead, "\""))
  if (length(opens) == 0L) {
    return(tokens)
  }
  # A quoted token runs to the first quote that is not half of a doubled pair,
  # which may lie in a later piece (the token holds the separator). Where that
  # quote is, in every piece, is worked out once for all of them: a list of
  # thousands of values with one quoted among them costs one pass, not a copy
  # of the rest of the line per token.
  run_open <- attr(regexpr("^\"(?:[^\"]|\"\")*", lead, perl = TRUE), "match.length")
  run_in <- attr(regexpr("^(?:[^\"]|\"\")*", pieces, perl = TRUE), "match.length")
  closing <- which(run_in < nchar(pieces))
  keep <- rep(TRUE, length(pieces))
  free_from <- 1L
  for (k in opens) {
    if (k < free_from) {
      next
    }
    if (run_open[[k]] < nchar(lead[[k]])) {
      last <- k
      inner <- substr(lead[[k]], 2L, run_open[[k]])
      after <- substring(lead[[k]], run_open[[k]] + 2L)
    } else {
      last <- closing[findInterval(k, closing) + 1L]
      if (is.na(last)) {
        next # never closed: the piece stays a plain token
      }
      between <- if (last > k + 1L) pieces[(k + 1L):(last - 1L)] else character(0)
      inner <- paste(
        c(substring(lead[[k]], 2L), between, substr(pieces[[last]], 1L, run_in[[last]])),
        collapse = sep
      )
      after <- substring(pieces[[last]], run_in[[last]] + 2L)
    }
    # The closing quote must end the token: only blanks may follow it, up to
    # the next separator.
    if (grepl("^[[:space:]]*$", after, perl = TRUE)) {
      tokens[[k]] <- gsub("\"\"", "\"", inner, fixed = TRUE)
      if (last > k) {
        keep[(k + 1L):last] <- FALSE
      }
      free_from <- last + 1L
    }
  }
  tokens[keep]
}
