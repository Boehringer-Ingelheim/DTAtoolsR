#' @title DTAMetaData Class
#' @description This class holds comprehensive metadata information for Data Transfer Agreements,
#' including study identity, ordered agreement sections, version history,
#' transmission details, error handling, and contact information.
#' @import S7
#' @export
#'
#' @param title title (optional; a DTA may carry datasets without metadata)
#' @param version current version string
#' @param date current date
#' @param header header/organization name
#' @param version_history list of version records; each record must be a list with
#'   exactly:
#'   \itemize{
#'     \item \code{version}: version string (e.g. "1.0")
#'     \item \code{date}: Date object for this version; a character string
#'       \code{"YYYY-MM-DD"}, as loaded from YAML, is also read as a date
#'     \item \code{changes}: one or more non-empty character descriptions (a
#'       character vector or list of strings) of what was changed in this version
#'   }
#' @param receiver list with \code{affiliation} (\code{name}, \code{address},
#'   \code{country}) and \code{contacts} (authorized to request corrections), an
#'   unnamed list of contacts. A contact accepts \code{name}, \code{role},
#'   \code{email}, \code{phone}, \code{department}, \code{address},
#'   \code{company}, \code{signature}, \code{reviewer} and \code{backup}.
#' @param supplier list with affiliation and contacts, as \code{receiver}
#' @param transmission list with \code{type}, \code{frequency},
#'   \code{notification}, \code{test_upload}, \code{blinded_transfer},
#'   \code{date_first_transfer}, \code{date_last_transfer} and the optional text
#'   fields \code{extent}, \code{scope}, \code{packaging}, \code{security},
#'   \code{checksum}, \code{test_requirements} and
#'   \code{blinding_requirements}, which must each be a single non-\code{NA}
#'   character string; blank strings are allowed for drafts.
#' @param error_handling character description of error handling procedures
#' @param authorized_for_corrections character or list indicating BI contact(s)
#'   authorized to request corrections; a contact given as a list accepts the
#'   keys of a contact above
#' @param template A machine-owned provenance record written by the template
#'   engine that generated this document, e.g. \code{list(id = "...", version = "...")}.
#'   Never set by a specification author. When non-empty, \code{id} and
#'   \code{version} are each required to be a single non-empty character.
#' @param study Optional named list containing \code{id} and/or
#'   \code{protocol_id}. Each supplied value must be a single non-\code{NA},
#'   nonblank character string. Unknown, duplicate, or unnamed fields are
#'   rejected. Study identity is independent of \code{header} and imposes no
#'   dataset constraints.
#' @param sections Ordered named list of agreement section records, serialized
#'   as a YAML mapping. Names must be unique identifiers matching
#'   \code{^[A-Za-z][A-Za-z0-9_]*$}. Each record contains exactly \code{title}
#'   (a single non-\code{NA}, nonblank character string) and \code{text}
#'   (a single non-\code{NA} character string, which may be blank for a draft).
#'   Section order and text are preserved, without an executable Markdown or
#'   HTML contract. Empty \code{study} and \code{sections} lists are omitted
#'   from list and YAML serialization.
#' @param dtatools_version The DTAtools release that last wrote this
#'   specification as YAML, e.g. \code{"0.29.0"}. Machine-owned: the Shiny app
#'   records it each time it saves the document, replacing any earlier value, and
#'   a specification author never sets it. Optional: a file the app has not
#'   saved has none. Must be a single version string of integers separated by
#'   \code{.} or \code{-}. The package API alone (\code{as.list()} with
#'   \code{yaml::write_yaml()}) writes whatever value the object holds and does
#'   not stamp one.
#' @return An object of class DTAMetaData.
#'
#' @details
#' The keys of the nested mappings above are closed, at construction and on every
#' later assignment: any other key, an abbreviated one included, is an error of
#' class \code{dta_metadata_unknown_key}; a value that is not the mapping or list
#' expected there one of class \code{dta_metadata_invalid_shape}; and a key
#' written twice one of class \code{dta_duplicate_key}. The messages name keys,
#' never values.
#'
#' Date-valued metadata fields (\code{date}, \code{transmission$date_first_transfer}
#' and \code{transmission$date_last_transfer}) may be supplied as strings. A string
#' that is exactly an ISO date becomes a \code{Date}.
#'
#' \code{transmission$date_first_transfer} and \code{transmission$date_last_transfer}
#' are untyped list elements, so a string that has no ISO date at its start
#' (\code{"after approval"}, \code{"2 weeks after approval"},
#' \code{"final transfer by 2026-12-31"}) is a legitimate free-text phrase and is
#' kept verbatim as character.
#'
#' \code{date}, in contrast, is declared \code{Date}-typed (see the \code{date}
#' property) and cannot hold a phrase: a string with no ISO date at its start
#' cannot be represented and becomes \code{NA}, the same coercion \code{as.Date()}
#' would perform. Unlike the transmission fields, that loss is recorded as an
#' import issue in \code{@import_issues}, carrying the original string verbatim, so
#' \code{check()} on the enclosing \code{DTA} still fails rather than reporting
#' \code{metadata_ok = TRUE} over a top-level date that was silently discarded.
#'
#' A string that *starts* with an ISO date but carries trailing text
#' (\code{"2026-12-31 at the earliest"}) is the dangerous case for any of the three
#' fields: \code{as.Date()} silently discards the trailing words, turning a
#' qualified statement in a data transfer agreement into a committed date. Such a
#' value is still converted to the \code{Date} - \code{validate_transmission_dates()}
#' and the exported documents need a real \code{Date} - but the loss is recorded as
#' an import issue in \code{@import_issues}, carrying the original string verbatim.
#' Import issues make \code{check()} on the enclosing \code{DTA} fail, so the
#' discarded qualification can never pass silently.
#'
#' @examples
#'
#' DTAMetaData(title = "Clinical Data Transfer", version = "1.0")
#' DTAMetaData(
#'   title = "Clinical Data Transfer", version = "1.0",
#'   study = list(id = "ST-001", protocol_id = "P-001"),
#'   sections = list(scope = list(title = "Scope", text = "First line\nSecond line")),
#'   transmission = list(packaging = "One archive per transfer", security = "")
#' )
DTAMetaData <- S7::new_class(
  "DTAMetaData",
  constructor = function(
    title = NULL,
    version = NULL,
    date = NULL,
    header = NULL,
    version_history = list(),
    receiver = list(),
    supplier = list(),
    transmission = list(),
    error_handling = NULL,
    authorized_for_corrections = NULL,
    template = list(),
    study = list(),
    sections = list(),
    dtatools_version = NULL
  ) {
    import_issues <- list()

    # First: the date processing below fails on a transmission that is no
    # mapping with a message about its own subscripts.
    .dta_metadata_check_nested(
      receiver, supplier, transmission, version_history, authorized_for_corrections, template
    )

    if (is.character(date)) {
      parsed <- .parse_metadata_date(date, field = "date", require_date = TRUE)
      date <- parsed$value
      import_issues <- c(import_issues, parsed$issues)
    }

    # Process transmission dates: convert character dates to Date, keep phrases
    # as-is, and record an import issue for any date that had to drop trailing
    # text to become a Date.
    if (length(transmission) > 0) {
      processed <- .process_transmission_dates(transmission)
      transmission <- processed$transmission
      import_issues <- c(import_issues, processed$issues)
    }
    import_issues <- c(import_issues, .dta_history_date_issues(version_history))

    new_object(
      S7_object(),
      title = title,
      version = version,
      date = date,
      header = header,
      version_history = version_history,
      receiver = receiver,
      supplier = supplier,
      transmission = transmission,
      error_handling = error_handling,
      authorized_for_corrections = authorized_for_corrections,
      template = template,
      study = study,
      sections = sections,
      dtatools_version = dtatools_version,
      import_issues = import_issues
    )
  },
  properties = list(
    title = class_character_or_null,
    version = class_character_or_null,
    date = class_Date_or_null,
    header = class_character_or_null,
    version_history = class_list,
    receiver = class_list,
    supplier = class_list,
    transmission = class_list,
    error_handling = class_character_or_null,
    authorized_for_corrections = class_character_or_list_or_null,
    template = S7::new_property(S7::class_list, default = list()),
    study = S7::new_property(S7::class_list, default = list()),
    sections = S7::new_property(S7::class_list, default = list()),
    dtatools_version = class_character_or_null,
    import_issues = S7::new_property(S7::class_list, default = list())
  ),
  validator = function(self) {
    # Here too: a property assigned after construction passes no constructor.
    .dta_metadata_check_nested(
      self@receiver, self@supplier, self@transmission, self@version_history,
      self@authorized_for_corrections, self@template
    )

    errors <- c(
      .dta_metadata_validate_study(self@study),
      .dta_metadata_validate_sections(self@sections),
      .dta_metadata_validate_tool_version(self@dtatools_version),
      .dta_metadata_validate_transmission_text(self@transmission)
    )

    # One string each; their classes admit NA and vectors.
    for (field in c("title", "version", "header", "error_handling")) {
      value <- S7::prop(self, field)
      if (!is.null(value) && !.dta_metadata_is_text(value)) {
        errors <- c(errors, paste0("'", field, "' must be a single non-NA character string."))
      }
    }
    # NA stays: it is how a date that could not be read is held.
    if (!is.null(self@date) && length(self@date) != 1L) {
      errors <- c(errors, "'date' must be a single date.")
    }
    if (isTRUE(self@version == "")) {
      errors <- c(errors, "'version' cannot be an empty string.")
    }
    if (isTRUE(self@title == "")) {
      errors <- c(errors, "'title' cannot be an empty string.")
    }

    # Validate version_history structure
    if (length(self@version_history) > 0) {
      for (i in seq_along(self@version_history)) {
        hist <- self@version_history[[i]]
        if (!is.list(hist)) {
          errors <- c(errors, paste0("version_history[[", i, "]] must be a list."))
        } else {
          required_fields <- c("version", "date", "changes")
          missing_fields <- setdiff(required_fields, names(hist))
          if (length(missing_fields) > 0) {
            errors <- c(errors, paste0(
              "version_history[[", i, "]] missing required fields: ",
              paste(missing_fields, collapse = ", "),
              ". Each version record must have: version (string), date (Date), changes (description)."
            ))
          }
          # changes is one or more descriptions (character vector or list of
          # strings, as YAML `changes: [a, b]` loads); none may be empty or NA.
          if (!is.null(hist$changes)) {
            ch <- hist$changes
            is_text <- if (is.list(ch)) all(vapply(ch, is.character, logical(1))) else is.character(ch)
            ch <- unlist(ch)
            if (!is_text || length(ch) == 0) {
              errors <- c(errors, paste0(
                "version_history[[", i, "]]$changes must be one or more non-empty character strings."
              ))
            } else if (anyNA(ch) || any(!nzchar(ch))) {
              errors <- c(errors, paste0(
                "version_history[[", i, "]]$changes cannot be an empty string or NA."
              ))
            }
          }
        }
      }
    }

    # Validate transmission structure if provided
    if (length(self@transmission) > 0) {
      # date_first_transfer and date_last_transfer can be either Date or character
      if (!is.null(self@transmission$date_first_transfer)) {
        val <- self@transmission$date_first_transfer
        if (!is.character(val) && !inherits(val, "Date")) {
          errors <- c(errors, "transmission$date_first_transfer must be a Date or character string.")
        }
      }
      if (!is.null(self@transmission$date_last_transfer)) {
        val <- self@transmission$date_last_transfer
        if (!is.character(val) && !inherits(val, "Date")) {
          errors <- c(errors, "transmission$date_last_transfer must be a Date or character string.")
        }
      }
    }

    # Validate template provenance: a partially written record is worse than
    # none, because the rebase feature trusts it. When present, `id` and
    # `version` must each be a single non-empty character.
    if (length(self@template) > 0) {
      tid <- self@template$id
      tversion <- self@template$version
      if (!is.character(tid) || length(tid) != 1 || !nzchar(tid)) {
        errors <- c(errors, "template$id must be a single non-empty character string.")
      }
      if (!is.character(tversion) || length(tversion) != 1 || !nzchar(tversion)) {
        errors <- c(errors, "template$version must be a single non-empty character string.")
      }
    }

    if (length(errors) > 0) {
      paste(errors, collapse = "\n")
    }
  }
)


#' @title Split an ISO Date Prefix from a String
#' @description
#' Returns the leading \code{YYYY-MM-DD} date of a string together with whatever
#' text follows it. Unlike \code{as.Date(x, format = "\%Y-\%m-\%d")}, which parses
#' the prefix and throws the rest away without a word, the trailing text is
#' handed back so the caller can decide what to do with it.
#' @param value A single character string.
#' @return A list with \code{date} (a \code{Date}, or \code{NA} when the string
#'   does not start with a real calendar date) and \code{residue} (the trimmed
#'   trailing text, \code{""} when the string is exactly a date).
#' @keywords internal
.split_date_prefix <- function(value) {
  no_date <- list(date = as.Date(NA), residue = NA_character_)

  matched <- regmatches(
    value,
    regexec("^\\s*(\\d{4}-\\d{2}-\\d{2})(.*)$", value)
  )[[1]]

  if (length(matched) == 0) {
    return(no_date)
  }

  parsed <- suppressWarnings(as.Date(matched[2], format = "%Y-%m-%d"))
  if (is.na(parsed)) {
    # Digit-shaped but not a real calendar date (e.g. "2026-02-30 foo").
    return(no_date)
  }

  list(date = parsed, residue = trimws(matched[3]))
}


#' @title Import Issue Record for a Metadata Field
#' @description
#' Builds a one-row record in the canonical import-error shape
#' (\code{dta_empty_import_errors()}). Metadata values have no row/column
#' coordinates, so the metadata field path is recorded in \code{column} and
#' \code{row} stays \code{NA}.
#' @param field Character. Field path, e.g. \code{"transmission$date_last_transfer"}.
#' @param raw Character. The original value, verbatim.
#' @param reason Character. Machine-readable reason code.
#' @param declared_type Character. The type the value was coerced into.
#' @return A one-row data.frame with columns \code{row}, \code{column},
#'   \code{raw}, \code{declared_type} and \code{reason}.
#' @keywords internal
.metadata_import_issue <- function(field, raw, reason, declared_type = "Date") {
  rbind(
    dta_empty_import_errors(),
    data.frame(
      row = NA_integer_,
      column = field,
      raw = raw,
      declared_type = declared_type,
      reason = reason,
      stringsAsFactors = FALSE
    )
  )
}


#' @title Parse a Metadata Date Field
#' @description
#' Converts a metadata date string to a \code{Date} without silently discarding
#' anything. A bare ISO date converts cleanly; a date followed by qualifying text
#' converts but reports an import issue carrying the original string; a string
#' with no leading ISO date is a free-text phrase and is returned untouched.
#' @param value The supplied value.
#' @param field Character. Field path used in the import issue record.
#' @param require_date Logical. When \code{TRUE} the field is typed \code{Date}
#'   and a phrase cannot be stored, so an unparseable string is coerced the way
#'   \code{as.Date()} would coerce it (to \code{NA}) - and, unlike the
#'   \code{FALSE} case where a phrase is legitimate free text, that \code{NA}
#'   is recorded as an import issue, since a Date-typed field silently losing
#'   its value is exactly the discard \code{@import_issues} exists to catch.
#' @return A list with \code{value} (the value to store) and \code{issues} (a
#'   possibly empty list of import issue records).
#' @keywords internal
.parse_metadata_date <- function(value, field, require_date = FALSE) {
  none <- list(value = value, issues = list())

  if (!is.character(value) || length(value) != 1 || is.na(value)) {
    return(none)
  }

  split <- .split_date_prefix(value)

  if (is.na(split$date)) {
    if (isTRUE(require_date)) {
      # The field is Date-typed, so a phrase cannot be stored: it becomes NA,
      # exactly as as.Date() would coerce it. Unlike the free-text case below,
      # that NA is a real loss -- nothing about it is legitimate the way a
      # transmission-date phrase is -- so it is recorded as an import issue
      # rather than passing silently.
      return(list(
        value = suppressWarnings(as.Date(value, format = "%Y-%m-%d")),
        issues = list(.metadata_import_issue(field, value, "not_convertible"))
      ))
    }
    # A bare date that is none ("2026-02-30") is a typing error, not a phrase:
    # it is kept as written and reported.
    if (grepl("^\\s*\\d{4}-\\d{2}-\\d{2}\\s*$", value)) {
      return(list(value = value, issues = list(.metadata_import_issue(field, value, "not_convertible"))))
    }
    # A phrase with no parseable date prefix ("after approval", "2 weeks after
    # approval", "final transfer by 2026-12-31"). Documented, legitimate input
    # for a free-text field: keep it verbatim and do NOT report an import issue.
    return(none)
  }

  issues <- if (nzchar(split$residue)) {
    list(.metadata_import_issue(field, value, "trailing_residue"))
  } else {
    list()
  }

  list(value = split$date, issues = issues)
}


# The import issues of the dates in the version history. The records are kept as
# written; only a date that cannot be read as it stands is reported.
.dta_history_date_issues <- function(version_history) {
  issues <- list()
  for (i in seq_along(version_history)) {
    record <- version_history[[i]]
    value <- if (is.list(record)) record[["date"]]
    if (is.null(value) || inherits(value, "Date")) {
      next
    }
    field <- paste0("version_history[[", i, "]]$date")
    issues <- c(issues, if (is.character(value) && length(value) == 1L && !is.na(value)) {
      .parse_metadata_date(value, field, require_date = TRUE)$issues
    } else {
      list(.metadata_import_issue(field, toString(unlist(value)), "not_convertible"))
    })
  }
  issues
}


#' @title Process Transmission Dates
#' @description Helper to convert transmission date fields from character to Date if they're valid dates
#' @param transmission A transmission list.
#' @return A list with \code{transmission} (the processed list) and \code{issues}
#'   (a possibly empty list of import issue records).
#' @keywords internal
.process_transmission_dates <- function(transmission) {
  date_fields <- c("date_first_transfer", "date_last_transfer")
  issues <- list()

  for (field in date_fields) {
    if (is.null(transmission[[field]]) || !is.character(transmission[[field]])) {
      next
    }

    parsed <- .parse_metadata_date(
      transmission[[field]],
      field = paste0("transmission$", field)
    )
    transmission[[field]] <- parsed$value
    issues <- c(issues, parsed$issues)
  }

  list(transmission = transmission, issues = issues)
}


#' @title Coerce a Version History Date to a Date
#' @description
#' Version history records reach this package from three routes - built in R
#' (a \code{Date}), loaded from YAML (a character string), or omitted entirely
#' (\code{NULL}) - and the validator accepts all three. This helper normalises
#' any of them to a length-one \code{Date}, using \code{NA} for a missing or
#' unparseable value rather than raising, so that a single odd record cannot take
#' down a whole history.
#' @param value A \code{Date}, number, character string, \code{NULL}, or anything
#'   else found in a \code{version_history} record.
#' @return A length-one \code{Date}, possibly \code{NA}.
#' @keywords internal
.history_date <- function(value) {
  if (is.null(value) || length(value) == 0) {
    return(as.Date(NA))
  }

  value <- value[[1]]

  if (inherits(value, "Date")) {
    return(value)
  }
  if (is.numeric(value)) {
    return(as.Date(value, origin = "1970-01-01"))
  }
  if (is.character(value)) {
    return(suppressWarnings(as.Date(value, format = "%Y-%m-%d")))
  }

  as.Date(NA)
}


#' @importFrom cli cli_div cli_text
#' @name print
#' @export
method(print, DTAMetaData) <- function(x, ...) {
  cli::cli_div(theme = list(span.emph = list(color = "orange")))
  cli::cli_text("<{.emph DTAMetaData}>")

  print_info(x)

  invisible(x)
}

#' @importFrom cli cli_alert_info cli_alert cli_text
#' @name print_info
#' @usage print_info(x, ...)
#' @export
# `inherits = FALSE` scopes this lookup to this package's namespace; without
# it, an attached package exporting a plain function of the same name would
# make this guard skip creating the generic. See `R/00_helpers.R` for the
# full account.
if (!exists("print_info", mode = "function", inherits = FALSE)) {
  print_info <- new_generic("print_info", "x")
}
method(print_info, DTAMetaData) <- function(x, ...) {
  if (!is.null(x@title)) {
    cli::cli_alert_info("Title: {x@title}")
  }
  if (!is.null(x@version)) {
    cli::cli_alert_info("Version: {x@version}")
  }
  if (!is.null(x@date)) {
    cli::cli_alert_info("Date: {x@date}")
  }
  if (!is.null(x@header)) {
    cli::cli_alert_info("Header: {x@header}")
  }
  if (!is.null(x@study$id)) {
    cli::cli_alert_info("Study ID: {x@study$id}")
  }
  if (!is.null(x@study$protocol_id)) {
    cli::cli_alert_info("Protocol ID: {x@study$protocol_id}")
  }

  if (length(x@sections) > 0) {
    cli::cli_alert_info("Agreement Sections:")
    for (id in names(x@sections)) {
      section <- x@sections[[id]]
      cli::cli_alert("  {section$title} [{id}]")
      cli::cli_text("{section$text}")
    }
  }

  # Version History
  if (length(x@version_history) > 0) {
    cli::cli_alert_info("Version History:")
    for (i in seq_along(x@version_history)) {
      hist <- x@version_history[[i]]
      version_str <- hist$version %||% "N/A"
      # `format(NULL, "%Y-%m-%d")` returns the string "NULL", which `%||%` does
      # not catch, so a record without a date used to print "v1.0 (NULL)".
      hist_date <- .history_date(hist$date)
      date_str <- if (is.na(hist_date)) "N/A" else format(hist_date, "%Y-%m-%d")
      cli::cli_alert("  [{i}] v{version_str} ({date_str})")
      if (!is.null(hist$changes)) {
        changes_str <- paste(unlist(hist$changes), collapse = "; ")
        cli::cli_text("       {changes_str}")
      }
    }
  }

  # Receiver
  if (length(x@receiver) > 0) {
    cli::cli_alert_info("Receiver:")
    if (!is.null(x@receiver$affiliation)) {
      aff <- x@receiver$affiliation
      if (is.list(aff)) {
        cli::cli_alert("  Affiliation:")
        for (aff_field in names(aff)) {
          cli::cli_text("    {aff_field}: {aff[[aff_field]]}")
        }
      }
    }
    if (!is.null(x@receiver$contacts)) {
      cli::cli_alert("  Contacts:")
      for (nc in seq_along(x@receiver$contacts)) {
        contact <- x@receiver$contacts[[nc]]
        contact_str <- .format_contact(contact)
        cli::cli_text("    [{nc}] {contact_str}")
      }
    }
  }

  # Supplier
  if (length(x@supplier) > 0) {
    cli::cli_alert_info("Supplier:")
    if (!is.null(x@supplier$affiliation)) {
      aff <- x@supplier$affiliation
      if (is.list(aff)) {
        cli::cli_alert("  Affiliation:")
        for (aff_field in names(aff)) {
          cli::cli_text("    {aff_field}: {aff[[aff_field]]}")
        }
      }
    }
    if (!is.null(x@supplier$contacts)) {
      cli::cli_alert("  Contacts:")
      for (nc in seq_along(x@supplier$contacts)) {
        contact <- x@supplier$contacts[[nc]]
        contact_str <- .format_contact(contact)
        cli::cli_text("    [{nc}] {contact_str}")
      }
    }
  }

  # Transmission
  if (length(x@transmission) > 0) {
    cli::cli_alert_info("Transmission:")
    for (nm in names(x@transmission)) {
      val <- x@transmission[[nm]]
      if (inherits(val, "Date")) {
        val_str <- format(val, "%Y-%m-%d")
      } else if (is.logical(val)) {
        val_str <- if (val) "Yes" else "No"
      } else {
        val_str <- as.character(val)
      }
      cli::cli_alert("  {nm}: {val_str}")
    }
  }

  # Error Handling
  if (!is.null(x@error_handling)) {
    cli::cli_alert_info("Error Handling: {x@error_handling}")
  }

  # Authorized for Corrections
  if (!is.null(x@authorized_for_corrections)) {
    if (is.list(x@authorized_for_corrections)) {
      auth_str <- paste(unlist(x@authorized_for_corrections), collapse = ", ")
    } else {
      auth_str <- x@authorized_for_corrections
    }
    cli::cli_alert_info("Authorized for Corrections: {auth_str}")
  }

  invisible(x)
}


#' @title Format Contact Information
#' @description Helper to format contact list as readable string
#' @param contact A contact, as a list, or a value that is returned as text.
#' @return A character string.
#' @keywords internal
.format_contact <- function(contact) {
  if (!is.list(contact)) {
    return(as.character(contact))
  }

  parts <- c()
  if (!is.null(contact$name)) parts <- c(parts, contact$name)
  if (!is.null(contact$role)) parts <- c(parts, paste0("(", contact$role, ")"))
  if (!is.null(contact$email)) parts <- c(parts, contact$email)

  # Add special flags
  flags <- c()
  if (isTRUE(contact$signature)) flags <- c(flags, "signature")
  if (isTRUE(contact$reviewer)) flags <- c(flags, "reviewer")
  if (isTRUE(contact$backup)) flags <- c(flags, "backup")
  if (length(flags) > 0) {
    parts <- c(parts, paste0("[", paste(flags, collapse = ", "), "]"))
  }

  paste(parts, collapse = " ")
}


#' @importFrom cli cli_alert_info
#' @name print_short_info
#' @export
if (!exists("print_short_info", mode = "function", inherits = FALSE)) {
  print_short_info <- new_generic("print_short_info", "x")
}
method(print_short_info, DTAMetaData) <- function(x, ...) {
  # `title` and `suffix` are INTERPOLATED as variables in the literal template
  # handed to cli, never pasted into a string that is itself used as the
  # template: this used to build `message` with paste0() and pass the whole,
  # already-assembled string to cli_alert_info(), so a title or version
  # containing a literal "{" (data appended by plain concatenation, not
  # through cli's own interpolation) made cli try to evaluate it as an
  # expression and abort. Braces inside a value cli itself interpolates are
  # escaped by cli, regardless of how that value was computed.
  title <- x@title
  suffix <- ""
  if (!is.null(x@version)) {
    suffix <- paste0(suffix, " ", x@version)
  }
  if (!is.null(x@date)) {
    suffix <- paste0(suffix, " ", format(x@date, "%Y-%m-%d"))
  }

  cli::cli_alert_info("Metadata: {title}{suffix}")

  invisible(x)
}


#' @title Create Example DTAMetaData Object
#' @description This function creates example \code{DTAMetaData}
#' objects with various levels of completeness and structure.
#'
#' @param index Numeric. 1 = basic example, 2 = full example with history and transmission,
#'   3 = example with date phrases for transfers
#'
#' @importFrom cli cli_abort
#'
#' @return An object of class \code{DTAMetaData} with example metadata.
#' @examples
#' example_metadata <- create_example_DTAMetaData()
#' print(example_metadata)
#' @export
create_example_DTAMetaData <- function(index = 1) {
  # nolint
  switch(as.character(index),
    `1` = DTAMetaData(
      title = "Example DTA",
      version = "1.0",
      date = Sys.Date(),
      header = "Example Company header"
    ),
    `2` = DTAMetaData(
      title = "Clinical Data Transfer Agreement",
      version = "2.0",
      date = as.Date("2026-01-15"),
      header = "Boehringer Ingelheim",
      version_history = list(
        list(
          version = "1.0",
          date = as.Date("2025-10-01"),
          changes = "Initial version"
        ),
        list(
          version = "1.5",
          date = as.Date("2025-12-01"),
          changes = "Added error handling procedures"
        ),
        list(
          version = "2.0",
          date = as.Date("2026-01-15"),
          changes = "Final review and approval"
        )
      ),
      receiver = list(
        affiliation = list(
          name = "Test Company",
          country = "USA"
        ),
        contacts = list(
          list(
            name = "Alice Smith",
            role = "Lead Data Manager",
            email = "alice.smith@testcompany.com",
            department = "Data Management",
            signature = TRUE,
            reviewer = TRUE
          ),
          list(
            name = "Bob Johnson",
            role = "Clinical Bioinformatician",
            email = "bob.johnson@testcompany.com",
            department = "Bioinformatics",
            signature = TRUE,
            reviewer = TRUE
          )
        )
      ),
      supplier = list(
        affiliation = list(
          name = "Supplier Company Inc.",
          address = "123 Data Street, City",
          country = "Germany"
        ),
        contacts = list(
          list(
            name = "Emily Turner",
            role = "Senior Data Manager",
            email = "emily.turner@supplier.com",
            department = "Data Management",
            phone = "321-654-0987",
            signature = TRUE
          )
        )
      ),
      transmission = list(
        type = "Secure SFTP server",
        frequency = "One-time transfer",
        notification = "Email notification",
        test_upload = FALSE,
        blinded_transfer = FALSE,
        date_first_transfer = as.Date("2026-02-01"),
        date_last_transfer = as.Date("2026-03-31")
      ),
      error_handling = "Critical errors must be reported within 24 hours. BI contacts (marked as 'reviewer') are authorized to request corrections without prior consultation.",
      authorized_for_corrections = c("Alice Smith", "Bob Johnson")
    ),
    `3` = DTAMetaData(
      title = "Genomic Findings Data Transfer",
      version = "1.0",
      date = Sys.Date(),
      header = "Biomarker Data Transfer",
      transmission = list(
        type = "Secure cloud storage",
        frequency = "Monthly transfers",
        notification = "Email + Slack notification",
        test_upload = TRUE,
        blinded_transfer = TRUE,
        date_first_transfer = "2 weeks after approval",
        date_last_transfer = "Final transfer by 2026-12-31"
      ),
      error_handling = "Non-critical errors: 5 business day correction window. Critical errors block transfer and require immediate contact.",
      authorized_for_corrections = "BI Data Management Team"
    ),
    cli::cli_abort("Invalid index: {index}.")
  )
}
