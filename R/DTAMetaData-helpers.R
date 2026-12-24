# A mapping is an ordinary named list, not a data frame or a list array.
# Empty lists are the absent representation for study and sections.
.dta_metadata_is_mapping <- function(value) {
  if (!is.list(value) || is.object(value) || !is.null(dim(value))) {
    return(FALSE)
  }
  nms <- names(value)
  length(value) == 0 ||
    (!is.null(nms) && !anyNA(nms) && all(nzchar(nms)) && !anyDuplicated(nms))
}

# The keys of the mappings nested in `metadata:`: the one list the class,
# validate_template() and the template library schema are held to.
.dta_metadata_keys <- list(
  party = c("affiliation", "contacts"),
  affiliation = c("name", "address", "country"),
  contact = c(
    "name", "role", "email", "phone", "department", "address", "company",
    "signature", "reviewer", "backup"
  ),
  transmission = c(
    "type", "frequency", "notification", "test_upload", "blinded_transfer",
    "date_first_transfer", "date_last_transfer", "extent", "scope",
    "packaging", "security", "checksum", "test_requirements",
    "blinding_requirements"
  ),
  version_history = c("version", "date", "changes")
)

# Refuses a nested metadata mapping that is none, writes a key twice or holds a
# key it does not have. NULL and an empty list are an unfilled mapping. Paths
# and key names are printed, never a value.
.dta_metadata_check_mapping <- function(value, path, keys) {
  if (is.null(value) || (is.list(value) && length(value) == 0L)) {
    return(invisible(NULL))
  }
  if (!is.list(value) || is.object(value) || is.null(names(value))) {
    cli::cli_abort("{.field {path}} must be a mapping.", class = "dta_metadata_invalid_shape")
  }
  dta_abort_duplicate_keys(names(value), path)
  unknown <- unique(setdiff(names(value), keys))
  if (length(unknown) > 0L) {
    shown <- ifelse(nzchar(unknown), unknown, "(no name)")
    cli::cli_abort(
      c(
        "Unknown key(s) {.val {shown}} in {.field {path}}.",
        i = "It accepts exactly {.val {keys}}; a name is not completed from its first letters."
      ),
      class = "dta_metadata_unknown_key", keys = unknown
    )
  }
}

# The shapes and keys of every mapping nested in the metadata fields. The keys
# of the template engine's own record are not closed, but none is written twice.
.dta_metadata_check_nested <- function(receiver, supplier, transmission, version_history,
                                       authorized_for_corrections, template) {
  dta_abort_duplicate_keys(names(template), "template")
  keys <- .dta_metadata_keys
  parties <- list(receiver = receiver, supplier = supplier)
  for (side in names(parties)) {
    party <- parties[[side]]
    .dta_metadata_check_mapping(party, side, keys$party)
    .dta_metadata_check_mapping(party[["affiliation"]], paste0(side, "$affiliation"), keys$affiliation)
    contacts <- party[["contacts"]]
    path <- paste0(side, "$contacts")
    if (length(contacts) > 0L && (!is.list(contacts) || !is.null(names(contacts)))) {
      cli::cli_abort("{.field {path}} must be a list of contacts.", class = "dta_metadata_invalid_shape")
    }
    for (i in seq_along(contacts)) {
      .dta_metadata_check_mapping(contacts[[i]], paste0(path, "[[", i, "]]"), keys$contact)
    }
  }
  .dta_metadata_check_mapping(transmission, "transmission", keys$transmission)
  if (is.list(version_history)) {
    for (i in seq_along(version_history)) {
      # A record that is no list at all is the validator's own finding.
      if (is.list(version_history[[i]])) {
        .dta_metadata_check_mapping(version_history[[i]], paste0("version_history[[", i, "]]"), keys$version_history)
      }
    }
  }
  # Names, or contacts: one mapping, or a list holding mappings among names.
  auth <- authorized_for_corrections
  if (is.list(auth)) {
    if (!is.null(names(auth))) {
      .dta_metadata_check_mapping(auth, "authorized_for_corrections", keys$contact)
    } else {
      for (i in which(vapply(auth, is.list, logical(1)))) {
        .dta_metadata_check_mapping(auth[[i]], paste0("authorized_for_corrections[[", i, "]]"), keys$contact)
      }
    }
  }
  invisible(NULL)
}

# Validate without trimming or otherwise changing the author's stored text.
.dta_metadata_is_text <- function(value, blank = TRUE) {
  is.character(value) && length(value) == 1L && is.null(dim(value)) &&
    !is.na(value) && (blank || nzchar(trimws(value, whitespace = "[\\h\\v]")))
}

.dta_metadata_validate_study <- function(study) {
  if (!.dta_metadata_is_mapping(study)) {
    return("study must be a named list with unique, non-empty field names.")
  }
  errors <- character()
  unknown <- setdiff(names(study), c("id", "protocol_id"))
  if (length(unknown) > 0) {
    errors <- c(errors, paste0("study has unknown fields: ", paste(unknown, collapse = ", "), "."))
  }
  for (field in intersect(names(study), c("id", "protocol_id"))) {
    if (!.dta_metadata_is_text(study[[field]], blank = FALSE)) {
      errors <- c(errors, paste0("study$", field, " must be a single non-NA, nonblank character string."))
    }
  }
  errors
}

# `dtatools_version` is machine-written (by the app, on save), but a hand-edited
# or foreign file can still carry anything, so it is checked like any other
# field: a bare version number or nothing. \z, not $, so a trailing newline
# does not pass.
.dta_metadata_validate_tool_version <- function(version) {
  if (is.null(version)) {
    return(character())
  }
  if (.dta_metadata_is_text(version, blank = FALSE) &&
    grepl("^[0-9]+([.-][0-9]+)*\\z", version, perl = TRUE)) {
    return(character())
  }
  "dtatools_version must be a single version string of integers separated by '.' or '-', such as \"0.29.0\"."
}

.dta_metadata_validate_sections <- function(sections) {
  if (!.dta_metadata_is_mapping(sections)) {
    return("sections must be a named list with unique, non-empty identifiers.")
  }
  errors <- character()
  for (id in names(sections)) {
    # \z anchors to the actual end, so a final newline is not a valid ID.
    if (!grepl("^[A-Za-z][A-Za-z0-9_]*\\z", id, perl = TRUE)) {
      errors <- c(errors, paste0("sections identifier '", id, "' must match ^[A-Za-z][A-Za-z0-9_]*$."))
    }
    section <- sections[[id]]
    path <- paste0("sections$", id)
    if (!.dta_metadata_is_mapping(section) || !setequal(names(section), c("title", "text"))) {
      errors <- c(errors, paste0(path, " must be a record with exactly 'title' and 'text' fields."))
      next
    }
    if (!.dta_metadata_is_text(section$title, blank = FALSE)) {
      errors <- c(errors, paste0(path, "$title must be a single non-NA, nonblank character string."))
    }
    if (!.dta_metadata_is_text(section$text)) {
      errors <- c(errors, paste0(path, "$text must be a single non-NA character string (blank is allowed)."))
    }
  }
  errors
}

.dta_metadata_validate_transmission_text <- function(transmission) {
  fields <- c(
    "extent", "scope", "packaging", "security", "checksum",
    "test_requirements", "blinding_requirements"
  )
  errors <- character()
  for (i in which(names(transmission) %in% fields)) {
    if (!.dta_metadata_is_text(transmission[[i]])) {
      errors <- c(errors, paste0(
        "transmission$", names(transmission)[[i]],
        " must be a single non-NA character string (blank is allowed)."
      ))
    }
  }
  errors
}

#' @title Render Date Values as ISO Strings
#' @description
#' \code{yaml::write_yaml()} has no date type: it writes a \code{Date} as its
#' underlying number of days (\code{date: 20468.0}), and reading that back gives
#' a double, which the \code{DTAMetaData} constructor rejects because \code{@date}
#' is typed \code{Date}. Writing the ISO string instead produces YAML the
#' constructor already knows how to parse, so the object survives the round trip
#' it exists for.
#' @param value Any value; only \code{Date} values are changed.
#' @return The value, with \code{Date} rendered as \code{"YYYY-MM-DD"}.
#' @keywords internal
.date_to_iso <- function(value) {
  if (inherits(value, "Date")) {
    # An NA date would format to NA_character_, which YAML writes as
    # `.na.character` and reads back as a string the constructor rejects. An
    # unset date is NULL, which round-trips.
    if (length(value) == 1L && is.na(value)) {
      return(NULL)
    }
    return(format(value, "%Y-%m-%d"))
  }
  value
}


#' @name as.list
#' @usage NULL
#' @export
# MAINTENANCE: this method is hand-written field by field rather than iterating
# S7 properties, so it does NOT pick up a new DTAMetaData property
# automatically. Adding a property to the class without adding it here means it
# is silently dropped on the next save -- if you add a property, add it here
# too.
method(as.list, DTAMetaData) <- function(x, ...) {
  result <- list(
    title = x@title,
    version = x@version,
    date = .date_to_iso(x@date),
    header = x@header,
    version_history = lapply(x@version_history, function(record) {
      if (is.list(record) && !is.null(record$date)) {
        # `record$date <- NULL` would drop the key the validator requires.
        record["date"] <- list(.date_to_iso(record$date))
      }
      record
    }),
    receiver = x@receiver,
    supplier = x@supplier,
    transmission = lapply(x@transmission, .date_to_iso),
    error_handling = x@error_handling,
    authorized_for_corrections = x@authorized_for_corrections,
    # Machine-owned, like `template` below. Unlike import_issues these MUST
    # round-trip. The app overwrites dtatools_version with its own release
    # whenever it saves (dta_to_list(), utils_dta.R); this method writes
    # whatever the object holds.
    dtatools_version = x@dtatools_version,
    # Machine-owned provenance: it is what the rebase feature will trust.
    template = x@template,
    study = x@study,
    sections = x@sections
  )

  # Write the original text of a date that raised an import issue, so the
  # constructor reproduces the same issue on read. Only while the field still
  # holds what that text resolved to; a value changed since load is written as is.
  for (issue in x@import_issues) {
    if (!issue$reason %in% c("trailing_residue", "not_convertible")) next
    if (!isTRUE(.dta_metadata_issue_stands(x, issue))) next
    # A history date is stored as it was written, so there is nothing to restore.
    if (startsWith(issue$column, "version_history")) next
    if (identical(issue$column, "date")) {
      result$date <- issue$raw
    } else {
      result$transmission[[sub("transmission$", "", issue$column, fixed = TRUE)]] <- issue$raw
    }
  }

  keep <- vapply(
    names(result),
    function(name) !.dta_metadata_field_is_absent(result[[name]], name),
    logical(1)
  )
  result[keep]
}

# Whether the date field an import issue is about still holds what the text
# that raised it resolved to. NA for an issue about no known date field.
.dta_metadata_issue_stands <- function(x, issue) {
  if (startsWith(issue$column, "version_history")) {
    # Any record, not the numbered one: a new entry shifts the positions.
    return(any(vapply(x@version_history, function(record) {
      date <- if (is.list(record)) record[["date"]]
      !is.null(date) && !inherits(date, "Date") && identical(toString(unlist(date)), issue$raw)
    }, logical(1))))
  }
  current <- switch(issue$column,
    "date" = x@date,
    "transmission$date_first_transfer" = x@transmission$date_first_transfer,
    "transmission$date_last_transfer" = x@transmission$date_last_transfer,
    return(NA)
  )
  if (identical(issue$reason, "not_convertible")) {
    return(length(current) == 0 || is.na(current) || identical(current, issue$raw))
  }
  resolved <- .parse_metadata_date(issue$raw, issue$column, require_date = TRUE)$value
  inherits(current, "Date") && identical(current, resolved)
}

# Properties whose UNSET representation is an empty list rather than NULL, so
# an empty one carries no information and is not written.
#
# `authorized_for_corrections` is deliberately NOT here: it defaults to NULL,
# which makes `list()` an explicit choice by the author ("no one, and I am
# saying so") rather than the absence of one -- the same present-but-blank
# state `""` expresses for a scalar. Dropping it would erase a distinction the
# class can actually represent.
.dta_metadata_empty_list_is_absent <- c(
  "version_history", "receiver", "supplier", "transmission", "template",
  "study", "sections"
)

# Whether one metadata field is absent, and so not written at all.
#
# This replaces four fields (title, version, date, header) that used to be
# emitted unconditionally -- which is how a field nothing had ever set still
# reached the file as `header: ~`. NULL is absent for every property.
#
# The empty-list case has to stay per-property, because the class represents
# "unset" differently depending on the property: an empty list IS the unset
# state for the collection-valued ones above, and a deliberate blank for the
# ones that default to NULL. One predicate over both would either start
# writing `receiver: []` into every document that has no receiver, or silently
# discard an author's explicit blank.
.dta_metadata_field_is_absent <- function(value, name) {
  if (is.null(value)) {
    return(TRUE)
  }
  name %in% .dta_metadata_empty_list_is_absent && length(value) == 0
}


#' @title Get Authorized Contacts for Corrections
#' @description Retrieve list of contacts authorized to request corrections from receiver
#'
#' @param x A DTAMetaData object
#'
#' @return A character vector of names or list of contacts authorized for
#'   corrections; NULL when none is set.
#'
#' @examples
#' md <- create_example_DTAMetaData(2)
#' get_authorized_for_corrections(md)
#'
#' @export
get_authorized_for_corrections <- function(x) {
  tryCatch(
    x@authorized_for_corrections,
    error = function(e) {
      cli::cli_abort("x must be a DTAMetaData object with @authorized_for_corrections property")
    }
  )
}


#' @title Get Receiver Contacts with Reviewer Role
#' @description Retrieve receiver contacts who have the reviewer role (authorized to request corrections)
#'
#' @param x A DTAMetaData object
#' @param name_only Logical. If TRUE, return only names; if FALSE, return full contact objects
#'
#' @return A character vector of reviewer names or list of reviewer contact
#'   objects; \code{NULL} when there is no receiver or the receiver has no
#'   contacts.
#'
#' @examples
#' md <- create_example_DTAMetaData(2)
#' get_receiver_reviewers(md)
#'
#' @export
get_receiver_reviewers <- function(x, name_only = TRUE) {
  receiver <- tryCatch(
    x@receiver,
    error = function(e) {
      cli::cli_abort("x must be a DTAMetaData object with receiver and contacts")
    }
  )
  contacts <- receiver$contacts
  if (is.null(contacts)) {
    return(NULL)
  }

  reviewers <- Filter(function(c) isTRUE(c$reviewer), contacts)
  if (!name_only) {
    return(reviewers)
  }
  vapply(reviewers, function(c) {
    # A name written as a number, or as a YAML `yes`, is read as text.
    name <- as.character(unlist(c$name))
    if (all(is.na(name))) NA_character_ else paste(name, collapse = ", ")
  }, character(1))
}


#' @title Get Transmission Start and End Dates
#' @description Extract transmission transfer dates, whether they are Date objects or character phrases
#'
#' @param x A DTAMetaData object
#'
#' @return A list with elements first_transfer and last_transfer
#'
#' @examples
#' md <- create_example_DTAMetaData(2)
#' get_transmission_dates(md)
#'
#' @export
get_transmission_dates <- function(x) {
  tryCatch(
    {
      if (is.null(x@transmission) || length(x@transmission) == 0) {
        return(list(first_transfer = NULL, last_transfer = NULL))
      }

      list(
        first_transfer = x@transmission$date_first_transfer,
        last_transfer = x@transmission$date_last_transfer
      )
    },
    error = function(e) {
      cli::cli_abort("x must be a DTAMetaData object with @transmission property")
    }
  )
}


#' @title Get Version History as Data Frame
#' @description Convert version history to a data frame for easier inspection
#'
#' @param x A DTAMetaData object
#'
#' @return A data frame with columns: version, date, changes
#'
#' @details
#' Version history records may carry their date as a \code{Date} (built in R), as
#' a character string (loaded from YAML), or not at all. Each record's date is
#' therefore converted individually via \code{.history_date()}; a missing or
#' unparseable date becomes \code{NA} on that row instead of aborting the whole
#' call.
#'
#' @examples
#' md <- create_example_DTAMetaData(2)
#' get_version_history_df(md)
#'
#' @export
get_version_history_df <- function(x) {
  # Only the property access is guarded. Wrapping the whole body, as this
  # function used to, turned every internal failure into the same "x must be a
  # DTAMetaData object" message - which was flatly untrue for a well-formed
  # object whose history simply mixed Date and character dates.
  history <- tryCatch(
    x@version_history,
    error = function(e) {
      cli::cli_abort(
        "{.arg x} must be a DTAMetaData object with a {.field version_history} property."
      )
    }
  )

  if (!is.list(history)) {
    cli::cli_abort(
      "{.field version_history} must be a list, not {.cls {class(history)}}."
    )
  }

  if (length(history) == 0) {
    return(data.frame(
      version = character(0),
      date = as.Date(character(0)),
      changes = character(0)
    ))
  }

  field_as_character <- function(record, field) {
    value <- if (is.list(record)) record[[field]] else NULL
    if (is.null(value) || length(value) == 0) {
      return(NA_character_)
    }
    value <- as.character(unlist(value))
    if (!length(value)) {
      return(NA_character_)
    }
    # Several change descriptions are one cell, joined as in the documents.
    if (field == "changes") paste(value, collapse = "; ") else value[[1]]
  }

  data.frame(
    version = vapply(history, field_as_character, character(1), field = "version"),
    date = do.call(c, lapply(history, function(record) {
      .history_date(if (is.list(record)) record$date else NULL)
    })),
    changes = vapply(history, field_as_character, character(1), field = "changes"),
    stringsAsFactors = FALSE
  )
}


#' @title Validate Transmission Dates
#' @description Check that transmission dates are valid (either Date objects or
#' non-empty character phrases).
#' The check also fails when both dates are Date objects and the first transfer
#' date is after the last.
#'
#' @param x A DTAMetaData object
#'
#' @return A list with elements is_valid (logical) and messages (character vector)
#'
#' @examples
#' md <- create_example_DTAMetaData(2)
#' validate_transmission_dates(md)
#'
#' @export
validate_transmission_dates <- function(x) {
  tryCatch(
    {
      messages <- c()
      is_valid <- TRUE

      if (is.null(x@transmission) || length(x@transmission) == 0) {
        return(list(is_valid = TRUE, messages = "No transmission data to validate"))
      }

      first <- x@transmission$date_first_transfer
      last <- x@transmission$date_last_transfer

      if (!is.null(first) && !inherits(first, "Date") && (is.character(first) && nchar(first) == 0)) {
        messages <- c(messages, "date_first_transfer cannot be empty character")
        is_valid <- FALSE
      }

      if (!is.null(last) && !inherits(last, "Date") && (is.character(last) && nchar(last) == 0)) {
        messages <- c(messages, "date_last_transfer cannot be empty character")
        is_valid <- FALSE
      }

      if (!is.null(first) && !is.null(last) && inherits(first, "Date") && inherits(last, "Date")) {
        if (first > last) {
          messages <- c(messages, "date_first_transfer cannot be after date_last_transfer")
          is_valid <- FALSE
        }
      }

      if (is_valid && length(messages) == 0) {
        messages <- "All transmission dates are valid"
      }

      list(is_valid = is_valid, messages = messages)
    },
    error = function(e) {
      cli::cli_abort("Error validating transmission dates: {e$message}")
    }
  )
}


#' @title Metadata Import Errors
#' @description
#' Returns the values that could not be represented in their declared metadata
#' type, in the same shape as the per-table import errors on the validation
#' axis (\code{row}, \code{column}, \code{raw}, \code{declared_type},
#' \code{reason}).
#'
#' An issue about a date whose value has been changed since loading is no longer
#' reported.
#'
#' Metadata has no rows or columns, so \code{row} is always \code{NA} and
#' \code{column} carries the metadata field path, e.g.
#' \code{"transmission$date_last_transfer"}.
#'
#' @param x A DTAMetaData object
#'
#' @return A data.frame with one row per import error; zero rows when the
#'   metadata imported cleanly.
#'
#' @examples
#' md <- DTAMetaData(
#'   title = "Qualified Date",
#'   transmission = list(date_last_transfer = "2026-12-31 at the earliest")
#' )
#' metadata_import_errors(md)
#'
#' @export
metadata_import_errors <- function(x) {
  issues <- tryCatch(
    x@import_issues,
    error = function(e) {
      cli::cli_abort(
        "{.arg x} must be a DTAMetaData object with an {.field import_issues} property."
      )
    }
  )

  # An issue about a date that was changed since loading is settled.
  if (is.list(issues)) {
    issues <- Filter(function(i) !isFALSE(.dta_metadata_issue_stands(x, i)), issues)
  }

  if (!is.list(issues) || length(issues) == 0) {
    return(dta_empty_import_errors())
  }

  out <- do.call(rbind, c(list(dta_empty_import_errors()), issues))
  rownames(out) <- NULL
  out
}


#' @title Human-Readable Metadata Import Error Messages
#' @description
#' The per-table equivalent, \code{dta_import_error_messages()}, ends every
#' message with "imported as NA", which is not what happens to metadata: the
#' value *was* stored, as a \code{Date}, and what went missing is the text around
#' it. The message therefore names both the part that was kept and the part that
#' was dropped, and quotes the original verbatim.
#' @param import_errors A data.frame in the shape of
#'   \code{dta_empty_import_errors()}.
#' @return A character vector, one message per row.
#' @keywords internal
dta_metadata_import_error_messages <- function(import_errors) {
  if (!is.data.frame(import_errors) || nrow(import_errors) == 0) {
    return(character(0))
  }

  vapply(
    seq_len(nrow(import_errors)),
    function(i) {
      raw <- as.character(import_errors$raw[[i]])
      field <- as.character(import_errors$column[[i]])
      declared_type <- as.character(import_errors$declared_type[[i]])
      reason <- as.character(import_errors$reason[[i]])

      if (identical(reason, "trailing_residue")) {
        kept <- sub("^\\s*(\\d{4}-\\d{2}-\\d{2}).*$", "\\1", raw)
        dropped <- trimws(sub("^\\s*\\d{4}-\\d{2}-\\d{2}", "", raw))
        return(sprintf(
          paste0(
            "metadata field '%s' was written as '%s'; only '%s' fits the ",
            "declared type '%s', so the qualification '%s' was dropped"
          ),
          field, raw, kept, declared_type, dropped
        ))
      }

      sprintf(
        "metadata field '%s' with value '%s' cannot be represented as declared type '%s' (%s)",
        field, raw, declared_type, reason
      )
    },
    character(1)
  )
}


#' @title Metadata Import Messages
#' @description
#' Converts the metadata import axis into message rows carrying exactly the same
#' columns, in the same order, as the per-table message frames, so the two can be
#' bound together. \code{dataset} is \code{NA} because metadata belongs to the
#' \code{DTA} as a whole rather than to any one dataset.
#' @param x A DTAMetaData object.
#' @return A data.frame of messages, or the empty message frame.
#' @keywords internal
dta_metadata_messages_to_df <- function(x) {
  errors <- metadata_import_errors(x)

  if (nrow(errors) == 0) {
    return(dta_empty_messages())
  }

  out <- data.frame(
    dataset = rep(NA_character_, nrow(errors)),
    target = rep("metadata", nrow(errors)),
    severity = rep("error", nrow(errors)),
    source = rep("import", nrow(errors)),
    rule_id = rep(NA_character_, nrow(errors)),
    row = suppressWarnings(as.numeric(errors$row)),
    column = as.character(errors$column),
    keyword = as.character(errors$reason),
    message = dta_metadata_import_error_messages(errors),
    stringsAsFactors = FALSE
  )

  dta_attach_message_ids(out)
}


# `messages()` method for DTAMetaData: reports the metadata import axis, i.e. the
# values whose declared type could only be reached by discarding part of what was
# written. Metadata belongs to the DTA as a whole rather than to a dataset, so it
# is queried through the metadata object: `messages(metadata(dta))`.
#' @export
S7::method(messages, DTAMetaData) <- function(x, as_tibble = TRUE) {
  dta_to_tibble_if_available(
    dta_metadata_messages_to_df(x),
    as_tibble = as_tibble
  )
}
