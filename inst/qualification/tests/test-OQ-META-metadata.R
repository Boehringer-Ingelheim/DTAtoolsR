# Transfer metadata. REQ-META-001 .. REQ-META-017.
#
# DTAMetaData describes the AGREEMENT rather than the data: who is sending
# what to whom, under whose authority a correction may be requested, and by
# when. None of it passes through the three validation axes, so a defect here
# is invisible to check() and would otherwise reach a signed document
# unnoticed.

# ---- fixtures -----------------------------------------------------------------

# One of each documented date-parsing outcome, built by hand so every branch
# is deliberately hit exactly once: a bare ISO date (top-level), an ISO date
# with trailing text (transmission), and a free-text phrase with no leading
# date (transmission).
qmeta_dates <- function() {
  DTAMetaData(
    title = "Date parsing probe",
    date = "2026-05-01",
    transmission = list(
      date_first_transfer = "2026-12-31 at the earliest",
      date_last_transfer = "2 weeks after approval"
    )
  )
}

# Every key the specification accepts, populated - including template, which
# create_example_DTAMetaData() never sets - so the YAML round trip below
# exercises the whole surface at once rather than the bundled example's
# particular subset of it.
qmeta_full <- function() {
  DTAMetaData(
    title = "Clinical Data Transfer Agreement",
    version = "2.0",
    date = as.Date("2026-01-15"),
    header = "Boehringer Ingelheim",
    version_history = list(
      list(version = "1.0", date = as.Date("2025-10-01"), changes = "Initial version"),
      list(version = "2.0", date = as.Date("2026-01-15"), changes = "Final review and approval")
    ),
    receiver = list(
      affiliation = list(name = "Test Company", country = "USA"),
      contacts = list(list(name = "Alice Smith", role = "Lead Data Manager", reviewer = TRUE))
    ),
    supplier = list(
      affiliation = list(name = "Supplier Company Inc.", country = "Germany")
    ),
    transmission = list(
      type = "Secure SFTP server",
      date_first_transfer = as.Date("2026-02-01"),
      date_last_transfer = as.Date("2026-03-31")
    ),
    error_handling = "Critical errors must be reported within 24 hours.",
    authorized_for_corrections = c("Alice Smith"),
    template = list(id = "clinical-transfer", version = "1.0"),
    study = list(id = "DEMO-001", protocol_id = "PROTOCOL-01"),
    sections = list(
      responsibilities = list(title = "Responsibilities", text = "Review files.\n\nReport discrepancies."),
      retention = list(title = "Retention", text = "Keep the files for ten years.")
    ),
    dtatools_version = "1.2.3"
  )
}

# ---- the validator --------------------------------------------------------------

test_that("OQ-META-001 | title and version reject an empty string, but not an unset one | REQ-META-001", {
  e_title <- tryCatch(DTAMetaData(title = ""), error = function(e) e)
  qa_check(
    "an empty title is rejected",
    inherits(e_title, "error") &&
      grepl("'title' cannot be an empty string", conditionMessage(e_title), fixed = TRUE)
  )

  e_version <- tryCatch(DTAMetaData(version = ""), error = function(e) e)
  qa_check(
    "an empty version is rejected",
    inherits(e_version, "error") &&
      grepl("'version' cannot be an empty string", conditionMessage(e_version), fixed = TRUE)
  )

  # Simply not supplying title/version is not the same thing as supplying an
  # empty one - only the empty STRING is rejected, never its absence.
  md <- DTAMetaData()
  qa_step("an unset title stays NULL", NULL, md@title)
  qa_step("an unset version stays NULL", NULL, md@version)
})

test_that("OQ-META-002 | version_history rejects a record that is not a list, or one missing a required field | REQ-META-002", {
  e_not_list <- tryCatch(DTAMetaData(version_history = list("v1.0")), error = function(e) e)
  qa_check(
    "a record that is not a list is rejected",
    inherits(e_not_list, "error") &&
      grepl("version_history[[1]] must be a list", conditionMessage(e_not_list), fixed = TRUE)
  )

  e_missing <- tryCatch(
    DTAMetaData(version_history = list(list(version = "1.0"))),
    error = function(e) e
  )
  qa_check(
    "the missing fields are named in the condition",
    inherits(e_missing, "error") &&
      grepl("missing required fields: date, changes", conditionMessage(e_missing), fixed = TRUE)
  )

  md <- DTAMetaData(version_history = list(
    list(version = "1.0", date = as.Date("2026-01-01"), changes = "Initial")
  ))
  qa_step("a complete record is accepted and kept as supplied", "1.0", md@version_history[[1]]$version)
})

test_that("OQ-META-003 | version_history changes are one or more non-empty descriptions | REQ-META-003", {
  rec <- function(changes) {
    list(list(version = "1.0", date = as.Date("2026-01-01"), changes = changes))
  }
  # Two descriptions are valid, whether given as a vector or a list; both are
  # kept exactly as supplied.
  md_vec <- DTAMetaData(version_history = rec(c("Added files", "Added rules")))
  qa_step("a character vector of two descriptions is kept", c("Added files", "Added rules"), md_vec@version_history[[1]]$changes)
  md_lst <- DTAMetaData(version_history = rec(list("Added files", "Added rules")))
  qa_step("a list of two descriptions is kept", 2L, length(md_lst@version_history[[1]]$changes))

  # An empty collection, an empty entry and an NA entry are each rejected
  # with the package's own message, never a raw R coercion error.
  for (case in list(
    list(label = "an empty character vector", value = character(0)),
    list(label = "a vector holding an empty string", value = c("Added files", "")),
    list(label = "a vector holding NA", value = c("Added files", NA))
  )) {
    e <- tryCatch(DTAMetaData(version_history = rec(case$value)), error = function(e) e)
    qa_check(
      paste(case$label, "is rejected with the package message"),
      inherits(e, "error") &&
        grepl("version_history[[1]]$changes", conditionMessage(e), fixed = TRUE)
    )
  }

  e <- tryCatch(
    DTAMetaData(version_history = list(
      list(version = "1.0", date = as.Date("2026-01-01"), changes = "")
    )),
    error = function(e) e
  )
  qa_check(
    "an empty changes string is rejected",
    inherits(e, "error") &&
      grepl("changes cannot be an empty string", conditionMessage(e), fixed = TRUE)
  )
})

test_that("OQ-META-004 | transmission dates reject a value that is neither Date nor character | REQ-META-004", {
  e_first <- tryCatch(DTAMetaData(transmission = list(date_first_transfer = 123)), error = function(e) e)
  qa_check(
    "a numeric date_first_transfer is rejected",
    inherits(e_first, "error") &&
      grepl("date_first_transfer must be a Date or character string", conditionMessage(e_first), fixed = TRUE)
  )

  e_last <- tryCatch(DTAMetaData(transmission = list(date_last_transfer = TRUE)), error = function(e) e)
  qa_check(
    "a logical date_last_transfer is rejected",
    inherits(e_last, "error") &&
      grepl("date_last_transfer must be a Date or character string", conditionMessage(e_last), fixed = TRUE)
  )
})

test_that("OQ-META-005 | template, when present, requires a non-empty id and version | REQ-META-005", {
  e_no_version <- tryCatch(DTAMetaData(template = list(id = "tpl1")), error = function(e) e)
  qa_check(
    "a template missing version is rejected",
    inherits(e_no_version, "error") &&
      grepl("template$version must be a single non-empty character string", conditionMessage(e_no_version), fixed = TRUE)
  )

  e_empty_id <- tryCatch(DTAMetaData(template = list(id = "", version = "1.0")), error = function(e) e)
  qa_check(
    "an empty template id is rejected",
    inherits(e_empty_id, "error") &&
      grepl("template$id must be a single non-empty character string", conditionMessage(e_empty_id), fixed = TRUE)
  )

  md <- DTAMetaData(template = list(id = "tpl1", version = "1.0"))
  qa_step("a complete template is kept verbatim", list(id = "tpl1", version = "1.0"), md@template)
})

# ---- date parsing -----------------------------------------------------------------

test_that("OQ-META-006 | a bare ISO date, a date with trailing text, and a dateless phrase parse three different ways | REQ-META-006 REQ-META-007 REQ-META-008", {
  md <- qmeta_dates()

  qa_step("a bare ISO date becomes a Date", "2026-05-01", format(md@date, "%Y-%m-%d"))
  qa_step(
    "a date with trailing text also becomes a Date",
    "2026-12-31", format(md@transmission$date_first_transfer, "%Y-%m-%d")
  )
  qa_step(
    "a phrase with no leading date is kept verbatim as text",
    "2 weeks after approval", md@transmission$date_last_transfer
  )
  qa_check(
    "the phrase is stored as character, never coerced towards Date",
    is.character(md@transmission$date_last_transfer)
  )

  issues <- metadata_import_errors(md)
  qa_step("exactly one import issue is recorded, for the trailing-residue field only", 1L, nrow(issues))
  qa_step(
    "the import issue names the field, keeps the raw value verbatim, and gives the reason",
    list(
      column = "transmission$date_first_transfer",
      raw = "2026-12-31 at the earliest",
      declared_type = "Date",
      reason = "trailing_residue"
    ),
    list(
      column = issues$column[[1]], raw = issues$raw[[1]],
      declared_type = issues$declared_type[[1]], reason = issues$reason[[1]]
    )
  )
  qa_step("the import issue carries no row - metadata has none", TRUE, is.na(issues$row[[1]]))
})

test_that("OQ-META-007 | the top-level date field cannot hold a phrase, and is coerced to NA with an import issue recorded | REQ-META-009", {
  # Closes DEV-009: unlike a transmission date, the top-level `date` property
  # is typed Date and so cannot store a phrase verbatim. A phrase with no
  # leading ISO date supplied there is coerced the way as.Date() would coerce
  # it - to NA - but, unlike the earlier behaviour, that loss is now recorded
  # as an import issue rather than passing silently.
  md <- DTAMetaData(title = "t", date = "after approval")

  qa_step("the date becomes NA", TRUE, is.na(md@date))
  qa_step("the property keeps its Date class even when NA", "Date", class(md@date))

  issues <- metadata_import_errors(md)
  qa_step("exactly one import issue is recorded for the discarded phrase", 1L, nrow(issues))
  qa_step(
    "the import issue names the field, keeps the raw value verbatim, and gives the reason",
    list(column = "date", raw = "after approval", reason = "not_convertible"),
    list(column = issues$column[[1]], raw = issues$raw[[1]], reason = issues$reason[[1]])
  )
})

# ---- validate_transmission_dates() -------------------------------------------------

test_that("OQ-META-008 | validate_transmission_dates flags a first-transfer date after the last, and accepts everything else | REQ-META-010", {
  bad <- DTAMetaData(transmission = list(
    date_first_transfer = as.Date("2026-06-01"),
    date_last_transfer = as.Date("2026-01-01")
  ))
  result_bad <- validate_transmission_dates(bad)
  qa_step("an inverted date range is invalid", FALSE, result_bad$is_valid)
  qa_check("the messages are character", is.character(result_bad$messages))
  message <- paste(result_bad$messages, collapse = " ")
  qa_check(
    "the message names the problem: both transfer dates",
    grepl("date_first_transfer", message, fixed = TRUE) && grepl("date_last_transfer", message, fixed = TRUE)
  )

  # "No later than" includes the same day.
  valid <- list(
    "dates in order" = DTAMetaData(transmission = list(
      date_first_transfer = as.Date("2026-01-01"), date_last_transfer = as.Date("2026-06-01")
    )),
    "first and last transfer on the same day" = DTAMetaData(transmission = list(
      date_first_transfer = as.Date("2026-03-15"), date_last_transfer = as.Date("2026-03-15")
    )),
    "no transmission data" = DTAMetaData(title = "no transmission")
  )
  for (label in names(valid)) {
    result <- validate_transmission_dates(valid[[label]])
    qa_step(paste0(label, ": is_valid"), TRUE, result$is_valid)
    qa_check(paste0(label, ": the messages are character"), is.character(result$messages))
  }
})

# ---- accessors ----------------------------------------------------------------------

test_that("OQ-META-009 | get_version_history_df returns its three documented columns, normalising every date form | REQ-META-011", {
  md <- DTAMetaData(version_history = list(
    list(version = "1.0", date = as.Date("2025-10-01"), changes = "Initial version"),
    list(version = "1.1", date = "2025-11-01", changes = "Loaded from YAML"),
    list(version = "1.2", date = NULL, changes = "No date supplied")
  ))
  hist <- get_version_history_df(md)

  qa_step("the frame carries exactly its documented columns", c("version", "date", "changes"), names(hist))
  qa_step("one row per record", 3L, nrow(hist))
  qa_step(
    "a Date record and a character record (as loaded from YAML) both normalise to the same Date column",
    c("2025-10-01", "2025-11-01"),
    format(hist$date[1:2], "%Y-%m-%d")
  )
  qa_step("a record with no date becomes NA rather than aborting the whole call", TRUE, is.na(hist$date[[3]]))
  qa_step("the date column stays typed Date throughout", "Date", class(hist$date))
})

test_that("OQ-META-010 | get_version_history_df on an empty history returns a typed zero-row frame | REQ-META-011", {
  hist <- get_version_history_df(DTAMetaData(title = "no history"))
  qa_step("the frame carries exactly its documented columns", c("version", "date", "changes"), names(hist))
  qa_step("it has zero rows", 0L, nrow(hist))
  qa_step("the date column is still typed Date, not logical or character", "Date", class(hist$date))
})

test_that("OQ-META-011 | get_authorized_for_corrections returns the property verbatim | REQ-META-012", {
  as_vector <- DTAMetaData(authorized_for_corrections = c("Alice Smith", "Bob Johnson"))
  qa_step(
    "a character vector is returned unchanged",
    c("Alice Smith", "Bob Johnson"), get_authorized_for_corrections(as_vector)
  )

  as_text <- DTAMetaData(authorized_for_corrections = "BI Data Management Team")
  qa_step("a single string is returned unchanged", "BI Data Management Team", get_authorized_for_corrections(as_text))

  unset <- DTAMetaData(title = "unset")
  qa_step("an unset property is NULL", NULL, get_authorized_for_corrections(unset))
})

test_that("OQ-META-012 | get_receiver_reviewers filters to reviewers and respects name_only | REQ-META-013", {
  md <- DTAMetaData(receiver = list(contacts = list(
    list(name = "Alice", reviewer = TRUE),
    list(name = "Bob", reviewer = FALSE),
    list(name = "Carol", reviewer = TRUE)
  )))

  qa_step(
    "name_only = TRUE (the default) returns only the reviewers' names, in contact order",
    c("Alice", "Carol"), get_receiver_reviewers(md)
  )

  full <- get_receiver_reviewers(md, name_only = FALSE)
  qa_step("name_only = FALSE returns the full contact records instead of just names", 2L, length(full))
  qa_step(
    "and every record returned really does carry the reviewer flag",
    c(TRUE, TRUE), vapply(full, function(contact) isTRUE(contact$reviewer), logical(1))
  )
})

test_that("OQ-META-013 | get_receiver_reviewers returns NULL when there is no receiver or no contacts | REQ-META-013", {
  no_receiver <- DTAMetaData(title = "no receiver")
  qa_step("no receiver at all", NULL, get_receiver_reviewers(no_receiver))

  no_contacts <- DTAMetaData(receiver = list(affiliation = list(name = "Acme")))
  qa_step("a receiver with an affiliation but no contacts list", NULL, get_receiver_reviewers(no_contacts))
})

test_that("OQ-META-014 | get_transmission_dates returns the two transfer dates, or NULL when unset | REQ-META-014", {
  md <- DTAMetaData(transmission = list(
    date_first_transfer = as.Date("2026-02-01"),
    date_last_transfer = as.Date("2026-03-31")
  ))
  qa_step(
    "both dates are returned verbatim, under their documented names",
    list(first_transfer = as.Date("2026-02-01"), last_transfer = as.Date("2026-03-31")),
    get_transmission_dates(md)
  )

  qa_step(
    "no transmission data returns both elements as NULL rather than aborting",
    list(first_transfer = NULL, last_transfer = NULL),
    get_transmission_dates(DTAMetaData(title = "none"))
  )
})

test_that("OQ-META-015 | metadata_import_errors carries the canonical import-error columns | REQ-META-015", {
  clean <- metadata_import_errors(DTAMetaData(title = "clean"))
  qa_step(
    "the frame carries exactly its documented columns",
    c("row", "column", "raw", "declared_type", "reason"), names(clean)
  )
  qa_step("a clean metadata object has zero import errors", 0L, nrow(clean))

  dirty <- metadata_import_errors(DTAMetaData(
    title = "dirty", transmission = list(date_last_transfer = "2026-12-31 at the earliest")
  ))
  qa_step("one row is recorded for the one coerced value", 1L, nrow(dirty))
  qa_step("row is always NA - metadata has no rows to point at", TRUE, is.na(dirty$row[[1]]))
  qa_step("column carries the metadata field path", "transmission$date_last_transfer", dirty$column[[1]])
})

test_that("OQ-META-016 | messages surfaces a metadata object's own import issues | REQ-META-016", {
  clean <- as.data.frame(messages(DTAMetaData(title = "clean")))
  qa_step(
    "the frame carries the same ten columns as a table's messages",
    c("id", "dataset", "target", "severity", "source", "rule_id", "row", "column", "keyword", "message"),
    names(clean)
  )
  qa_step("a clean metadata object reports no messages", 0L, nrow(clean))

  md <- DTAMetaData(title = "dirty", date = "2026-05-01 pending signature")
  msgs <- as.data.frame(messages(md))
  qa_step("one message is reported for the one import issue", 1L, nrow(msgs))
  qa_step(
    "it is tagged as an import finding against the metadata target, not any dataset",
    list(source = "import", target = "metadata", dataset = NA_character_),
    list(source = msgs$source[[1]], target = msgs$target[[1]], dataset = msgs$dataset[[1]])
  )
  qa_check(
    "the message names both the part that was kept and the part that was dropped",
    grepl("2026-05-01", msgs$message[[1]], fixed = TRUE) &&
      grepl("pending signature", msgs$message[[1]], fixed = TRUE)
  )
})

# ---- YAML round trip ------------------------------------------------------------------

test_that("OQ-META-017 | a full metadata document survives a YAML round trip | REQ-META-017", {
  original <- qmeta_full()
  path <- file.path(qa_tempdir(), "metadata.yaml")
  as_list <- as.list(original)
  yaml::write_yaml(as_list, path)

  expected_keys <- c(
    "authorized_for_corrections", "date", "dtatools_version", "error_handling", "header", "receiver",
    "sections", "study", "supplier", "template", "title", "transmission", "version", "version_history"
  )
  qa_step("every accepted key the fixture set is written", expected_keys, sort(names(as_list)))

  raw <- qa_read_yaml(path)
  qa_step("the written date is an ISO string, not the underlying numeric day count", "2026-01-15", raw$date)
  qa_check("it is character, never numeric", is.character(raw$date))

  restored <- do.call(DTAMetaData, raw)

  qa_step("title survives", original@title, restored@title)
  qa_step("version survives", original@version, restored@version)
  qa_step("date survives", original@date, restored@date)
  qa_step("header survives", original@header, restored@header)
  qa_step("study identifiers survive", list(id = "DEMO-001", protocol_id = "PROTOCOL-01"), restored@study)
  qa_step("section paragraphs survive", "Review files.\n\nReport discrepancies.", restored@sections$responsibilities$text)
  qa_step("error_handling survives", original@error_handling, restored@error_handling)
  qa_step(
    "authorized_for_corrections survives",
    original@authorized_for_corrections, restored@authorized_for_corrections
  )
  qa_step("receiver survives, contacts and all", original@receiver, restored@receiver)
  qa_step("supplier survives", original@supplier, restored@supplier)
  qa_step("template survives - it is machine-owned provenance and must round-trip exactly", original@template, restored@template)
  qa_step("dtatools_version survives as the same text", "1.2.3", restored@dtatools_version)
  qa_step("the whole transmission survives, its dates as dates", original@transmission, restored@transmission)
  qa_step("every section survives, title and text", original@sections, restored@sections)

  qa_step(
    "every version_history record survives, its date as the ISO text it was written as",
    list(
      list(version = "1.0", date = "2025-10-01", changes = "Initial version"),
      list(version = "2.0", date = "2026-01-15", changes = "Final review and approval")
    ),
    restored@version_history
  )
  qa_step(
    "and get_version_history_df() still normalises them back to the original Dates",
    c("2025-10-01", "2026-01-15"),
    format(get_version_history_df(restored)$date, "%Y-%m-%d")
  )
})

test_that("OQ-META-018 | import_issues is never written to YAML, but the original text of a qualified date is, so a round trip reproduces the issue | REQ-META-017 REQ-META-018", {
  # Every kind of issue the requirement names, on each field that can raise it:
  # the text, the reason, and the date it resolves to (none for a phrase).
  cases <- list(
    list(field = "date", raw = "2026-05-01 pending signature", reason = "trailing_residue", resolved = "2026-05-01"),
    list(field = "date", raw = "after approval", reason = "not_convertible", resolved = NA_character_),
    list(field = "date_first_transfer", raw = "2026-01-10 in the morning", reason = "trailing_residue", resolved = "2026-01-10"),
    list(field = "date_last_transfer", raw = "2026-12-31 at the earliest", reason = "trailing_residue", resolved = "2026-12-31")
  )
  value_of <- function(md, field) if (field == "date") md@date else md@transmission[[field]]
  written_of <- function(x, field) if (field == "date") x$date else x$transmission[[field]]
  round_trip <- function(md) {
    path <- file.path(qa_tempdir(), "metadata.yaml")
    yaml::write_yaml(as.list(md), path)
    do.call(DTAMetaData, qa_read_yaml(path))
  }

  for (case in cases) {
    label <- paste0(case$field, " '", case$raw, "'")
    original <- if (case$field == "date") {
      DTAMetaData(title = "t", date = case$raw)
    } else {
      DTAMetaData(title = "t", transmission = stats::setNames(list(case$raw), case$field))
    }
    qa_step(paste0(label, ": the source object has one import issue"), 1L, nrow(metadata_import_errors(original)))

    as_list <- as.list(original)
    qa_check(paste0(label, ": as.list() never carries import_issues"), !"import_issues" %in% names(as_list))
    qa_step(paste0(label, ": the original text is written"), case$raw, written_of(as_list, case$field))

    restored <- round_trip(original)
    issues <- metadata_import_errors(restored)
    qa_step(paste0(label, ": the reloaded document reports one issue"), 1L, nrow(issues))
    qa_step(
      paste0(label, ": with the same reason and raw text"),
      list(reason = case$reason, raw = case$raw),
      list(reason = issues$reason[[1]], raw = issues$raw[[1]])
    )
    qa_step(
      paste0(label, ": and the date it resolved to"),
      case$resolved, format(value_of(restored, case$field), "%Y-%m-%d")
    )

    # A value changed after loading is written as itself and carries no issue.
    changed <- original
    if (case$field == "date") {
      changed@date <- as.Date("2027-02-03")
    } else {
      changed@transmission[[case$field]] <- as.Date("2027-02-03")
    }
    qa_step(paste0(label, ": a changed value is written as itself"), "2027-02-03", written_of(as.list(changed), case$field))
    reread <- round_trip(changed)
    qa_step(paste0(label, ": and reads back without an issue"), 0L, nrow(metadata_import_errors(reread)))
    qa_step(paste0(label, ": as the new date"), "2027-02-03", format(value_of(reread, case$field), "%Y-%m-%d"))
  }
})

# ---- the tool version stamp --------------------------------------------------------

test_that("OQ-META-023 | dtatools_version accepts a bare version number and nothing else, is written before template, and a two-part value stays text | REQ-META-023", {
  for (ok in c("0.29.0", "1", "1.0", "0.29.0.9000", "1.2-3")) {
    qa_step(paste0("'", ok, "' is accepted unchanged"), ok, DTAMetaData(dtatools_version = ok)@dtatools_version)
  }
  qa_step("an unset value stays NULL", NULL, DTAMetaData()@dtatools_version)

  bad <- list(
    "empty" = "", "blank" = " ", "trailing space" = "0.29.0 ", "trailing newline" = "1.0\n",
    "leading v" = "v0.29", "not a number" = "abc", "trailing dot" = "0.29.",
    "NA" = NA_character_, "two strings" = c("1.0", "2.0"), "a double" = 0.29,
    "an integer" = 1L, "a logical" = TRUE
  )
  for (label in names(bad)) {
    err <- tryCatch(DTAMetaData(dtatools_version = bad[[label]]), error = function(e) e)
    qa_check(
      paste("a value that is", label, "is rejected, naming the field"),
      inherits(err, "error") && grepl("dtatools_version", conditionMessage(err), fixed = TRUE)
    )
  }

  stamped <- as.list(DTAMetaData(
    title = "T", version = "1.0", template = list(id = "tpl", version = "1"),
    dtatools_version = "0.1.0"
  ))
  qa_step("the stamp is written", "0.1.0", stamped$dtatools_version)
  qa_check(
    "and sits before template",
    match("dtatools_version", names(stamped)) < match("template", names(stamped))
  )
  qa_check(
    "an unset stamp is omitted, not written empty",
    !"dtatools_version" %in% names(as.list(DTAMetaData(title = "T", version = "1.0")))
  )

  # "1.0" would read back as the number 1 if the writer left it unquoted.
  path <- file.path(qa_tempdir(), "stamp.yaml")
  two_part <- DTAMetaData(title = "T", version = "1.0", dtatools_version = "1.0")
  yaml::write_yaml(list(metadata = as.list(two_part)), path)
  qa_step("a two-part value is written as text", "1.0", qa_read_yaml(path)$metadata$dtatools_version)
  qa_step(
    "and reads back as the same text",
    "1.0", read_dta_from_yaml(path)@metadata@dtatools_version
  )

  # The linter vets the same field. Unquoted, YAML reads 0.29 as a number.
  lint_path <- file.path(qa_tempdir(), "stamp_lint.yaml")
  writeLines(c("metadata:", "  title: T", "  version: '1'", "  dtatools_version: 0.29"), lint_path)
  found <- lint_dta(lint_path)
  row <- found[found$code == "metadata_invalid", ]
  qa_step("a non-text stamp is one metadata_invalid finding", 1L, nrow(row))
  qa_step("at severity error", "error", row$severity)
  qa_check("that names the field", grepl("dtatools_version", row$message, fixed = TRUE))
})

test_that("OQ-META-025 | a corrected metadata date is no longer an import error | REQ-META-025", {
  md <- DTAtools::DTAMetaData(title = "Corrected", date = "tbd")
  qa_step("the unreadable date is reported", "date", DTAtools::metadata_import_errors(md)$column)
  md@date <- as.Date("2026-01-15")
  qa_step("after the correction nothing is reported", 0L, nrow(DTAtools::metadata_import_errors(md)))
})

test_that("OQ-META-026 | a version history date that cannot be read is an import issue, the record kept | REQ-META-026", {
  record <- function(date) list(version = "1", date = date, changes = "x")
  md <- DTAMetaData(title = "t", version_history = list(
    record("2026-12-31 (pending approval)"), record("17.12.2024"), record("2026-01-31"),
    record(20241217)
  ))
  issues <- metadata_import_errors(md)
  qa_step(
    "the two texts and the number are reported, the third record is a date",
    c("version_history[[1]]$date", "version_history[[2]]$date", "version_history[[4]]$date"), issues$column
  )
  qa_step("the words are still in the record", "2026-12-31 (pending approval)", md@version_history[[1]]$date)
})

test_that("OQ-META-027 | a text field takes one string and date takes one date | REQ-META-027", {
  refused <- function(expr) {
    tryCatch(
      {
        expr
        FALSE
      },
      error = function(e) grepl("must be a single", conditionMessage(e), fixed = TRUE)
    )
  }
  qa_check("two titles are refused", refused(DTAMetaData(title = c("a", "b"))))
  qa_check("a missing version is refused", refused(DTAMetaData(version = NA_character_)))
  qa_check("two headers are refused", refused(DTAMetaData(header = c("a", "b"))))
  qa_check(
    "two dates are refused",
    refused(DTAMetaData(date = as.Date(c("2026-01-01", "2026-02-02"))))
  )
  md <- DTAMetaData(title = "t")
  qa_check("an assigned vector is refused too", refused(md@error_handling <- c("a", "b")))
})

test_that("OQ-META-028 | a date that names no day is reported, a phrase is not | REQ-META-008", {
  md <- DTAMetaData(title = "t", transmission = list(
    date_first_transfer = "2026-02-30", date_last_transfer = "after approval"
  ))
  qa_step("one issue, for the impossible date", "transmission$date_first_transfer", metadata_import_errors(md)$column)
  qa_step("which is kept as written", "2026-02-30", md@transmission$date_first_transfer)
})
