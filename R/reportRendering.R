#' @keywords internal
#' @title Escape Text for HTML Embedding
#' @description
#' Vectorized function that escapes special HTML characters in character vectors
#' for safe embedding in HTML text and attribute contexts.
#' @param x A character vector (or coercible to character). Non-character values
#'   are coerced with `as.character()`. `NA` values are treated as empty strings.
#' @return A character vector of the same length as `x` with HTML entities escaped.
#'   Ampersands are always escaped first to avoid double-escaping.
.report_html_escape <- function(x) {
  x <- as.character(x)
  x <- ifelse(is.na(x), "", x)
  # Escape & first, then <, >, ", ' to avoid double-escaping
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  x <- gsub("'", "&#39;", x, fixed = TRUE)
  x
}

#' @keywords internal
#' @title Placeholder for Missing Values in the Report
#' @description
#' The em dash shown for missing/unknown values, built via `intToUtf8()`
#' rather than a literal character so this file's source stays pure ASCII
#' (`R CMD check` flags non-ASCII bytes in code, comments excepted).
#' @return A length-1 character string holding a single em dash.
.report_em_dash <- function() {
  intToUtf8(8212L)
}


#' @keywords internal
#' @title Map Validation Status to CSS-Safe Token
#' @description
#' Maps a status string from validation results (or a simplified three-way status)
#' to one of three CSS-class-safe tokens: "pass", "fail", or "pending".
#' @param status A character string (possibly `NA`). Expected values:
#'   "validated", "failed", "skipped", "not_validated", "outdated", or the simplified
#'   "pass", "fail", "pending".
#' @return One of "pass", "fail", or "pending".
.report_status_label <- function(status) {
  if (length(status) != 1 || is.na(status)) {
    return("pending")
  }

  status <- as.character(status)

  if (status %in% c("failed", "fail")) {
    return("fail")
  }

  if (status %in% c("validated", "pass")) {
    return("pass")
  }

  # Anything else: "skipped", "not_validated", "outdated", unrecognized -> "pending"
  "pending"
}


#' @keywords internal
#' @title Display Label for Status Class
#' @description
#' Maps a status CSS class ("pass", "fail", "pending") to a human-readable display label.
#' @param status_class One of "pass", "fail", or "pending".
#' @return A capitalized display label: "Pass", "Fail", or "Pending".
.report_status_display <- function(status_class) {
  switch(status_class,
    pass = "Pass",
    fail = "Fail",
    pending = "Pending",
    "Unknown"
  )
}


#' @keywords internal
#' @title Add the Metadata Axis to the Overview Rows
#' @description
#' `results()` carries one row per dataset target and none for metadata: the
#' metadata verdict is computed by `check()` and kept on the object, never in
#' the frame `results()` returns. The overview is the first thing a reviewer
#' reads and for many it is the only thing, so a transfer that is invalid ONLY
#' because of a metadata import error must not headline as "everything passed"
#' while the fault sits in a message row further down the same page.
#'
#' One row is added for the metadata axis when, and only when, it has something
#' to report. A clean transfer's overview stays a statement about its targets,
#' which is what the per-target table below the cards is for.
#' @param x The object being reported on.
#' @param results_df The frame returned by `results(x)`.
#' @return `results_df`, with one metadata row appended where warranted.
.report_with_metadata_row <- function(x, results_df) {
  if (!inherits(x, "DTAtools::DTA")) {
    return(results_df)
  }
  md <- tryCatch(metadata(x), error = function(e) NULL)
  if (is.null(md)) {
    return(results_df)
  }
  errors <- tryCatch(metadata_import_errors(md), error = function(e) NULL)
  n_errors <- if (is.data.frame(errors)) nrow(errors) else 0L
  if (n_errors == 0) {
    return(results_df)
  }

  # Built from the frame itself, so the row keeps every column results() has
  # and the right type for each, whatever that set becomes.
  row <- if (is.data.frame(results_df) && ncol(results_df) > 0) {
    out <- results_df[NA_integer_, , drop = FALSE]
    rownames(out) <- NULL
    out
  } else {
    data.frame(
      dataset = NA_character_, target = NA_character_, target_type = NA_character_,
      status = NA_character_, n_columnspec_errors = NA_integer_,
      n_rule_errors = NA_integer_, n_import_errors = NA_integer_,
      stringsAsFactors = FALSE
    )
  }
  # Blank rather than NA: this cell renders straight into the table, and the
  # metadata axis belongs to the transfer rather than to any one dataset.
  row$dataset <- ""
  row$target <- "metadata"
  if ("target_type" %in% names(row)) {
    row$target_type <- "metadata"
  }
  row$status <- "failed"
  row$n_columnspec_errors <- 0L
  row$n_rule_errors <- 0L
  row$n_import_errors <- as.integer(n_errors)

  if (!is.data.frame(results_df) || nrow(results_df) == 0) {
    return(row)
  }
  rbind(results_df, row)
}


#' @keywords internal
#' @title File-Count Findings of a Checked DTA
#' @description
#' The rows of the `"last_file_count_findings"` attribute `check()` leaves on a
#' DTA. Like the metadata axis, a file count outside the declared bounds fails
#' the run (`last_validation_ok`) without appearing in `results()` or
#' `messages()`, so the report folds it in itself.
#' @param x The object being reported on.
#' @return A data frame with at least one row, or `NULL` when there is nothing
#'   to report (also for an unchecked DTA, which has no attribute).
.report_file_count_findings <- function(x) {
  f <- attr(x, "last_file_count_findings", exact = TRUE)
  if (is.data.frame(f) && nrow(f) > 0 && all(c("dataset", "message") %in% names(f))) f else NULL
}

#' @keywords internal
#' @title Add the File-Count Axis to the Overview Rows
#' @description
#' One failed row per dataset whose file count is outside its declared bounds,
#' appended to the `results()` frame, so the overview cards agree with
#' `last_validation_ok`.
#' @param x The object being reported on.
#' @param results_df The frame returned by `results(x)`.
#' @return `results_df` with the rows appended.
.report_with_file_count_rows <- function(x, results_df) {
  f <- .report_file_count_findings(x)
  if (is.null(f)) {
    return(results_df)
  }
  n <- nrow(f)
  rows <- if (is.data.frame(results_df) && ncol(results_df) > 0) {
    results_df[rep(NA_integer_, n), , drop = FALSE]
  } else {
    data.frame(
      dataset = rep(NA_character_, n), target = NA_character_,
      target_type = NA_character_, status = NA_character_,
      n_columnspec_errors = NA_integer_, n_rule_errors = NA_integer_,
      n_import_errors = NA_integer_, stringsAsFactors = FALSE
    )
  }
  rownames(rows) <- NULL
  rows$dataset <- as.character(f$dataset)
  rows$target <- "file count"
  if ("target_type" %in% names(rows)) {
    rows$target_type <- "file count"
  }
  rows$status <- "failed"
  rows$n_columnspec_errors <- 0L
  rows$n_rule_errors <- 0L
  rows$n_import_errors <- 0L

  if (!is.data.frame(results_df) || nrow(results_df) == 0) {
    return(rows)
  }
  rbind(results_df, rows)
}

#' @keywords internal
#' @title Add the File-Count Findings to the Messages Table
#' @description
#' One message row per finding, appended after the ids `messages()` assigned.
#' Called after the inspect panels are built: a finding has no inspect detail.
#' @param x The object being reported on.
#' @param msgs The frame returned by `messages(x, as_tibble = FALSE)`.
#' @return `msgs` with the rows appended.
.report_with_file_count_messages <- function(x, msgs) {
  f <- .report_file_count_findings(x)
  if (is.null(f) || !is.data.frame(msgs)) {
    return(msgs)
  }
  n <- nrow(f)
  rows <- msgs[rep(NA_integer_, n), , drop = FALSE]
  rownames(rows) <- NULL
  rows$id <- as.integer(max(c(0L, msgs$id), na.rm = TRUE) + seq_len(n))
  rows$dataset <- as.character(f$dataset)
  rows$target <- "file count"
  rows$severity <- "error"
  rows$source <- "file_count"
  rows$message <- as.character(f$message)
  if (nrow(msgs) == 0) {
    return(rows)
  }
  rbind(msgs, rows)
}


#' @keywords internal
#' @title Container Findings of a Checked DTA
#' @description
#' The rows of the `"last_container_findings"` attribute `check()` leaves on a
#' DTA (see `container_findings()`). Like the file count, a file outside its
#' container affects the verdict without appearing in `results()` or
#' `messages()`, so the report folds it in itself.
#' @param x The object being reported on.
#' @return A data frame with at least one row, or `NULL` when there is nothing
#'   to report (also for an unchecked DTA, which has no attribute).
.report_container_findings <- function(x) {
  f <- attr(x, "last_container_findings", exact = TRUE)
  if (is.data.frame(f) && nrow(f) > 0 && all(c("dataset", "status", "message") %in% names(f))) f else NULL
}

# The file a finding is about, so findings of one dataset stay distinguishable.
.report_container_target <- function(f) {
  nm <- ifelse(is.na(f$file), basename(as.character(f$item)), as.character(f$file))
  paste0("container: ", nm)
}

#' @keywords internal
#' @title Add the Container Axis to the Overview Rows
#' @description
#' One row per file not known to be inside its container: `failed` for a file
#' that is `outside` (`ok` FALSE), pending for `unverified` and `unrecorded`
#' (`ok` NA).
#' @param x The object being reported on.
#' @param res The frame returned by `results(x)`.
#' @return `res` with the rows appended.
.report_with_container_rows <- function(x, res) {
  f <- .report_container_findings(x)
  if (is.null(f)) {
    return(res)
  }
  n <- nrow(f)
  rows <- if (is.data.frame(res) && ncol(res) > 0) {
    res[rep(NA_integer_, n), , drop = FALSE]
  } else {
    data.frame(
      dataset = rep(NA_character_, n), target = NA_character_,
      target_type = NA_character_, status = NA_character_,
      n_columnspec_errors = NA_integer_, n_rule_errors = NA_integer_,
      n_import_errors = NA_integer_, stringsAsFactors = FALSE
    )
  }
  rownames(rows) <- NULL
  rows$dataset <- as.character(f$dataset)
  rows$target <- .report_container_target(f)
  if ("target_type" %in% names(rows)) {
    rows$target_type <- "container"
  }
  rows$status <- ifelse(f$status == "outside", "failed", "not_validated")
  rows$n_columnspec_errors <- 0L
  rows$n_rule_errors <- 0L
  rows$n_import_errors <- 0L

  if (!is.data.frame(res) || nrow(res) == 0) {
    return(rows)
  }
  rbind(res, rows)
}

#' @keywords internal
#' @title Add the Container Findings to the Messages Table
#' @description
#' One message row per finding, appended after the ids `messages()` assigned:
#' severity `error` for `outside`, `warning` for the others. Called after the
#' inspect panels are built: a finding has no inspect detail.
#' @param x The object being reported on.
#' @param msgs The frame returned by `messages(x, as_tibble = FALSE)`.
#' @return `msgs` with the rows appended.
.report_with_container_messages <- function(x, msgs) {
  f <- .report_container_findings(x)
  if (is.null(f) || !is.data.frame(msgs)) {
    return(msgs)
  }
  n <- nrow(f)
  rows <- msgs[rep(NA_integer_, n), , drop = FALSE]
  rownames(rows) <- NULL
  rows$id <- as.integer(max(c(0L, msgs$id), na.rm = TRUE) + seq_len(n))
  rows$dataset <- as.character(f$dataset)
  rows$target <- .report_container_target(f)
  rows$severity <- ifelse(f$status == "outside", "error", "warning")
  rows$source <- "container"
  rows$message <- as.character(f$message)
  if (nrow(msgs) == 0) {
    return(rows)
  }
  rbind(msgs, rows)
}

#' @keywords internal
#' @title Build Validation Summary HTML Section
#' @description
#' Renders the top-level summary section with pass/fail/pending counts and
#' a table of per-dataset/target results. A target whose verdict no longer
#' applies (`status` "outdated") counts as pending, is shown as "Outdated", and
#' a note says why.
#' @param results_df A data.frame from `DTAtools::results(dta)` with columns
#'   `dataset`, `target`, `target_type`, `status`, `n_columnspec_errors`,
#'   `n_rule_errors`, `n_import_errors`.
#' @return A length-1 character string containing the HTML section.
.report_summary_html <- function(results_df) {
  if (is.null(results_df) || nrow(results_df) == 0) {
    results_df <- data.frame(
      dataset = character(0),
      target = character(0),
      target_type = character(0),
      status = character(0),
      n_columnspec_errors = integer(0),
      n_rule_errors = integer(0),
      n_import_errors = integer(0),
      stringsAsFactors = FALSE
    )
  }

  # Classify each row by status. `vapply()`, not `sapply()`: `sapply()` over
  # a zero-length input (the empty-DTA case just above) returns `list()`
  # instead of `character(0)`, which breaks the `== "pass"` comparisons below.
  status_classes <- vapply(results_df$status, .report_status_label, character(1))
  n_pass <- sum(status_classes == "pass")
  n_fail <- sum(status_classes == "fail")
  n_pending <- sum(status_classes == "pending")

  # Build table rows
  tbody_rows <- if (nrow(results_df) == 0) {
    ""
  } else {
    paste0(
      "<tr data-dataset=\"",
      .report_html_escape(results_df$dataset),
      "\" data-target=\"",
      .report_html_escape(results_df$target),
      "\" data-status=\"",
      status_classes,
      "\">",
      "<td>", .report_html_escape(results_df$dataset), "</td>",
      "<td>", .report_html_escape(results_df$target), "</td>",
      "<td><span class=\"status-badge status-",
      status_classes,
      "\">",
      # vapply, not a direct vector call: .report_status_display() uses
      # switch(), which requires a length-1 EXPR per call (an R CMD check
      # ERROR under R >= 4, not just a warning, once results_df has more
      # than one row).
      ifelse(
        results_df$status %in% "outdated", "Outdated",
        vapply(status_classes, .report_status_display, character(1))
      ),
      "</span></td>",
      "<td>",
      # dta_format_count(): a count past the integer range is a double, which
      # paste() would write as 3e+09.
      ifelse(is.na(results_df$n_columnspec_errors), .report_em_dash(), dta_format_count(results_df$n_columnspec_errors)),
      "</td>",
      "<td>",
      ifelse(is.na(results_df$n_rule_errors), .report_em_dash(), dta_format_count(results_df$n_rule_errors)),
      "</td>",
      "<td>",
      ifelse(is.na(results_df$n_import_errors), .report_em_dash(), dta_format_count(results_df$n_import_errors)),
      "</td>",
      "</tr>",
      collapse = "\n"
    )
  }

  n_outdated <- sum(results_df$status %in% "outdated")
  outdated_note <- if (n_outdated > 0) {
    paste0(
      "<p class=\"report-outdated\">Outdated: ", dta_count_noun(n_outdated, "target", "targets"),
      " changed after the check (the data or the specification). The recorded verdict no longer applies, ",
      "and any message listed for such a target is about what was checked then. Run check() again.</p>"
    )
  } else {
    ""
  }

  glue::glue(
    '<section class="report-summary">
  <h2>Overview</h2>
  <div class="report-summary-cards">
    <div class="summary-card pass"><span class="summary-count">{n_pass}</span><span class="summary-label">Passed</span></div>
    <div class="summary-card fail"><span class="summary-count">{n_fail}</span><span class="summary-label">Failed</span></div>
    <div class="summary-card pending"><span class="summary-count">{n_pending}</span><span class="summary-label">Pending</span></div>
  </div>
  {outdated_note}
  <table class="report-table report-summary-table">
    <thead><tr><th>Dataset</th><th>Target</th><th>Status</th><th>Columnspec errors</th><th>Rule errors</th><th>Import errors</th></tr></thead>
    <tbody>
{if (nrow(results_df) > 0) tbody_rows else ""}
    </tbody>
  </table>
</section>'
  )
}


#' @keywords internal
#' @title What a Validation Report Was Run Over
#' @description
#' One row per input a checked DTA's verdict rests on, so a filed report can be
#' tied back to the data it describes: for a tabular dataset, every loaded
#' table -- with the delivered file(s) a streamed Arrow dataset scans and the
#' content-hash stamp an in-memory table carries -- and for a file dataset,
#' every delivered path. The `Kind` of a table is `streamed` (an Arrow
#' dataset), `lazy query` (an Arrow query: over a dataset it is named by that
#' dataset's files, over an Arrow Table held in memory it has no source file;
#' either way it carries no hash stamp), `one-shot stream` (a record batch
#' reader: nothing to name, nothing to hash) or `in memory`. Sizes and
#' modification times are read from the file
#' system. An input that was changed since `check()` saw it (the file of a
#' streamed table or of a file dataset, or a table in memory) says so instead:
#' what is there now is not what the verdict rests on. A streamed table that was
#' restored with `readRDS()` is named by the files `check()` recorded. A file on a
#' file system other than the local one is named, and said to be `not
#' available`. Nothing is
#' hashed here, because a delivery can be tens of gigabytes
#' and the report must not re-read it.
#' @param x A DTA object.
#' @return A data frame with columns `Dataset`, `Table`, `Kind`, `Source file`,
#'   `Size (bytes)`, `Modified (UTC)`, `Content hash` and `Container` (the
#'   container chain the file arrived through, joined with " > "; "loose" when
#'   delivered with `load_delivery()` outside any container, "on its own" when
#'   read with `load_file()`, "not recorded" without a record; empty only for
#'   a dataset with no container entry); zero rows when no dataset has data
#'   attached.
.report_inputs_df <- function(x) {
  input_row <- function(dataset, table, kind, path = NA_character_, hash = NA_character_,
                        container = "", changed = FALSE, local = TRUE) {
    size <- NA_character_
    modified <- NA_character_
    if (is.na(path) && changed) {
      size <- "changed since validation"
    } else if (!is.na(path) && !local) {
      size <- "not available"
    } else if (!is.na(path)) {
      info <- suppressWarnings(file.info(path))
      if (is.na(info$size)) {
        size <- "file not found"
      } else if (changed) {
        size <- "changed since validation"
      } else {
        size <- format(info$size, scientific = FALSE, big.mark = "")
        modified <- format(info$mtime, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
      }
    }
    data.frame(
      Dataset = dataset, Table = table, Kind = kind, `Source file` = path,
      `Size (bytes)` = size, `Modified (UTC)` = modified, `Content hash` = hash,
      Container = container,
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }

  rows <- list()
  for (ds in x@datasets) {
    id <- ds@id
    prov <- dta_provenance(ds)
    # "" for a dataset none of whose entries needs a container.
    has_container <- length(ds@files) > 0L && any(vapply(
      ds@files, function(h) !is.null(dta_effective_container(x, h)$filename), logical(1)
    ))
    chain_of <- function(key) {
      rec <- prov[[key]]
      if (is.null(rec)) {
        return(if (has_container) "not recorded" else "")
      }
      chain <- as.character(rec$container)
      if (length(chain)) {
        paste(chain, collapse = " > ")
      } else if (!has_container) {
        ""
      } else if (identical(rec$via, "file")) {
        "on its own"
      } else {
        "loose"
      }
    }
    if (inherits(ds, "DTAtools::DTADataSetFile")) {
      checked <- unname(Filter(function(e) !is.na(e$path), ds@validation_index))
      checked <- stats::setNames(lapply(checked, `[[`, "file_hash"), vapply(checked, `[[`, character(1), "path"))
      for (path in ds@file_paths) {
        hash <- checked[[path]]
        changed <- !is.null(hash) && !identical(hash, dta_file_fingerprint(path))
        rows[[length(rows) + 1L]] <- input_row(id, NA_character_, "file", path, container = chain_of(path), changed = changed)
      }
      next
    }
    tables <- tryCatch(ds@tables, error = function(e) list())
    table_names <- names(tables) %||% rep("", length(tables))
    for (k in seq_along(tables)) {
      tbl <- tables[[k]]
      # Every input is listed, named or not.
      nm <- if (nzchar(table_names[[k]])) table_names[[k]] else paste0("table ", k)
      entry <- ds@validation_index[[nm]]
      if (dta_table_is_lazy(tbl) && dta_table_is_detached(tbl)) {
        # Restored from a file: what it read is known from the check only.
        recorded <- entry$source_signal
        kind <- if (inherits(tbl, "Dataset")) {
          "streamed"
        } else if (inherits(tbl, "RecordBatchReader")) {
          "one-shot stream"
        } else {
          "lazy query"
        }
        now <- dta_files_signal(names(recorded))
        for (path in names(recorded) %||% NA_character_) {
          rows[[length(rows) + 1L]] <- input_row(
            id, nm, kind, path,
            container = chain_of(nm),
            changed = !is.na(path) && !identical(now[[path]], recorded[[path]])
          )
        }
      } else if (inherits(tbl, "Dataset") || inherits(tbl, "arrow_dplyr_query")) {
        files <- unique(dta_lazy_source_files(tbl))
        if (length(files) == 0) files <- NA_character_
        kind <- if (inherits(tbl, "Dataset")) "streamed" else "lazy query"
        changed <- dta_changed_files(tbl, entry$source_signal)
        local <- dta_local_source_files(tbl)
        for (path in files) {
          rows[[length(rows) + 1L]] <- input_row(id, nm, kind, path, container = chain_of(nm), changed = path %in% changed, local = path %in% local)
        }
      } else if (inherits(tbl, "RecordBatchReader")) {
        # Read once and spent: no file to name and nothing to hash.
        rows[[length(rows) + 1L]] <- input_row(id, nm, "one-shot stream", container = chain_of(nm))
      } else {
        rows[[length(rows) + 1L]] <- input_row(
          id, nm, "in memory",
          hash = dta_table_hash_stamp(tbl) %||% NA_character_,
          container = chain_of(nm),
          changed = !is.null(entry$table_hash) && !identical(entry$table_hash, dta_table_signal_now(tbl))
        )
      }
    }
  }

  if (length(rows) == 0) {
    return(input_row("", "", "")[0, , drop = FALSE])
  }
  do.call(rbind, rows)
}

#' @keywords internal
#' @title Build the Inputs Section of a Validation Report
#' @param x A DTA object.
#' @return A character string of HTML.
.report_inputs_html <- function(x) {
  df <- .report_inputs_df(x)
  body <- if (nrow(df) == 0) {
    '<p class="report-inputs-empty">No data was attached to any dataset of this transfer.</p>'
  } else {
    .report_kv_table_html(df)
  }
  paste0(
    '<section class="report-inputs">\n  <h2>Inputs</h2>\n  ',
    body,
    "\n</section>"
  )
}

#' @keywords internal
#' @title Build Messages Table HTML Section
#' @description
#' Renders the messages table with filter controls and support for "show more" toggles
#' on repeated identical messages.
#' @param messages_df A data.frame from `DTAtools::messages(dta, as_tibble = FALSE)`
#'   with columns `id`, `dataset`, `target`, `severity`, `source`, `rule_id`,
#'   `row`, `column`, `keyword`, `message`.
#' @param max_repeats Positive integer or `NULL`/`Inf`. Rows beyond the first
#'   `max_repeats` of an identical message group are hidden by default.
#' @return A length-1 character string containing the HTML section.
.report_messages_table_html <- function(messages_df, max_repeats = 5) {
  # Validate before the empty-data early return below, so an invalid
  # `max_repeats` is rejected consistently regardless of how much data
  # happens to be present -- a DTA with zero messages must not silently let
  # a bad `max_repeats` through. Capping compares `rank_within_group ==
  # max_repeats` with exact equality (see below), which only ever matches
  # for a whole number; a non-integer such as `2.5` would cap rows (`>`
  # matches ranks 3+) without ever emitting the "show more" toggle to reveal
  # them again, so whole-number-ness is enforced here, not just positivity.
  capping_enabled <- !is.null(max_repeats) && is.finite(max_repeats)
  if (capping_enabled && (max_repeats < 1 || max_repeats != round(max_repeats))) {
    cli::cli_abort(
      "'max_repeats' must be a positive whole number, or NULL/Inf to disable capping."
    )
  }

  if (is.null(messages_df) || nrow(messages_df) == 0) {
    # Empty table with filter controls
    return(
      '<section class="report-messages">
  <h2>Validation messages</h2>
  <div class="report-controls">
    <input type="text" class="report-filter-text" data-filter-target="messages-table" placeholder="Filter messages...">
    <select class="report-filter-select" data-filter-column="dataset" data-filter-target="messages-table">
      <option value="">All datasets</option>
    </select>
    <select class="report-filter-select" data-filter-column="target" data-filter-target="messages-table">
      <option value="">All targets</option>
    </select>
    <select class="report-filter-select" data-filter-column="source" data-filter-target="messages-table">
      <option value="">All sources</option>
    </select>
  </div>
  <table class="report-table report-messages-table" id="messages-table">
    <thead>
      <tr>
        <th class="sortable" data-sort-key="id">ID</th>
        <th class="sortable" data-sort-key="dataset">Dataset</th>
        <th class="sortable" data-sort-key="target">Target</th>
        <th class="sortable" data-sort-key="source">Source</th>
        <th class="sortable" data-sort-key="row">Row</th>
        <th class="sortable" data-sort-key="column">Column</th>
        <th class="sortable" data-sort-key="rule_id">Rule</th>
        <th class="sortable" data-sort-key="message">Message</th>
      </tr>
    </thead>
    <tbody>
    </tbody>
  </table>
</section>'
    )
  }

  # Build composite key for grouping: dataset|target|source|rule_id|column|keyword|message.
  # NA is mapped to a placeholder token so a real value can never collide with
  # a missing one, and the join separator is a control character unlikely to
  # appear in real data -- this key is never shown to the user, just used to
  # tell repeated messages apart. Both come from intToUtf8() rather than
  # literal characters so this file's source stays pure ASCII (R CMD check
  # flags non-ASCII bytes in code, comments excepted).
  na_marker <- intToUtf8(8709L) # U+2205 EMPTY SET
  key_sep <- intToUtf8(9247L) # U+241F SYMBOL FOR UNIT SEPARATOR
  make_key <- function(dataset, target, source, rule_id, column, keyword, message) {
    dataset <- if (is.na(dataset)) na_marker else as.character(dataset)
    target <- if (is.na(target)) na_marker else as.character(target)
    source <- if (is.na(source)) na_marker else as.character(source)
    rule_id <- if (is.na(rule_id)) na_marker else as.character(rule_id)
    column <- if (is.na(column)) na_marker else as.character(column)
    keyword <- if (is.na(keyword)) na_marker else as.character(keyword)
    message <- if (is.na(message)) na_marker else as.character(message)
    paste(dataset, target, source, rule_id, column, keyword, message, sep = key_sep)
  }

  keys <- mapply(
    make_key,
    messages_df$dataset, messages_df$target, messages_df$source,
    messages_df$rule_id, messages_df$column, messages_df$keyword,
    messages_df$message,
    SIMPLIFY = TRUE
  )

  # Assign group number based on first appearance
  unique_keys <- unique(keys)
  group_num <- match(keys, unique_keys)

  # Rank within each group (for capping logic)
  rank_within_group <- stats::ave(seq_along(keys), keys, FUN = seq_along)

  # Count total rows per group
  group_total <- stats::ave(seq_along(keys), keys, FUN = length)

  # `capping_enabled` and validation already resolved above, before the
  # empty-data early return. `&&`/`||` require length-1 operands (an error,
  # not just a warning, since R 4.3), so re-using that scalar here keeps the
  # length-N comparison below a plain vectorized `>`.
  is_capped <- if (capping_enabled) {
    rank_within_group > max_repeats
  } else {
    rep(FALSE, length(rank_within_group))
  }

  # `messages_df` is ordered by (dataset, target, source, row) -- rows
  # belonging to the same repeated-message group are NOT generally
  # contiguous (e.g. row 5 and row 6 can each contribute one row to the same
  # "HEIGHT required" group, interleaved with other columns' messages on
  # those same rows). Cluster identical-message groups together, preserving
  # first-appearance order of groups and original row order within each
  # group, so a group's "show more" toggle can be placed directly after its
  # own visible rows.
  ord <- order(group_num, rank_within_group)
  messages_df <- messages_df[ord, , drop = FALSE]
  group_num <- group_num[ord]
  rank_within_group <- rank_within_group[ord]
  group_total <- group_total[ord]
  is_capped <- is_capped[ord]

  # Build table rows
  n <- nrow(messages_df)
  table_rows <- character(n)
  for (i in seq_len(n)) {
    row_style <- if (is_capped[i]) ' style="display:none;"' else ""
    row_class <- if (is_capped[i]) ' class="msg-row msg-row-extra"' else ' class="msg-row"'

    row <- sprintf(
      '<tr%s data-id="%s" data-dataset="%s" data-target="%s" data-source="%s" data-group="g%d" data-capped="%s"%s>
  <td>%d</td>
  <td>%s</td>
  <td>%s</td>
  <td>%s</td>
  <td>%s</td>
  <td>%s</td>
  <td>%s</td>
  <td>%s</td>
</tr>',
      row_class,
      messages_df$id[i],
      .report_html_escape(messages_df$dataset[i]),
      .report_html_escape(messages_df$target[i]),
      .report_html_escape(messages_df$source[i]),
      group_num[i],
      if (is_capped[i]) "true" else "false",
      row_style,
      messages_df$id[i],
      .report_html_escape(messages_df$dataset[i]),
      .report_html_escape(messages_df$target[i]),
      .report_html_escape(messages_df$source[i]),
      if (is.na(messages_df$row[i])) "" else dta_format_count(messages_df$row[i]),
      .report_html_escape(if (is.na(messages_df$column[i])) "" else messages_df$column[i]),
      .report_html_escape(if (is.na(messages_df$rule_id[i])) "" else messages_df$rule_id[i]),
      .report_html_escape(messages_df$message[i])
    )
    table_rows[i] <- row
  }

  # Insert a "show more" row directly after the last VISIBLE row of each
  # capped group. Rows are now clustered by group (see `ord` above), so the
  # row at rank == max_repeats is immediately followed by its group's capped
  # rows (rank max_repeats+1 .. group_total) -- no need to also check "is
  # this the group's last row overall", because for a capped group it never
  # is: the capped rows are exactly what comes right after. (An earlier
  # version required both conditions, which meant the group boundary check
  # was never satisfied at rank == max_repeats for any group that actually
  # had rows left to cap, so no "more" row was ever emitted -- caught by
  # tests/testthat/test-exportValidationReport.R's exact-count assertions.)
  if (capping_enabled) {
    for (i in seq_len(n)) {
      if (rank_within_group[i] == max_repeats && group_total[i] > max_repeats) {
        more_row <- sprintf(
          '<tr class="msg-more-row" data-group="g%d">
  <td colspan="8"><button type="button" class="show-more-btn" data-group="g%d">Show %d more like this</button></td>
</tr>',
          group_num[i],
          group_num[i],
          group_total[i] - max_repeats
        )
        table_rows[i] <- paste0(table_rows[i], "\n", more_row)
      }
    }
  }

  tbody_html <- paste0(table_rows, collapse = "\n")

  # Build filter select options for unique non-NA values
  unique_datasets <- sort(enc2utf8(unique(messages_df$dataset[!is.na(messages_df$dataset)])), method = "radix")
  dataset_options <- paste0(
    '<option value="', .report_html_escape(unique_datasets), '">',
    .report_html_escape(unique_datasets), "</option>",
    collapse = "\n    "
  )

  unique_targets <- sort(enc2utf8(unique(messages_df$target[!is.na(messages_df$target)])), method = "radix")
  target_options <- paste0(
    '<option value="', .report_html_escape(unique_targets), '">',
    .report_html_escape(unique_targets), "</option>",
    collapse = "\n    "
  )

  unique_sources <- sort(enc2utf8(unique(messages_df$source[!is.na(messages_df$source)])), method = "radix")
  source_options <- paste0(
    '<option value="', .report_html_escape(unique_sources), '">',
    .report_html_escape(unique_sources), "</option>",
    collapse = "\n    "
  )

  glue::glue(
    '<section class="report-messages">
  <h2>Validation messages</h2>
  <div class="report-controls">
    <input type="text" class="report-filter-text" data-filter-target="messages-table" placeholder="Filter messages...">
    <select class="report-filter-select" data-filter-column="dataset" data-filter-target="messages-table">
      <option value="">All datasets</option>
{dataset_options}
    </select>
    <select class="report-filter-select" data-filter-column="target" data-filter-target="messages-table">
      <option value="">All targets</option>
{target_options}
    </select>
    <select class="report-filter-select" data-filter-column="source" data-filter-target="messages-table">
      <option value="">All sources</option>
{source_options}
    </select>
  </div>
  <table class="report-table report-messages-table" id="messages-table">
    <thead>
      <tr>
        <th class="sortable" data-sort-key="id">ID</th>
        <th class="sortable" data-sort-key="dataset">Dataset</th>
        <th class="sortable" data-sort-key="target">Target</th>
        <th class="sortable" data-sort-key="source">Source</th>
        <th class="sortable" data-sort-key="row">Row</th>
        <th class="sortable" data-sort-key="column">Column</th>
        <th class="sortable" data-sort-key="rule_id">Rule</th>
        <th class="sortable" data-sort-key="message">Message</th>
      </tr>
    </thead>
    <tbody>
{tbody_html}
    </tbody>
  </table>
</section>'
  )
}


#' @keywords internal
#' @title Fallback for a Missing/Blank/NA Scalar
#' @description
#' Returns `default` when `x` is `NULL`, not length 1, or `NA`; otherwise
#' returns `x` coerced to character (or `default` if that coercion is blank).
#' Used throughout this file instead of `%||%` because it also covers the
#' length-1, `NA` and blank-string checks that `%||%` (which only tests for
#' `NULL`) does not.
#' @param x A scalar value, or `NULL`.
#' @param default Character scalar to fall back to.
#' @return A length-1 character string.
.report_or_default <- function(x, default) {
  if (is.null(x) || length(x) != 1 || is.na(x)) {
    return(default)
  }
  x_chr <- as.character(x)
  if (!nzchar(x_chr)) default else x_chr
}

#' @keywords internal
#' @title Escape Function for HTML or Plain Output
#' @param html If `TRUE`, HTML-escape; otherwise return `as.character`.
#' @return A function.
.report_escaper <- function(html) {
  if (isTRUE(html)) .report_html_escape else as.character
}

#' @keywords internal
#' @title Human-Readable "Should Be" Text for a Column Spec Violation
#' @description
#' The flattened `columnspec_columnspec` column holds what the finding was
#' judged against: the constraint's value for `type`, `maxLength`, `enum`,
#' `const`, `pattern`, `format`, `minimum`, `maximum`, `rowLabelHeader` and
#' the matrix size keywords, and the column's name for `required`. Keywords
#' such as `required`, `additionalProperties`, `finite`, `propertyNames` and
#' `uniqueNames` have a fixed sentence, and an unlisted keyword falls back.
#' This turns the keyword and that value into one plain-language sentence
#' instead of surfacing the validator's generic message.
#' @param row1 A one-row data.frame: the first row of one message's
#'   `inspect()` output.
#' @param html If `FALSE`, return plain text instead of HTML-escaped text.
#' @return A length-1 character string, HTML-escaped.
.report_columnspec_expected_text <- function(row1, html = TRUE) {
  esc <- .report_escaper(html)
  fallback <- function() {
    msg <- if ("columnspec_message" %in% names(row1) && !is.na(row1[["columnspec_message"]])) {
      row1[["columnspec_message"]]
    } else if ("message" %in% names(row1) && !is.na(row1[["message"]])) {
      row1[["message"]]
    } else {
      "(unknown constraint)"
    }
    esc(msg)
  }

  kw <- if ("columnspec_keyword" %in% names(row1)) row1[["columnspec_keyword"]] else NA
  if (is.na(kw)) {
    return(fallback())
  }
  kw <- as.character(kw)

  spec <- if ("columnspec_columnspec" %in% names(row1)) row1[["columnspec_columnspec"]] else NA
  # The enum keyword's spec is a "; "-joined list, and type's is a plain
  # ","-joined list -- different separators for different keywords
  # (dta_columnspec_error_rows() call sites in R/columnSpecChecks.R). Escape
  # first, then re-join for prose so the multi-value keywords each get their
  # own readable separator.
  spec_text <- if (!is.na(spec)) esc(as.character(spec)) else ""
  spec_text_prose <- gsub("; ", ", ", spec_text, fixed = TRUE)

  switch(kw,
    required = "The value must be present (not missing).",
    additionalProperties = "The specs declare no such column; it must not be present.",
    type = paste0("Must be of type: ", gsub(",", ", ", spec_text, fixed = TRUE), "."),
    maxLength = paste0("Must be at most ", spec_text, " character(s)."),
    enum = paste0("Must be one of: ", spec_text_prose, "."),
    const = paste0("Must be exactly: ", spec_text, "."),
    pattern = paste0("Must match the pattern: ", spec_text),
    # An R date/time format is told apart by its `%`, which no SAS format has.
    format = paste0(
      if (!is.na(spec) && grepl("%", as.character(spec), fixed = TRUE)) {
        "Must fit the R date/time format: "
      } else {
        "Must fit the SAS format: "
      },
      spec_text, "."
    ),
    minimum = paste0("The value is below the declared minimum (", spec_text, ")."),
    maximum = paste0("The value is above the declared maximum (", spec_text, ")."),
    finite = "The value must be finite (not Inf or -Inf).",
    dta_check_not_run = "A column specification that can be turned into checks, so that the column's values are examined.",
    rowLabelHeader = paste0(
      "The header line must hold ",
      if (nzchar(spec_text)) paste0("\"", spec_text, "\"") else "an empty field",
      " above this row-label column. If the file is right, change the row label's header in the specification."
    ),
    propertyNames = "Every data-column label must satisfy the rule declared under matrix.columns.",
    uniqueNames = "Every data-column label must be unique and must not repeat a row-label id.",
    minProperties = paste0("The matrix has fewer data columns than the declared minimum (", spec_text, ")."),
    maxProperties = paste0("The matrix has more data columns than the declared maximum (", spec_text, ")."),
    minItems = paste0("The matrix has fewer data rows than the declared minimum (", spec_text, ")."),
    maxItems = paste0("The matrix has more data rows than the declared maximum (", spec_text, ")."),
    fallback()
  )
}

# The column-spec keywords whose "actual" text names what was found without
# reading any value: the column is absent, undeclared or unchecked. (A matrix
# header finding is not one of them: the field may hold a wrong text, which only
# the detail knows, so without the detail it is called unread.)
.report_columnspec_keywords_without_value <- c(
  "required", "additionalProperties", "dta_check_not_run"
)

#' @keywords internal
#' @title The Actual Offending Value for a Column Spec Violation
#' @param row1 A one-row data.frame: the first row of one message's
#'   `inspect()` output.
#' @param html If `FALSE`, return plain text instead of HTML-escaped text.
#' @return A length-1 character string, HTML-escaped.
.report_columnspec_actual_text <- function(row1, html = TRUE) {
  kw <- if ("columnspec_keyword" %in% names(row1)) as.character(row1[["columnspec_keyword"]]) else NA_character_
  data_val <- if ("columnspec_data" %in% names(row1)) row1[["columnspec_data"]] else NA

  # The values of this column were not looked at, so there is no offending value
  # to show -- and "(missing / not present)" below would say the opposite of what
  # is true of a column that is in the table.
  if (identical(kw, "dta_check_not_run")) {
    return("(no check was run on this column)")
  }

  if (identical(kw, "required") || is.na(data_val) || !nzchar(as.character(data_val))) {
    # `additionalProperties` reaches this through the NA `data` test, not the
    # keyword test, and lands on the same text -- which reads backwards for a
    # column that is emphatically present. Name what was actually found.
    if (identical(kw, "additionalProperties")) {
      return("(an undeclared column)")
    }
    # A header field of a matrix that is present and empty, or not there.
    if (identical(kw, "rowLabelHeader")) {
      return("(an empty field, or no field)")
    }
    # Here either the keyword is `required` or the value is "" or NA. A value
    # that is there and empty (an in-memory table; a file read turns an empty
    # field into a missing one) is not absent.
    if (!identical(kw, "required") && !is.na(data_val)) {
      return("(an empty string)")
    }
    return("(missing / not present)")
  }
  .report_escaper(html)(as.character(data_val))
}

#' @keywords internal
#' @title "Should Be" Text for an Import (Type-Coercion) Error
#' @param row1 A one-row data.frame: the first row of one message's
#'   `inspect()` output.
#' @param html If `FALSE`, return plain text instead of HTML-escaped text.
#' @return A length-1 character string, HTML-escaped.
.report_import_expected_text <- function(row1, html = TRUE) {
  declared <- if ("import_declared_type" %in% names(row1)) row1[["import_declared_type"]] else NA
  declared_text <- .report_or_default(declared, "")
  if (nzchar(declared_text)) {
    paste0("A value representable as the declared type: ", .report_escaper(html)(declared_text), ".")
  } else {
    "A value representable in the column's declared type."
  }
}

#' @keywords internal
#' @title The Raw Offending Value for an Import (Type-Coercion) Error
#' @param row1 A one-row data.frame: the first row of one message's
#'   `inspect()` output.
#' @param html If `FALSE`, return plain text instead of HTML-escaped text.
#' @return A length-1 character string, HTML-escaped.
.report_import_actual_text <- function(row1, html = TRUE) {
  raw <- if ("import_raw" %in% names(row1)) row1[["import_raw"]] else NA
  raw_text <- .report_or_default(raw, "")
  if (nzchar(raw_text)) .report_escaper(html)(raw_text) else "(empty)"
}

# "Should be" text of a rule violation: the shared one-line rule wording
# (.rule_summary), HTML-escaped unless html = FALSE. Without a resolvable
# rule there is nothing to describe.
.report_rule_should_be <- function(rule_def, html = TRUE) {
  if (!.rule_is(rule_def, "DTARule")) {
    return("(rule definition not available; see technical detail below)")
  }
  text <- .rule_summary(rule_def)
  if (isTRUE(html)) .report_html_escape(text) else text
}

#' @keywords internal
#' @title "What This Rule Checks" Explanation Box
#' @description
#' A neutral (not pass/fail-colored) box describing the rule's own
#' definition, shown above the should-be/actual comparison so a reader
#' understands the rule's intent before its failure. The rule ID and kind
#' come first, followed by the shared plain-English wording of the rule
#' (`.rule_html_dl()`: purpose, statement, lists and missing-value notes).
#' Only built for `type == "rule"` messages; the caller skips it entirely
#' for columnspec/import messages, whose "should be" text already states the
#' constraint in full.
#' @param rule_def An S7 rule object, or `NULL`.
#' @param specs The dataset's `DTAColumnSpecCollection`, or `NULL`: the wording
#'   of the rule's notes depends on the declared types of its columns.
#' @return A length-1 character string (`""` when `rule_def` is `NULL`).
.report_rule_explain_html <- function(rule_def, specs = NULL) {
  if (!.rule_is(rule_def, "DTARule")) {
    return("")
  }

  id_text <- .report_or_default(tryCatch(rule_def@id, error = function(e) NULL), "")
  id_dt <- if (nzchar(id_text)) {
    paste0("<dt>Rule ID</dt><dd>", .report_html_escape(id_text), "</dd>")
  } else {
    ""
  }
  type_dt <- paste0("<dt>Rule type</dt><dd>", .report_html_escape(.rule_kind_label(rule_def)), "</dd>")
  body <- .rule_html_dl(rule_def, specs)

  glue::glue(
    '<div class="inspect-explain">
  <div class="inspect-explain-title">What this rule checks</div>
  <dl>
{id_dt}
{type_dt}
{body}
  </dl>
</div>'
  )
}

#' @keywords internal
#' @title Table of Every Captured Offending Row for a Rule Violation
#' @description
#' Unlike a single should-be/actual line, this renders EVERY row `inspect()`
#' captured for the message (not just the first) -- `failing_*` columns when
#' present, else `context_*` -- deduplicated, since flattening can recycle
#' the same preview across the multiple rows one message id can carry.
#' @param inspect_rows A data.frame with one or more rows, all for the same
#'   message id.
#' @return A length-1 character string: an HTML table, or a "none captured"
#'   placeholder.
.report_rule_failing_rows_html <- function(inspect_rows) {
  nms <- names(inspect_rows)
  failing_cols <- nms[grepl("^failing_", nms)]
  context_cols <- nms[grepl("^context_", nms)]
  use_cols <- if (length(failing_cols) > 0) failing_cols else context_cols
  prefix_pattern <- if (length(failing_cols) > 0) "^failing_" else "^context_"

  if (length(use_cols) == 0) {
    return('<p class="inspect-none">No offending rows were captured.</p>')
  }

  sub <- inspect_rows[, use_cols, drop = FALSE]
  names(sub) <- sub(prefix_pattern, "", names(sub))
  names(sub)[names(sub) == ".row"] <- "Row"
  if ("Row" %in% names(sub)) {
    sub <- sub[, c("Row", setdiff(names(sub), "Row")), drop = FALSE]
  }

  sub <- unique(sub)
  if (nrow(sub) == 0) {
    return('<p class="inspect-none">No offending rows were captured.</p>')
  }

  .report_kv_table_html(sub)
}

#' @keywords internal
#' @title Table of Every Captured Group Condition Violation
#' @description
#' A single message id can carry more than one violation record (e.g. more
#' than one group, or more than one failing constraint); this renders all of
#' them, deduplicated, rather than only the first.
#' @param inspect_rows A data.frame with one or more rows, all for the same
#'   message id.
#' @return A length-1 character string: an HTML table, or a "none captured"
#'   placeholder.
.report_group_violation_breakdown_html <- function(inspect_rows) {
  nms <- names(inspect_rows)
  gv_cols <- nms[grepl("^group_violation_", nms)]
  if (length(gv_cols) == 0) {
    return('<p class="inspect-none">No violation detail was captured.</p>')
  }

  sub <- inspect_rows[, gv_cols, drop = FALSE]
  names(sub) <- sub("^group_violation_", "", names(sub))

  # Drop rows that are entirely empty (padding from flattening's recycling
  # of a shorter detail frame up to the record's row count).
  has_content <- vapply(seq_len(nrow(sub)), function(i) {
    row_vals <- as.character(unlist(sub[i, , drop = FALSE]))
    any(!is.na(row_vals) & nzchar(row_vals))
  }, logical(1))
  sub <- sub[has_content, , drop = FALSE]
  sub <- unique(sub)

  if (nrow(sub) == 0) {
    return('<p class="inspect-none">No violation detail was captured.</p>')
  }

  names(sub) <- tools::toTitleCase(names(sub))
  .report_kv_table_html(sub)
}

#' @keywords internal
#' @title The Text of One Value in a Detail Panel
#' @description
#' A number, and the number of a `difftime`, as [dta_display_number()] writes it
#' (`as.character()` writes the double 100000 as `1e+05`); an `hms` stays a time
#' of day, and anything else is what `as.character()` gives.
#' @param x One value.
#' @return A length-1 character string.
.report_cell_text <- function(x) {
  # is.numeric() is FALSE for a difftime; an hms is one too.
  if (inherits(x, "difftime") && !inherits(x, "hms")) {
    x <- as.numeric(x)
  }
  if (is.numeric(x)) dta_display_number(x) else as.character(x)
}

#' @keywords internal
#' @title Render a Data Frame as an HTML Table
#' @description
#' Shared table-body builder for `.report_rule_failing_rows_html()` and
#' `.report_group_violation_breakdown_html()`: every cell is escaped, `NA`
#' renders as an empty cell.
#' @param df A data.frame with at least one row and one column.
#' @return A length-1 character string containing a `<table>`.
.report_kv_table_html <- function(df) {
  header <- paste0("<th>", .report_html_escape(names(df)), "</th>", collapse = "")
  body_rows <- vapply(seq_len(nrow(df)), function(i) {
    cells <- vapply(names(df), function(k) {
      val <- df[[k]][i]
      cell_text <- if (is.na(val)) "" else .report_html_escape(.report_cell_text(val))
      paste0("<td>", cell_text, "</td>")
    }, character(1))
    paste0("<tr>", paste(cells, collapse = ""), "</tr>")
  }, character(1))

  paste0(
    '<table class="report-table inspect-rows-table"><thead><tr>', header,
    "</tr></thead><tbody>", paste(body_rows, collapse = ""), "</tbody></table>"
  )
}

#' @keywords internal
#' @title Build Inspection Detail Panel HTML
#' @description
#' Renders a hidden detail panel for one validation message: a plain-language
#' "should be" vs "actual" comparison, a "What this rule checks" box for rule
#' violations, and the raw technical detail in a collapsible section.
#' @param inspect_rows A data.frame with ONE OR MORE rows, all sharing the
#'   same message `id`, as returned by
#'   `DTAtools::inspect(dta, id = id, as_tibble = FALSE)`. `inspect()` can
#'   legitimately return more than one row per id (a rule's failing-row
#'   preview, or multiple group_condition violations); every row is used
#'   where it matters (the "actual" tables), while metadata that's constant
#'   across rows (`id`, `type`, `message`) is read from the first. The panel
#'   headline is not a column: it is built from `message`.
#' @param rule_def Optional S7 rule object to describe; `NULL` for
#'   columnspec/import messages, or when the rule definition could not be
#'   resolved.
#' @param specs The dataset's `DTAColumnSpecCollection`, or `NULL`.
#' @return A length-1 character string containing the HTML detail panel.
.report_inspect_panel_html <- function(inspect_rows, rule_def = NULL, specs = NULL) {
  row1 <- inspect_rows[1, , drop = FALSE]

  id <- if ("id" %in% names(row1)) row1[["id"]] else NA
  if (is.na(id)) {
    return("")
  }

  type <- if ("type" %in% names(row1) && !is.na(row1[["type"]])) as.character(row1[["type"]]) else "unknown"

  badge_label <- switch(type,
    rule = "Rule failure",
    columnspec = "Column spec violation",
    import = "Import error",
    "Message"
  )

  # Plain message only -- not the "[dataset/target] message" headline
  # dta_inspect_tabular_message() also provides (R/validationReporting.R),
  # which repeats context the panel's own dataset/target/badge already show.
  headline <- if ("message" %in% names(row1) && !is.na(row1[["message"]])) {
    .report_html_escape(row1[["message"]])
  } else {
    "Validation message"
  }

  is_group_condition <- !is.null(rule_def) && inherits(rule_def, "DTAtools::DTARuleGroupCondition")
  explain_html <- if (identical(type, "rule")) .report_rule_explain_html(rule_def, specs) else ""

  if (identical(type, "columnspec")) {
    should_be <- .report_columnspec_expected_text(row1)
    actual <- .report_columnspec_actual_text(row1)
  } else if (identical(type, "import")) {
    should_be <- .report_import_expected_text(row1)
    actual <- .report_import_actual_text(row1)
  } else if (identical(type, "rule") && is_group_condition) {
    should_be <- .report_rule_should_be(rule_def)
    # The violation summary (which group, which constraint, why) plus the
    # actual column VALUES for the rows involved -- dta_inspect_tabular_message()
    # populates failing_rows_preview for group_condition too (its preview_cols
    # includes group_by + every condition's columns), so the same
    # .report_rule_failing_rows_html() table applies here as for other rules.
    affected_rows_html <- .report_rule_failing_rows_html(inspect_rows)
    actual <- paste0(
      .report_group_violation_breakdown_html(inspect_rows),
      '<p class="inspect-actual-note">Affected rows (column values):</p>',
      affected_rows_html
    )
  } else if (identical(type, "rule")) {
    should_be <- .report_rule_should_be(rule_def)
    actual <- .report_rule_failing_rows_html(inspect_rows)
  } else {
    should_be <- if ("message" %in% names(row1) && !is.na(row1[["message"]])) {
      .report_html_escape(row1[["message"]])
    } else {
      ""
    }
    actual <- if (identical(type, "unknown")) {
      "Detail could not be generated for this message; only the validation message itself is available."
    } else {
      "(see technical detail below)"
    }
  }

  # Technical detail: the first row's raw columns, key/value.
  kv_rows <- character(0)
  for (col_name in names(row1)) {
    val <- row1[[col_name]]
    if (is.na(val) || is.null(val)) {
      next
    }
    # A row number, a count or a data value past 99999 is a double, which
    # as.character() writes as 1e+05: .report_cell_text() writes it in plain
    # digits where that is at most 25 characters.
    shown <- .report_cell_text(val)
    kv_rows <- c(kv_rows, sprintf(
      "<tr><td>%s</td><td>%s</td></tr>",
      .report_html_escape(col_name),
      .report_html_escape(shown)
    ))
  }

  kv_html <- if (length(kv_rows) > 0) {
    paste0(kv_rows, collapse = "\n      ")
  } else {
    ""
  }

  glue::glue(
    '<div class="inspect-panel" id="inspect-panel-{id}" hidden>
  <div class="inspect-summary">
    <span class="inspect-badge inspect-badge-{type}">{badge_label}</span>
    <div class="inspect-msg">{headline}</div>
  </div>
{explain_html}
  <div class="inspect-cmp">
    <div class="inspect-box inspect-expected">
      <div class="inspect-box-title">&#x2714; Should be</div>
      <div class="inspect-box-body">{should_be}</div>
    </div>
    <div class="inspect-box inspect-actual">
      <div class="inspect-box-title">&#x2716; Actual</div>
      <div class="inspect-box-body">{actual}</div>
    </div>
  </div>
  <details class="inspect-details">
    <summary>Full technical detail</summary>
    <table class="report-table inspect-kv-table">
      <tbody>
{kv_html}
      </tbody>
    </table>
  </details>
</div>'
  )
}
