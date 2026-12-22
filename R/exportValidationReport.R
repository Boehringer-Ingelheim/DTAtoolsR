#' @title Export a Standalone HTML Validation Report
#' @description
#' Renders a self-contained HTML file (no external assets) summarizing
#' validation results for a `DTA` object: a pass/fail overview per
#' dataset/target, and a sortable, filterable table of every validation
#' message with click-to-inspect detail. Repeated identical messages (same
#' dataset/target/source/rule/column/keyword/message, differing only by row)
#' are capped at `max_repeats` in the default view with a "show more" toggle
#' in the resulting HTML.
#'
#' So that a filed report can be tied back to what it describes, its header
#' records the generation time with its UTC offset, the DTAtools and R
#' versions, and the specification's version (`metadata(x)@version`), and an
#' Inputs section lists every table and file the verdict rests on: the source
#' file(s) of a streamed dataset or a file dataset with their size and
#' modification time, and the content-hash stamp of a table held in memory. The
#' `Kind` column says what each table is: `streamed` (an Arrow dataset),
#' `lazy query` (an Arrow query: over a dataset it is named by that dataset's
#' files, over an Arrow Table held in memory it has no source file), `one-shot
#' stream` (a record batch reader, which can be read once: nothing to name and
#' nothing to hash) or `in memory`; only a table held in memory carries a hash
#' stamp. Nothing is re-read to produce it.
#'
#' When the detail of a finding cannot be read back (a delivered file that was
#' moved or removed after `check()`, say), the report is still written: the
#' messages of a dataset whose detail could not be read keep their bare
#' message in the report, the other datasets keep their detail, and the
#' reason is given in a warning of class `dta_report_detail_unavailable`. That
#' warning is not silenced by `quiet`, which only silences the success message.
#' A delivery that cannot be read at all (an unreadable encoding, say) aborts
#' instead, as it always did.
#' @import S7
#' @importFrom cli cli_abort cli_alert_success
#' @importFrom glue glue
#'
#' @param x A `DTA` object, already validated via [check()].
#' @param file Character. Output `.html` file path.
#' @param max_repeats Positive integer (default `5`). Maximum number of
#'   repeated identical messages shown before the rest collapse behind a
#'   "show more" toggle in the report. Pass `NULL` or `Inf` to disable
#'   capping and always show every message.
#' @param overwrite Logical. Whether to overwrite an existing file at `file`.
#'   Default `FALSE`.
#' @param quiet Logical. If `TRUE`, suppresses the success message. Default
#'   `FALSE`.
#' @param title Optional character scalar used as the report's page title
#'   and, beneath the document name, its subtitle. Defaults to the DTA's
#'   metadata title (`metadata(x)@title`) when available, else
#'   `"Validation Report"`.
#' @param document_name Optional character: what this kind of document is
#'   called, shown as the report's main heading above `title`. A vector is
#'   joined with `" / "`. `NULL` (the default) uses "Data Transfer Agreement".
#' @param organisation,organisation_unit Optional single strings naming the
#'   organisation (and unit within it) issuing the report; shown in the header
#'   block when given. `NULL` or empty (the default) shows nothing.
#' @return Invisibly returns `file`.
#' @export
#' @examples
#' dta <- create_example_DTA()
#' dta <- check(dta, quiet = TRUE)
#' out <- tempfile(fileext = ".html")
#' write_validation_report(dta, out)
write_validation_report <- function(
  x, file, max_repeats = 5, overwrite = FALSE, quiet = FALSE, title = NULL,
  document_name = NULL, organisation = NULL, organisation_unit = NULL
) {
  # Validate input
  if (!inherits(x, "DTAtools::DTA")) {
    cli::cli_abort("'x' must be a DTA object.")
  }

  .set_export_ctx(document_name, organisation, organisation_unit)

  # Check file overwrite
  if (file.exists(file) && !overwrite) {
    cli::cli_abort("File '{file}' already exists. Set overwrite = TRUE to replace.")
  }

  if (!is.null(title) && length(title) != 1) {
    cli::cli_abort("'title' must be a single character string, or NULL.")
  }

  # Determine title. `metadata(x)` returns a `DTAMetaData` S7 object -- `@title`,
  # not `$title` (S7 objects don't support `$` property access). `nzchar(NA)`
  # is TRUE by default (a well-known nzchar() gotcha), so `is.na()` is
  # checked explicitly -- otherwise a `title = NA_character_` caller would
  # skip the fallback entirely and end up with an empty `<title>` and subtitle.
  if (is.null(title) || is.na(title) || !nzchar(title)) {
    title <- tryCatch(
      {
        meta_title <- DTAtools::metadata(x)@title
        if (!is.null(meta_title) && length(meta_title) == 1 && nzchar(meta_title)) {
          meta_title
        } else {
          NULL
        }
      },
      error = function(e) NULL
    )

    if (is.null(title)) {
      title <- "Validation Report"
    }
  }

  # Get results and messages
  res <- DTAtools::results(x)
  # The metadata axis counts toward this transfer's verdict (check() folds
  # metadata import errors into its overall ok), so the overview has to show
  # it too. Without this the summary cards and the verdict disagree, and the
  # cards are what a reader sees first.
  res <- .report_with_metadata_row(x, res)
  # Likewise a file count outside the declared bounds (also folded into
  # last_validation_ok by check()); its messages are added to the table below.
  res <- .report_with_file_count_rows(x, res)
  # And a file outside (or not verified inside) its container.
  res <- .report_with_container_rows(x, res)
  msgs <- DTAtools::messages(x, as_tibble = FALSE)

  # Fetch inspect() detail for every message with ONE call, not one call per
  # row: inspect() internally re-collects and re-sorts the full messages()
  # table on every invocation (see dta_get_message_rows_by_id() /
  # dta_collect_messages_for_dataset() in R/validationReporting.R), so
  # calling it inside the per-message loop below made report generation
  # O(n^2) in the message count -- exactly the workload `max_repeats`
  # capping implies can be large. `split()` then gives each message id's
  # row(s) in O(1) average lookup instead of re-scanning per row.
  inspect_index <- NULL
  if (nrow(msgs) > 0) {
    # One failing group loses only its own detail: the isolation, and the
    # reason each lost group failed with, are dta_inspect_isolated()'s.
    isolated <- dta_inspect_isolated(x, msgs)
    inspect_all <- isolated$detail
    for (group in names(isolated$failures)) {
      # The group keeps its isolation, but its panels fall back to the bare
      # message row: say so, and why, whatever `quiet` says.
      label <- if (identical(group, "\001metadata")) "metadata" else group
      reason <- isolated$failures[[group]]
      cli::cli_warn(
        c(
          "The report has no detail for the messages of {.val {label}}.",
          "x" = "{reason}"
        ),
        class = "dta_report_detail_unavailable"
      )
    }
    if (!is.null(inspect_all) && nrow(inspect_all) > 0 && "id" %in% names(inspect_all)) {
      inspect_index <- list(df = inspect_all, by_id = split(seq_len(nrow(inspect_all)), inspect_all$id))
    }
  }

  # Build inspect panels for each message
  inspect_panels <- character(nrow(msgs))

  for (i in seq_len(nrow(msgs))) {
    msg_id <- msgs$id[i]
    msg_row <- msgs[i, , drop = FALSE]
    dataset_name <- as.character(msg_row$dataset)
    source_type <- as.character(msg_row$source)

    # inspect() can legitimately return more than one row for a single id
    # (e.g. a rule's failing-row preview, or several group_condition
    # violations for the same message) -- ALL of them are passed through so
    # .report_inspect_panel_html() can show every captured row, not just the
    # first.
    rows_for_id <- if (!is.null(inspect_index)) inspect_index$by_id[[as.character(msg_id)]] else NULL
    inspect_rows <- if (!is.null(rows_for_id)) {
      inspect_index$df[rows_for_id, , drop = FALSE]
    } else {
      msg_row
    }

    # Look up rule definition if this is a rule message
    rule_def <- NULL
    if (source_type == "rule" && !is.na(msg_row$rule_id)) {
      rule_def <- dta_find_rule_def(x, dataset_name, as.character(msg_row$rule_id))
    }

    # Build inspect panel
    inspect_panels[i] <- .report_inspect_panel_html(
      inspect_rows,
      rule_def = rule_def, specs = dta_find_dataset_specs(x, dataset_name)
    )
  }

  inspect_panels_html <- paste0(inspect_panels, collapse = "\n")

  # Read CSS (with fallback to empty string)
  css_content <- tryCatch(
    {
      css_path <- system.file("report", "report.css", package = "DTAtools")
      if (nzchar(css_path) && file.exists(css_path)) {
        paste0(readLines(css_path, warn = FALSE), collapse = "\n")
      } else {
        ""
      }
    },
    error = function(e) ""
  )

  # Read JS (with fallback to empty string)
  js_content <- tryCatch(
    {
      js_path <- system.file("report", "report.js", package = "DTAtools")
      if (nzchar(js_path) && file.exists(js_path)) {
        paste0(readLines(js_path, warn = FALSE), collapse = "\n")
      } else {
        ""
      }
    },
    error = function(e) ""
  )

  # Build HTML document
  summary_html <- .report_summary_html(res)
  msgs <- .report_with_file_count_messages(x, msgs)
  msgs <- .report_with_container_messages(x, msgs)
  messages_html <- .report_messages_table_html(msgs, max_repeats = max_repeats)
  # The offset makes the moment unambiguous to a reader in another timezone.
  timestamp <- format(Sys.time(), "%Y-%m-%d %H:%M:%S %z")
  pkg_version <- as.character(utils::packageVersion("DTAtools"))
  r_version <- as.character(getRversion())
  escaped_title <- .report_html_escape(title)
  # The document name is the main heading; the title sits beneath it.
  escaped_name <- .report_html_escape(.export_document_name())
  org_line <- .export_org_line()
  org_html <- if (nzchar(org_line)) {
    paste0('<div class="report-meta report-org">', .report_html_escape(org_line), "</div>")
  } else {
    ""
  }
  # The specification version the verdict was reached against -- the report is
  # a statement about this version of the agreement, not about the agreement.
  spec_version <- tryCatch(DTAtools::metadata(x)@version, error = function(e) NULL)
  spec_version <- if (is.character(spec_version) && length(spec_version) == 1 && !is.na(spec_version) && nzchar(spec_version)) {
    .report_html_escape(spec_version)
  } else {
    "not set"
  }
  inputs_html <- .report_inputs_html(x)

  html_doc <- glue::glue(
    '<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="utf-8">
<title>{escaped_title}</title>
<style>
{css_content}
</style>
</head>
<body>
<header class="report-header">
  <h1>{escaped_name}</h1>
  <div class="report-subtitle">{escaped_title}</div>
  {org_html}
  <div class="report-meta">Generated {timestamp} &middot; DTAtools {pkg_version} &middot; R {r_version}</div>
  <div class="report-meta report-meta-spec">Specification version {spec_version}</div>
</header>
{summary_html}
{inputs_html}
{messages_html}
<div id="inspect-panels" hidden>
{inspect_panels_html}
</div>
<div id="inspect-overlay" class="inspect-overlay" hidden>
  <div class="inspect-overlay-backdrop" id="inspect-overlay-backdrop"></div>
  <div class="inspect-overlay-panel">
    <button type="button" class="inspect-overlay-close" id="inspect-overlay-close" aria-label="Close">&times;</button>
    <div id="inspect-overlay-content"></div>
  </div>
</div>
<script>
{js_content}
</script>
</body>
</html>'
  )

  # Write file
  .dta_write_staged(file, function(stage) writeLines(html_doc, con = stage))

  # Report success
  if (!isTRUE(quiet)) {
    cli::cli_alert_success("Report saved to {file}")
  }

  invisible(file)
}
