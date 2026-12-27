# -----------------------------------------------------------------------------
# Utilities: thin, safe wrappers around the DTAtools API.
# The app mutates the DTA object mainly through these helpers (a few spots in
# app.R, e.g. restoring the version history after a rebuild, set properties
# directly).
#
# `%||%` and `dta_try()` below are the two primitives every other engine file
# (template_core.R, template_create.R, template_inherit.R, template_index.R,
# dataset_template.R, vocabulary.R, party_profiles.R, ...) uses without
# redefining -- this is the file the rest of the engine most depends on, which
# is why the rule below lives here once rather than at every call site that
# follows it.
#
# RULE: a list parsed from (or copied out of) a template author's YAML -- a
# template definition, a dataset body, a column, an option, a vocabulary slot,
# a `values_from:` binding, and so on -- is read with `[[` (exact match),
# never `$`. `$` on a list falls back to PARTIAL name matching when there is
# no exact key, so `x$foo` silently returns `x$foobar` when `foo` is absent
# and `foobar` is the only key starting with `foo`. On YAML with real, adjacent
# field names that turns "this field is absent" into "this field is present,
# with a different field's value" -- four such collisions are real, not
# theoretical, in this package's own shipped template corpus: `values`/
# `values_from`, `dataset`/`datasets`, `column`/`columns` and `vocabulary`/
# `vocabulary_slots`. See dataset_template.R's read_dataset_template()/
# build_dataset_from_template() and vocabulary.R's normalise_vocabulary_
# slots()/normalise_values_from() for the fixed call sites, and
# R/validateTemplate.R (the package-side sibling of this engine) for the same
# rule applied to its own two independently-discovered collisions.
#
# `$` stays fine for a list this engine's OWN code constructs with a fixed,
# known key set (an internal record, a `dta_try()` result, a normalised slot,
# a reactive value) -- those names are ours, so the hazard does not apply.
# -----------------------------------------------------------------------------

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# Run an expression, capturing errors as a value instead of crashing the app.
# Returns list(ok = TRUE/FALSE, value = <result>, error = <message or NULL>).
dta_try <- function(expr) {
  tryCatch(
    list(ok = TRUE, value = force(expr), error = NULL),
    error = function(e) {
      out <- list(ok = FALSE, value = NULL, error = conditionMessage(e))
      # A `dta_lint_error` carries EVERY finding as a data.frame; keep it so the
      # UI can list them one per line instead of one wrapped paragraph.
      if (is.data.frame(e$findings) && nrow(e$findings) > 0) out$findings <- e$findings
      out
    }
  )
}

# ---- Spec check (linter) ---------------------------------------------------

dta_empty_findings <- function() {
  data.frame(
    dataset = character(0), object = character(0), id = character(0),
    severity = character(0), code = character(0), message = character(0),
    stringsAsFactors = FALSE
  )
}

# Findings of DTAtools::lint_dta() for a DTA object (or YAML path / list). Never
# throws, and never reports a crashed linter as a clean document: a failure
# becomes one `lint_failed` error finding, so the Spec check panel shows it.
dta_lint <- function(x) {
  if (is.null(x)) {
    return(dta_empty_findings())
  }
  out <- tryCatch(suppressWarnings(DTAtools::lint_dta(x)), error = function(e) e)
  if (inherits(out, "error")) {
    return(data.frame(
      dataset = NA_character_, object = NA_character_, id = NA_character_,
      severity = "error", code = "lint_failed",
      message = conditionMessage(out), stringsAsFactors = FALSE
    ))
  }
  if (!is.data.frame(out) || nrow(out) == 0) dta_empty_findings() else out
}

# One display line per finding: "[dataset / object id] message".
dta_finding_lines <- function(f) {
  if (!is.data.frame(f) || nrow(f) == 0) {
    return(character(0))
  }
  where <- vapply(seq_len(nrow(f)), function(i) {
    parts <- c(f$dataset[[i]], f$id[[i]])
    paste(parts[!is.na(parts) & nzchar(parts)], collapse = " / ")
  }, character(1))
  ifelse(nzchar(where), paste0(where, ": ", f$message), f$message)
}

# The same findings as a <ul>, errors first. NULL when there are none.
dta_findings_ui <- function(f) {
  if (!is.data.frame(f) || nrow(f) == 0) {
    return(NULL)
  }
  f <- f[order(f$severity != "error"), , drop = FALSE]
  tags$ul(
    class = "spec-findings",
    lapply(seq_len(nrow(f)), function(i) {
      tags$li(
        class = paste0("spec-finding ", f$severity[[i]]),
        tags$strong(paste0(f$severity[[i]], " ", f$code[[i]], ": ")),
        dta_finding_lines(f[i, , drop = FALSE])
      )
    })
  )
}

# The dialog shown when a file could not be loaded: every finding, and the
# file's text in an editable box. The text box id carries `lf$nonce`, new on
# every open, so a re-shown dialog never inherits the cached value of an
# earlier one (the modal output cache trap).
dta_load_failure_modal <- function(lf) {
  modalDialog(
    title = paste("Could not load", lf$name %||% "the file"),
    tags$p(lf$error %||% "The file is not a valid specification."),
    dta_findings_ui(lf$findings),
    textAreaInput(paste0("load_failure_text_", lf$nonce), "Edit the YAML and load it again",
      value = lf$text, rows = 16, width = "100%"
    ),
    footer = tagList(
      modalButton("Cancel"),
      actionButton("load_corrected_yaml", "Load corrected YAML", class = "btn btn-primary")
    ),
    size = "l", easyClose = FALSE
  )
}

# ---- Rules <-> columns (list form) -------------------------------------------

# One step of a constraint selector following its condition. `b` is the
# selector's binding (see gconstr_bind in app.R), `reported` the value the
# browser holds, `row_names` the names on the condition rows (named by row).
#
# A value reported that the app did not send is the user's pick. Otherwise the
# selector keeps meaning the same rows: it keeps its name while one of them
# carries it (a compound condition renamed row by row) and takes their new name
# once none does. By row and not by name, because typing passes through other
# names ("c2" on its way to "c10" is "c1" for a moment).
dta_follow_condition <- function(b, reported, row_names) {
  if (!is.null(reported) && !identical(reported, b$input)) {
    echo <- match(reported, b$sent)
    if (!is.na(echo)) {
      b$sent <- b$sent[-seq_len(echo)]
    } else if (!identical(reported, b$value)) {
      b$value <- reported
      b$rows <- character(0)
      b$sent <- character(0)
    }
    b$input <- reported
  }
  if (nzchar(b$value)) {
    rows <- intersect(b$rows, names(row_names))
    carry <- names(row_names)[row_names == b$value]
    if (length(rows) == 0) {
      rows <- carry
    } else if (any(rows %in% carry)) {
      # A row given the name since joins in, one that left it drops out. A row
      # that already had it when the selector arrived there does not join.
      was <- if (is.null(b$seen)) row_names else b$seen
      rows <- carry[carry %in% rows | !(was[carry] %in% b$value)]
    }
    mine <- row_names[rows]
    if (any(nzchar(mine))) b$value <- mine[nzchar(mine)][[1]]
    b$rows <- rows
  }
  b$seen <- row_names
  b
}

# Every column a rule (as dta_rule_to_list() returns it) refers to.
dta_rule_list_columns <- function(l) {
  cols <- switch(l$type %||% "",
    col_range = ,
    col_unique = as.character(unlist(l$columns)),
    col_condition = c(names(l$condition), names(l$then)),
    group_condition = c(
      as.character(unlist(l$group_by)),
      unlist(lapply(l$conditions, names), use.names = FALSE)
    ),
    character(0)
  )
  unique(as.character(cols))
}

# Rules of a dataset that use column `id`: ids, in rule order.
dta_rules_using_column <- function(dta, dataset, id) {
  ds <- dta_get_dataset(dta, dataset)
  rules <- tryCatch(ds@specs@rules, error = function(e) NULL) %||% list()
  hit <- vapply(rules, function(r) {
    l <- dta_rule_to_list(r)
    !is.null(l) && id %in% dta_rule_list_columns(l)
  }, logical(1))
  vapply(rules[hit], function(r) as.character(r@id), character(1))
}

# A rule list with column `old` renamed to `new` wherever the rule refers to it.
dta_rule_list_rename <- function(l, old, new) {
  sw <- function(x) {
    x[x %in% old] <- new
    x
  }
  rn <- function(x) {
    if (!is.null(names(x))) names(x) <- sw(names(x))
    x
  }
  # Exact [[ throughout: `$` would let `condition` partial-match `conditions`.
  if (!is.null(l[["columns"]])) l[["columns"]] <- sw(as.character(unlist(l[["columns"]])))
  if (!is.null(l[["group_by"]])) l[["group_by"]] <- sw(as.character(unlist(l[["group_by"]])))
  if (!is.null(l[["condition"]])) l[["condition"]] <- rn(l[["condition"]])
  if (!is.null(l[["then"]])) l[["then"]] <- rn(l[["then"]])
  if (!is.null(l[["conditions"]])) l[["conditions"]] <- lapply(l[["conditions"]], rn)
  l
}

# The declared type family (text, number, integer, logical, temporal) of every
# column of a dataset, as a character vector named by column id; NA for a column
# whose type is unknown. Decided by the package's own type tables, never by a
# bare type name.
dta_column_families <- function(dta, dataset) {
  ds <- dta_get_dataset(dta, dataset)
  cols <- tryCatch(ds@specs@columns, error = function(e) NULL) %||% list()
  fam <- vapply(cols, function(c) {
    tryCatch(
      {
        family <- dta_pkg_type_family(c@structure)
        # "time" apart from the other temporal types: its bounds are not dates.
        if (identical(family, "temporal") && as.character(c@structure@type)[1] %in% c("Time", "hms")) "time" else family
      },
      error = function(e) NA_character_
    )
  }, character(1))
  stats::setNames(fam, names(cols))
}

# Ids of the columns a range rule may target: numeric ones only, whichever
# backend declares them (SAS Num / Int, R numeric / integer).
dta_numeric_column_ids <- function(dta, dataset) {
  fam <- dta_column_families(dta, dataset)
  names(fam)[fam %in% c("number", "integer")]
}

# ---- Loading -------------------------------------------------------------

# Reject a parsed YAML whose alias-EXPANDED size is absurd (an "alias bomb":
# nested anchors share memory while parsed, but every later walk or copy
# expands them exponentially). Walks the parsed object, stopping as soon as the
# leaf count passes `max_leaves`, so a bomb costs ~max_leaves steps, not 9^depth.
dta_check_yaml_size <- function(x, max_leaves = 1e6) {
  n <- 0
  walk <- function(v) {
    if (is.list(v) && length(v)) {
      for (e in v) walk(e)
    } else {
      n <<- n + 1
      if (n > max_leaves) {
        stop(
          "The YAML is too large once its anchors/aliases are expanded ",
          "(more than ", format(max_leaves, scientific = FALSE), " values). ",
          "Remove nested aliases and try again.",
          call. = FALSE
        )
      }
    }
  }
  walk(x)
  dta_check_spec_cardinality(x)
  invisible(TRUE)
}

# Reject a spec that declares an absurd NUMBER of columns and rules. The leaf
# count above does not bound it: a column or rule costs a few milliseconds to
# build and lint, and the app lints a loaded document several times on the one
# synchronous worker, so ~1e5 objects (a few MB of YAML, well inside the leaf
# limit) would hold every other session for many minutes. Counts the
# `columns:`/`row_labels:`/`rules:` entries of every dataset (or of a bare dataset YAML) and
# refuses past `max_objects`, so a bomb costs one pass over the dataset list.
dta_max_spec_objects <- function() {
  n <- suppressWarnings(as.numeric(getOption("dta_app.max_spec_objects", 10000)))
  if (length(n) != 1L || is.na(n) || n < 1) 10000 else n
}

dta_check_spec_cardinality <- function(x, max_objects = dta_max_spec_objects()) {
  if (!is.list(x)) {
    return(invisible(TRUE))
  }
  count <- function(ds) {
    if (!is.list(ds)) {
      return(0)
    }
    n <- 0
    # `row_labels:` is where a matrix dataset keeps its column specifications.
    for (k in c("columns", "row_labels", "rules", "files")) {
      # `files:` is one mapping or a list of entries; only the list is a count.
      if (is.list(ds[[k]]) && (k != "files" || is.null(names(ds[[k]])))) n <- n + length(ds[[k]])
    }
    n
  }
  # A document (`datasets:`), a bare dataset, or a bare list of datasets.
  datasets <- if (is.list(x[["datasets"]])) {
    x[["datasets"]]
  } else if (is.null(names(x))) {
    x
  } else {
    list(x)
  }
  total <- 0
  for (ds in datasets) {
    total <- total + count(ds)
    if (total > max_objects) {
      stop(
        "The specification declares more than ",
        format(max_objects, scientific = FALSE, big.mark = ""),
        " columns, row labels and rules in total, which is too many to check in a shared ",
        "session. Split it into several documents.",
        call. = FALSE
      )
    }
  }
  invisible(TRUE)
}

# Why an uploaded file must not be read as a specification, or NULL when it may.
# Judged before anything reads it: `accept =` on a fileInput() only filters the
# file picker (a drop delivers any file, up to the app-wide upload cap), and
# reading, parsing and echoing a large one holds every session of the worker.
# The limit is options(dta_app.max_spec_bytes), 5 MB by default; the size is the
# file's on disk, not the one the browser declared.
dta_spec_upload_problem <- function(name, datapath) {
  if (!tolower(tools::file_ext(name)) %in% c("yaml", "yml")) {
    return("A specification is a .yaml or .yml file; this one was not read.")
  }
  limit <- suppressWarnings(as.numeric(getOption("dta_app.max_spec_bytes", 5 * 1024^2)))
  if (length(limit) != 1L || is.na(limit) || limit < 1) limit <- 5 * 1024^2
  size <- file.size(datapath)
  if (is.na(size)) {
    return("The uploaded file is no longer there.")
  }
  if (size > limit) {
    return(sprintf(
      "The file is too large for a specification (%s; the limit is %s) and was not read.",
      format(structure(size, class = "object_size"), units = "auto"),
      format(structure(limit, class = "object_size"), units = "auto")
    ))
  }
  NULL
}

# Read a YAML file into a DTA object, detecting its shape first.
# A DTA YAML has a top-level `metadata:` and/or `datasets:` key. A standalone
# DATASET YAML (e.g. gf_dataset.yaml) has the dataset fields at the top level
# (`name`, `type`, `files`, `columns`) and NO `datasets`/`metadata` key -- it is
# read via read_dataset_from_yaml() and dropped into a NEW, EMPTY DTA (default
# metadata) so the user continues in the full DTA workspace: they can fill in the
# metadata, add more datasets and export a complete DTA (rather than being stuck
# in a restricted dataset-only view).
# Returns the usual dta_try() list plus two flags:
#   has_metadata    : TRUE when the source YAML carried a `metadata:` section.
#   wrapped_dataset : TRUE when a standalone dataset YAML was wrapped into a new
#                     empty DTA (used only for an informative load message).
dta_read_yaml <- function(path) {
  raw <- dta_try({
    parsed <- yaml::read_yaml(path)
    dta_check_yaml_size(parsed)
    parsed
  })
  if (!raw$ok) {
    return(list(
      ok = FALSE, value = NULL, error = raw$error,
      has_metadata = FALSE, wrapped_dataset = FALSE
    ))
  }
  y <- raw$value
  has_metadata <- is.list(y) && !is.null(y$metadata)
  is_dta <- is.list(y) && (has_metadata || !is.null(y$datasets))

  if (is_dta) {
    res <- dta_try(DTAtools::read_dta_from_yaml(path))
    res$has_metadata <- has_metadata
    res$wrapped_dataset <- FALSE
    return(res)
  }

  # Standalone dataset YAML -> create a NEW, EMPTY DTA (metadata defaults to an
  # empty DTAMetaData()) and put the dataset into it, so the user continues in
  # the full DTA workspace instead of a restricted dataset-only view.
  res <- dta_try({
    ds <- DTAtools::read_dataset_from_yaml(path)
    DTAtools::DTA(datasets = ds)
  })
  res$has_metadata <- FALSE
  res$wrapped_dataset <- isTRUE(res$ok)
  res
}

# Validate a raw YAML STRING as a DTA/DTADataSet by staging it to a temp file
# and reusing dta_read_yaml() (which checks YAML syntax FIRST, then DTA/dataset
# structure). Returns the same list shape as dta_read_yaml() -- so callers get
# ok/value/error plus has_metadata/wrapped_dataset. Used by the
# editable Raw YAML tab so a save only replaces the loaded document when the text
# is BOTH valid YAML AND a valid DTA / DTADataSet (a bare dataset YAML is wrapped
# into a new empty DTA, exactly like loading one on the landing page).
dta_read_yaml_text <- function(text) {
  tmp <- tempfile(fileext = ".yaml")
  on.exit(unlink(tmp), add = TRUE)
  written <- tryCatch(
    {
      con <- file(tmp, open = "wb")
      writeLines(enc2utf8(as.character(text)), con, useBytes = TRUE)
      close(con)
      TRUE
    },
    error = function(e) FALSE
  )
  if (!isTRUE(written)) {
    return(list(
      ok = FALSE, value = NULL,
      error = "Could not stage the YAML text for validation.",
      has_metadata = FALSE, wrapped_dataset = FALSE
    ))
  }
  dta_read_yaml(tmp)
}

# ---- Creating ------------------------------------------------------------

# Build an EMPTY DTA: metadata only, no datasets. Backs the landing page's
# "Create new" button, for starting a specification from nothing rather than
# from a file or a template.
#
# `datasets = list()` is load-bearing, not decorative. DTA()'s `datasets`
# argument defaults to NULL while the @datasets property is declared
# class_list, so the S7 property check REJECTS DTA(metadata = ...) with no
# datasets argument -- the constructor never coerces its own default to a
# list. Passing the empty list explicitly is what makes an empty document
# constructible at all. The same gap is recorded package-side in
# tests/testthat/test-DTA.R.
#
# A zero-dataset DTA is a state the workspace already supports: build_
# structure() returns list() (not NULL) for it, which is what keeps the app in
# the workspace instead of bouncing back to the landing page, and removing the
# last dataset already reaches the same state.
#
# The single version_history entry seeded below exists for the same reason
# the other two "new document" routes each seed one: a document created from
# nothing still has a version the author chose right here, on the create-new
# dialog, so its history should start with that version rather than first
# appearing whenever it is next bumped to whatever version comes after it.
# This mirrors the template route (every bundled creation template declares
# its own version_history entry in YAML) and the "Create new from current"
# route (dta_restart_version_history(), versioning.R). The entry is written
# CLOSED -- this helper never leaves an "open version" recorded in the app --
# so a later export cannot overwrite its `changes` text with a diff.
dta_create_empty <- function(title, version, date = Sys.Date()) {
  dta_try({
    entry <- list(version = version, date = date, changes = "Initial version.")
    DTAtools::DTA(
      datasets = list(),
      metadata = DTAtools::DTAMetaData(
        title = title,
        version = version,
        date = date,
        version_history = list(entry)
      )
    )
  })
}

# ---- Introspection -------------------------------------------------------

dta_dataset_names <- function(dta) {
  ds <- tryCatch(DTAtools::datasets(dta), error = function(e) list())
  nm <- names(ds)
  if (is.null(nm)) character(0) else nm
}

dta_get_dataset <- function(dta, name) {
  tryCatch(DTAtools::datasets(dta, name), error = function(e) NULL)
}

# The shape of DTAtools::container_findings(), with no rows.
dta_empty_container_findings <- function() {
  data.frame(
    dataset = character(0), item = character(0), file = character(0),
    container = character(0), arrived = character(0), status = character(0),
    message = character(0), stringsAsFactors = FALSE
  )
}

# The packaging findings of `dta`, with a check that cannot run kept apart from
# a check that found nothing. DTAtools::container_findings() is returned
# unchanged when it works. When it throws, an empty frame would read as "every
# file is packaged as agreed" in every surface that reads it (the chip, the
# dataset list, the summary button, the report banner), so the frame instead
# holds one row per dataset with status "not_checkable" and the cause in the
# message. One row per dataset, not one NA row: readers filter on
# `findings$dataset == id`. A missing document, or one without datasets, has
# nothing to mark and gives the empty frame.
dta_container_findings_or_not_checkable <- function(dta) {
  if (is.null(dta)) {
    return(dta_empty_container_findings())
  }
  cause <- NULL
  f <- tryCatch(
    DTAtools::container_findings(dta),
    error = function(e) {
      cause <<- gsub("\\s+", " ", trimws(conditionMessage(e)))
      NULL
    }
  )
  if (is.data.frame(f)) {
    return(f)
  }
  ids <- dta_dataset_names(dta)
  if (length(ids) == 0L) {
    return(dta_empty_container_findings())
  }
  data.frame(
    dataset = ids, item = NA_character_, file = NA_character_,
    container = NA_character_, arrived = NA_character_, status = "not_checkable",
    message = paste0(
      "The packaging of dataset '", ids, "' could not be checked: ",
      cause %||% "no findings table was returned"
    ),
    stringsAsFactors = FALSE
  )
}

# What a person reads for a dataset: its name, else its id. Mirrors the
# package's internal dta_dataset_label(), which the app cannot reach.
dta_dataset_label <- function(ds) {
  nm <- tryCatch(ds@name, error = function(e) NULL)
  if (is.null(nm) || !length(nm) || is.na(nm[1]) || !nzchar(nm[1])) {
    return(tryCatch(ds@id, error = function(e) ""))
  }
  nm[1]
}

# A form value -> NULL when blank (unset), else the trimmed string.
dta_blank_to_null <- function(x) {
  if (is.null(x) || length(x) == 0) {
    return(NULL)
  }
  v <- trimws(as.character(x)[1])
  if (is.na(v) || !nzchar(v)) NULL else v
}

# File handlers (DTAFile objects) of a dataset.
dta_handlers <- function(ds) {
  h <- tryCatch(ds@files, error = function(e) list())
  if (is.null(h)) list() else h
}

handler_min <- function(h) {
  v <- tryCatch(DTAtools::min_number_of_files(h), error = function(e) NA_real_)
  suppressWarnings(as.numeric(v))[1]
}

handler_max <- function(h) {
  v <- tryCatch(DTAtools::max_number_of_files(h), error = function(e) NA_real_)
  suppressWarnings(as.numeric(v))[1]
}

handler_is_pattern <- function(h) {
  isTRUE(tryCatch(h@pattern, error = function(e) FALSE))
}

# The declared filename or pattern ONLY -- never glue anything else onto this.
# It is read back verbatim in the exported specification document
# (.build_file_specs_table(), R/documentBuilders.R, which feeds both the
# built-in layout and the {FILE_SPECS}/{DATASETS} template blocks), so a suffix
# here would make a declared filename unrecoverable from the export. Callers
# that also want the allowed-endings restriction use handler_endings() below
# and surface it as its own, clearly-labelled field.
handler_expected <- function(h) {
  fn <- tryCatch(h@filename, error = function(e) NA_character_)
  paste(fn, collapse = ", ")
}

# The allowed-endings restriction ("extensions") a `type = "any"` handler may
# declare, as a display string ("pdf, zip") or "" when none is set. Kept
# separate from handler_expected() -- see the comment there.
handler_endings <- function(h) {
  ext <- tryCatch(h@extensions, error = function(e) NULL)
  if (is.null(ext) || length(ext) == 0) "" else paste(ext, collapse = ", ")
}

# The .zip / .xpt a handler's file arrives inside ("sdtm_*.zip"), or "" when the
# entry declares none -- or is an object that predates the property.
handler_container <- function(h) {
  ct <- tryCatch(h@container, error = function(e) NULL)
  if (is.null(ct)) "" else ct
}

handler_hint <- function(h) {
  pd <- tryCatch(h@pattern_description, error = function(e) NULL)
  info <- tryCatch(h@info, error = function(e) NULL)
  parts <- c(
    if (!is.null(pd) && nzchar(pd)) pd else NULL,
    if (!is.null(info) && length(info) > 0) paste(unlist(info), collapse = " ") else NULL
  )
  paste(parts, collapse = " \u2014 ")
}

handler_count_label <- function(h) {
  mn <- handler_min(h)
  mx <- handler_max(h)
  if (is.na(mn) && is.na(mx)) {
    return("")
  }
  if (!is.na(mn) && !is.na(mx) && mn == mx) {
    sprintf("%d file%s", as.integer(mn), if (mn == 1) "" else "s")
  } else {
    sprintf(
      "%s\u2013%s files", ifelse(is.na(mn), "?", as.integer(mn)),
      ifelse(is.na(mx), "?", as.integer(mx))
    )
  }
}

# Does a dropped file name match this handler? Mirrors matches_filename():
# basename only, regex (pattern) or exact set membership, case-sensitive.
# matches_filename() may return a VECTOR when the handler carries multiple
# filenames/patterns -> reduce with any(). Never wrap in isTRUE() alone, which
# collapses a length>1 result to FALSE and silently rejects valid files.
handler_matches <- function(h, filename) {
  res <- tryCatch(
    DTAtools::matches_filename(h, filename),
    error = function(e) FALSE
  )
  isTRUE(any(as.logical(res), na.rm = TRUE))
}

# ---- Mutations -----------------------------------------------------------

# Copy an uploaded temp file to a fresh path whose basename is the ORIGINAL
# upload name. Shiny stores uploads as "0.csv", "1.csv", ... (input$file$datapath);
# matches_filename() / read_file() key off basename(file), so passing the raw
# datapath makes the package see "0.csv" -- which matches no handler pattern and
# a valid file is wrongly rejected inside load_file(). Returns the staged copy,
# or NA when there is none: it never returns the client's datapath, so what a
# caller opens is always a copy this function made.
#
# Two rules keep the staged copy inside its own fresh directory. A datapath that
# is not a single existing file that is not a directory yields NA (it used to be returned
# unchanged on a failed copy, so a directory reached the reader). And a client
# name that would resolve onto the directory or outside it used to make the
# target the shared temporary directory of every session, so such a name is
# replaced by the basename of the datapath. On Windows basename() already turns
# "a\.." into "..", so the literal "." / ".." test catches it; the
# normalizePath() comparison catches names Windows resolves to the folder itself
# or its parent (e.g. "...", ". ."). On POSIX such names are ordinary file
# names. The folder is normalised first because normalizePath() only
# canonicalises paths that exist (8.3 names, junctions, symlinks such as macOS
# /var), so a non-canonical tempdir() spelling would otherwise fail the
# comparison for every upload. No folder is left behind when NA is returned.
dta_stage_upload <- function(datapath, filename, tmpdir = tempdir()) {
  if (length(datapath) != 1L || is.na(datapath) || !file.exists(datapath) ||
    dir.exists(datapath)) {
    return(NA_character_)
  }
  base <- basename(filename %||% "")
  target_dir <- tempfile("dta_upload_", tmpdir = tmpdir)
  if (!dir.create(target_dir, recursive = TRUE, showWarnings = FALSE)) {
    return(NA_character_)
  }
  res <- tryCatch(
    {
      target_dir <- normalizePath(target_dir, winslash = "/", mustWork = TRUE)
      target <- file.path(target_dir, base)
      usable <- nzchar(base) && !base %in% c(".", "..") &&
        identical(
          dirname(normalizePath(target, winslash = "/", mustWork = FALSE)),
          target_dir
        )
      if (!usable) {
        target <- file.path(target_dir, basename(datapath))
      }
      if (isTRUE(file.copy(datapath, target, overwrite = FALSE))) target else NA_character_
    },
    error = function(e) NA_character_
  )
  if (is.na(res)) {
    unlink(target_dir, recursive = TRUE)
  }
  res
}

# Is this the id of a file input? The ids are fixed (dta_file, tmpl_carry_file,
# delivery_files) or built per dataset slot as up_<dataset>_<slot>.
dta_is_file_input_id <- function(id) {
  if (!is.character(id)) {
    return(rep(FALSE, length(id)))
  }
  id %in% c("dta_file", "tmpl_carry_file", "delivery_files") |
    (!is.na(id) & grepl("^up_[0-9]+_[0-9]+$", id))
}

# Tell client-supplied file-input values from real uploads. Only client messages
# reach the callback that feeds note(): a real upload is written by Shiny's
# upload machinery and never does, so a marked id means the current value of that
# input was supplied by the client and must not be used as a server path. A mark
# is consumed by the observer that handles the value, so a later genuine upload
# is accepted; every interleaving fails closed (a genuine upload racing a forged
# value is refused, never the reverse).
dta_upload_guard <- function() {
  marks <- new.env(parent = emptyenv())
  list(
    note = function(data) {
      if (is.list(data) && length(data) > 0L && !is.null(names(data))) {
        for (i in seq_along(data)) {
          id <- sub(":.*$", "", names(data)[i])
          if (!is.na(id) && dta_is_file_input_id(id) && !is.null(data[[i]])) {
            assign(id, TRUE, envir = marks)
          }
        }
      }
      invisible(NULL)
    },
    take = function(id) {
      hit <- exists(id, envir = marks, inherits = FALSE)
      if (hit) rm(list = id, envir = marks)
      hit
    }
  )
}

# Connect the guard to a session. A browser can set the value of a file input
# itself (Shiny.setInputValue), so the datapath in such a value is not a server
# path this session may open. The guard learns which file inputs the client
# wrote: the first note() covers values delivered in the client's init message,
# which Shiny applies before the server function runs, and the callback covers
# every later message (a real upload never passes through it). A Shiny without
# the callback must fail loudly rather than run unguarded. The mock session of
# testServer() has the method as a no-op.
dta_upload_guard_install <- function(guard, session, inputs) {
  guard$note(inputs)
  if (is.function(session$onInputReceived)) {
    session$onInputReceived(guard$note)
  } else {
    stop("This Shiny version does not report client input messages; the upload guard cannot run.", call. = FALSE)
  }
  invisible(guard)
}

# Why a file-input value is not what Shiny's own upload would have delivered, or
# NULL when it is. A real upload is a data frame whose datapath is
# <tempdir()>/<24 hex characters>/<index><.ext>, the layout Shiny's upload
# context creates. This is a second, version-independent check that closes the
# arbitrary-path read even if a future Shiny delivered client values by another
# route. It is NOT by itself a session binding (another session's upload has the
# same shape): the guard above is the binding. The reason is for tests and
# comments and is never shown to users.
dta_upload_value_problem <- function(value, tmp = tempdir()) {
  if (!is.data.frame(value)) {
    return("not a data frame")
  }
  if (nrow(value) < 1L) {
    return("no rows")
  }
  for (col in c("name", "datapath")) {
    x <- value[[col]]
    if (!is.character(x) || anyNA(x) || any(!nzchar(x))) {
      return(sprintf("column '%s' is missing or not a usable character column", col))
    }
  }
  nt <- sub("/+$", "", normalizePath(tmp, winslash = "/", mustWork = FALSE))
  for (p in value$datapath) {
    if (!file.exists(p) || dir.exists(p)) {
      return("not a file that exists and is not a directory")
    }
    np <- normalizePath(p, winslash = "/", mustWork = FALSE)
    if (!identical(dirname(dirname(np)), nt)) {
      return("not directly inside an upload directory of the temporary directory")
    }
    if (!grepl("^[0-9a-f]{24}$", basename(dirname(np)))) {
      return("upload directory name has the wrong shape")
    }
    if (!grepl("^[0-9]+([.][[:alnum:]]+)?$", basename(np))) {
      return("file name has the wrong shape")
    }
  }
  NULL
}

# Is a dropped file a delivery container? A .zip archive, or a SAS transport
# file (.xpt, optionally gzip-compressed). Restates the package's internal
# dta_container_kind() rule: the app does not call package internals (same
# reason as dta_bound_item_name() below).
dta_is_container_name <- function(name) {
  grepl("\\.zip$|\\.xpt(\\.gz)?$", basename(as.character(name)), ignore.case = TRUE)
}

# List the data files bundled in inst/extdata that can populate an upload slot,
# i.e. everything EXCEPT the YAML specification documents. Returns basenames.
dta_example_data_files <- function() {
  dir <- system.file("extdata", package = "DTAtools")
  if (!nzchar(dir) || !dir.exists(dir)) {
    return(character(0))
  }
  files <- list.files(dir, full.names = FALSE, recursive = FALSE)
  if (length(files) == 0) {
    return(character(0))
  }
  files <- files[!dir.exists(file.path(dir, files))] # drop any subdirectories
  ext <- tolower(tools::file_ext(files))
  files <- files[!ext %in% c("yaml", "yml")] # drop YAML specification docs
  sort(files, method = "radix") # the same order in every locale
}

# Absolute path to a bundled example data file (given its basename). Returns ""
# when the name is empty or is not one of the bundled example files -- the
# whitelist check keeps a crafted input value from reading an arbitrary path.
dta_example_data_path <- function(filename) {
  if (is.null(filename) || !nzchar(filename)) {
    return("")
  }
  if (!basename(filename) %in% dta_example_data_files()) {
    return("")
  }
  system.file("extdata", basename(filename), package = "DTAtools")
}

# The order the landing page offers the bundled examples in: a deliberate
# teaching progression -- one tabular dataset, then one dataset fed by several
# files, then a never-parsed file dataset alongside a tabular one, then the
# genomics specification. Plain alphabetical order put that sequence at the
# mercy of the filenames (and of the user's collation locale); naming it here
# means a later example cannot silently jump the queue.
dta_example_yaml_preferred_order <- c(
  "clinical_dta.yaml",
  "clinical_dta_multiple_files.yaml",
  "clinical_dta_with_file_dataset.yaml",
  "gf_dataset.yaml",
  "matrix_dta.yaml"
)

# Applies that order to a set of basenames: the preferred names that are
# actually present, in the order named above, then everything else in
# C-collation order -- method = "radix", so an example added later lands in the
# same place on a German machine as it does in CI.
#
# Split out from dta_example_yaml_files() so the POLICY can be tested with
# inputs the bundled inst/extdata does not contain. The interesting cases are
# exactly the ones the real directory cannot produce today: an example that is
# not on the preferred list, a preferred name that is absent (a typo, or a file
# removed), and a duplicate in the constant. Nothing here may drop a file --
# every input basename must come out exactly once.
dta_order_example_yaml_files <- function(files) {
  known <- intersect(dta_example_yaml_preferred_order, files)
  c(known, sort(setdiff(files, known), method = "radix"))
}

# List the YAML specification documents bundled in inst/extdata (basenames),
# i.e. the counterpart of dta_example_data_files() that keeps ONLY .yaml/.yml.
# Used by the landing page to offer every bundled example DTA to load, in the
# order dta_order_example_yaml_files() decides.
dta_example_yaml_files <- function() {
  dir <- system.file("extdata", package = "DTAtools")
  if (!nzchar(dir) || !dir.exists(dir)) {
    return(character(0))
  }
  files <- list.files(dir, full.names = FALSE, recursive = FALSE)
  if (length(files) == 0) {
    return(character(0))
  }
  files <- files[!dir.exists(file.path(dir, files))] # drop any subdirectories
  ext <- tolower(tools::file_ext(files))
  files <- files[ext %in% c("yaml", "yml")] # keep YAML specs only
  dta_order_example_yaml_files(files)
}

# Absolute path to a bundled example YAML (given its basename). Returns "" when
# the name is empty or not one of the bundled YAML specs -- the whitelist check
# keeps a crafted input value from reading an arbitrary path.
dta_example_yaml_path <- function(filename) {
  if (is.null(filename) || !nzchar(filename)) {
    return("")
  }
  if (!basename(filename) %in% dta_example_yaml_files()) {
    return("")
  }
  system.file("extdata", basename(filename), package = "DTAtools")
}

# Load a file into a dataset via the package. Returns dta_try() result whose
# value (on success) is the UPDATED dta object.
#
# No `stream` argument: load_file() decides for itself. Its default is "auto",
# which reads a file into memory below the size threshold and scans a larger
# one in batches. Asking the user to choose put a storage-strategy question in
# front of someone who came to validate a file, and the answer is one the size
# of the file already determines.
#
# The load runs with cli.width = Inf so a failure reads as sentences broken only
# between cli bullets, not wrapped at 80 columns. `display_name` replaces the
# (temporary) upload path in the failure text with the name the user delivered.
#
# It runs under the app's container limits too (dta_app_container_options()), for
# this call only: a loose upload reaches load_file() directly, so without them a
# gzip file would be judged only by its size on disk.
dta_load_file <- function(dta, dataset, file, handler_index, name = NULL, display_name = NULL) {
  op <- options(c(list(cli.width = Inf), dta_app_container_options()))
  on.exit(options(op), add = TRUE)
  # The default key belongs to the DATASET TYPE, not to this helper. A tabular
  # dataset names a table after the file with its extension stripped; a file
  # dataset keys by the delivered name, extension kept, which is what
  # dta_file_target_keys() produces and what every report for that class uses.
  #
  # This used to hardcode the tabular rule for both. The app's own call site
  # passes `name` explicitly and so never noticed, but every other caller got a
  # key no report for a file dataset would ever look up -- and now that
  # load_file() for a DTADataSetFile refuses a `name` that is not the delivered
  # basename, that same default aborts outright instead of failing quietly.
  # dta_bound_item_name() is the single place that branch is written.
  ds_type <- tryCatch(
    dta_get_dataset(dta, dataset)@type,
    error = function(e) NA_character_
  )
  nm <- name %||% dta_bound_item_name(ds_type, file)
  rows_missing <- character(0)
  r <- dta_try(withCallingHandlers(
    DTAtools::load_file(
      dta,
      dataset = dataset,
      file = file,
      handler_index = handler_index,
      name = nm
    ),
    # For the caller to show once the file is bound: the console is not the user.
    dta_xpt_rows_missing = function(w) {
      rows_missing <<- c(rows_missing, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  ))
  r$rows_missing <- rows_missing
  # A refusal for size names an R option; the user gets the app's wording.
  if (!isTRUE(r$ok) && is.character(r$error) && length(r$error) == 1L) {
    r$error <- dta_app_reason(r$error)
  }
  if (!isTRUE(r$ok) && !is.null(display_name) && nzchar(display_name) && !is.null(r$error)) {
    paths <- unique(c(
      file,
      normalizePath(file, winslash = "/", mustWork = FALSE),
      normalizePath(file, winslash = "\\", mustWork = FALSE)
    ))
    for (p in paths[nzchar(paths)]) {
      r$error <- gsub(p, display_name, r$error, fixed = TRUE)
    }
  }
  r
}

# Run validation for all datasets or one named dataset. Returns dta_try()
# result whose value (on success) is the UPDATED dta object.
dta_check <- function(dta, dataset = NULL) {
  op <- options(dta_scratch_options())
  on.exit(options(op), add = TRUE)
  # check(datasets = ) keeps the file-count findings of the datasets it does
  # not check (re-judged on the datasets as they are now), so the attribute it
  # returns is already complete; merging the prior rows in here as well would
  # count them twice and keep rows a fix has made stale.
  out <- dta_try({
    # check() warns (class `dta_validation_finding`) for a finding that rides
    # on the returned object instead: a file count outside its declared bounds
    # (`last_file_count_findings`) or a file not verified inside its container
    # (`last_container_findings`); the status map and the report read those.
    # Muffling that one class is safe. Every other warning still propagates.
    withCallingHandlers(
      if (is.null(dataset)) {
        DTAtools::check(dta, quiet = TRUE, persist = FALSE)
      } else {
        DTAtools::check(dta, datasets = dataset, quiet = TRUE, persist = FALSE)
      },
      warning = function(w) {
        if (inherits(w, "dta_validation_finding")) invokeRestart("muffleWarning")
      }
    )
  })
  out
}

# File-count findings recorded by the last check(), or NULL when there are
# none. Never throws: the attribute may be absent or malformed.
dta_file_count_findings <- function(dta) {
  f <- tryCatch(
    attr(dta, "last_file_count_findings", exact = TRUE),
    error = function(e) NULL
  )
  if (!is.data.frame(f) || nrow(f) == 0 || !all(c("dataset", "message") %in% names(f))) {
    return(NULL)
  }
  # The attribute survives removing or renaming a dataset, so a finding can
  # outlive the dataset it was about; drop those rather than report a ghost.
  live <- tryCatch(dta_dataset_names(dta), error = function(e) NULL)
  if (!is.null(live)) f <- f[f$dataset %in% live, , drop = FALSE]
  if (nrow(f) == 0) NULL else f
}

# The human-readable reasons behind those findings (character(0) when none).
# `datasets` restricts them to the datasets of the current run.
dta_file_count_messages <- function(dta, datasets = NULL) {
  f <- dta_file_count_findings(dta)
  if (is.null(f)) {
    return(character(0))
  }
  if (!is.null(datasets)) f <- f[f$dataset %in% datasets, , drop = FALSE]
  as.character(f$message)
}

# Container findings recorded by the last check(), or NULL when there are none.
# Never throws: the attribute may be absent or malformed.
dta_container_findings <- function(dta) {
  f <- tryCatch(
    attr(dta, "last_container_findings", exact = TRUE),
    error = function(e) NULL
  )
  if (!is.data.frame(f) || nrow(f) == 0 || !all(c("dataset", "status", "message") %in% names(f))) {
    return(NULL)
  }
  live <- tryCatch(dta_dataset_names(dta), error = function(e) NULL)
  if (!is.null(live)) f <- f[f$dataset %in% live, , drop = FALSE]
  if (nrow(f) == 0) NULL else f
}

# check() leaves its file-count and packaging findings on the document, and the
# reports read them from there. An edit builds a new document, or changes what
# is bound to it, without renewing them, so every report is written from this
# copy: counts judged now for the datasets that have a verdict (`status`, the
# app's status map), packaging for the whole document, as check() does it.
dta_report_document <- function(dta, status) {
  judged <- Filter(
    function(nm) isTRUE(dta_lookup(status, nm, "pending") %in% c("pass", "fail")),
    dta_dataset_names(dta)
  )
  count_finding <- get("dta_tabular_file_count_finding", envir = asNamespace("DTAtools"))
  counts <- lapply(judged, function(nm) count_finding(dta_get_dataset(dta, nm)))
  attr(dta, "last_file_count_findings") <- do.call(rbind, lapply(
    Filter(Negate(is.null), counts), as.data.frame
  ))
  attr(dta, "last_container_findings") <- dta_container_findings_or_not_checkable(dta)
  dta
}

# The human-readable reasons behind those findings (character(0) when none).
# `datasets` restricts them to the datasets of the current run.
dta_container_messages <- function(dta, datasets = NULL) {
  f <- dta_container_findings(dta)
  if (is.null(f)) {
    return(character(0))
  }
  if (!is.null(datasets)) f <- f[f$dataset %in% datasets, , drop = FALSE]
  as.character(f$message)
}

# Update a single metadata scalar field, returning an updated dta object.
# For the OPTIONAL nullable fields (date, error_handling,
# authorized_for_corrections) a blank/empty value UNSETS the property (NULL)
# instead of storing "" -- so an empty field is "not set at all" in the object
# (and is omitted from the serialized YAML).
#
# A character value is stored TRIMMED. The blank test below already decides
# that surrounding whitespace is not content -- a field of spaces counts as
# empty -- so storing the untrimmed string would contradict a rule this
# function has already applied to the same value. It also matters beyond
# tidiness for the two fields that identify the document: `title` and
# `version` reach the exported Word document, the download filename stub and
# the version-history diff, so a title that gained a trailing space would be
# reported as a change to a version that renders identically to the one
# before it. The landing page's "Create new" already trims both before the
# document exists (see dta_create_empty()'s callers); this is what keeps
# editing a field afterwards from putting the whitespace back.
#
# The is.character() guard is load-bearing: `authorized_for_corrections` is
# character OR list (class_character_or_list_or_null), and trimws() on a list
# would corrupt it. `date` is already converted to a Date above and so is
# untouched here.
#
# Normalisation is deliberately LAZY -- a document that already carries a
# padded value keeps it until that field is next edited. Trimming on load
# instead would silently modify a document the author never touched.
dta_set_metadata_field <- function(dta, field, value) {
  dta_try({
    md <- DTAtools::metadata(dta)
    unset_when_blank <- c("date", "error_handling", "authorized_for_corrections")
    is_blank <- is.null(value) ||
      length(value) == 0 ||
      (is.character(value) && !any(nzchar(trimws(value)))) ||
      (length(value) == 1 && is.na(value))
    if (identical(field, "date")) {
      if (is_blank) {
        value <- NULL
      } else {
        value <- tryCatch(as.Date(value), error = function(e) value)
        if (inherits(value, "Date") && all(is.na(value))) value <- NULL
      }
    } else if (field %in% unset_when_blank && is_blank) {
      value <- NULL
    }
    if (is.character(value)) value <- trimws(value)
    S7::prop(md, field) <- value
    dta@metadata <- md
    dta
  })
}

# ---- Study identity and ordered agreement sections ------------------------

dta_set_study_field <- function(dta, field, value) {
  dta_try({
    md <- DTAtools::metadata(dta)
    if (is.null(value) ||
      (is.character(value) && length(value) == 1L && !is.na(value) && !nzchar(trimws(value)))) {
      value <- NULL
    }
    md@study <- list_set_path(md@study, field, value)
    dta@metadata <- md
    dta
  })
}

# Replacing a section keeps its position, including an explicit ID change.
# The S7 property validates the complete candidate before it replaces metadata.
dta_save_agreement_section <- function(dta, id, title, text, previous_id = NULL) {
  dta_try({
    md <- DTAtools::metadata(dta)
    sections <- md@sections
    if (!is.character(id) || length(id) != 1L || is.na(id) ||
      !grepl("^[A-Za-z][A-Za-z0-9_]*$", id)) {
      cli::cli_abort("A section ID must start with a letter and contain only letters, digits or underscores.")
    }
    if (!is.null(previous_id) && !(previous_id %in% names(sections))) {
      cli::cli_abort("The section being edited no longer exists.")
    }
    if (id %in% names(sections) && !identical(id, previous_id)) {
      cli::cli_abort("A section with ID {.val {id}} already exists.")
    }
    section <- list(title = title, text = text)
    if (is.null(previous_id)) {
      sections <- list_set_path(sections, id, section)
    } else {
      sections <- list_set_path(sections, previous_id, section)
      names(sections)[match(previous_id, names(sections))] <- id
    }
    md@sections <- sections
    dta@metadata <- md
    dta
  })
}

dta_remove_agreement_section <- function(dta, id) {
  dta_try({
    md <- DTAtools::metadata(dta)
    if (length(id) != 1L || is.na(id) || !(id %in% names(md@sections))) {
      cli::cli_abort("The section to remove no longer exists.")
    }
    md@sections <- list_set_path(md@sections, id, NULL)
    dta@metadata <- md
    dta
  })
}

dta_move_agreement_section <- function(dta, id, direction) {
  dta_try({
    md <- DTAtools::metadata(dta)
    sections <- md@sections
    if (length(id) != 1L || is.na(id) || !(id %in% names(sections))) {
      cli::cli_abort("The section to move no longer exists.")
    }
    if (length(direction) != 1L || is.na(direction) || !(direction %in% c("up", "down"))) {
      cli::cli_abort("Choose either up or down when moving a section.")
    }
    from <- match(id, names(sections))
    to <- from + if (identical(direction, "up")) -1L else 1L
    if (to >= 1L && to <= length(sections)) {
      order <- seq_along(sections)
      order[c(from, to)] <- c(to, from)
      md@sections <- sections[order]
      dta@metadata <- md
    }
    dta
  })
}

# ---- People / contacts ---------------------------------------------------
# Contacts live under metadata receiver/supplier as `$contacts` (a list of
# person lists). Roles are free text; multiple roles are comma-joined so the
# document exporter (which reads a single `role`) keeps working.

dta_contacts <- function(dta, side) {
  md <- tryCatch(DTAtools::metadata(dta), error = function(e) NULL)
  if (is.null(md)) {
    return(list())
  }
  side_list <- tryCatch(S7::prop(md, side), error = function(e) NULL)
  cs <- side_list$contacts %||% list()
  if (is.null(cs)) list() else cs
}

# "Authorized for corrections" is a list of names, not links to contacts: a
# renamed or removed contact's stored string stays selected and simply lands
# under "Entered manually" in the picker.
dta_authorized_values <- function(dta) {
  md <- tryCatch(DTAtools::metadata(dta), error = function(e) NULL)
  v <- if (is.null(md)) NULL else tryCatch(S7::prop(md, "authorized_for_corrections"), error = function(e) NULL)
  v <- trimws(as.character(unlist(v)))
  unique(v[!is.na(v) & nzchar(v)])
}

dta_authorized_choices <- function(dta) {
  names_of <- function(side) {
    n <- vapply(dta_contacts(dta, side), function(cx) as.character(cx$name %||% "")[1], character(1))
    n <- trimws(n)
    n[!is.na(n) & nzchar(n)]
  }
  receiver <- unique(names_of("receiver"))
  supplier <- setdiff(unique(names_of("supplier")), receiver)
  manual <- setdiff(dta_authorized_values(dta), c(receiver, supplier))
  groups <- list(Receiver = receiver, Supplier = supplier, "Entered manually" = manual)
  groups <- groups[lengths(groups) > 0L]
  if (length(groups) == 0L) {
    return(list())
  }
  lapply(groups, function(x) stats::setNames(x, x))
}

dta_add_contact <- function(dta, side, name, roles = "", email = "",
                            department = "", phone = "", address = "") {
  dta_try({
    md <- DTAtools::metadata(dta)
    side_list <- tryCatch(S7::prop(md, side), error = function(e) NULL) %||% list()
    contacts <- side_list$contacts %||% list()
    role_str <- paste(roles[nzchar(roles)], collapse = ", ")
    person <- list(name = name, role = role_str, email = email)
    # Optional richer fields (omit when blank) so add + edit stay symmetrical.
    extra <- list(department = department, phone = phone, address = address)
    for (k in names(extra)) {
      v <- extra[[k]]
      if (!is.null(v) && is.character(v) && nzchar(v)) person[[k]] <- v
    }
    contacts[[length(contacts) + 1L]] <- person
    side_list$contacts <- contacts
    S7::prop(md, side) <- side_list
    dta@metadata <- md
    dta
  })
}

dta_remove_contact <- function(dta, side, index) {
  dta_try({
    md <- DTAtools::metadata(dta)
    side_list <- tryCatch(S7::prop(md, side), error = function(e) NULL) %||% list()
    contacts <- side_list$contacts %||% list()
    if (index >= 1 && index <= length(contacts)) {
      contacts[[index]] <- NULL
    }
    side_list$contacts <- contacts
    S7::prop(md, side) <- side_list
    dta@metadata <- md
    dta
  })
}

# Swap a contact with its neighbour; a move past either end is a no-op.
dta_move_contact <- function(dta, side, index, direction) {
  dta_try({
    if (length(side) != 1L || is.na(side) || !(side %in% c("receiver", "supplier"))) {
      cli::cli_abort("Choose either receiver or supplier when moving a contact.")
    }
    if (length(direction) != 1L || is.na(direction) || !(direction %in% c("up", "down"))) {
      cli::cli_abort("Choose either up or down when moving a contact.")
    }
    md <- DTAtools::metadata(dta)
    side_list <- tryCatch(S7::prop(md, side), error = function(e) NULL) %||% list()
    contacts <- side_list$contacts %||% list()
    to <- index + if (identical(direction, "up")) -1L else 1L
    if (index >= 1 && index <= length(contacts) && to >= 1 && to <= length(contacts)) {
      contacts[c(index, to)] <- contacts[c(to, index)]
      side_list$contacts <- contacts
      S7::prop(md, side) <- side_list
      dta@metadata <- md
    }
    dta
  })
}

contact_display <- function(person) {
  nm <- person$name %||% "(unnamed)"
  role <- person$role %||% ""
  if (nzchar(role)) sprintf("%s \u2014 %s", nm, role) else nm
}

# ---- Affiliation (side-level) --------------------------------------------
# Affiliation belongs to the SIDE (receiver / supplier), NOT to individual
# contacts: metadata receiver/supplier each carry a single `$affiliation` list
# (fields: name [organization], country, address). Contacts are a sibling list.

dta_affiliation <- function(dta, side) {
  md <- tryCatch(DTAtools::metadata(dta), error = function(e) NULL)
  if (is.null(md)) {
    return(list())
  }
  side_list <- tryCatch(S7::prop(md, side), error = function(e) NULL)
  aff <- side_list$affiliation %||% list()
  if (is.null(aff)) list() else aff
}

# Update one affiliation field, returning an updated dta object. A NULL value
# leaves the field untouched; an empty string removes it.
dta_set_affiliation <- function(dta, side, name = NULL, country = NULL, address = NULL) {
  dta_try({
    md <- DTAtools::metadata(dta)
    side_list <- tryCatch(S7::prop(md, side), error = function(e) NULL) %||% list()
    aff <- side_list$affiliation %||% list()
    set_field <- function(a, key, val) {
      if (is.null(val)) {
        return(a)
      }
      if (nzchar(val)) a[[key]] <- val else a[[key]] <- NULL
      a
    }
    aff <- set_field(aff, "name", name)
    aff <- set_field(aff, "country", country)
    aff <- set_field(aff, "address", address)
    side_list$affiliation <- aff
    S7::prop(md, side) <- side_list
    dta@metadata <- md
    dta
  })
}

# ---- Status / results ----------------------------------------------------

# Number of data items actually bound to a dataset -- the SOURCE OF TRUTH for
# "does this dataset have data": tabular -> number of tables; file -> number of
# bound file paths. Robust to either slot being absent.
dta_dataset_content_count <- function(ds) {
  if (is.null(ds)) {
    return(0L)
  }
  ty <- tryCatch(ds@type, error = function(e) NA_character_)
  n <- if (identical(ty, "file")) {
    length(tryCatch(ds@file_paths, error = function(e) character(0)))
  } else {
    length(tryCatch(ds@tables, error = function(e) list()))
  }
  as.integer(n %||% 0L)
}

# Readiness of a dataset for validation. has_data guards the "vacuous pass" bug
# (a 0-table dataset must never validate as passed). Returns
# list(count, min, has_data, ready).
dta_dataset_readiness <- function(dta, dataset) {
  ds <- dta_get_dataset(dta, dataset)
  count <- dta_dataset_content_count(ds)
  mn <- tryCatch(DTAtools::min_number_of_files(ds), error = function(e) NA_real_)
  mn <- suppressWarnings(as.numeric(mn))[1]
  has_data <- count > 0
  ready <- has_data && (is.na(mn) || count >= mn)
  list(count = count, min = mn, has_data = has_data, ready = ready)
}

# Compute a per-dataset status map: "nodata" | "pending" | "pass" | "fail".
# A dataset with zero bound tables/files is ALWAYS "nodata" -- never "pass" --
# regardless of any vacuous validation result the package may have produced.
#
# "pass" needs a current verdict on every bound table: one that was bound,
# replaced or delivered after the last check, or whose data or specification
# changed since (results() counts both in n_not_validated) keeps the dataset
# "pending", because "pass" over it would certify a table nobody checked. A table
# that failed still makes the dataset "fail", whatever the rest of its tables are
# doing.
dta_status_map <- function(dta) {
  names_ds <- dta_dataset_names(dta)
  out <- stats::setNames(rep("pending", length(names_ds)), names_ds)
  if (length(names_ds) == 0) {
    return(out)
  }

  res <- tryCatch(DTAtools::results(dta), error = function(e) NULL)
  # One dataset must not be able to blind the whole map. results(dta) walks
  # every dataset and aborts outright if ANY of them cannot report -- a tabular
  # dataset with no tables loaded raises "No tables found in dataset." -- which
  # would leave every OTHER dataset, including ones that just validated
  # cleanly, showing as merely pending. That is easy to reach the moment a
  # document holds more than one dataset and the user fills in one of them:
  # they check it, it passes, and nothing turns green.
  #
  # Falling back to asking each dataset on its own keeps the failure local to
  # the dataset that actually cannot answer.
  if (is.null(res)) {
    per_dataset <- lapply(names_ds, function(nm) {
      tryCatch(
        DTAtools::results(dta_get_dataset(dta, nm)),
        error = function(e) NULL
      )
    })
    per_dataset <- Filter(
      function(r) !is.null(r) && nrow(r) > 0,
      per_dataset
    )
    res <- if (length(per_dataset) > 0) do.call(rbind, per_dataset) else NULL
  }
  have_res <- !is.null(res) && nrow(res) > 0
  if (have_res) {
    n_invalid <- if ("n_invalid" %in% names(res)) suppressWarnings(as.numeric(res$n_invalid)) else rep(NA_real_, nrow(res))
    n_valid <- if ("n_valid" %in% names(res)) suppressWarnings(as.numeric(res$n_valid)) else rep(NA_real_, nrow(res))
    n_validated <- if ("n_validated" %in% names(res)) suppressWarnings(as.numeric(res$n_validated)) else rep(NA_real_, nrow(res))
    n_unvalidated <- if ("n_not_validated" %in% names(res)) suppressWarnings(as.numeric(res$n_not_validated)) else rep(NA_real_, nrow(res))
    ds_col <- if ("dataset" %in% names(res)) as.character(res$dataset) else names_ds
  }

  for (nm in names_ds) {
    # No bound data -> nodata, independent of results().
    if (dta_dataset_content_count(dta_get_dataset(dta, nm)) == 0) {
      out[[nm]] <- "nodata"
      next
    }
    if (!have_res) {
      out[[nm]] <- "pending"
      next
    }
    idx <- which(ds_col == nm)
    if (length(idx) == 0) {
      out[[nm]] <- "pending"
      next
    }
    inv <- sum(n_invalid[idx], na.rm = TRUE)
    val <- sum(n_valid[idx], na.rm = TRUE)
    done <- sum(n_validated[idx], na.rm = TRUE)
    # results() repeats a dataset's counts on each of its rows, so only whether
    # the sum is above zero is meaningful here, never its size.
    unvalidated <- sum(n_unvalidated[idx], na.rm = TRUE)
    if (!is.na(inv) && inv > 0) {
      out[[nm]] <- "fail"
    } else if (unvalidated > 0) {
      out[[nm]] <- "pending"
    } else if (done > 0 || val > 0) {
      out[[nm]] <- "pass"
    } else {
      out[[nm]] <- "pending"
    }
  }
  # A dataset whose supplied file count is outside its declared bounds fails
  # even when every table it holds is valid; results() cannot see that, so
  # the findings recorded by check() are folded in here. This map is the single
  # source for the chips, the completion toast and the report banner.
  for (nm in dta_file_count_findings(dta)$dataset) {
    if (nm %in% names(out) && !identical(out[[nm]], "nodata")) out[[nm]] <- "fail"
  }
  out
}

# ---- Loaded-file management ----------------------------------------------
# A dataset binds data as named items: tabular datasets keep an @tables list
# (name -> Arrow table), file datasets keep @file_paths. load_file() names each
# table after the file (file_path_sans_ext), so a file <-> table is 1:1. These
# helpers expose that mapping to the app: detect overwrite conflicts, show a
# per-file validation state, and remove individual / all bound files.

# Names of the data items currently bound to a dataset (dataset-wide truth):
# table names for tabular datasets, file basenames for file datasets.
dta_dataset_table_names <- function(ds) {
  if (is.null(ds)) {
    return(character(0))
  }
  ty <- tryCatch(ds@type, error = function(e) NA_character_)
  if (identical(ty, "file")) {
    fp <- tryCatch(ds@file_paths, error = function(e) character(0)) %||% character(0)
    basename(fp)
  } else {
    names(tryCatch(ds@tables, error = function(e) list())) %||% character(0)
  }
}

# Compute a bound item's key: the single source of truth for how a dataset's
# inputs are indexed. For file datasets, the key is the basename WITH extension
# (matching what the package's dta_file_target_keys() produces and what
# validation_status(), messages(), inspect(), and dta_unload_table() all key
# on). For tabular datasets, the key is the basename WITHOUT extension
# (a table name). Must be vectorised over filename.
#
# For a tabular dataset a COMPRESSION suffix is stripped before the extension,
# so "x.csv" and "x.csv.gz" name the same table -- the rule load_file() applies
# in the package. Without it, re-uploading a gzipped copy of an already loaded
# file added a second table called "x.csv" beside "x", carrying the old data
# and the old verdict. Only gzip is listed, matching the package's
# dta_compression_extensions(); it is restated here rather than called because
# that helper is internal to DTAtools and this file is sourced by Shiny, not
# by the package.
dta_bound_item_name <- function(type, filename) {
  base <- basename(filename)
  if (identical(type, "file")) {
    return(base)
  }

  compressed <- tolower(tools::file_ext(base)) %in% "gz"
  base[compressed] <- tools::file_path_sans_ext(base[compressed])
  tools::file_path_sans_ext(base)
}

# Per-table validation status: named vector
# table -> "pass" | "fail" | "unknown" | "pending".
#
#   "pending" = no current verdict (no tick): not validated yet, or the data or
#               specification changed after the check (status "outdated", whose
#               ok and counts are all NA)
#   "pass"= validated, all THREE axes clean (column spec, rules, import)
#   "fail"    = validated with column spec, rule OR import errors
#   "unknown" = validated, but the import axis was never checked
#
# Validation has three axes, and ok = columnspec_valid && rules_valid &&
# import_valid. A table whose only defect is a value that could not be
# represented in its declared type has zero column spec and zero rule errors, so
# reading only those two axes paints it green while ok is FALSE. n_import_errors
# is therefore weighed exactly like the other two counts.
#
# NA is not a pass. A run that did not settle the import axis reports
# n_import_errors = NA ("unknown"), and its recorded `ok` is whatever the other
# two axes concluded -- so an NA import count can arrive alongside ok = TRUE.
# That combination means "re-run check(force = TRUE)", not "clean", and gets its
# own third state rather than being folded into pass or fail. The column being
# entirely ABSENT is a different situation (an object older than the column
# itself, e.g. a hand-built status frame) and keeps the old two-axis behaviour.
dta_table_status_map <- function(dta, dataset) {
  ds <- dta_get_dataset(dta, dataset)
  if (is.null(ds)) {
    return(stats::setNames(character(0), character(0)))
  }
  vs <- tryCatch(as.data.frame(DTAtools::validation_status(ds)),
    error = function(e) NULL
  )
  dta_table_status_from_status_df(vs)
}

# Pure core of dta_table_status_map(): maps a validation_status() data.frame to
# the per-table status vector. Split out so the status logic is testable without
# constructing a DTA.
dta_table_status_from_status_df <- function(vs) {
  empty <- stats::setNames(character(0), character(0))
  if (is.null(vs) || !is.data.frame(vs) || nrow(vs) == 0) {
    return(empty)
  }
  tcol <- if ("table" %in% names(vs)) "table" else if ("target" %in% names(vs)) "target" else names(vs)[1]
  ok <- if ("ok" %in% names(vs)) vs$ok else rep(NA, nrow(vs))
  count <- function(col) {
    if (col %in% names(vs)) suppressWarnings(as.numeric(vs[[col]])) else rep(NA_real_, nrow(vs))
  }
  nse <- count("n_columnspec_errors")
  nre <- count("n_rule_errors")
  nie <- count("n_import_errors")
  positive <- function(n) !is.na(n) & n > 0
  has_err <- positive(nse) | positive(nre) | positive(nie) | (!is.na(ok) & !ok)
  import_unknown <- ("n_import_errors" %in% names(vs)) & is.na(nie)

  st <- rep("pending", nrow(vs))
  st[!is.na(ok) & ok] <- "pass"
  # An unchecked import axis downgrades a pass to "unknown" ...
  st[import_unknown & st == "pass"] <- "unknown"
  # ... but a defect observed on any axis is still a definite failure.
  st[has_err] <- "fail"
  stats::setNames(st, as.character(vs[[tcol]]))
}

# Look up ONE name in a named vector or list, with a default for an absent name.
#
# `[[` is null-safe on a LIST and is NOT null-safe on an ATOMIC vector:
# `list(a = 1)[["b"]]` is NULL, but `c(a = "1")[["b"]]` throws "subscript out of
# bounds". Crucially, `x[["b"]] %||% "default"` cannot rescue the atomic case --
# the error is raised while evaluating the left operand, so `%||%` never runs.
#
# Both status maps are atomic character vectors -- dta_status_map() and
# dta_table_status_from_status_df() both end in stats::setNames() over a
# character vector -- while rv$status is *also* assigned a bare list() when a
# document is closed. Neither shape may therefore be assumed at the point of
# use, and an absent name is entirely normal: a map is empty where
# validation_status() or results() could not answer, and the app renders such a
# name as "pending".
dta_lookup <- function(x, name, default = NULL) {
  if (is.null(x) || is.null(name) || length(name) != 1L) {
    return(default)
  }
  name <- as.character(name)
  if (is.na(name)) {
    return(default)
  }
  nms <- names(x)
  if (is.null(nms) || !(name %in% nms)) {
    return(default)
  }
  out <- x[[name]]
  if (is.null(out)) default else out
}

# Reset ("not validated") the validation status of one/all tables of a dataset,
# used after an overwrite so a stale pass/fail is never shown for changed data.
# Returns dta_try() result (value = updated DTA).
dta_clear_validation <- function(dta, dataset, tables = NULL) {
  dta_try({
    ds <- DTAtools::datasets(dta, dataset)
    ds <- DTAtools::clear_validation(ds, tables = tables, remove_artifacts = FALSE)
    dta@datasets[[dataset]] <- ds
    dta
  })
}

# Does this dataset carry an @import_issues property? Only DTADataSetTabular
# does; a file dataset has no typed tables and therefore no import issues.
# DTAMetaData also carries an @import_issues property (its own, metadata-level
# shape), so a bare prop_names() check would claim a metadata object has
# per-table issues. Require a dataset as well as the property.
dta_has_import_issues <- function(ds) {
  if (!inherits(ds, "DTAtools::DTADataSet")) {
    return(FALSE)
  }

  isTRUE("import_issues" %in% tryCatch(S7::prop_names(ds), error = function(e) character(0)))
}

# `ds` without the provenance records of `keys` (an object that predates the
# property is returned as it is).
dta_drop_provenance <- function(ds, keys) {
  prov <- tryCatch(ds@provenance, error = function(e) NULL)
  if (length(prov) > 0) try(ds@provenance <- prov[setdiff(names(prov), keys)], silent = TRUE)
  # A matrix's raw heads are keyed by table name just the same.
  heads <- tryCatch(ds@heads, error = function(e) NULL)
  if (length(heads) > 0) try(ds@heads <- heads[setdiff(names(heads), keys)], silent = TRUE)
  ds
}

# Remove ONE bound file/table (and its validation state) from a dataset.
# ORDER MATTERS: the table's per-table state (validation_index, validation_store
# AND import_issues) is cleared BEFORE the table/file itself is dropped. The
# DTADataSetTabular validator forbids any of those three lists being LONGER than
# `tables`, so dropping a VALIDATED table first would transiently leave more
# entries than tables (vindex > tables) and abort the whole removal (F20).
# Clearing that state first keeps every intermediate object valid, so removing a
# table that was already validated always succeeds.
dta_unload_table <- function(dta, dataset, table) {
  dta_try({
    ds <- DTAtools::datasets(dta, dataset)
    # 1) Drop this table's validation state FIRST (index + store together).
    vi <- tryCatch(ds@validation_index, error = function(e) list()) %||% list()
    vi[[table]] <- NULL
    ds@validation_index <- vi
    vsr <- tryCatch(ds@validation_store, error = function(e) list()) %||% list()
    vsr[[table]] <- NULL
    ds@validation_store <- vsr
    # ... and its import issues, which are keyed by table name just the same.
    # Left behind, they would outlive the table and be re-attached to a new file
    # that happens to reuse the name.
    if (dta_has_import_issues(ds)) {
      ii <- tryCatch(ds@import_issues, error = function(e) list()) %||% list()
      ii[[table]] <- NULL
      ds@import_issues <- ii
    }
    # 2) Then remove the table/file itself.
    ty <- tryCatch(ds@type, error = function(e) NA_character_)
    if (identical(ty, "file")) {
      fp <- tryCatch(ds@file_paths, error = function(e) character(0)) %||% character(0)
      fh <- tryCatch(ds@file_handlers, error = function(e) NULL)
      keep <- basename(fp) != table
      ds@file_paths <- fp[keep]
      # The recorded handler of each file moves with it; a record that is not in
      # step with the paths is dropped (the package then matches by name).
      ds@file_handlers <- if (length(fh) == length(fp)) fh[keep] else integer(0)
      # Provenance of a file dataset is keyed by the bound path.
      ds <- dta_drop_provenance(ds, fp[!keep])
    } else {
      tabs <- tryCatch(ds@tables, error = function(e) list()) %||% list()
      tabs[[table]] <- NULL
      ds@tables <- tabs
      ds <- dta_drop_provenance(ds, table)
    }
    dta@datasets[[dataset]] <- ds
    dta
  })
}

# Remove ALL bound files/tables (and all validation state) from a dataset.
dta_unload_all <- function(dta, dataset) {
  dta_try({
    ds <- DTAtools::datasets(dta, dataset)
    # Same order as dta_unload_table(): clear the per-table state before the
    # tables, so no intermediate object has more state entries than tables.
    ds@validation_index <- list()
    ds@validation_store <- list()
    if (dta_has_import_issues(ds)) {
      ds@import_issues <- list()
    }
    ty <- tryCatch(ds@type, error = function(e) NA_character_)
    if (identical(ty, "file")) {
      ds@file_paths <- character(0)
      ds@file_handlers <- integer(0)
    } else {
      ds@tables <- list()
    }
    try(ds@provenance <- list(), silent = TRUE)
    if (length(tryCatch(ds@heads, error = function(e) NULL)) > 0) try(ds@heads <- list(), silent = TRUE)
    dta@datasets[[dataset]] <- ds
    dta
  })
}

# Per-error messages for a single dataset (data.frame). Empty df if none.
dta_dataset_messages <- function(dta, dataset) {
  ds <- dta_get_dataset(dta, dataset)
  if (is.null(ds)) {
    return(data.frame())
  }
  res <- dta_try(as.data.frame(DTAtools::messages(ds)))
  if (!res$ok || is.null(res$value)) {
    return(data.frame())
  }
  res$value
}

# ---- Load-error log -------------------------------------------------------
# A file that failed to load leaves no table behind, so messages() cannot
# report it. The app keeps one row per (dataset, table) here and shows it with
# the dataset's messages. All helpers are pure.
#
# `slot` is the file entry a file was refused BY NAME, else NA. Such a file was
# never a candidate for any table of that entry, so its row would otherwise
# outlive the right file loading there: it is cleared by any load into the slot.

dta_load_errors_empty <- function() {
  data.frame(
    dataset = character(0), table = character(0), file = character(0),
    message = character(0), slot = integer(0), stringsAsFactors = FALSE
  )
}

dta_load_errors_add <- function(le, dataset, table, file, message, slot = NA_integer_) {
  le <- dta_load_errors_clear(le, dataset, table)
  rbind(le, data.frame(
    dataset = as.character(dataset), table = as.character(table),
    file = as.character(file), message = as.character(message),
    slot = as.integer(slot), stringsAsFactors = FALSE
  ))
}

# Drop the rows of `dataset`: those of one `table` when given, and with `slot`
# also the rows refused by name through that file entry.
dta_load_errors_clear <- function(le, dataset, table = NULL, slot = NULL) {
  hit <- le$dataset == dataset
  if (!is.null(table) || !is.null(slot)) {
    by_table <- if (is.null(table)) FALSE else le$table == table
    by_slot <- if (is.null(slot)) FALSE else !is.na(le$slot) & le$slot == as.integer(slot)
    hit <- hit & (by_table | by_slot)
  }
  le[!hit, , drop = FALSE]
}

# Follow a file entry that moved: `map` is old index -> new index
# (dta_handler_index_map()). Rows of `dataset` whose slot is gone are dropped;
# NA slots and other datasets are untouched.
dta_load_errors_remap <- function(le, dataset, map) {
  mine <- le$dataset == dataset & !is.na(le$slot)
  new <- rep(NA_integer_, nrow(le))
  new[mine] <- as.integer(unlist(map))[le$slot[mine]]
  le$slot[mine] <- new[mine]
  le[!(mine & is.na(new)), , drop = FALSE]
}

dta_load_errors_rename <- function(le, old, new) {
  le$dataset[le$dataset == old] <- new
  le
}

dta_load_errors_keep <- function(le, datasets) {
  le[le$dataset %in% datasets, , drop = FALSE]
}

# The rows of `dataset` shaped like messages(), so they list with them.
dta_load_error_rows <- function(le, dataset) {
  r <- le[le$dataset == dataset, , drop = FALSE]
  n <- nrow(r)
  data.frame(
    id = rep(NA_integer_, n), dataset = as.character(r$dataset),
    target = as.character(r$table), source = rep("load", n),
    row = rep(NA_integer_, n), column = rep(NA_character_, n),
    rule_id = rep(NA_character_, n), message = as.character(r$message),
    stringsAsFactors = FALSE
  )
}

# Stack two message data.frames on the union of their columns (a first, then b);
# a column one of them lacks is NA. Either may be empty or have no columns.
dta_bind_message_rows <- function(a, b) {
  a <- as.data.frame(a)
  b <- as.data.frame(b)
  cols <- union(names(a), names(b))
  fill <- function(x) {
    for (cn in setdiff(cols, names(x))) x[[cn]] <- rep(NA, nrow(x))
    x[, cols, drop = FALSE]
  }
  if (length(cols) == 0L) {
    return(data.frame())
  }
  out <- rbind(fill(a), fill(b))
  rownames(out) <- NULL
  out
}

# Metadata import errors, as message rows (data.frame; empty df if none).
#
# These are DTA-LEVEL: metadata belongs to the document, not to a dataset, so
# messages(dta) reports them with target == "metadata" and messages(ds) -- what
# the per-dataset messages dock shows -- never contains them. The metadata
# editor is the only place they can be seen, hence this helper. Queried through
# messages(metadata(dta)), which yields exactly those rows and, unlike
# messages(dta), does not require the DTA to have any datasets.
dta_metadata_import_messages <- function(dta) {
  md <- tryCatch(DTAtools::metadata(dta), error = function(e) NULL)
  if (is.null(md)) {
    return(data.frame())
  }
  res <- dta_try(as.data.frame(DTAtools::messages(md)))
  if (!res$ok || is.null(res$value)) {
    return(data.frame())
  }
  res$value
}

# Pull the fields an IMPORT inspect record carries out of one flattened
# inspect() row (as a list). inspect() puts the structured import error in
# `import_*` columns (from its import_matches frame); the flat message columns
# are the fallback for a record that carries only those.
#
# Kept here, out of the server, so the column names and their fallbacks -- the
# part that silently breaks when the package renames a field -- are testable
# without launching Shiny. Every element is a length-1 character, "" when
# absent.
dta_inspect_import_fields <- function(r) {
  first <- function(...) {
    for (v in list(...)) {
      if (!is.null(v) && length(v) >= 1 && !is.na(v[[1]]) && nzchar(as.character(v[[1]]))) {
        return(as.character(v[[1]]))
      }
    }
    ""
  }
  list(
    column = first(r[["import_column"]], r[["column"]]),
    raw = first(r[["import_raw"]]),
    declared_type = first(r[["import_declared_type"]]),
    reason = first(r[["import_reason"]], r[["keyword"]]),
    row = first(r[["import_row"]], r[["row"]], r[["context_.row"]])
  )
}

# Deep-dive detail for one message id within a dataset (data.frame).
dta_inspect <- function(dta, dataset, id) {
  ds <- dta_get_dataset(dta, dataset)
  if (is.null(ds)) {
    return(dta_try(stop("dataset not found")))
  }
  dta_try(as.data.frame(DTAtools::inspect(ds, id = id)))
}

# ---- Export --------------------------------------------------------------

dta_export <- function(dta, file, format, signature_list = NULL, doc_args = list()) {
  format <- tolower(format %||% "")
  # PDF gets a dedicated, robust path (see dta_export_pdf); other formats go
  # straight to the package writer.
  if (identical(format, "pdf")) {
    return(dta_try(dta_export_pdf(dta, file, signature_list, doc_args)))
  }
  dta_try(do.call(DTAtools::write_dta, c(
    list(
      dta,
      file = file,
      format = format,
      overwrite = TRUE,
      include_signatures = !is.null(signature_list),
      signature_list = signature_list,
      quiet = TRUE
    ),
    doc_args
  )))
}

# Does `file` exist and begin with the %PDF- magic bytes? Used to VERIFY a
# converter actually produced a genuine PDF (rather than a mislabelled DOCX or
# an empty file, which is what made the export button appear to do nothing).
dta_is_pdf <- function(file) {
  if (is.null(file) || !file.exists(file)) {
    return(FALSE)
  }
  if (isTRUE(file.info(file)$size < 5)) {
    return(FALSE)
  }
  sig <- tryCatch(
    {
      con <- file(file, "rb")
      on.exit(close(con), add = TRUE)
      readChar(con, 5L, useBytes = TRUE)
    },
    error = function(e) ""
  )
  isTRUE(grepl("^%PDF-", sig %||% ""))
}

# Locate a LibreOffice/soffice binary (PATH first, then common install dirs).
dta_find_soffice <- function() {
  cand <- Sys.which(c("soffice", "libreoffice"))
  cand <- cand[nzchar(cand)]
  if (length(cand)) {
    return(unname(cand[[1]]))
  }
  guesses <- c(
    "C:/Program Files/LibreOffice/program/soffice.exe",
    "C:/Program Files (x86)/LibreOffice/program/soffice.exe",
    "/usr/bin/soffice", "/usr/bin/libreoffice", "/usr/local/bin/soffice",
    "/Applications/LibreOffice.app/Contents/MacOS/soffice"
  )
  hit <- guesses[file.exists(guesses)]
  if (length(hit)) hit[[1]] else ""
}

# Convert docx -> pdf with a headless LibreOffice call. Returns TRUE only when a
# real PDF lands at `file`.
dta_soffice_to_pdf <- function(soffice, docx, file) {
  outdir <- tempfile("pdfout")
  dir.create(outdir)
  on.exit(unlink(outdir, recursive = TRUE), add = TRUE)
  ok <- tryCatch(
    {
      system2(
        soffice,
        c(
          "--headless", "--norestore", "--convert-to", "pdf",
          "--outdir", shQuote(outdir), shQuote(docx)
        ),
        stdout = TRUE, stderr = TRUE, timeout = 120
      )
      TRUE
    },
    error = function(e) FALSE,
    warning = function(w) TRUE
  )
  produced <- file.path(outdir, paste0(tools::file_path_sans_ext(basename(docx)), ".pdf"))
  if (isTRUE(ok) && file.exists(produced)) file.copy(produced, file, overwrite = TRUE)
  dta_is_pdf(file)
}

# First pandoc-usable PDF engine found on the system, or "" when none exists.
# pandoc CANNOT make a PDF without one, so we probe before attempting (otherwise
# it errors with "pdflatex not found"). The probe is the package's own, so the app
# offers a PDF exactly where the package's PDF writers find an engine.
dta_pandoc_pdf_engine <- function() {
  get(".pandoc_pdf_engine", envir = asNamespace("DTAtools"))()
}

# Convert docx -> pdf via pandoc, but only when a PDF engine is actually present.
dta_pandoc_to_pdf <- function(docx, file) {
  if (!requireNamespace("rmarkdown", quietly = TRUE)) {
    return(FALSE)
  }
  if (!isTRUE(tryCatch(rmarkdown::pandoc_available(), error = function(e) FALSE))) {
    return(FALSE)
  }
  engine <- dta_pandoc_pdf_engine()
  if (!nzchar(engine)) {
    return(FALSE)
  }
  ok <- tryCatch(
    {
      rmarkdown::pandoc_convert(
        input = normalizePath(docx, winslash = "/", mustWork = TRUE),
        to = "pdf",
        output = normalizePath(file, winslash = "/", mustWork = FALSE),
        options = c("--pdf-engine", engine)
      )
      TRUE
    },
    error = function(e) FALSE
  )
  isTRUE(ok) && dta_is_pdf(file)
}

# Render Markdown lines to a valid, self-contained, FORMATTED multi-page PDF
# using R's built-in graphics devices -- NO external tools (LaTeX / LibreOffice /
# Chrome) required, so a PDF can ALWAYS be produced. The Markdown is actually
# "compiled": headings, inline **bold** labels, bullet lists, `| pipe |` tables
# and `---` rules are drawn as formatted content (not dumped as raw source).
# cairo_pdf (full Unicode) is preferred; base pdf() with a Latin1 transliteration
# is the ultimate fallback.
dta_markdown_to_pdf <- function(lines, file) {
  cairo_ok <- tryCatch(as.logical(capabilities("cairo"))[1], error = function(e) FALSE)
  if (is.na(cairo_ok)) cairo_ok <- FALSE

  ascii <- function(x) x
  opened <- FALSE
  if (isTRUE(cairo_ok)) {
    # A cairo that reports itself available can still fail to load (macOS
    # without XQuartz: "failed to load cairo DLL"). R signals that as a
    # warning, not an error, and then opens no device, so the warning has to
    # count as a failure or the PDF is never written.
    opened <- tryCatch(
      {
        grDevices::cairo_pdf(file, width = 8.27, height = 11.69, onefile = TRUE, pointsize = 10)
        TRUE
      },
      error = function(e) FALSE,
      warning = function(w) FALSE
    )
  }
  if (!isTRUE(opened)) {
    # Base pdf() renders only Latin1 with the built-in fonts: transliterate.
    ascii <- function(x) {
      x <- enc2utf8(as.character(x) %||% "")
      x <- gsub("[\u2012-\u2015]", "-", x) # figure/en/em dashes
      x <- gsub("[\u2018\u2019]", "'", x) # curly single quotes
      x <- gsub("[\u201C\u201D]", '"', x) # curly double quotes
      x <- gsub("\u2022", "*", x) # bullet
      out <- iconv(x, from = "UTF-8", to = "latin1", sub = "?")
      ifelse(is.na(out), gsub("[^ -~]", "?", x), out)
    }
    grDevices::pdf(file, width = 8.27, height = 11.69, onefile = TRUE, pointsize = 10)
  }
  on.exit(grDevices::dev.off(), add = TRUE)
  dta_render_markdown(lines, ascii = ascii)
  invisible(file)
}

# ---- Inline Markdown for the built-in PDF renderer ------------------------
#
# The Markdown the package writes (write_dta(format = "md")) carries more than
# plain text: a linked table of contents "[1 Title](#1-title)", entities such
# as "&amp;" in headings and cells, backslash escapes ("clinical\_data",
# "a\|b"), "<br>" for a line break inside a table cell, and autolinks such as
# "<a@b.org>" or "<ftp://host/file>". The renderer below draws text with R
# graphics and understands none of that on its own, so every piece of text goes
# through these three steps first:
#   dta_md_inline()      links -> their text, images -> alt text, autolinks ->
#                        the address without "<>" and "mailto:", <br> -> "\n",
#                        any other HTML tag dropped; escape pairs are skipped
#                        so an escaped "\<" is never mistaken for a tag.
#   dta_md_decode()      backslash escapes and entities -> the characters.
#   dta_md_split_cells() one table row -> cells, splitting on unescaped "|".
# Decoding comes last, so "&lt;br&gt;" in the text is shown as the literal
# characters "<br>" and is not turned into a line break.

# Replace every match of `pattern` in `x` by fn(match); text between matches is
# kept. `x` is a single string.
.dta_md_replace <- function(x, pattern, fn) {
  m <- gregexpr(pattern, x, perl = TRUE)[[1]]
  if (m[[1]] == -1L) {
    return(x)
  }
  hits <- regmatches(x, list(m))[[1]]
  regmatches(x, list(m)) <- list(vapply(hits, fn, character(1), USE.NAMES = FALSE))
  x
}

dta_md_inline <- function(x) {
  x <- as.character(x)[1]
  if (is.na(x) || !nzchar(x)) {
    return("")
  }
  link_text <- "((?:[^\\]\\\\]|\\\\.)*)"
  label <- "[A-Za-z0-9](?:[A-Za-z0-9-]*[A-Za-z0-9])?"
  email_local <- "[A-Za-z0-9.!#$%&'*+/=?^_`{|}~-]+"
  email_domain <- paste0(label, "(?:\\.", label, ")*")
  pattern <- paste0(
    "\\\\[[:punct:]]", # an escape pair: kept, decoded later
    "|!\\[", link_text, "\\]\\([^)]*\\)", # image
    "|\\[", link_text, "\\]\\([^)]*\\)", # link
    "|<[A-Za-z][A-Za-z0-9+.-]{1,31}:[^<>\\s]*>", # autolink: <scheme:...>
    "|<", email_local, "@", email_domain, ">", # autolink: <a@b.org>
    "|<br\\s*/?>", # line break
    "|<!--.*?-->", # comment
    "|</?[A-Za-z][^>]*>" # any other tag
  )
  .dta_md_replace(x, pattern, function(h) {
    if (startsWith(h, "\\")) {
      return(h)
    }
    if (grepl("^<br\\s*/?>$", h, ignore.case = TRUE)) {
      return("\n")
    }
    # An autolink shows its address; "mailto:" is dropped, other schemes
    # (https:, ftp:, ...) stay because they are part of what is written.
    if (grepl("^<[A-Za-z][A-Za-z0-9+.-]{1,31}:[^<>\\s]*>$", h, perl = TRUE) ||
      grepl("^<[^<>\\s:]+@[^<>\\s]+>$", h, perl = TRUE)) {
      return(sub("^<(?:[Mm][Aa][Ii][Ll][Tt][Oo]:)?(.*)>$", "\\1", h, perl = TRUE))
    }
    if (startsWith(h, "<")) {
      return("")
    }
    # image or link: keep the text between the brackets
    sub("^!?\\[((?:[^\\]\\\\]|\\\\.)*)\\]\\([^)]*\\)$", "\\1", h, perl = TRUE)
  })
}

dta_md_decode <- function(x) {
  x <- as.character(x)[1]
  if (is.na(x) || !nzchar(x)) {
    return("")
  }
  named <- c(
    amp = "&", lt = "<", gt = ">", quot = "\"", apos = "'", nbsp = " "
  )
  .dta_md_replace(
    x,
    "\\\\[[:punct:]]|&(?:#[0-9]{1,7}|#[xX][0-9A-Fa-f]{1,6}|[A-Za-z][A-Za-z0-9]*);",
    function(h) {
      if (startsWith(h, "\\")) {
        return(substr(h, 2L, 2L))
      }
      body <- substr(h, 2L, nchar(h) - 1L)
      if (startsWith(body, "#")) {
        code <- if (grepl("^#[xX]", body)) {
          strtoi(substr(body, 3L, nchar(body)), 16L)
        } else {
          strtoi(substr(body, 2L, nchar(body)), 10L)
        }
        if (is.na(code) || code < 1L || code > 0x10FFFF || (code >= 0xD800 && code <= 0xDFFF)) {
          return(h)
        }
        return(intToUtf8(code))
      }
      if (body %in% names(named)) named[[body]] else h
    }
  )
}

dta_md_split_cells <- function(row) {
  s <- trimws(as.character(row)[1])
  # A "|" separates cells unless an odd number of backslashes precedes it: a
  # backslash escapes the next character, so a pair of them before a pipe
  # leaves it a separator. One regex pass finds every separator and
  # regmatches(invert = TRUE) cuts the cells out. Both work on BYTES: character
  # offsets into UTF-8 text are recomputed from the start of the row, which made
  # a long non-ASCII row quadratic. "|" and "\\" are ASCII, so no multibyte
  # character is ever split. (Growing a vector one character at a time was
  # quadratic too.)
  m <- gregexpr("(?<!\\\\)(?:\\\\\\\\)*\\K\\|", s, perl = TRUE, useBytes = TRUE)
  cells <- regmatches(s, m, invert = TRUE)[[1]]
  Encoding(cells) <- Encoding(s)
  # Only a pipe that really is the last character closes the row.
  if (endsWith(s, "|") && m[[1]][length(m[[1]])] == nchar(s, "bytes")) {
    cells <- cells[-length(cells)]
  }
  if (startsWith(s, "|") && length(cells) > 0) {
    cells <- cells[-1L]
  }
  trimws(cells)
}

# Draw "compiled" Markdown onto the CURRENT graphics device, managing its own
# A4 pages via plot.new(). Headings (levels 1-6, graded in size), inline
# **bold** and *italic* text, bullet and numbered lists, `| pipe |` tables and
# `---` rules are rendered as formatted content -- never dumped as raw source.
# `ascii` transliterates glyphs for devices whose fonts lack full Unicode
# (identity for cairo). Kept separate from the device set-up
# so it can also target other devices (e.g. PNG previews).
dta_render_markdown <- function(lines, ascii = function(x) x) {
  lines <- as.character(lines)
  if (length(lines) == 0) lines <- ""
  op <- graphics::par(mar = c(0, 0, 0, 0), family = "sans")
  on.exit(graphics::par(op), add = TRUE)

  pageW <- 8.27
  pageH <- 11.69
  mL <- 0.85
  mR <- 0.85
  mT <- 0.9
  mB <- 0.85
  contentW <- pageW - mL - mR
  y <- NA_real_

  new_page <- function() {
    graphics::plot.new()
    graphics::plot.window(
      xlim = c(0, pageW), ylim = c(0, pageH),
      xaxs = "i", yaxs = "i", asp = NA
    )
    y <<- pageH - mT
  }
  new_page()

  lh <- function(cex) graphics::strheight("Ag", cex = cex, font = 1) * 1.35
  sw <- function(s, cex, font) graphics::strwidth(s, cex = cex, font = font)
  ensure <- function(space) if (y - space < mB) new_page()

  break_token <- function(tok, cex, font, maxw) {
    if (sw(tok, cex, font) <= maxw || !nzchar(tok)) {
      return(tok)
    }
    out <- character(0)
    cur <- ""
    for (ch in strsplit(tok, "")[[1]]) {
      if (nzchar(cur) && sw(paste0(cur, ch), cex, font) > maxw) {
        out <- c(out, cur)
        cur <- ch
      } else {
        cur <- paste0(cur, ch)
      }
    }
    if (nzchar(cur)) out <- c(out, cur)
    out
  }

  # Draw a list of words (each list(text=, bold=, italic=)) with word-wrapping
  # and proper per-word bold/italic; advances the y cursor.
  draw_words <- function(words, cex = 1, indent = 0, italic = FALSE, color = "black") {
    startX <- mL + indent
    maxX <- mL + contentW
    spaceW <- sw(" ", cex, 1)
    step <- lh(cex)
    ensure(step)
    x <- startX
    started <- FALSE
    for (w in words) {
      if (isTRUE(w$br)) {
        # A <br> in the source: end the line, even when nothing follows.
        y <<- y - step
        ensure(step)
        x <- startX
        started <- FALSE
        next
      }
      it <- isTRUE(italic) || isTRUE(w$italic)
      font <- if (it && isTRUE(w$bold)) 4 else if (it) 3 else if (isTRUE(w$bold)) 2 else 1
      pieces <- break_token(ascii(w$text), cex, font, maxX - startX)
      for (pi in seq_along(pieces)) {
        piece <- pieces[[pi]]
        ww <- sw(piece, cex, font)
        if (started && x + ww > maxX + 1e-9) {
          y <<- y - step
          ensure(step)
          x <- startX
        }
        graphics::text(x, y, piece, adj = c(0, 1), cex = cex, font = font, col = color)
        x <- x + ww + spaceW
        started <- TRUE
        if (pi < length(pieces)) {
          y <<- y - step
          ensure(step)
          x <- startX
        }
      }
    }
    y <<- y - step
  }

  # Split inline-Markdown text (links and tags already resolved by
  # dta_md_inline()) into runs list(text=, bold=, italic=): **bold**, *italic*,
  # and either inside the other. An escaped "\\*" is never an emphasis mark,
  # and neither is a "*" with a space inside it ("5 * 3 * 2").
  emph_segments <- function(text, bold = FALSE, italic = FALSE) {
    if (!nzchar(text)) {
      return(list())
    }
    bold_re <- "(?s)(?<![\\\\*])\\*\\*(?=\\S)(.+?)(?<=\\S)(?<!\\\\)\\*\\*"
    ital_re <- "(?s)(?<![\\\\*])\\*(?![\\s*])(.+?)(?<![\\s\\\\*])\\*(?!\\*)"
    mb <- regexpr(bold_re, text, perl = TRUE)
    mi <- regexpr(ital_re, text, perl = TRUE)
    if (mb[1] == -1L && mi[1] == -1L) {
      return(list(list(text = text, bold = bold, italic = italic)))
    }
    use_bold <- mb[1] != -1L && (mi[1] == -1L || mb[1] <= mi[1])
    m <- if (use_bold) mb else mi
    mark <- if (use_bold) 2L else 1L
    len <- attr(m, "match.length")
    before <- substr(text, 1L, m[1] - 1L)
    inner <- substr(text, m[1] + mark, m[1] + len - 1L - mark)
    after <- substr(text, m[1] + len, nchar(text))
    c(
      emph_segments(before, bold, italic),
      emph_segments(inner, bold || use_bold, italic || !use_bold),
      emph_segments(after, bold, italic)
    )
  }

  # Split a line into word tokens carrying their bold/italic state. Links,
  # <br>, escapes and entities are resolved here (see dta_md_inline() and
  # dta_md_decode()); a <br> becomes a list(br = TRUE) entry that draw_words()
  # turns into a new line.
  parse_rich <- function(text) {
    segs <- emph_segments(dta_md_inline(text))
    words <- list()
    for (s in segs) {
      parts <- strsplit(s$text, "\n", fixed = TRUE)[[1]]
      if (grepl("\n$", s$text)) parts <- c(parts, "")
      for (k in seq_along(parts)) {
        if (k > 1L) words[[length(words) + 1L]] <- list(br = TRUE)
        toks <- strsplit(parts[[k]], "[ \t]+")[[1]]
        toks <- toks[nzchar(toks)]
        for (t in toks) {
          words[[length(words) + 1L]] <- list(
            text = dta_md_decode(t), bold = s$bold, italic = s$italic
          )
        }
      }
    }
    words
  }

  wrap_text <- function(text, maxw, cex, font) {
    text <- ascii(text)
    if (!nzchar(text)) {
      return("")
    }
    toks <- strsplit(text, "[ \t]+")[[1]]
    toks <- toks[nzchar(toks)]
    if (length(toks) == 0) {
      return("")
    }
    out <- character(0)
    cur <- ""
    for (t in toks) {
      for (p in break_token(t, cex, font, maxw)) {
        cand <- if (nzchar(cur)) paste(cur, p) else p
        if (nzchar(cur) && sw(cand, cex, font) > maxw) {
          out <- c(out, cur)
          cur <- p
        } else {
          cur <- cand
        }
      }
    }
    if (nzchar(cur)) out <- c(out, cur)
    out
  }

  draw_heading <- function(level, text) {
    level <- min(level, 6L)
    cex <- c(1.7, 1.4, 1.22, 1.08, 1.0, 0.95)[level]
    # Keep a heading together with the first line under it.
    ensure(lh(cex) * 4)
    y <<- y - lh(cex) * c(0.35, 0.85, 0.65, 0.5, 0.4, 0.3)[level]
    # A closing run of "#" ("## Title ##") is not part of the title.
    text <- sub("\\s+#+\\s*$", "", text)
    words <- Filter(function(w) !isTRUE(w$br), parse_rich(text))
    words <- lapply(words, function(w) {
      w$bold <- TRUE
      w
    })
    draw_words(words, cex = cex, color = "#1b3a5b")
    if (level <= 2) {
      graphics::segments(mL, y + lh(cex) * 0.08, mL + contentW, y + lh(cex) * 0.08,
        col = "#9bb3c9", lwd = if (level == 1) 1.2 else 0.7
      )
      y <<- y - lh(cex) * 0.28
    }
  }

  draw_hr <- function() {
    y <<- y - lh(1) * 0.35
    ensure(lh(1) * 0.2)
    graphics::segments(mL, y, mL + contentW, y, col = "#9bb3c9", lwd = 0.7)
    y <<- y - lh(1) * 0.45
  }

  # One list item: a bullet (or its number, for an ordered list), then the
  # wrapped text, indented past the marker.
  draw_bullet <- function(text, level = 0L, marker = NULL) {
    ensure(lh(1))
    off <- 0.25 * level
    if (is.null(marker)) {
      graphics::text(mL + 0.08 + off, y, ascii("\u2022"), adj = c(0, 1), cex = 1, font = 1, col = "#1b3a5b")
      indent <- 0.26 + off
    } else {
      graphics::text(mL + 0.04 + off, y, ascii(marker), adj = c(0, 1), cex = 1, font = 1, col = "#1b3a5b")
      indent <- 0.34 + off
    }
    draw_words(parse_rich(text), cex = 1, indent = indent)
  }

  # One cell of a pipe table -> its lines of text: links, escapes and entities
  # resolved, and a <br> starting a new line.
  cell_lines <- function(cell) {
    segs <- emph_segments(dta_md_inline(cell))
    txt <- dta_md_decode(paste(vapply(segs, function(s) s$text, character(1)), collapse = ""))
    strsplit(paste0(txt, "\n"), "\n", fixed = TRUE)[[1]]
  }

  draw_table <- function(header, rows) {
    cex <- 0.9
    pad <- 0.06
    ncol <- length(header)
    if (ncol == 0) {
      return(invisible())
    }
    fit <- function(v, k) if (length(v) >= k) v[[k]] else ""
    # Cells -> lines of text once, so widths and drawing agree.
    prep <- function(r) lapply(seq_len(ncol), function(j) cell_lines(fit(r, j)))
    header <- prep(header)
    rows <- lapply(rows, prep)
    natural <- numeric(ncol)
    for (r in c(list(header), rows)) {
      for (j in seq_len(ncol)) {
        natural[j] <- max(natural[j], vapply(r[[j]], function(l) sw(ascii(l), cex, 2), numeric(1)))
      }
    }
    natural <- natural + 2 * pad
    if (sum(natural) > contentW) natural <- natural * (contentW / sum(natural))
    colw <- natural
    xl <- mL + c(0, cumsum(colw)[-ncol])
    draw_row <- function(cells, header = FALSE) {
      font <- if (header) 2L else 1L
      wr <- lapply(seq_len(ncol), function(j) {
        unlist(lapply(cells[[j]], wrap_text, colw[j] - 2 * pad, cex, font))
      })
      nlin <- max(1L, vapply(wr, length, 1L))
      rowH <- nlin * lh(cex) + pad
      ensure(rowH)
      top <- y
      if (header) graphics::rect(mL, top - rowH, mL + sum(colw), top, col = "#e8eef4", border = NA)
      for (j in seq_len(ncol)) {
        ty <- top - pad
        for (ln in wr[[j]]) {
          graphics::text(xl[j] + pad, ty, ln, adj = c(0, 1), cex = cex, font = font)
          ty <- ty - lh(cex)
        }
      }
      graphics::rect(mL, top - rowH, mL + sum(colw), top, border = "#b9c7d6", lwd = 0.6)
      for (j in seq_len(ncol)[-1]) graphics::segments(xl[j], top, xl[j], top - rowH, col = "#b9c7d6", lwd = 0.6)
      y <<- top - rowH
    }
    y <<- y - lh(cex) * 0.2
    draw_row(header, header = TRUE)
    for (r in rows) draw_row(r, header = FALSE)
    y <<- y - lh(cex) * 0.35
  }

  is_sep <- function(s) grepl("^[[:space:]|:\\-]+$", s) && grepl("-", s)

  n <- length(lines)
  i <- 1L
  while (i <= n) {
    ln <- lines[[i]]
    if (grepl("^\\s*$", ln)) {
      y <- y - lh(1) * 0.5
      i <- i + 1L
      next
    }
    if (grepl("^\\s*\\|", ln) && i < n && is_sep(lines[[i + 1L]])) {
      header <- dta_md_split_cells(ln)
      j <- i + 2L
      rows <- list()
      while (j <= n && grepl("^\\s*\\|", lines[[j]])) {
        rows[[length(rows) + 1L]] <- dta_md_split_cells(lines[[j]])
        j <- j + 1L
      }
      draw_table(header, rows)
      i <- j
      next
    }
    if (grepl("^#{1,6}\\s", ln)) {
      lvl <- nchar(sub("^(#+)\\s.*$", "\\1", ln))
      draw_heading(lvl, sub("^#{1,6}\\s+", "", ln))
      i <- i + 1L
      next
    }
    if (grepl("^-{3,}\\s*$", ln)) {
      draw_hr()
      i <- i + 1L
      next
    }
    if (grepl("^\\s*[-*+]\\s+\\S", ln)) {
      level <- nchar(sub("^(\\s*).*$", "\\1", ln)) %/% 2L
      draw_bullet(sub("^\\s*[-*+]\\s+", "", ln), level)
      i <- i + 1L
      next
    }
    if (grepl("^\\s*[0-9]{1,9}[.)]\\s+\\S", ln)) {
      level <- nchar(sub("^(\\s*).*$", "\\1", ln)) %/% 2L
      draw_bullet(
        sub("^\\s*[0-9]{1,9}[.)]\\s+", "", ln), level,
        marker = sub("^\\s*([0-9]{1,9}[.)]).*$", "\\1", ln)
      )
      i <- i + 1L
      next
    }
    # A line that is one single italic span, such as a rule's type "*Range*":
    # drawn smaller and grey, as a caption.
    if (grepl("^\\s*\\*(?![\\s*])(?:[^*\\\\]|\\\\.)+(?<![\\s\\\\])\\*\\s*$", ln, perl = TRUE)) {
      inner <- sub("^\\s*\\*(.*)\\*\\s*$", "\\1", ln)
      words <- Filter(function(w) !isTRUE(w$br), parse_rich(inner))
      draw_words(words, cex = 0.9, italic = TRUE, color = "#555555")
      i <- i + 1L
      next
    }
    draw_words(parse_rich(ln), cex = 1)
    i <- i + 1L
  }
  invisible()
}

# Robust PDF export (the "Export as PDF" option behind the "Export DTA" button):
# build the DOCX first (always works via officer), then
# convert with the best engine available and VERIFY a real PDF resulted. When no
# external converter exists we still produce a valid PDF from the Markdown export
# via R's own device. When even the Markdown export fails, the export FAILS: it
# used to fall back to a title-only page saying the layout "could not be
# generated", which opened as a valid PDF and so read as a successful export of
# an agreement whose content was missing.
dta_export_pdf <- function(dta, file, signature_list = NULL, doc_args = list()) {
  docx <- tempfile(fileext = ".docx")
  on.exit(unlink(docx), add = TRUE)
  do.call(DTAtools::write_dta, c(
    list(
      dta,
      file = docx, format = "docx", overwrite = TRUE,
      include_signatures = !is.null(signature_list),
      signature_list = signature_list, quiet = TRUE
    ),
    doc_args
  ))

  # 1) LibreOffice / soffice (best fidelity to the DOCX layout).
  soffice <- dta_find_soffice()
  if (nzchar(soffice) && dta_soffice_to_pdf(soffice, docx, file)) {
    return(invisible(file))
  }
  # 2) pandoc, but only when a PDF engine (LaTeX/typst/wkhtmltopdf) is present.
  if (dta_pandoc_to_pdf(docx, file)) {
    return(invisible(file))
  }

  # 3) Self-contained fallback: render the Markdown export to a real PDF with
  #    R's built-in device (no external tools).
  md <- tempfile(fileext = ".md")
  on.exit(unlink(md), add = TRUE)
  md_error <- tryCatch(
    {
      do.call(DTAtools::write_dta, c(
        list(
          dta,
          file = md, format = "md", overwrite = TRUE,
          include_signatures = !is.null(signature_list),
          signature_list = signature_list, quiet = TRUE
        ),
        doc_args
      ))
      NULL
    },
    error = function(e) conditionMessage(e)
  )
  lines <- if (is.null(md_error)) {
    tryCatch(readLines(md, warn = FALSE), error = function(e) character(0))
  } else {
    character(0)
  }
  if (length(lines) == 0) {
    # Nothing is written to `file`: a page that only says the content is
    # missing must not be handed out as the agreement.
    unlink(file)
    stop(paste0(
      "Could not produce a PDF on this system: no LibreOffice or PDF-capable ",
      "pandoc engine was found, and the document text for the built-in PDF ",
      "renderer could not be generated",
      if (!is.null(md_error)) paste0(" (", md_error, ")") else "",
      "."
    ))
  }
  rendered <- tryCatch(
    {
      dta_markdown_to_pdf(lines, file)
      TRUE
    },
    error = function(e) FALSE
  )
  if (!isTRUE(rendered) || !dta_is_pdf(file)) {
    unlink(file)
    stop(paste0(
      "Could not produce a PDF on this system (no LibreOffice, LaTeX or ",
      "PDF-capable pandoc engine, and the built-in PDF device failed)."
    ))
  }
  invisible(file)
}

# Build a self-contained HTML validation SUMMARY for a validated DTA. Summarises
# per-dataset status (from the app's status map) and, when available, the
# per-target detail from results(). Returns a single HTML string.
#
# Distinct from DTAtools::write_validation_report(), which the Validation
# messages dock offers as "Report": that one lists the individual validation
# messages, this one certifies the overall per-dataset outcome.
#
# `findings` are the container findings (DTAtools::container_findings() rows);
# NULL computes them from `dta`. A file outside its required container fails the
# banner, a file whose packaging is unverified (checked on its own, or no record
# of how it arrived) leaves it incomplete, and so does a packaging check that
# could not run ("not_checkable" findings, one per dataset): that is never a pass.
dta_build_validation_report <- function(dta, status = NULL, document_name = NULL,
                                        organisation = NULL, organisation_unit = NULL,
                                        findings = NULL) {
  esc <- function(x) htmltools::htmlEscape(as.character(x %||% ""))
  ts <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

  title <- tryCatch(
    {
      md <- dta@metadata
      t <- tryCatch(md@title, error = function(e) NULL)
      if (!is.null(t) && length(t) && nzchar(t)) t else NULL
    },
    error = function(e) NULL
  )

  st <- unlist(status %||% list())
  status_label <- function(s) {
    switch(s %||% "",
      pass = "Passed",
      fail = "Failed",
      nodata = "No data",
      pending = "Not validated",
      s %||% "Unknown"
    )
  }
  ds_names <- names(st)
  validated <- ds_names[st %in% c("pass", "fail")]
  n_pass <- sum(st[validated] == "pass")
  n_fail <- sum(st[validated] == "fail")
  n_nodata <- sum(st == "nodata")
  # Everything that was NOT validated: skipped for missing data, still pending,
  # or any status the app grows later. These are what make a run incomplete.
  n_unvalidated <- length(st) - length(validated)
  n_pending <- n_unvalidated - n_nodata

  res <- dta_try(as.data.frame(DTAtools::results(dta)))
  rdf <- if (isTRUE(res$ok)) res$value else NULL

  ds_rows <- paste0(vapply(ds_names, function(nm) {
    # Provably present today (ds_names IS names(st)), routed through the helper
    # so the invariant is enforced rather than merely true.
    s <- dta_lookup(st, nm, "pending")
    cls <- if (identical(s, "pass")) "ok" else if (identical(s, "fail")) "bad" else "muted"
    label <- tryCatch(dta_get_dataset(dta, nm)@name, error = function(e) NULL) %||% ""
    paste0(
      "<tr><td>", esc(nm), "</td><td>", esc(label), "</td><td class='", cls, "'>",
      esc(status_label(s)), "</td></tr>"
    )
  }, character(1)), collapse = "")

  detail_html <- ""
  if (!is.null(rdf) && nrow(rdf) > 0) {
    # n_import_errors is the third validation axis: without it a table that
    # failed ONLY because a value was unrepresentable in its declared type shows
    # up in the report with two zero counts and no visible reason.
    want <- intersect(
      c(
        "dataset", "target", "status", "n_columnspec_errors",
        "n_rule_errors", "n_import_errors", "validated_at"
      ),
      names(rdf)
    )
    if (length(want) > 0) {
      head_cells <- paste0(vapply(
        want, function(h) paste0("<th>", esc(h), "</th>"),
        character(1)
      ), collapse = "")
      body_rows <- paste0(vapply(seq_len(nrow(rdf)), function(i) {
        cells <- paste0(vapply(
          want, function(h) paste0("<td>", esc(rdf[[h]][i]), "</td>"),
          character(1)
        ), collapse = "")
        paste0("<tr>", cells, "</tr>")
      }, character(1)), collapse = "")
      detail_html <- paste0(
        "<h2>Per-target detail</h2><table><thead><tr>", head_cells,
        "</tr></thead><tbody>", body_rows, "</tbody></table>"
      )
    }
  }

  # Three-state banner. "Passed" is reserved for the case where EVERY dataset in
  # the DTA was actually validated and passed -- a dataset skipped for missing
  # data leaves the run incomplete, and calling that a pass overstates it.
  #
  # A recorded file-count failure can never produce "pass", even if the status
  # map handed in does not reflect it.
  count_msgs <- dta_file_count_messages(dta)
  count_failed <- !is.null(dta_file_count_findings(dta))
  if (is.null(findings)) {
    # A check that cannot run is "not_checkable" findings, never no findings.
    findings <- dta_container_findings_or_not_checkable(dta)
  }
  findings <- if (is.data.frame(findings) && all(c("status", "message") %in% names(findings))) {
    findings
  } else {
    data.frame(status = character(0), message = character(0), stringsAsFactors = FALSE)
  }
  n_outside <- sum(findings$status == "outside")
  n_not_checkable <- sum(findings$status == "not_checkable")
  n_unverified <- sum(findings$status %in% c("unverified", "unrecorded"))
  banner_cls <- if (n_fail > 0 || count_failed || n_outside > 0) {
    "warn"
  } else if (n_pass > 0 && n_unvalidated == 0 && n_unverified == 0 && n_not_checkable == 0) {
    "pass"
  } else {
    "incomplete"
  }
  banner_txt <- switch(banner_cls,
    warn = "VALIDATION FAILED",
    pass = "VALIDATION PASSED",
    "VALIDATION INCOMPLETE"
  )
  summary_line <- paste0(
    n_pass, " passed, ", n_fail, " failed, ",
    n_nodata, " without data",
    if (n_pending > 0) paste0(", ", n_pending, " not validated") else "",
    if (nrow(findings) > n_not_checkable) {
      n_found <- nrow(findings) - n_not_checkable
      paste0(", ", n_found, if (n_found == 1) " packaging finding" else " packaging findings")
    } else {
      ""
    },
    if (n_not_checkable > 0) {
      paste0(
        ", packaging not checkable for ", n_not_checkable,
        if (n_not_checkable == 1) " dataset" else " datasets"
      )
    } else {
      ""
    },
    "."
  )
  doc_name <- paste(document_name %||% "Data Transfer Agreement", collapse = " / ")
  # The caveat points at the table below it, so it is only worth printing when
  # that table actually has rows to point at.
  caveat <- paste0(
    if (identical(banner_cls, "warn") && n_outside > 0) {
      paste0(
        "<div class='caveat'>Files arrived outside the container the agreement ",
        "requires, so this ", esc(doc_name), " fails. See &ldquo;Delivery&rdquo; below.</div>"
      )
    } else {
      ""
    },
    if (identical(banner_cls, "incomplete") && n_unvalidated > 0) {
      paste0(
        "<div class='caveat'>Not every dataset was validated, so this ", esc(doc_name), " ",
        "cannot be reported as passed. Load the missing data and re-check the ",
        "datasets listed below as &ldquo;No data&rdquo; or &ldquo;Not ",
        "validated&rdquo;.</div>"
      )
    } else {
      ""
    },
    if (identical(banner_cls, "incomplete") && n_unverified > 0) {
      paste0(
        "<div class='caveat'>Some files were not verified inside their ",
        "container, so this ", esc(doc_name), " cannot be reported as passed. See ",
        "&ldquo;Delivery&rdquo; below.</div>"
      )
    } else {
      ""
    },
    if (identical(banner_cls, "incomplete") && n_not_checkable > 0) {
      paste0(
        "<div class='caveat'>The packaging of the files could not be checked, ",
        "so this ", esc(doc_name), " cannot be reported as passed. See ",
        "&ldquo;Delivery&rdquo; below.</div>"
      )
    } else {
      ""
    }
  )
  # Why a dataset failed on file count: the per-target table below cannot show
  # it because every table may be individually valid. Messages are escaped.
  count_html <- if (length(count_msgs) > 0) {
    paste0(
      "<h2>File count</h2><ul>",
      paste0("<li>", vapply(count_msgs, esc, character(1)), "</li>", collapse = ""),
      "</ul>"
    )
  } else {
    ""
  }
  # Packaging, judged on the document as a whole: the same findings that set the
  # banner, so nothing says passed while one is listed. Messages are escaped.
  delivery_html <- if (nrow(findings) > 0) {
    lead <- ifelse(
      findings$status == "outside", "Not inside its container: ",
      ifelse(findings$status == "not_checkable", "Not checkable: ", "Not verified: ")
    )
    paste0(
      "<h2>Delivery</h2><ul>",
      paste0("<li>", vapply(paste0(lead, findings$message), esc, character(1)), "</li>", collapse = ""),
      "</ul>"
    )
  } else {
    ""
  }
  subtitle <- if (!is.null(title)) {
    paste0("<div class='subtitle'>", esc(title), "</div>")
  } else {
    ""
  }
  # The document name is the main heading; the DTA's title sits beneath it.
  org_line <- paste(Filter(nzchar, trimws(c(organisation, organisation_unit))), collapse = " · ")
  org_html <- if (nzchar(org_line)) paste0("<div class='subtitle'>", esc(org_line), "</div>") else ""

  css <- paste0(
    "body{font-family:Segoe UI,Arial,sans-serif;color:#222;margin:32px}",
    "h1{font-size:22px;margin:0 0 4px}h2{font-size:16px;margin:22px 0 8px}",
    ".subtitle{font-size:15px;color:#444;margin-bottom:8px}",
    ".meta{color:#666;font-size:13px;margin-bottom:16px}",
    ".banner{display:inline-block;padding:10px 18px;border-radius:8px;",
    "font-weight:700;letter-spacing:.04em}",
    ".banner.pass{background:#e6f4ea;color:#1e7e34;border:1px solid #2e7d32}",
    ".banner.warn{background:#fdecea;color:#b71c1c;border:1px solid #c62828}",
    ".banner.incomplete{background:#fcf4e6;color:#8a6d3b;border:1px solid #c77700}",
    ".summary{margin:10px 0 4px;font-size:14px}",
    ".caveat{margin:8px 0 0;font-size:14px;color:#8a6d3b;max-width:52em}",
    "table{border-collapse:collapse;font-size:13px;margin-top:6px}",
    "th,td{border:1px solid #ccc;padding:5px 10px;text-align:left}",
    "th{background:#f4f4f4}td.ok{color:#1e7e34;font-weight:600}",
    "td.bad{color:#b71c1c;font-weight:600}td.muted{color:#888}"
  )

  paste0(
    "<!doctype html><html lang='en'><head><meta charset='utf-8'>",
    "<title>", esc(doc_name), " - Validation Summary</title><style>", css, "</style></head><body>",
    "<h1>", esc(doc_name), "</h1>",
    "<div class='subtitle'>Validation Summary</div>", subtitle, org_html,
    "<div class='meta'>Generated ", esc(ts), "</div>",
    "<div class='banner ", banner_cls, "'>", banner_txt, "</div>",
    "<div class='summary'>", esc(summary_line), "</div>", caveat,
    "<h2>Datasets</h2><table><thead><tr><th>Dataset</th><th>Name</th><th>Status</th></tr>",
    "</thead><tbody>", ds_rows, "</tbody></table>", count_html, delivery_html, detail_html,
    "</body></html>"
  )
}

# Supported dataset types (fallback to known set if internal symbol absent).
dta_supported_types <- function() {
  types <- tryCatch(
    get("__DTAtools_supported_dataset_types__", envir = asNamespace("DTAtools")),
    error = function(e) NULL
  )
  types %||% c("tabular", "file", "matrix")
}

# The YAML key a dataset body keeps its column specs under: "row_labels" for a
# matrix, "columns" otherwise. The helper is unexported, so it is reached by
# namespace (the app's helpers are sourced into an environment that cannot see
# unexported package functions).
dta_dataset_spec_key <- function(body) {
  get("dta_dataset_spec_key", envir = asNamespace("DTAtools"))(body)
}

# More unexported package helpers the matrix editor needs, reached the same way.
dta_pkg_matrix_spec_from_list <- function(x) {
  get("dta_matrix_spec_from_list", envir = asNamespace("DTAtools"))(x)
}
dta_pkg_find_rule_def <- function(x, dataset_name, rule_id) {
  get("dta_find_rule_def", envir = asNamespace("DTAtools"))(x, dataset_name, rule_id)
}

# ---- Matrix datasets: small readers --------------------------------------

dta_is_matrix_ds <- function(ds) inherits(ds, "DTAtools::DTADataSetMatrix")

# The row key ids of a matrix dataset; character(0) for anything else.
dta_matrix_key_ids <- function(dta, dataset) {
  ds <- dta_get_dataset(dta, dataset)
  if (!dta_is_matrix_ds(ds)) {
    return(character(0))
  }
  as.character(ds@matrix@row_key)
}

# What the header line holds above a row-label column: NULL (its ID), a text
# ("" = an empty field) or FALSE (no field). The package's own reader.
dta_row_label_header <- function(col) {
  get("dta_row_label_header", envir = asNamespace("DTAtools"))(col)
}

# A column spec as a row label with that header.
dta_pkg_row_label <- function(spec, header = NULL) {
  get("DTAColumnSpecRowLabel", envir = asNamespace("DTAtools"))(spec, header = header)
}

# Supported column-structure backends (drives the Edit-columns backend dropdown).
dta_supported_backends <- function() {
  b <- tryCatch(
    get("__DTAtools_supported_backends__", envir = asNamespace("DTAtools")),
    error = function(e) NULL
  )
  b %||% "SAS"
}

# ---- Type vocabulary of the backends ---------------------------------------
# The package owns the vocabulary: one table of declared types per backend, each
# type with its family (text, number, integer, logical, temporal). The app asks
# for it by namespace and lists no type name of its own, except the one mapping
# below that no table holds. Every helper here is a pure function of its
# arguments: the configured default backend is passed in, never read.

# The type names of one backend, in the order a picker shows them.
dta_backend_types <- function(backend) {
  get("dta_backend_types", envir = asNamespace("DTAtools"), inherits = FALSE)(backend)
}

# The family of one declared type (NA for an unknown one), and of a structure.
dta_pkg_family_of <- function(backend, type) {
  get("dta_family_of", envir = asNamespace("DTAtools"), inherits = FALSE)(backend, type)
}
dta_pkg_type_family <- function(structure) {
  get("dta_type_family", envir = asNamespace("DTAtools"), inherits = FALSE)(structure)
}

# Bare (backend-less) SAS storage types. Kept for its callers and pinned by tests.
dta_sas_types <- function() dta_backend_types("SAS")

# Which type of one backend is the same kind of column as which type of the
# other: row i of SAS and row i of R. Switching the Backend in the column editor
# follows it. R `logical` has no SAS counterpart and is not listed. A test pins
# every row to the package's own families, so a type cannot drift out of step.
dta_backend_type_map <- function() {
  data.frame(
    SAS = c("Char", "Num", "Int", "Date", "DateTime", "Time"),
    R = c("character", "numeric", "integer", "Date", "POSIXct", "hms"),
    stringsAsFactors = FALSE
  )
}

# The first type of `backend` whose family is `family`: "Char" and "character"
# for "text". NA when the backend has none.
dta_type_of_family <- function(backend, family) {
  types <- dta_backend_types(backend)
  fam <- vapply(types, function(t) dta_pkg_family_of(backend, t), character(1))
  types[which(fam == family)[1]]
}

# The text type of a backend: what a new column or a new row label starts as.
dta_text_type <- function(backend) dta_type_of_family(backend, "text")

# The backend a matrix's cells are written with: what a new row label of it
# starts as, whatever the library prefers. NA for anything that is not a matrix.
dta_matrix_backend <- function(dta, dataset) {
  ds <- dta_get_dataset(dta, dataset)
  if (!dta_is_matrix_ds(ds)) {
    return(NA_character_)
  }
  cells <- tryCatch(as.list(ds@matrix)[["cells"]], error = function(e) NULL)
  dta_split_type(cells[["type"]])$backend
}

# The backend the app starts NEW columns and new matrix cells with
# (data_types.default of dta-app.yaml): "SAS" unless the config names a supported
# backend. It only decides what is preselected; it hides nothing, and a column
# or matrix that exists keeps its own backend. Total over any input.
dta_default_backend <- function(cfg = NULL) {
  dt <- if (is.list(cfg)) cfg[["data_types"]] else NULL
  d <- if (is.list(dt)) dt[["default"]] else NULL
  if (is.character(d) && length(d) == 1L && !is.na(d) && d %in% dta_supported_backends()) d else "SAS"
}

# A prefixed type string ("R numeric") as list(backend, type, family). The
# backend is matched in any letter case and returned canonical; the type must be
# a canonical name of that backend. All three are NA for anything else, a bare
# type included: whether to read a bare one as SAS is the caller's call.
dta_split_type <- function(x) {
  none <- list(backend = NA_character_, type = NA_character_, family = NA_character_)
  x <- trimws(as.character(x %||% "")[1])
  if (is.na(x) || !nzchar(x)) {
    return(none)
  }
  m <- regmatches(x, regexec("^(\\S+)\\s+(.+)$", x))[[1]]
  hit <- if (length(m) == 3L) match(toupper(m[2]), toupper(dta_supported_backends())) else NA_integer_
  if (is.na(hit)) {
    return(none)
  }
  backend <- dta_supported_backends()[hit]
  type <- trimws(m[3])
  list(backend = backend, type = type, family = dta_pkg_family_of(backend, type))
}

# The cell types a matrix offers for a backend, as a named vector: the value is
# the prefixed type, the name its label. Number, integer and text cells only;
# the SAS labels read exactly as they always did.
dta_matrix_cell_types <- function(backend) {
  kinds <- c(number = "decimal numbers", integer = "whole numbers", text = "text")
  types <- vapply(names(kinds), function(f) dta_type_of_family(backend, f), character(1))
  keep <- !is.na(types)
  if (!any(keep)) {
    return(character(0))
  }
  values <- paste(backend, types[keep])
  stats::setNames(values, sprintf("%s (%s)", values, kinds[keep]))
}

# A client-side test that input `id` is one of `values` (or none of them), built
# from the values a radio offers so no condition hard-codes a type name.
dta_js_one_of <- function(id, values, negate = FALSE) {
  sprintf(
    "[%s].indexOf(input.%s) %s 0",
    paste0("'", values, "'", collapse = ", "), id, if (negate) "<" else ">="
  )
}

# What the Matrix layout form shows or hides by cell type, as conditionalPanel
# conditions over the cell types of the matrix's own backend: the range for
# anything but text, "Allow Inf" for the number cell.
dta_matrix_cell_conditions <- function(backend) {
  vals <- unname(dta_matrix_cell_types(backend))
  fam <- vapply(vals, function(v) dta_split_type(v)$family, character(1))
  list(
    range = dta_js_one_of("mx_cell_type", vals[fam == "text"], negate = TRUE),
    infinite = dta_js_one_of("mx_cell_type", vals[fam == "number"])
  )
}

# The label of the matrix cell Format field, NULL for a backend whose cells take
# no format (R number, integer and text cells never do).
dta_matrix_cell_format_label <- function(backend) {
  if (!is.character(backend) || length(backend) != 1L || is.na(backend)) {
    return(NULL)
  }
  switch(backend,
    SAS = "SAS format (e.g. 8.2)",
    NULL
  )
}

# The Format box's placeholder and the hint under the column editor's type row,
# per backend ("" = none).
dta_format_placeholder <- function(backend) {
  if (!is.character(backend) || length(backend) != 1L || is.na(backend)) {
    return("")
  }
  switch(backend,
    SAS = "e.g. $9. / 8.2",
    R = "e.g. %Y-%m-%d (Date, POSIXct, hms only)",
    ""
  )
}
dta_format_hint <- function(backend) {
  if (!is.character(backend) || length(backend) != 1L || is.na(backend)) {
    return("")
  }
  switch(backend,
    R = paste(
      "An R format is written with %Y %m %d %H %M %S, as in %Y-%m-%d, and applies to Date, POSIXct and hms only;",
      "left empty it gets the type's default. Length applies to character only."
    ),
    ""
  )
}

# What the Inspect panel says a value had to fit when a column's format check
# failed. An R date/time format is told apart by its `%`, which no SAS format
# has: the same rule the package's reports use.
dta_format_expected_text <- function(format) {
  fmt <- as.character(format %||% "")[1]
  if (!is.na(fmt) && grepl("%", fmt, fixed = TRUE)) {
    paste0("fit R date/time format ", fmt)
  } else {
    paste0("fit SAS format ", fmt)
  }
}

# The type, format and length a column editor holds after its Backend is
# switched from `from` to `to`. The type becomes the other backend's type of the
# same kind (dta_backend_type_map()); one with no counterpart (R logical) becomes
# the text type, with a `notice` to say so. The format is ALWAYS cleared, since a
# SAS and a strptime format are not interchangeable, and the length goes unless
# the new type is text. Switching to the backend it already has changes nothing.
dta_switch_backend <- function(from, to, type, format = "", length = "") {
  type <- as.character(type %||% "")[1]
  if (is.na(type)) type <- ""
  if (identical(from, to)) {
    return(list(type = type, format = format, length = length, notice = NULL))
  }
  map <- dta_backend_type_map()
  hit <- match(type, map[[from]])
  new <- if (is.na(hit)) NA_character_ else map[[to]][[hit]]
  notice <- NULL
  if (is.na(new)) {
    new <- dta_text_type(to)
    if (nzchar(type)) {
      notice <- sprintf("%s %s has no %s counterpart, so the type is now %s %s.", from, type, to, to, new)
    }
  }
  list(
    type = new,
    format = "",
    length = if (identical(dta_pkg_family_of(to, new), "text")) length else "",
    notice = notice
  )
}

# A backend prefix typed in front of a format ("R %Y-%m-%d"): list(backend, rest),
# the backend NA when the first word is no known backend. dta_set_column() pastes
# the real prefix itself, so a typed one is removed first.
dta_split_format <- function(format) {
  x <- sub("^\\s+", "", as.character(format %||% "")[1])
  if (is.na(x)) {
    return(list(backend = NA_character_, rest = ""))
  }
  m <- regmatches(x, regexec("^(\\S+)\\s+(.*)$", x))[[1]]
  hit <- if (length(m) == 3L) match(toupper(m[2]), toupper(dta_supported_backends())) else NA_integer_
  if (is.na(hit)) {
    return(list(backend = NA_character_, rest = x))
  }
  list(backend = dta_supported_backends()[hit], rest = m[3])
}

# Condition operators offered in the rule editor (mirrors evaluateRules()).
# Operators offered by the conditional-rule builder (IF / THEN). Named vector:
# names are the friendly labels shown in the UI, values are the keys the schema
# engine (evaluate_condition) understands. "min_max" is a UI-only convenience
# that the app expands into the engine's `min` + `max` keys.
dta_condition_operators <- function() {
  c(
    "equals" = "equals",
    "not equals" = "not_equals",
    "greater" = "greater",
    "greater or equal" = "greater_equal",
    "less" = "less",
    "less or equal" = "less_equal",
    "between (min/max)" = "min_max",
    "in (list)" = "in",
    "not in (list)" = "not_in",
    "matches pattern" = "pattern",
    "empty" = "empty"
  )
}

# ---- Serialization: DTA / DTADataSet -> YAML -----------------------------
# The DTAtools package ships write_columns_to_yaml() (collection only) but NO
# serializer for a whole DTA or a DTADataSet. These helpers build a plain list
# that mirrors the hand-written example YAMLs (proven to load) and emit it with
# yaml::as.yaml(). Columns are built MANUALLY (never via as.list()) because
# as.list(structure) yields "SAS " for a NULL format (paste("SAS", NULL)); here
# type/format/length are emitted only when actually present.

# YAML text of a specification. Every number is written as write_columns_to_yaml()
# writes it (up to 15 significant digits): the default of yaml::as.yaml() is 7,
# which moves a range bound or a permitted value.
dta_as_yaml <- function(x) {
  yaml::as.yaml(
    x,
    indent = 2, line.sep = "\n",
    handlers = list(numeric = get("dta_yaml_number", envir = asNamespace("DTAtools")))
  )
}

# Drop unset (NULL) and zero-length elements recursively so emitted YAML has no
# blanks. A NULL member of a sequence is not unset: it is the `~` (missing) of
# `in: [x, ~]`, and dropping it would change the condition.
.dta_compact <- function(x) {
  if (is.list(x)) {
    member <- if (is.null(names(x))) vapply(x, is.null, logical(1)) else rep(FALSE, length(x))
    x <- lapply(x, .dta_compact)
    keep <- member | lengths(x) > 0
    x <- x[keep]
    if (length(x) == 0) {
      return(NULL)
    }
  }
  x
}

# Convert any Date objects to "YYYY-MM-DD" strings (YAML has no Date scalar).
.dta_stringify_dates <- function(x) {
  if (inherits(x, "Date")) {
    return(format(x, "%Y-%m-%d"))
  }
  if (is.list(x)) {
    return(lapply(x, .dta_stringify_dates))
  }
  x
}

# Blank-line the sections of an emitted YAML document, for readability only.
#
# yaml::as.yaml() emits one unbroken block of text; a real specification runs to
# several hundred lines and reads as a wall. This separates `metadata:` from
# `datasets:`, each dataset from the next, and each of `files:`/`columns:`/
# `rules:` from what follows -- while leaving column entries, rule entries and
# `values:` lists tight, which is where blank lines would only add noise.
#
# It POST-PROCESSES the emitted string rather than pasting per-section chunks
# together. as.yaml() stays the single source of truth for quoting, escaping and
# indentation, this stays a pure character -> character function that can be
# tested on its own, and -- crucially -- the OTHER as.yaml() calls in this file
# are untouched: dta_match_handlers(), dta_handlers_signature() and
# dta_specs_signature() use the emitted text as an equality signature, not for
# display, and must stay byte-stable.
#
# `max_depth` is the deepest block that earns surrounding blank lines, counting
# a top-level key as depth 1. dta_to_yaml_text() passes 3 (metadata / datasets,
# then their children, then a dataset's own keys); dta_dataset_to_yaml_text()
# passes 1, because a standalone dataset document IS a `datasets:` entry hoisted
# to the root -- two levels shallower. Both views therefore lay out identical
# dataset content identically.
#
# Depth is tracked with a stack rather than computed as indent / 2, because
# as.yaml() renders a sequence at the SAME indent as its key -- `columns:` and
# its `- id:` entries are both indented two spaces -- so the arithmetic reading
# would collapse those two levels into one and blank-separate every column. A
# sequence entry therefore ranks half a level below a mapping key at its indent.
dta_yaml_blank_lines <- function(text, max_depth = 3L) {
  if (!is.character(text) || length(text) != 1L || is.na(text) || !nzchar(text)) {
    return(text)
  }
  if (max_depth < 1L) {
    return(text)
  }
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  if (length(lines) < 3L) {
    return(text)
  }
  indent_of <- function(s) attr(regexpr("^ *", s), "match.length")

  # Does this line open a block, or does it already carry its value inline?
  # `columns:` opens one; `description: some text` cannot -- in block style a
  # key with an inline value has no children, so anything indented below it is
  # the emitter FOLDING that value across lines.
  #
  # This asks about the line's OWN shape rather than trying to recognise a
  # continuation, because a continuation cannot be recognised: `and then Note:
  # something` wrapped off the end of a description is indistinguishable from a
  # mapping entry, and any test that reads it as one splits a user's prose.
  # A plain value that would end in a colon is quoted by the emitter, so the
  # trailing-colon test is not fooled by `label: 'Ratio:'`.
  opens_children <- function(body) {
    grepl(":[ \t]*$", sub("^(- )*", "", body))
  }
  # The header of a block scalar: `|` or `>`, then an indentation indicator and
  # a chomping indicator IN EITHER ORDER (the spec allows both, and as.yaml
  # writes `|2-` whenever the first content line begins with a space). Anchored
  # on whitespace so a plain value that merely ENDS in one of those characters
  # -- `pattern: .*>` -- is not mistaken for one.
  opens_block_scalar <- function(body) {
    grepl("(^|[ \t])[|>]([0-9]+[-+]?|[-+][0-9]*)?[ \t]*$", body)
  }

  # -- Group the lines into units. A unit is one structural line, plus every
  # line that belongs to its value rather than to the structure.
  units <- list()
  i <- 1L
  n <- length(lines)
  while (i <= n) {
    line <- lines[[i]]
    if (!nzchar(trimws(line))) {
      # as.yaml() never emits a blank line, so this text is either already laid
      # out or came from somewhere else. Either way it is not ours to respace.
      return(text)
    }
    ind <- indent_of(line)
    body <- substring(line, ind + 1L)
    dashes <- attr(regexpr("^(- )*", body), "match.length")
    floor_ind <- ind + dashes
    own <- line
    scalar <- opens_block_scalar(body)
    i <- i + 1L
    if (scalar) {
      # A block scalar's body is opaque: it may contain blank lines and lines
      # that look like keys. Carry it through untouched -- a blank line inserted
      # INSIDE one changes the value, not the layout.
      while (i <= n &&
        (!nzchar(trimws(lines[[i]])) || indent_of(lines[[i]]) > floor_ind)) {
        own <- c(own, lines[[i]])
        i <- i + 1L
      }
    } else if (!opens_children(body)) {
      # A folded value's continuations are indented exactly like children would
      # be. Reading them as structure brackets a long `description:` with blank
      # lines it never asked for, and splits any prose containing a colon.
      while (i <= n && indent_of(lines[[i]]) > floor_ind) {
        own <- c(own, lines[[i]])
        i <- i + 1L
      }
    }
    units[[length(units) + 1L]] <- list(
      rank = 2L * ind + as.integer(dashes > 0L),
      scalar = scalar,
      lines = own
    )
  }
  m <- length(units)
  if (m < 2L) {
    return(text)
  }
  ranks <- vapply(units, function(u) u$rank, integer(1))

  # -- Depth of each unit, and whether it has anything nested under it. Only a
  # block that spans several lines earns blank lines around it.
  depth <- integer(m)
  nested <- vapply(units, function(u) isTRUE(u$scalar), logical(1))
  stack <- integer(0)
  for (j in seq_len(m)) {
    while (length(stack) > 0L && ranks[[stack[[length(stack)]]]] >= ranks[[j]]) {
      stack <- stack[-length(stack)]
    }
    depth[[j]] <- length(stack) + 1L
    if (length(stack) > 0L) nested[[stack[[length(stack)]]]] <- TRUE
    stack <- c(stack, j)
  }
  spaced <- nested & depth <= max_depth

  # -- Emit. A blank goes before a spaced block and after one ends; both reduce
  # to "before this unit", so at most one is ever inserted. A unit that is the
  # FIRST child of its parent closes nothing, and gets no blank -- `datasets:`
  # stays flush against the dataset that opens it.
  chunks <- vector("list", m)
  stack <- integer(0)
  for (j in seq_len(m)) {
    gap <- FALSE
    closed <- FALSE
    while (length(stack) > 0L && ranks[[stack[[length(stack)]]]] >= ranks[[j]]) {
      if (spaced[[stack[[length(stack)]]]]) gap <- TRUE
      stack <- stack[-length(stack)]
      closed <- TRUE
    }
    if (closed && spaced[[j]]) gap <- TRUE
    chunks[[j]] <- if (gap && j > 1L) c("", units[[j]]$lines) else units[[j]]$lines
    stack <- c(stack, j)
  }
  out <- unlist(chunks, use.names = FALSE)
  res <- paste0(
    paste(out, collapse = "\n"),
    if (endsWith(text, "\n")) "\n" else ""
  )

  # -- Guard. Nothing but blank lines may have changed; if anything else did,
  # hand back the original. Losing the layout is a nuisance, losing a
  # specification is not, and this is cosmetic either way.
  #
  # The re-parse is UNCONDITIONAL, and deliberately so. An earlier version ran
  # it only where a block scalar had been detected -- which left the one case
  # that can actually corrupt a value guarded by the very detection that would
  # have to fail for it to arise. Reading the document back costs less than a
  # millisecond at any size this app serializes, so it is not worth being
  # clever about. The line comparison above stays as a cheaper first rejection;
  # on its own it proves only that no line was dropped or reordered, not that a
  # blank landed somewhere harmless.
  if (!identical(out[nzchar(out)], lines[nzchar(lines)])) {
    return(text)
  }
  same <- tryCatch(
    identical(yaml::yaml.load(res), yaml::yaml.load(text)),
    error = function(e) FALSE
  )
  if (!isTRUE(same)) {
    return(text)
  }
  res
}

# Recover a handler's file-type token ("csv" / "tsv" / "sas7bdat" / "xpt" /
# "any") from its S7 class. The transport branch must come before the SAS one:
# DTAFileXPT extends DTAFileSAS7BDAT, so testing the parent first would save
# every `type: xpt` entry as `sas7bdat`.
#
# Any other class is refused: a token is what gets saved, and no document can
# say "delimited by this separator" (DTAFileFactory() builds no DTAFileDelim),
# so calling one "csv" would save it without its separator.
dta_handler_type <- function(h) {
  if (inherits(h, "DTAtools::DTAFileAny")) {
    return("any")
  }
  if (inherits(h, "DTAtools::DTAFileXPT")) {
    return("xpt")
  }
  if (inherits(h, "DTAtools::DTAFileSAS7BDAT")) {
    return("sas7bdat")
  }
  if (inherits(h, "DTAtools::DTAFileTSV")) {
    return("tsv")
  }
  if (inherits(h, "DTAtools::DTAFileCSV")) {
    return("csv")
  }
  cli::cli_abort("The app has no file type for a {.cls {class(h)[[1L]]}} handler.")
}

# ---- Reader settings of a tabular handler ---------------------------------
# A DTAFileTabular carries the settings that decide HOW its file is parsed --
# `has_header`, `quote`, `missing_values` and `encoding`. None of them used to
# be serialised, so a handler read from a YAML that set one came back from the
# app with the constructor default and the file was silently read a different
# way.
#
# The set is DERIVED rather than listed here, so a reader option added to
# DTAFileTabular is carried by the next document the app saves without another
# edit to this file. Two filters make that safe.
#
#   * The DTAFile base properties are emitted by dta_handler_to_list() in their
#     own shapes (`number_of_files` collapses a min/max pair; `info` keeps the
#     keys of its entries), so they are excluded here rather than written twice
#     -- a document carrying both `number_of_files` and a min/max pair is one
#     DTAFile's own constructor refuses.
#   * A property the CONSTRUCTOR does not take cannot be read back.
#     DTAFileCSV()/DTAFileTSV() fix `sep` themselves, and
#     DTAFileFactory(type = "csv", sep = ",") aborts with "unused argument", so
#     emitting `sep` would turn a document containing one into a document the
#     app rejects -- the same trap dta_handler_type() describes above for a
#     DTAFileDelim.
#
# `any` is deliberately outside all of this: its one extra property,
# `extensions`, is already emitted by name, and a DTAFileAny parses nothing.
# A `sas7bdat` handler has no reader settings either: it is not a
# DTAFileTabular, so .dta_reader_setting_names() returns none for it, and its
# constructor refuses all of them.

# A throwaway handler of `type`, carrying nothing but its constructor's own
# defaults. It answers both questions the filters ask -- which arguments that
# constructor accepts, and what it puts in each property when the document says
# nothing -- from DTAFileFactory() itself, so a type the factory learns to build
# needs no change here.
.dta_handler_probe <- function(type) {
  tryCatch(
    DTAtools::DTAFileFactory(type = as.character(type %||% "")[1], filename = "probe"),
    error = function(e) NULL
  )
}

# The reader-setting property names of `h`, in property order. Empty for a
# handler that is not tabular, or a type nothing can rebuild.
.dta_reader_setting_names <- function(h, probe) {
  if (is.null(probe) || !inherits(h, "DTAtools::DTAFileTabular")) {
    return(character(0))
  }
  props <- tryCatch(S7::prop_names(h), error = function(e) character(0))
  base <- tryCatch(
    names(DTAtools::DTAFile@properties),
    error = function(e) character(0)
  )
  accepted <- tryCatch(
    names(formals(S7::S7_class(probe))),
    error = function(e) character(0)
  )
  intersect(setdiff(props, base), accepted)
}

# Every reader setting `h` carries, as a named list (the editor prefills from
# this, and hands back whatever it did not show a control for).
.dta_handler_reader_settings <- function(h, type = dta_handler_type(h)) {
  probe <- .dta_handler_probe(type)
  nms <- .dta_reader_setting_names(h, probe)
  stats::setNames(
    lapply(nms, function(p) tryCatch(S7::prop(h, p), error = function(e) NULL)),
    nms
  )
}

# The same settings for a DEFAULT handler of that type: what the constructor
# restores for every key the document leaves out.
.dta_handler_reader_defaults <- function(type) {
  probe <- .dta_handler_probe(type)
  if (is.null(probe)) {
    return(list())
  }
  .dta_handler_reader_settings(probe, type)
}

# One file handler -> plain list (mirrors the `files:` block of the examples).
# `container` is the reference written ("" = none); by default the one stored.
dta_handler_to_list <- function(h, container = handler_container(h)) {
  out <- list()
  fn <- tryCatch(h@filename, error = function(e) NULL)
  if (!is.null(fn) && length(fn) > 0) {
    out$filename <- if (length(fn) == 1) fn else as.list(fn)
  }
  out$type <- dta_handler_type(h)
  if (isTRUE(tryCatch(h@pattern, error = function(e) FALSE))) out$pattern <- TRUE
  mn <- handler_min(h)
  mx <- handler_max(h)
  if (!is.na(mn) && !is.na(mx) && mn == mx) {
    out$number_of_files <- as.integer(mn)
  } else {
    if (!is.na(mn)) out$min_number_of_files <- as.integer(mn)
    if (!is.na(mx)) out$max_number_of_files <- as.integer(mx)
  }
  pd <- tryCatch(h@pattern_description, error = function(e) NULL)
  if (!is.null(pd) && length(pd) > 0 && any(nzchar(pd))) out$pattern_description <- pd
  info <- tryCatch(h@info, error = function(e) NULL)
  if (!is.null(info) && length(info) > 0) out$info <- info
  if (nzchar(container)) out$container <- container
  ext <- tryCatch(h@extensions, error = function(e) NULL)
  if (!is.null(ext) && length(ext) > 0) {
    out$extensions <- if (length(ext) == 1) ext else as.list(ext)
  }
  # A setting left at its default is omitted, not written out: the constructor
  # restores it exactly, and spelling them all onto every handler would rewrite
  # every bundled specification to say what it already said.
  settings <- .dta_handler_reader_settings(h, out$type)
  defaults <- .dta_handler_reader_defaults(out$type)
  for (nm in names(settings)) {
    if (!identical(settings[[nm]], defaults[[nm]])) out[[nm]] <- settings[[nm]]
  }
  out
}

# One DTAColumnSpec -> plain list. Built by hand (see note above).
dta_column_to_list <- function(col) {
  g <- function(slot) tryCatch(S7::prop(col, slot), error = function(e) NULL)
  st <- tryCatch(col@structure, error = function(e) NULL)
  out <- list()
  out$id <- g("id")
  # A row label of a matrix: the header line's text above it ("" = an empty
  # field, FALSE = no field), written only when it is not the ID.
  hdr <- tryCatch(dta_row_label_header(col), error = function(e) NULL)
  if (!is.null(hdr)) out$header <- hdr
  lbl <- g("label")
  if (!is.null(lbl) && nzchar(lbl)) out$label <- lbl
  if (!is.null(st)) {
    backend <- tryCatch(st@backend, error = function(e) NULL) %||% "SAS"
    ty <- tryCatch(st@type, error = function(e) NULL)
    fmt <- tryCatch(st@format, error = function(e) NULL)
    len <- tryCatch(st@length, error = function(e) NULL)
    if (!is.null(ty) && length(ty) && nzchar(ty)) out$type <- paste(backend, ty)
    if (!is.null(fmt) && length(fmt) && nzchar(fmt)) out$format <- paste(backend, fmt)
    if (!is.null(len) && length(len) && !is.na(len)) out$length <- as.integer(len)
  }
  nl <- g("nullable")
  if (!is.null(nl) && length(nl) > 0) out$nullable <- isTRUE(nl)
  vals <- g("values")
  if (!is.null(vals) && length(vals) > 0) out$values <- vals
  ex <- g("examples")
  if (!is.null(ex) && length(ex) > 0) out$examples <- ex
  patt <- g("pattern")
  if (!is.null(patt) && length(patt) && nzchar(patt)) out$pattern <- patt
  cc <- g("colclass")
  if (!is.null(cc) && length(cc) > 0) out$colclass <- cc
  desc <- g("description")
  if (!is.null(desc) && length(desc) && nzchar(desc)) out$description <- desc
  out
}

# One DTARule -> plain list, with the SHORT type token and `columns` (plural).
dta_rule_to_list <- function(rule) {
  raw <- tryCatch(as.list(rule), error = function(e) NULL)
  if (is.null(raw)) {
    return(NULL)
  }
  ty <- raw$type %||% ""
  out <- list(id = raw$id, type = ty)
  if (!is.null(raw$description) && length(raw$description) && nzchar(raw$description)) {
    out$description <- raw$description
  }
  if (identical(ty, "col_condition")) {
    out$condition <- raw$condition
    out$then <- raw$then
  } else if (identical(ty, "col_range")) {
    out$columns <- raw$columns
    if (!is.null(raw$min)) out$min <- raw$min
    if (!is.null(raw$max)) out$max <- raw$max
  } else if (identical(ty, "col_unique")) {
    out$columns <- raw$columns
  } else if (identical(ty, "group_condition")) {
    out$group_by <- raw$group_by
    out$conditions <- raw$conditions
    out$constraints <- raw$constraints
  }
  out
}

# Human-friendly label for a short rule-type token (used by the rule editor and
# the inspect popup).
dta_rule_type_label <- function(type) {
  t <- type %||% ""
  switch(t,
    col_condition = "Conditional (IF/THEN)",
    col_range = "Range",
    col_unique = "Unique",
    group_condition = "Grouped condition",
    if (nzchar(t)) t else "\u2014"
  )
}

# The reference an entry is written with when the dataset leaves its document:
# its own container reference with an id replaced by the container's file name
# (`none` stays `none`), else -- `apply_default` -- the default container's file
# name, so the standalone file keeps the requirement. "" = none written.
.dta_handler_ref_outside <- function(h, containers, apply_default = TRUE) {
  own <- handler_container(h)
  if (nzchar(own)) {
    if (identical(own, "none") || grepl(".", own, fixed = TRUE)) {
      return(own)
    }
    hit <- containers[[own]]
    return(if (is.null(hit)) own else hit@filename)
  }
  if (apply_default) {
    for (ct in containers) {
      if (isTRUE(ct@default)) {
        return(ct@filename)
      }
    }
  }
  ""
}

# One DTADataSet -> plain list (standalone-dataset shape). Without `dta` the
# entries keep their references as stored (the shape inside a document); with
# it they are written for use outside it (see .dta_handler_ref_outside()).
dta_dataset_to_list <- function(ds, dta = NULL, apply_default = TRUE) {
  if (is.null(ds)) {
    return(list())
  }
  out <- list()
  out$id <- tryCatch(ds@id, error = function(e) NULL)
  out$type <- tryCatch(ds@type, error = function(e) NULL) %||% "tabular"
  label <- tryCatch(ds@name, error = function(e) NULL)
  if (!is.null(label) && length(label) && nzchar(label)) out$name <- label
  desc <- tryCatch(ds@description, error = function(e) NULL)
  if (!is.null(desc) && length(desc) && nzchar(desc)) out$description <- desc
  ts <- tryCatch(ds@template_source, error = function(e) NULL)
  if (!is.null(ts) && length(ts) && nzchar(ts)) out$template_source <- ts
  tv <- tryCatch(ds@template_version, error = function(e) NULL)
  if (!is.null(tv) && length(tv) && nzchar(tv)) out$template_version <- tv
  td <- tryCatch(ds@template_date, error = function(e) NULL)
  if (!is.null(td) && length(td) > 0) out$template_date <- .dta_stringify_dates(td)
  handlers <- dta_handlers(ds)
  entry <- function(h) {
    if (is.null(dta)) {
      dta_handler_to_list(h)
    } else {
      dta_handler_to_list(h, container = .dta_handler_ref_outside(h, .ctr_list(dta), apply_default))
    }
  }
  if (length(handlers) == 1) {
    out$files <- entry(handlers[[1]])
  } else if (length(handlers) > 1) {
    out$files <- unname(lapply(handlers, entry))
  }
  cols <- tryCatch(ds@specs@columns, error = function(e) NULL)
  if (!is.null(cols) && length(cols) > 0) {
    out[[if (identical(out$type, "matrix")) "row_labels" else "columns"]] <-
      unname(lapply(cols, dta_column_to_list))
  }
  if (identical(out$type, "matrix")) {
    mx <- tryCatch(as.list(ds@matrix), error = function(e) NULL)
    if (!is.null(mx)) out$matrix <- mx
  }
  rules <- tryCatch(ds@specs@rules, error = function(e) NULL)
  if (!is.null(rules) && length(rules) > 0) {
    out$rules <- unname(Filter(Negate(is.null), lapply(rules, dta_rule_to_list)))
  }
  out
}

# The DTAtools release doing the serializing: what `dtatools_version` records.
# The PACKAGE version, not the app bundle's (dta_bundle_version(), app.R): the
# package is what reads the file back, and on a server the two can differ.
# "" when it cannot be determined, so the caller keeps whatever the document
# already carried instead of writing a guess.
dta_tool_version <- function() {
  tryCatch(as.character(utils::packageVersion("DTAtools")), error = function(e) "")
}

# Whole DTA -> plain list (metadata, containers, datasets array).
#
# Every serialization records the release that wrote it in
# `metadata.dtatools_version`, replacing whatever the loaded file carried: the
# field names the LAST writer, and an unsaved file keeps what it had. It is set
# on the object, before as.list(), so the class validator vets the value and
# the key lands where as.list() puts it rather than at the end.
#
# A document with no metadata of its own is NOT stamped. A `metadata:` block
# holding only this key would not load again -- title and version are
# required -- so the stamp appears together with the first real metadata field.
dta_to_list <- function(dta) {
  out <- list()
  md <- tryCatch(DTAtools::metadata(dta), error = function(e) NULL)
  if (!is.null(md)) {
    ver <- dta_tool_version()
    if (nzchar(ver)) {
      md <- tryCatch(
        {
          S7::prop(md, "dtatools_version") <- ver
          md
        },
        error = function(e) md
      )
    }
    ml <- tryCatch(as.list(md), error = function(e) NULL)
    ml <- .dta_compact(.dta_stringify_dates(ml))
    if (length(setdiff(names(ml), "dtatools_version")) > 0) out$metadata <- ml
  }
  # Explicit containers only (an implied one is just a file name in an entry).
  cs <- .ctr_list(dta)
  if (length(cs) > 0) {
    out$containers <- unname(lapply(cs, function(ct) {
      el <- list(id = ct@id, filename = ct@filename)
      if (!is.null(ct@description)) el$description <- ct@description
      if (isTRUE(ct@default)) el$default <- TRUE
      el
    }))
  }
  names_ds <- dta_dataset_names(dta)
  if (length(names_ds) > 0) {
    out$datasets <- unname(lapply(names_ds, function(nm) {
      .dta_compact(dta_dataset_to_list(dta_get_dataset(dta, nm)))
    }))
  }
  out
}

# File name of the "Export DTA YAML" download: <title>_v<version>_<date>.yaml.
# Dots in the version are kept ("1.2.0" -> "v1.2.0", so "1.0" and "10" stay
# distinct); other separators fold to "_" and the segment is left out when
# there is no version.
dta_yaml_export_filename <- function(dta, date = Sys.Date()) {
  md <- tryCatch(DTAtools::metadata(dta), error = function(e) NULL)
  field <- function(name) {
    x <- tryCatch(as.character(S7::prop(md, name))[1], error = function(e) NULL)
    if (is.null(x) || is.na(x)) "" else x
  }
  ttl <- field("title")
  base <- if (nzchar(ttl)) gsub("[^A-Za-z0-9]+", "_", ttl) else "DTA"
  ver <- gsub("^[_.]+|[_.]+$", "", gsub("[^A-Za-z0-9.]+", "_", field("version")))
  paste0(base, if (nzchar(ver)) paste0("_v", ver), "_", date, ".yaml")
}

# Serialize a whole DTA to a YAML string. Returns dta_try() (value = character).
dta_to_yaml_text <- function(dta) {
  dta_try({
    lst <- .dta_compact(dta_to_list(dta))
    dta_yaml_blank_lines(
      dta_as_yaml(lst %||% list()),
      max_depth = 3L
    )
  })
}

# Serialize ONE dataset to a YAML string (standalone-dataset shape).
dta_dataset_to_yaml_text <- function(dta, dataset) {
  dta_try({
    ds <- dta_get_dataset(dta, dataset)
    if (is.null(ds)) stop(sprintf("Dataset '%s' not found.", dataset))
    lst <- .dta_compact(dta_dataset_to_list(ds, dta))
    # max_depth 1, not 3: this document is a `datasets:` entry hoisted to the
    # root, so the same keys sit two levels shallower than in the full document.
    dta_yaml_blank_lines(
      dta_as_yaml(lst %||% list()),
      max_depth = 1L
    )
  })
}

# ---- Dataset metadata editing --------------------------------------------
# The DTADataSet-level properties -- id, name, description and the three
# template_* fields -- as opposed to the DOCUMENT-level DTAMetaData handled by
# dta_set_metadata_field() above. Both are called "metadata"; they are different
# objects, and only these belong to a single dataset.
#
# `type` is deliberately absent from both helpers. It is fixed by the concrete
# class (DTADataSetTabular's constructor hardcodes "tabular",
# DTADataSetFile's "file"), but the property itself is a plain character whose
# validator only checks set membership -- so `ds@type <- "file"` on a tabular
# dataset SUCCEEDS and yields an object that claims to be file-backed while
# still carrying @specs, @tables and @import_issues. Everything downstream
# dispatches on the S7 class, so such an object behaves as tabular while every
# document it generates says otherwise. Changing a type means rebuilding the
# dataset in the other class, not assigning a field, so no helper here offers
# it and the editor shows no control for it.

# The editable fields of one dataset, as a plain list the editor form pre-fills
# from. NULL when the dataset does not exist. Every element is a length-1
# character, "" when the property is unset -- so the form never has to reason
# about NULL.
dta_dataset_meta_fields <- function(dta, dataset) {
  ds <- dta_get_dataset(dta, dataset)
  if (is.null(ds)) {
    return(NULL)
  }
  g <- function(prop) {
    v <- tryCatch(S7::prop(ds, prop), error = function(e) NULL)
    if (is.null(v) || length(v) == 0) {
      return("")
    }
    as.character(v)[1]
  }
  list(
    id = g("id"),
    name = g("name"),
    type = g("type"),
    description = g("description"),
    template_source = g("template_source"),
    template_version = g("template_version"),
    template_date = g("template_date")
  )
}

# Update one dataset's metadata, returning dta_try() whose value is the updated
# DTA.
#
# A blank optional field UNSETS the property (NULL) rather than storing "",
# matching dta_set_metadata_field()'s rule for the document-level fields: an
# empty field means "not set at all", and .dta_compact() then omits it from the
# serialized YAML entirely. `id` is not optional -- the DTADataSet validator
# rejects an empty one -- so it is required here.
#
# CHANGING THE ID RE-KEYS THE DATASET LIST IN PLACE. `dta@datasets` is keyed by
# id and datasets(dta, id) looks up by it, so the entry has to move; but every
# upload slot, example picker and nav button in the app is keyed by the
# dataset's POSITION and resolves its id only at click time. The obvious
# `datasets[[old]] <- NULL; datasets[[new]] <- ds` moves the dataset to the end
# of the list, after which those controls silently address the wrong dataset.
# The replace-in-place below is what keeps them correct.
dta_set_dataset_meta <- function(dta, dataset, id, name = NULL, description = NULL,
                                 template_source = NULL, template_version = NULL,
                                 template_date = NULL) {
  dta_try({
    nm <- trimws(as.character(id %||% "")[1])
    if (is.na(nm) || !nzchar(nm)) stop("A dataset ID is required.")

    # Resolved by position rather than through datasets(dta, dataset): the
    # position is needed anyway for the in-place replacement below, and this
    # reports a missing dataset as one plain sentence instead of surfacing the
    # generic's own abort.
    all_names <- names(dta@datasets) %||% character(0)
    pos <- match(dataset, all_names)
    if (is.na(pos)) stop(sprintf("Dataset '%s' not found.", dataset))
    ds <- dta@datasets[[pos]]

    # Without this the named-list assignment below would overwrite the other
    # dataset outright, destroying it with no error and no warning.
    if (nm %in% all_names[-pos]) {
      stop(sprintf("A dataset with ID '%s' already exists.", nm))
    }

    ds@id <- nm
    ds@name <- dta_blank_to_null(name)
    ds@description <- dta_blank_to_null(description)
    ds@template_source <- dta_blank_to_null(template_source)
    ds@template_version <- dta_blank_to_null(template_version)
    ds@template_date <- dta_blank_to_null(template_date)

    dsets <- dta@datasets
    dsets[[pos]] <- ds
    names(dsets)[pos] <- nm
    dta@datasets <- dsets
    dta
  })
}

# ---- Dataset add/remove ---------------------------------------------------
# Whole-dataset lifecycle: creating a new, empty dataset and deleting an
# existing one. Both return dta_try() whose value is the updated DTA, and both
# mutate `dta@datasets` -- the same named list dta_set_dataset_meta() above
# re-keys in place for a rename.

# Create a new, empty dataset of the given `type` and append it to `dta`.
#
# `type` is a CREATION-TIME choice only, never revisited afterwards -- see the
# comment above dta_set_dataset_meta() for why the property
# itself cannot be trusted once a dataset exists: assigning `ds@type` passes
# its validator without changing the S7 class, so nothing downstream would
# dispatch correctly on the new value. That is exactly why no helper in this
# file offers a way to change an existing dataset's type -- the only route to
# a different type is to add a new dataset and remove the old one.
#
# APPENDED AT THE END, never inserted anywhere else. Every nav button, upload
# slot and example picker in the app (see the dataset nav and upload observers
# in app.R) is keyed by
# the dataset's POSITION in `dta@datasets`, resolving the name only at click
# time -- so inserting ahead of an existing entry would silently repoint those
# controls at the wrong dataset. Appending is the one mutation that cannot do
# that: every existing index keeps meaning exactly what it meant before. Same
# reasoning as the in-place re-key in dta_set_dataset_meta() above; there it
# holds ONE index steady across a rename, here it holds every OTHER index
# steady across the list's growth.
#
# The matrix arguments (`row_label`, `header_mode`, `header_text`, `cell_type`) are
# used for type "matrix" only and ignored otherwise: a hidden conditional input
# still reports its value, so a user who switched back to Tabular must not
# get them.
dta_add_dataset <- function(dta, id, type = "tabular", name = NULL, description = NULL,
                            row_label = NULL, header_mode = NULL, header_text = NULL,
                            cell_type = NULL) {
  dta_try({
    nm <- trimws(as.character(id %||% "")[1])
    if (is.na(nm) || !nzchar(nm)) stop("A dataset ID is required.")

    all_names <- names(dta@datasets) %||% character(0)
    if (nm %in% all_names) {
      stop(sprintf("A dataset with ID '%s' already exists.", nm))
    }

    type <- tolower(trimws(as.character(type %||% "")[1]))
    if (!type %in% dta_supported_types()) {
      stop(sprintf(
        "Dataset type must be one of: %s.",
        paste(dta_supported_types(), collapse = ", ")
      ))
    }

    label <- dta_blank_to_null(name)
    desc <- dta_blank_to_null(description)

    ds <- if (identical(type, "matrix")) {
      lbl <- trimws(as.character(row_label %||% "")[1])
      if (is.na(lbl) || !nzchar(lbl)) stop("A row-label column ID is required.")
      if (grepl("\\s", lbl)) stop("Row-label column ID cannot contain whitespace.")
      hdr <- dta_row_label_header_value(header_mode, header_text)
      # A cell holds a number, a whole number or text, in either backend. The
      # row label is a text column of the SAME backend as the cells.
      ct <- as.character(cell_type %||% "")[1]
      sp <- dta_split_type(ct)
      if (!isTRUE(sp$family %in% c("number", "integer", "text"))) {
        stop("Choose the cell type.")
      }
      ct <- paste(sp$backend, sp$type)
      DTAtools::DTADataSetMatrix(
        id = nm,
        specs = DTAtools::DTAColumnSpecCollection(columns = stats::setNames(
          list(dta_pkg_row_label(
            DTAtools::DTAColumnSpec(
              id = lbl, type = paste(sp$backend, dta_text_type(sp$backend)), nullable = FALSE
            ), hdr
          )), lbl
        )),
        matrix = list(cells = list(type = ct, nullable = FALSE)),
        name = label, description = desc
      )
    } else if (identical(type, "tabular")) {
      DTAtools::DTADataSetTabular(
        id = nm,
        specs = DTAtools::DTAColumnSpecCollection(columns = list()),
        name = label,
        description = desc
      )
    } else {
      DTAtools::DTADataSetFile(id = nm, name = label, description = desc)
    }

    dsets <- dta@datasets
    dsets[[nm]] <- ds
    dta@datasets <- dsets
    dta
  })
}

# Remove one dataset from `dta`, resolved by position exactly like
# dta_set_dataset_meta() resolves its `dataset` argument.
#
# Removing the LAST remaining dataset is ALLOWED, not refused: the app's
# output$main renders the workspace whenever rv$structure is non-NULL, and
# build_structure() returns list() -- not NULL -- once there are zero
# datasets, so the workspace UI survives an empty DTA rather than falling back
# to the landing page.
dta_remove_dataset <- function(dta, dataset) {
  dta_try({
    all_names <- names(dta@datasets) %||% character(0)
    pos <- match(dataset, all_names)
    if (is.na(pos)) stop(sprintf("Dataset '%s' not found.", dataset))

    dsets <- dta@datasets
    dsets[[pos]] <- NULL
    dta@datasets <- dsets
    dta
  })
}

# ---- Column editing ------------------------------------------------------

dta_column_ids <- function(dta, dataset) {
  ds <- dta_get_dataset(dta, dataset)
  cols <- tryCatch(ds@specs@columns, error = function(e) NULL) %||% list()
  names(cols) %||% vapply(cols, function(c) tryCatch(c@id, error = function(e) ""), character(1))
}

# A compact data.frame overview of a dataset's columns (for the editor table).
dta_columns_overview <- function(dta, dataset) {
  ds <- dta_get_dataset(dta, dataset)
  cols <- tryCatch(ds@specs@columns, error = function(e) NULL) %||% list()
  if (length(cols) == 0) {
    return(data.frame())
  }
  ov <- dta_columns_overview_rows(cols)
  if (dta_is_matrix_ds(ds)) {
    # A row label also shows what the header line must hold above it.
    header <- vapply(cols, function(c) {
      h <- dta_row_label_header(c)
      if (identical(h, FALSE)) "(no field)" else if (is.null(h)) c@id else if (nzchar(trimws(h))) h else "(empty)"
    }, character(1))
    ov <- cbind(ov["id"], header = unname(header), ov[setdiff(names(ov), "id")], stringsAsFactors = FALSE)
  }
  ov
}

dta_columns_overview_rows <- function(cols) {
  do.call(rbind, lapply(cols, function(c) {
    l <- dta_column_to_list(c)
    constraint <- if (!is.null(l$values)) {
      paste(unlist(l$values), collapse = ", ")
    } else if (!is.null(l$pattern)) {
      paste0("/", l$pattern, "/")
    } else {
      ""
    }
    data.frame(
      id = l$id %||% "",
      label = l$label %||% "",
      type = l$type %||% "",
      length = if (is.null(l$length)) "" else as.character(l$length),
      nullable = if (is.null(l$nullable)) "" else as.character(isTRUE(l$nullable)),
      constraint = constraint,
      description = l$description %||% "",
      stringsAsFactors = FALSE
    )
  }))
}

# Editable fields of a single column (backend/type/format split out).
#
# `default_backend` is the backend of a column that declares NO type, so the
# editor offers it the types of the type system the library prefers; the form
# shows "no type" until one is chosen, and saves none until then. A type
# written without a backend ("Char") is a legacy SAS one and stays SAS.
dta_column_fields <- function(dta, dataset, id, default_backend = "SAS") {
  ds <- dta_get_dataset(dta, dataset)
  cols <- tryCatch(ds@specs@columns, error = function(e) NULL) %||% list()
  col <- cols[[id]]
  if (is.null(col)) {
    return(NULL)
  }
  l <- dta_column_to_list(col)
  bt <- l$type %||% ""
  backend <- if (nzchar(bt)) "SAS" else default_backend
  bare <- bt
  if (nzchar(bt) && grepl(" ", bt)) {
    sp <- strsplit(bt, " ", fixed = TRUE)[[1]]
    backend <- sp[1]
    bare <- paste(sp[-1], collapse = " ")
  }
  fmt <- l$format %||% ""
  if (nzchar(fmt) && grepl(" ", fmt)) fmt <- sub("^\\S+\\s+", "", fmt)
  list(
    id = l$id %||% "",
    label = l$label %||% "",
    backend = backend,
    type = bare,
    format = fmt,
    length = if (is.null(l$length)) "" else as.character(l$length),
    nullable = isTRUE(l$nullable),
    values = paste(dta_values_as_text(l$values), collapse = "\n"),
    pattern = l$pattern %||% "",
    examples = paste(dta_values_as_text(l$examples), collapse = "\n"),
    description = l$description %||% "",
    header_mode = dta_row_label_header_mode(col),
    header_text = {
      h <- dta_row_label_header(col)
      if (is.character(h)) h else ""
    }
  )
}

# ---- Header text of a row label (matrix datasets) -------------------------
# What the header line holds above a row-label column, as the form's two
# fields: a mode ("id": the row label's ID; "empty": an empty field; "text":
# `header_text`; "none": no field at all, first row label only) and the text.

dta_row_label_header_modes <- function() c("id", "empty", "text", "none")

dta_row_label_header_mode <- function(col) {
  h <- dta_row_label_header(col)
  if (is.null(h)) {
    "id"
  } else if (identical(h, FALSE)) {
    "none"
  } else if (nzchar(trimws(h))) {
    "text"
  } else {
    "empty"
  }
}

# The `header` value of a row label for a mode and text: NULL, "", a text or
# FALSE. Stops with a plain sentence on a missing choice or an empty text.
dta_row_label_header_value <- function(mode, text = NULL) {
  mode <- as.character(mode %||% "")[1]
  if (is.na(mode) || !mode %in% dta_row_label_header_modes()) {
    stop("Choose the header text above the row label.")
  }
  switch(mode,
    id = NULL,
    empty = "",
    none = FALSE,
    text = {
      # Kept as typed; the comparison with the file ignores surrounding spaces.
      txt <- as.character(text %||% "")[1]
      if (is.na(txt) || !nzchar(trimws(txt))) stop("Enter the header text, or choose Empty.")
      txt
    }
  )
}

# A column's permitted values as the lines of the form's box. A number is written
# so that it reads back as itself (100000, not 1e+05; 0.30000000000000004, not
# 0.3).
dta_values_as_text <- function(values) {
  values <- unlist(values)
  if (is.numeric(values)) {
    get("dta_display_number", envir = asNamespace("DTAtools"))(values)
  } else {
    as.character(values)
  }
}

# Whether a text box still holds the text it was given. A browser hands a box back
# with every line break as "\n", and drops one that directly follows <textarea>.
# The whole text is compared: "b" and "b\n" are the same lines, not the same box.
dta_box_unchanged <- function(text, shown) {
  lines <- function(x) gsub("\r\n?", "\n", paste(x, collapse = "\n"))
  lines(text) %in% c(lines(shown), sub("^\n", "", lines(shown)))
}

# The permitted values the text of the box stands for (one string, or its lines);
# `existing` are those the column has. A box nobody changed holds those very
# values, and a line that still shows one of them is that value, spaces at its
# ends and all digits included; any other line is trimmed text, and a blank one is
# none. `same_type` FALSE (the column got another type) keeps the text of a value
# only.
#
# A value with a line break, and an empty one, are not one line each: a changed
# list could not say what became of them, so it is refused.
dta_values_from_lines <- function(text, existing = NULL, same_type = TRUE) {
  existing <- unlist(existing)
  shown <- dta_values_as_text(existing)
  if (length(existing) > 0 && same_type && dta_box_unchanged(text, shown)) {
    return(existing)
  }
  lines <- strsplit(paste(text, collapse = "\n"), "\n", fixed = TRUE)[[1]]
  hit <- match(lines, shown)
  text <- ifelse(is.na(hit), trimws(lines), lines)
  keep <- nzchar(trimws(text)) | (!is.na(hit) & nzchar(text))
  text <- text[keep]
  hit <- hit[keep]
  if (length(text) == 0) {
    return(NULL)
  }
  if (any(is.na(shown) | !nzchar(shown) | grepl("[\r\n]", shown))) {
    stop(
      "This column has a permitted value that is empty or holds a line break, which one line per value cannot show. ",
      "Change its values in the Raw YAML, or clear them here first."
    )
  }
  if (same_type && !anyNA(hit)) {
    return(existing[hit])
  }
  if (same_type && is.numeric(existing)) {
    number <- suppressWarnings(as.numeric(text))
    number[!is.na(hit)] <- existing[hit[!is.na(hit)]]
    if (!anyNA(number)) {
      return(number)
    }
  }
  text
}

# Add or update a column (rename when old_id differs). Returns dta_try().
#
# RENAME GUARD mirrors dta_set_dataset_meta()'s rename guard: renaming onto an
# id another column already holds would otherwise fall straight through to
# `cols[[id]] <- spec` and silently destroy that column. Adding a column
# under an already-existing id with old_id = NULL is a different, intended
# operation -- an in-place update of that column -- and is left alone.
#
# CARRYOVER: the editor form exposes only a subset of DTAColumnSpec's
# properties. `colclass` has no field in the UI, so rebuilding the spec from
# form values alone would silently drop it on every save: it is looked up on
# the column being edited (by old_id when renaming, else by id) and passed
# through unchanged. `examples` has a field; a caller that passes NULL keeps
# the column's own.
dta_set_column <- function(dta, dataset, id, label = NULL, backend = "SAS",
                           type = NULL, format = NULL, length = NULL,
                           nullable = NULL, values = NULL, pattern = NULL,
                           description = NULL, old_id = NULL, examples = NULL,
                           header_mode = NULL, header_text = NULL) {
  dta_try({
    id <- trimws(as.character(id)[1] %||% "")
    if (!nzchar(id)) stop("A column id is required.")
    ds <- DTAtools::datasets(dta, dataset)
    # A column id is the exact header text and may hold spaces ("Subject ID"); the
    # constructor below judges it. A matrix row-label id may not (its header text
    # has its own field), so that one is refused here, as it always was.
    if (dta_is_matrix_ds(ds) && grepl("\\s", id)) {
      stop("Row-label column ID cannot contain whitespace.")
    }
    specs <- ds@specs
    cols <- specs@columns %||% list()

    renaming <- !is.null(old_id) && nzchar(old_id) && !identical(old_id, id)
    if (renaming && id %in% names(cols)) {
      stop(sprintf("A %s named '%s' already exists.", if (dta_is_matrix_ds(ds)) "row label" else "column", id))
    }
    existing <- cols[[if (renaming) old_id else id]]

    bk <- backend %||% "SAS"
    # A backend typed in front of the format ("R %Y-%m-%d") is removed before
    # the chosen one is pasted on. One that is not the chosen backend is
    # refused: pasting either would give a format of the wrong backend.
    typed <- dta_split_format(format)
    if (!is.na(typed$backend)) {
      if (!identical(typed$backend, bk)) {
        stop(sprintf(
          "The format starts with %s but the backend is %s: remove the prefix or change the backend.",
          typed$backend, bk
        ))
      }
      format <- typed$rest
    }
    type_arg <- if (!is.null(type) && nzchar(type)) paste(bk, type) else NULL
    format_arg <- if (!is.null(format) && nzchar(format)) paste(bk, format) else NULL
    len_arg <- NULL
    len_txt <- trimws(as.character(length)[1])
    if (!is.null(length) && length(length) && !is.na(len_txt) && nzchar(len_txt)) {
      # A length that is not a whole number is refused, never silently dropped:
      # the column would save without the width the author asked for.
      len_arg <- if (grepl("^[0-9]+$", len_txt)) suppressWarnings(as.integer(len_txt)) else NA_integer_
      if (is.na(len_arg)) stop("Length must be a whole number.")
      if (len_arg < 1L) stop("Length must be a whole number of at least 1.")
    }
    same_type <- !is.null(existing) &&
      identical(dta_column_to_list(existing)$type, type_arg)
    vals <- dta_values_from_lines(values, if (!is.null(existing)) existing@values, same_type)
    patt <- if (!is.null(pattern) && nzchar(pattern)) pattern else NULL
    # A one-line box drops the line breaks of a pattern; handed back otherwise
    # as it was shown, it is the pattern the column has.
    if (!is.null(existing) && identical(patt, gsub("[\r\n]", "", existing@pattern))) {
      patt <- existing@pattern
    }
    lbl <- if (!is.null(label) && nzchar(label)) label else NULL
    desc <- if (!is.null(description) && nzchar(description)) description else NULL
    if (!is.null(existing) && dta_box_unchanged(desc, existing@description)) {
      desc <- existing@description
    }
    # `examples`: NULL keeps the column's own (callers without the field), and so
    # does an unchanged box; other text replaces them, and an empty one clears them.
    ex <- if (is.null(examples) ||
      (!is.null(existing) && dta_box_unchanged(examples, dta_values_as_text(existing@examples)))) {
      if (!is.null(existing)) existing@examples else NULL
    } else {
      e <- trimws(strsplit(paste(examples, collapse = "\n"), "\n", fixed = TRUE)[[1]])
      if (any(nzchar(e))) e[nzchar(e)] else NULL
    }
    # An unticked box is also what a column that does not say it shows.
    if (!is.null(existing) && is.null(existing@nullable) && isFALSE(nullable)) nullable <- NULL
    spec <- DTAtools::DTAColumnSpec(
      id = id, label = lbl, type = type_arg, format = format_arg,
      length = len_arg, nullable = nullable, pattern = patt, values = vals,
      description = desc,
      examples = ex,
      colclass = if (!is.null(existing)) existing@colclass else NULL
    )
    if (dta_is_matrix_ds(ds)) {
      # A row label also says what the header line holds above it. `header_mode`
      # NULL (a caller without the field) keeps what the label had.
      hdr <- if (is.null(header_mode)) {
        if (!is.null(existing)) dta_row_label_header(existing) else NULL
      } else {
        dta_row_label_header_value(header_mode, header_text)
      }
      if (identical(hdr, FALSE)) {
        at <- if (!is.null(existing)) match(if (renaming) old_id else id, names(cols)) else length(cols) + 1L
        if (at != 1L) {
          stop("Only the first row label can have no field above it in the header line; choose Empty for an empty field.")
        }
      }
      spec <- dta_pkg_row_label(spec, hdr)
    }
    # An empty label or pattern text reads like none in the form, and neither is
    # written out. A column that is written as before was not edited and is kept.
    if (!is.null(existing) && identical(dta_column_to_list(spec), dta_column_to_list(existing))) {
      spec <- existing
    }
    if (renaming) {
      # A rename carries the column's name into the dataset's rules in the same
      # save. The new column is added next to the old one first, so every
      # intermediate object still satisfies the rules-vs-columns invariant:
      # old+new columns with the old rules, then old+new with the renamed
      # rules, then the old column removed.
      rl <- specs@rules %||% list()
      new_rules <- lapply(rl, function(r) {
        l <- dta_rule_to_list(r)
        if (is.null(l) || !(old_id %in% dta_rule_list_columns(l))) {
          return(r)
        }
        do.call(dta_build_rule, dta_rule_list_rename(l, old_id, id))
      })
      pos <- match(old_id, names(cols))
      both <- c(cols, stats::setNames(list(spec), id))
      specs@columns <- both
      if (length(new_rules) > 0) specs@rules <- new_rules
      final <- both[names(both) != old_id]
      if (!is.na(pos)) {
        ord <- append(setdiff(names(final), id), id, after = pos - 1L)
        final <- final[ord]
      }
      specs@columns <- final
    } else {
      cols[[id]] <- spec
      specs@columns <- cols
    }
    if (dta_is_matrix_ds(ds)) {
      # Row-label invariant: the row key follows a renamed label.
      m <- ds@matrix
      if (renaming && old_id %in% m@row_key) {
        m@row_key[m@row_key == old_id] <- id
      }
      if (id %in% m@row_key && isTRUE(nullable)) {
        stop(sprintf("Row key column '%s' cannot be nullable: a row needs an identity.", id))
      }
      ds <- S7::set_props(ds, specs = specs, matrix = m)
    } else {
      ds@specs <- specs
    }
    dta@datasets[[dataset]] <- ds
    dta
  })
}

dta_remove_column <- function(dta, dataset, id) {
  dta_try({
    # A column a rule still uses stays: removing it would leave the rule
    # pointing at nothing, which the spec invariant rejects anyway.
    used <- dta_rules_using_column(dta, dataset, id)
    if (length(used) > 0) {
      stop(sprintf(
        "Column %s is used by rule(s) %s -- remove or edit them first",
        id, paste(used, collapse = ", ")
      ))
    }
    ds <- DTAtools::datasets(dta, dataset)
    specs <- ds@specs
    cols <- specs@columns %||% list()
    if (dta_is_matrix_ds(ds)) {
      if (id %in% ds@matrix@row_key) {
        stop(sprintf("'%s' is the row key; choose another key under Matrix layout first.", id))
      }
      if (length(cols) == 1L) stop("A matrix dataset needs at least one row label.")
    }
    cols[[id]] <- NULL
    specs@columns <- cols
    ds@specs <- specs
    dta@datasets[[dataset]] <- ds
    dta
  })
}

# Move a column one position up or down in the spec order. A move past either
# end is a no-op (the object is returned unchanged). Returns dta_try().
dta_move_column <- function(dta, dataset, id, direction) {
  dta_try({
    ds <- DTAtools::datasets(dta, dataset)
    specs <- ds@specs
    cols <- specs@columns %||% list()
    ids <- names(cols)
    pos <- match(id, ids)
    if (is.na(pos)) stop("Column not found.")
    n <- length(cols)
    target <- if (identical(direction, "up")) pos - 1L else pos + 1L
    if (target >= 1L && target <= n) {
      ord <- seq_len(n)
      ord[c(pos, target)] <- ord[c(target, pos)]
      specs@columns <- cols[ord]
      if (dta_is_matrix_ds(ds) && identical(dta_row_label_header(cols[[1L]]), FALSE) && 1L %in% c(pos, target)) {
        stop(paste(
          "The first row label has no field above it in the header line, so it must stay first.",
          "Change its header text first."
        ))
      }
      ds@specs <- specs
      dta@datasets[[dataset]] <- ds
    }
    dta
  })
}

# TRUE when an edit of the row labels makes the loaded tables of a matrix
# dataset stale: a table is read under the row-label IDs, in order, and the
# header line's layout (whether it has a field above the first row label), so a
# rename, an added, removed or moved row label, or "No field" switched on or
# off asks for the file to be loaded again. FALSE with no table loaded.
dta_matrix_needs_reload <- function(before, after, dataset) {
  ds <- dta_get_dataset(after, dataset)
  if (!dta_is_matrix_ds(ds) || length(ds@tables) == 0L) {
    return(FALSE)
  }
  !identical(dta_matrix_layout(dta_get_dataset(before, dataset)), dta_matrix_layout(ds))
}

# What of a matrix dataset's specification decides how a file's header line is
# split: the row-label IDs in order, and whether the first has no header field.
# NULL for any other dataset.
dta_matrix_layout <- function(ds) {
  if (!dta_is_matrix_ds(ds)) {
    return(NULL)
  }
  cols <- ds@specs@columns
  list(names(cols), length(cols) > 0L && identical(dta_row_label_header(cols[[1L]]), FALSE))
}

# ---- Matrix layout form --------------------------------------------------

# A two-line sketch of the file a matrix dataset describes -- its header line
# and one data row, the row-label columns first -- as fixed-width text. Each
# header text stands above its column: an empty field is drawn as "", and a
# field the header line does not have (`header: No`) is left blank and named
# in the note, because drawing anything there would show a field.
# character(0) for any other dataset.
dta_matrix_sketch <- function(dta, dataset) {
  ds <- dta_get_dataset(dta, dataset)
  if (!dta_is_matrix_ds(ds)) {
    return(character(0))
  }
  cols <- ds@specs@columns
  ids <- names(cols)
  none <- vapply(cols, function(c) identical(dta_row_label_header(c), FALSE), logical(1))
  head <- vapply(cols, function(c) {
    h <- dta_row_label_header(c)
    if (identical(h, FALSE)) "" else if (is.null(h)) c@id else if (nzchar(trimws(h))) h else "\"\""
  }, character(1))
  w <- pmax(nchar(ids), nchar(head))
  pad <- function(x, width) paste0(x, strrep(" ", width - nchar(x)))
  note <- if (any(none)) sprintf("header line (no field above %s)", ids[none][[1L]]) else "header line"
  c(
    paste(c(pad(head, w), "label  ", "label  ", "\u2026", paste("  \u2190", note)), collapse = "  "),
    paste(c(pad(ids, w), "cell   ", "cell   ", "\u2026", "  \u2190 one line per row"), collapse = "  ")
  )
}

# The Matrix layout form's values for one matrix dataset (NULL for any other
# type). The names are the form's input names: the editor reads and writes
# exactly these.
dta_matrix_fields <- function(dta, dataset) {
  ds <- dta_get_dataset(dta, dataset)
  if (!dta_is_matrix_ds(ds)) {
    return(NULL)
  }
  m <- ds@matrix
  l <- as.list(m)
  ids <- names(ds@specs@columns) %||% character(0)
  hd <- l[["columns"]] %||% list()
  rw <- l[["rows"]] %||% list()
  cl <- l[["cells"]] %||% list()
  txt <- function(x) {
    x <- as.character(x %||% "")[1]
    if (is.na(x)) "" else x
  }
  num <- function(x) if (is.null(x) || length(x) == 0L) NA_real_ else as.numeric(x)[1]
  max_or_na <- function(v) if (is.infinite(v)) NA_real_ else as.numeric(v)
  # The cell type keeps the backend it is written with; only a bare type (no
  # backend in front) is a SAS one.
  ctype <- txt(cl[["type"]])
  sp <- dta_split_type(ctype)
  ctype <- if (is.na(sp$backend)) paste("SAS", ctype) else paste(sp$backend, sp$type)
  cfmt <- txt(cl[["format"]])
  list(
    row_labels = ids,
    columns_label = txt(hd[["label"]]),
    columns_description = txt(hd[["description"]]),
    columns_pattern = txt(hd[["pattern"]]),
    columns_values = paste(unlist(hd[["values"]]), collapse = "\n"),
    columns_length = txt(hd[["length"]]),
    n_columns_min = as.numeric(m@n_columns[[1L]]),
    n_columns_max = max_or_na(m@n_columns[[2L]]),
    row_key = as.character(m@row_key %||% ids[1L]),
    n_rows_min = as.numeric(m@n_rows[[1L]]),
    n_rows_max = max_or_na(m@n_rows[[2L]]),
    cell_type = ctype,
    cell_nullable = isTRUE(cl[["nullable"]]),
    range_min = num(cl[["range"]][["min"]]),
    range_max = num(cl[["range"]][["max"]]),
    infinite = isTRUE(cl[["infinite"]]),
    cell_values = paste(unlist(cl[["values"]]), collapse = "\n"),
    cell_pattern = txt(cl[["pattern"]]),
    cell_length = txt(cl[["length"]]),
    cell_format = if (nzchar(cfmt) && grepl(" ", cfmt)) sub("^\\S+\\s+", "", cfmt) else cfmt,
    cell_label = txt(cl[["label"]]),
    cell_description = txt(cl[["description"]])
  )
}

# Apply the Matrix layout form to a matrix dataset. Returns
# list(ok, value = <dta>, error, dropped): `dropped` names the settings the new
# cell type cannot carry ("Inf allowed", "range"), which were removed.
#
# The ORIGINAL settings are patched, field by field, for the fields the form
# changed only: rebuilding the settings from the form would rewrite every
# value the form cannot show faithfully (a scalar count, a number that
# was written as text).
dta_set_matrix <- function(dta, dataset, form) {
  op <- options(cli.width = Inf)
  on.exit(options(op), add = TRUE)
  dropped <- character(0)
  r <- dta_try({
    ds <- DTAtools::datasets(dta, dataset)
    if (!dta_is_matrix_ds(ds)) stop("This dataset is not a matrix dataset.")
    orig <- as.list(ds@matrix)
    pf <- dta_matrix_fields(dta, dataset)

    fm <- function(n) if (is.null(form[[n]])) pf[[n]] else form[[n]]
    txt <- function(x) {
      x <- as.character(x %||% "")[1]
      if (is.na(x)) "" else trimws(x)
    }
    lines_of <- function(x) {
      x <- as.character(x %||% "")[1]
      if (is.na(x)) {
        return(character(0))
      }
      v <- trimws(strsplit(x, "\n", fixed = TRUE)[[1L]])
      v[nzchar(v)]
    }
    nnum <- function(x) if (is.null(x) || length(x) == 0L) NA_real_ else suppressWarnings(as.numeric(x)[1])
    same_num <- function(a, b) {
      a <- nnum(a)
      b <- nnum(b)
      # numericInput hands back 15 significant digits, so compare at that precision.
      (is.na(a) && is.na(b)) || (!is.na(a) && !is.na(b) && signif(a, 15) == signif(b, 15))
    }
    # A count (data columns / rows) must be whole numbers, the maximum not below the minimum.
    check_count <- function(lo, hi, floor, who) {
      lo <- nnum(lo)
      hi <- nnum(hi)
      whole <- function(v) is.finite(v) && v == trunc(v)
      if (!is.na(lo) && !(whole(lo) && lo >= floor)) {
        stop(sprintf("%s: the minimum must be a whole number of at least %d.", who, floor))
      }
      if (!is.na(hi) && !(whole(hi) && hi >= (if (is.na(lo)) floor else lo))) {
        stop(sprintf("%s: the maximum must be a whole number not below the minimum.", who))
      }
    }
    chg <- function(n) {
      a <- fm(n)
      b <- pf[[n]]
      if (n %in% c("columns_values", "cell_values")) {
        return(!identical(lines_of(a), lines_of(b)))
      }
      if (n == "row_key") {
        return(!setequal(as.character(a), as.character(b)))
      }
      if (is.logical(b)) {
        return(!identical(isTRUE(a), isTRUE(b)))
      }
      if (is.numeric(b)) {
        return(!same_num(a, b))
      }
      !identical(txt(a), txt(b))
    }
    put <- function(sec, key, val) {
      if (is.null(val)) {
        orig[[sec]][[key]] <<- NULL
      } else {
        orig[[sec]][[key]] <<- val
      }
    }
    whole_or <- function(v) if (is.finite(v) && v == trunc(v) && abs(v) < .Machine$integer.max) as.integer(v) else v
    text_or_null <- function(s) if (nzchar(s)) s else NULL
    length_val <- function(s, who) {
      if (!nzchar(s)) {
        return(NULL)
      }
      if (!grepl("^[0-9]+$", s) || as.numeric(s) < 1) {
        stop(sprintf("%s length must be a whole number of at least 1.", who))
      }
      as.integer(s)
    }
    count_val <- function(lo, hi, default_min) {
      lo <- nnum(lo)
      hi <- nnum(hi)
      if (is.na(lo)) lo <- default_min
      if (is.na(hi)) hi <- Inf
      if (!is.na(hi) && lo == hi) {
        whole_or(lo)
      } else {
        out <- list(min = whole_or(lo))
        if (is.finite(hi)) out$max <- whole_or(hi)
        out
      }
    }

    if (chg("columns_label")) put("columns", "label", text_or_null(txt(fm("columns_label"))))
    if (chg("columns_description")) put("columns", "description", text_or_null(txt(fm("columns_description"))))
    if (chg("columns_pattern")) put("columns", "pattern", text_or_null(txt(fm("columns_pattern"))))
    if (chg("columns_values")) {
      v <- lines_of(fm("columns_values"))
      put("columns", "values", if (length(v) > 0L) v else NULL)
    }
    if (chg("columns_length")) put("columns", "length", length_val(txt(fm("columns_length")), "Label"))
    if (chg("n_columns_min") || chg("n_columns_max")) {
      check_count(fm("n_columns_min"), fm("n_columns_max"), 1L, "Data columns")
      put("columns", "count", count_val(fm("n_columns_min"), fm("n_columns_max"), 1))
    }

    if (chg("row_key")) {
      rk <- as.character(fm("row_key"))
      rk <- rk[!is.na(rk) & nzchar(rk)]
      if (length(rk) == 0L) stop("Choose at least one row key column.")
      for (kid in rk) {
        if (isTRUE(ds@specs@columns[[kid]]@nullable)) {
          stop(sprintf(
            "Row label '%s' may be missing, so it cannot be part of the row key; make it non-nullable under Row labels first.",
            kid
          ))
        }
      }
      put("rows", "key", rk)
    }
    if (chg("n_rows_min") || chg("n_rows_max")) {
      check_count(fm("n_rows_min"), fm("n_rows_max"), 0L, "Data rows")
      put("rows", "count", count_val(fm("n_rows_min"), fm("n_rows_max"), 1))
    }

    if (chg("cell_type")) {
      # Whichever backend the type is written with is kept; a type with none in
      # front is a SAS one, as it always was.
      ty <- trimws(as.character(fm("cell_type"))[1])
      sp <- dta_split_type(ty)
      if (is.na(sp$backend)) sp <- dta_split_type(paste("SAS", ty))
      if (!isTRUE(sp$family %in% c("number", "integer", "text"))) stop("Choose the cell type.")
      put("cells", "type", paste(sp$backend, sp$type))
    }
    # What the RESULTING cell type is, by family: "number", "integer" or "text".
    cur <- dta_split_type(orig[["cells"]][["type"]])
    rf <- cur$family
    as_numbers <- function(v) {
      nv <- suppressWarnings(as.numeric(v))
      if (anyNA(nv)) {
        stop(sprintf(
          "Allowed cell values must be numbers for %s cells.",
          paste(
            paste(cur$backend, c(dta_type_of_family(cur$backend, "number"), dta_type_of_family(cur$backend, "integer"))),
            collapse = " and "
          )
        ))
      }
      lapply(nv, whole_or)
    }
    if (chg("cell_nullable")) put("cells", "nullable", isTRUE(fm("cell_nullable")))
    if (chg("range_min") || chg("range_max")) {
      lo <- nnum(fm("range_min"))
      hi <- nnum(fm("range_max"))
      if (!is.na(lo) && !is.na(hi) && lo > hi) {
        stop("Cell range: the lowest allowed value must not exceed the highest.")
      }
      rng <- list()
      if (!is.na(lo)) rng$min <- whole_or(lo)
      if (!is.na(hi)) rng$max <- whole_or(hi)
      put("cells", "range", if (length(rng) > 0L) rng else NULL)
    }
    if (chg("infinite")) put("cells", "infinite", isTRUE(fm("infinite")))
    if (chg("cell_values")) {
      v <- lines_of(fm("cell_values"))
      if (length(v) > 0L && rf %in% c("number", "integer")) v <- as_numbers(v)
      put("cells", "values", if (length(v) > 0L) v else NULL)
    } else if (chg("cell_type") && length(orig$cells[["values"]]) > 0L) {
      # Untouched allowed values follow the new cell type.
      v <- unlist(orig$cells[["values"]])
      if (identical(rf, "text")) {
        put("cells", "values", as.list(as.character(v)))
      } else if (rf %in% c("number", "integer")) {
        put("cells", "values", as_numbers(v))
      }
    }
    if (chg("cell_pattern")) put("cells", "pattern", text_or_null(txt(fm("cell_pattern"))))
    if (chg("cell_length")) put("cells", "length", length_val(txt(fm("cell_length")), "Cell"))
    if (chg("cell_format")) {
      f <- txt(fm("cell_format"))
      put("cells", "format", if (!nzchar(f)) NULL else if (grepl(" ", f)) f else paste(cur$backend, f))
    }
    if (chg("cell_label")) put("cells", "label", text_or_null(txt(fm("cell_label"))))
    if (chg("cell_description")) put("cells", "description", text_or_null(txt(fm("cell_description"))))

    if (!is.null(orig$columns[["pattern"]]) && length(orig$columns[["values"]]) > 0L) {
      stop("Give the data labels a pattern or a list of allowed labels, not both.")
    }
    if (!is.null(orig$cells[["pattern"]]) && length(orig$cells[["values"]]) > 0L) {
      stop("Give the cells a pattern or a list of allowed values, not both.")
    }

    # What the RESULTING cell type cannot carry is removed, not refused.
    if (!identical(rf, "number") && !is.null(orig$cells[["infinite"]])) {
      if (isTRUE(orig$cells[["infinite"]])) dropped <- c(dropped, "Inf allowed")
      orig$cells[["infinite"]] <- NULL
    }
    if (identical(rf, "text") && length(orig$cells[["range"]]) > 0L) {
      dropped <- c(dropped, "range")
    }
    if (identical(rf, "text")) orig$cells[["range"]] <- NULL
    # An R cell takes a length only as R character; a SAS cell keeps its length
    # whatever its type, as it always did.
    if (identical(cur$backend, "R") && !identical(rf, "text") && length(orig$cells[["length"]]) > 0L) {
      dropped <- c(dropped, "length")
      orig$cells[["length"]] <- NULL
    }

    ds <- S7::set_props(ds, matrix = dta_pkg_matrix_spec_from_list(orig))
    dta@datasets[[dataset]] <- ds
    dta
  })
  list(
    ok = isTRUE(r$ok), value = if (isTRUE(r$ok)) r$value else NULL,
    error = r$error, dropped = if (isTRUE(r$ok)) dropped else character(0)
  )
}

# ---- Rule editing --------------------------------------------------------

# The one-sentence plain-English wording of a rule. It comes from the package
# (R/rulePhrasing.R), the single source every export, report and console
# printout describes rules with, so the editor and the Inspect panel say the
# same thing as a Word or HTML report. Rules are never shown as code. An
# internal, so it is looked up in the namespace rather than exported; "" when
# the installed package has no such function or the rule cannot be described.
dta_rule_summary <- function(rule) {
  fn <- tryCatch(
    get(".rule_summary", envir = asNamespace("DTAtools")),
    error = function(e) NULL
  )
  if (is.null(fn)) {
    return("")
  }
  out <- tryCatch(fn(rule), error = function(e) "")
  if (length(out) != 1L || is.na(out)) "" else as.character(out)
}

# A compact data.frame overview of a dataset's rules (for the editor table).
# `detail` is the rule's wording as dta_rule_summary() gives it.
dta_rules_overview <- function(dta, dataset) {
  ds <- dta_get_dataset(dta, dataset)
  rules <- tryCatch(ds@specs@rules, error = function(e) NULL) %||% list()
  if (length(rules) == 0) {
    return(data.frame())
  }
  do.call(rbind, lapply(seq_along(rules), function(i) {
    l <- dta_rule_to_list(rules[[i]])
    data.frame(
      index = i, id = l$id %||% "", type = l$type %||% "",
      detail = dta_rule_summary(rules[[i]]), description = l$description %||% "",
      stringsAsFactors = FALSE
    )
  }))
}

# Editable fields of a single rule (by 1-based index). Returns dta_rule_to_list().
dta_rule_fields <- function(dta, dataset, index) {
  ds <- dta_get_dataset(dta, dataset)
  rules <- tryCatch(ds@specs@rules, error = function(e) NULL) %||% list()
  if (index < 1 || index > length(rules)) {
    return(NULL)
  }
  dta_rule_to_list(rules[[index]])
}

# Build a DTARule from parts (dispatches on the short type token).
dta_build_rule <- function(id, type, description = NULL, condition = NULL,
                           then = NULL, columns = NULL, min = NULL, max = NULL,
                           group_by = NULL, conditions = NULL, constraints = NULL) {
  id <- trimws(as.character(id)[1] %||% "")
  if (!nzchar(id)) stop("A rule id is required.")
  if (grepl("\\s", id)) stop("Rule id cannot contain whitespace.")
  desc <- if (!is.null(description) && nzchar(description)) description else NULL
  ty <- type
  if (identical(ty, "col_condition")) {
    DTAtools::DTARuleColCondition(
      id = id, description = desc,
      condition = condition, then = then
    )
  } else if (identical(ty, "col_range")) {
    DTAtools::DTARuleColRange(
      id = id, columns = columns, description = desc,
      min = min, max = max
    )
  } else if (identical(ty, "col_unique")) {
    DTAtools::DTARuleColUnique(id = id, columns = columns, description = desc)
  } else if (identical(ty, "group_condition")) {
    DTAtools::DTARuleGroupCondition(
      id = id,
      description = desc,
      group_by = group_by,
      conditions = conditions,
      constraints = constraints
    )
  } else {
    stop(sprintf("Unknown rule type '%s'.", type))
  }
}

# Add (index NULL) or replace (1-based index) a rule. Returns dta_try().
dta_set_rule <- function(dta, dataset, index = NULL, id, type, description = NULL,
                         condition = NULL, then = NULL, columns = NULL,
                         min = NULL, max = NULL,
                         group_by = NULL, conditions = NULL, constraints = NULL) {
  dta_try({
    if (dta_is_matrix_ds(dta_get_dataset(dta, dataset)) &&
      startsWith(trimws(as.character(id %||% "")[1]), ".matrix:")) {
      stop("Rule IDs starting with '.matrix:' are reserved for the checks the matrix layout generates.")
    }
    rule <- dta_build_rule(
      id = id, type = type, description = description,
      condition = condition, then = then, columns = columns,
      min = min, max = max,
      group_by = group_by, conditions = conditions, constraints = constraints
    )
    ds <- DTAtools::datasets(dta, dataset)
    specs <- ds@specs
    rl <- specs@rules %||% list()
    # An index no rule has is a stale edit, not a request to add one.
    if (!is.null(index) && (index < 1 || index > length(rl))) {
      stop("Rule not found.")
    }
    if (is.null(index)) {
      rl[[length(rl) + 1L]] <- rule
    } else {
      rl[[index]] <- rule
    }
    specs@rules <- if (length(rl) == 0) NULL else rl
    ds@specs <- specs
    dta@datasets[[dataset]] <- ds
    dta
  })
}

dta_remove_rule <- function(dta, dataset, index) {
  dta_try({
    ds <- DTAtools::datasets(dta, dataset)
    specs <- ds@specs
    rl <- specs@rules %||% list()
    if (index >= 1 && index <= length(rl)) rl[[index]] <- NULL
    specs@rules <- if (length(rl) == 0) NULL else rl
    ds@specs <- specs
    dta@datasets[[dataset]] <- ds
    dta
  })
}

# Move a rule one position up or down. A move past either end is a no-op.
# @rules is a plain list (class_list_or_null), so we rebuild it via [[ to keep
# the reorder independent of any list-like wrapper. Returns dta_try().
dta_move_rule <- function(dta, dataset, index, direction) {
  dta_try({
    ds <- DTAtools::datasets(dta, dataset)
    specs <- ds@specs
    rl <- specs@rules %||% list()
    n <- length(rl)
    target <- if (identical(direction, "up")) index - 1L else index + 1L
    if (index >= 1L && index <= n && target >= 1L && target <= n) {
      items <- lapply(seq_len(n), function(i) rl[[i]])
      items[c(index, target)] <- items[c(target, index)]
      specs@rules <- if (length(items) == 0) NULL else items
      ds@specs <- specs
      dta@datasets[[dataset]] <- ds
    }
    dta
  })
}

# ---- File-handler editing -------------------------------------------------
# A dataset's file handlers (DTAFile objects in `ds@files`) are what the app
# shows as upload SLOTS. Unlike columns and rules they live in an UNNAMED,
# positional list, so every helper here addresses a handler by its 1-based
# index -- the same index the app uses in its upload keys ("<dataset>||<hi>").

# File types the editor can offer, per dataset type. This is the ONE list: the
# form builds its control from it and dta_set_handler() validates against it,
# so the two can never drift apart.
#
# A FILE dataset offers `any` and nothing else. DTADataSetFile exists to
# confirm that a deliverable arrived, is readable and is not empty -- it never
# reads a row -- so `csv` or `tsv` there would describe a parse that never
# happens, and invite a user to declare a PDF or an archive as something it is
# not.
#
# A TABULAR dataset is offered csv, tsv, sas7bdat and xpt, deliberately
# narrower than the DTAFile class tree: DTAFileFactory() -- the only route from
# a YAML document back to an object -- implements those four and `any`, so
# offering `delim` would create a handler that cannot be read back.
dta_handler_types <- function(dataset_type = "tabular") {
  if (identical(dataset_type, "file")) {
    "any"
  } else if (identical(dataset_type, "matrix")) {
    c("csv", "tsv")
  } else {
    c("csv", "tsv", "sas7bdat", "xpt")
  }
}

# Encodings the file editor offers by NAME. Unlike dta_handler_types() this is
# not a closed set and the control that shows it accepts free text: `encoding`
# ends up in iconv(), whose list of accepted names is platform-specific, so a
# fixed list here could only ever be a shortlist. These three are what a
# delivered extract is actually written in -- UTF-8, and the two single-byte
# encodings a Windows-authored CSV comes in.
dta_handler_encodings <- function() {
  c("UTF-8", "latin1", "windows-1252")
}

# A compact data.frame overview of a dataset's file handlers (editor table).
dta_handlers_overview <- function(dta, dataset) {
  hs <- dta_handlers(dta_get_dataset(dta, dataset))
  if (length(hs) == 0) {
    return(data.frame())
  }
  ca <- tryCatch(DTAtools::container_assignments(dta), error = function(e) NULL)
  do.call(rbind, lapply(seq_along(hs), function(i) {
    h <- hs[[i]]
    data.frame(
      filename = handler_expected(h),
      type = dta_handler_type(h),
      # Where the file must arrive: the effective file name (an id or the
      # default container resolved), not the stored reference.
      container = dta_effective_glob(dta, dataset, i, ca),
      pattern = if (handler_is_pattern(h)) "yes" else "no",
      files = handler_count_label(h),
      endings = handler_endings(h),
      description = handler_hint(h),
      stringsAsFactors = FALSE
    )
  }))
}

# Split a multi-line text-area value into trimmed, non-empty lines. Also
# tolerates an already-split character vector, so the same helper serves the
# editor's inputs and a direct programmatic call.
.dta_split_lines <- function(x) {
  parts <- unlist(strsplit(as.character(x %||% ""), "\n", fixed = TRUE))
  parts <- trimws(parts %||% character(0))
  parts[nzchar(parts)]
}

# A handler's `info` is free-form: the bundled specs use a YAML sequence of
# single-key mappings (`- data: smrnaseq`), others a plain list of strings. The
# editor shows one entry per line, so a KEYED entry has to render as "key: value"
# and parse back into the same mapping -- rendering it as a bare string would
# silently drop the key the moment the handler was saved.
.dta_info_to_lines <- function(info) {
  if (is.null(info) || length(info) == 0) {
    return(character(0))
  }
  unlist(lapply(seq_along(info), function(i) {
    entry <- info[[i]]
    nm <- names(info)[i]
    if (is.list(entry) && !is.null(names(entry))) {
      return(paste0(names(entry), ": ", unlist(entry)))
    }
    if (!is.null(nm) && nzchar(nm)) {
      return(paste0(nm, ": ", as.character(entry)))
    }
    as.character(entry)
  }), use.names = FALSE)
}

.dta_lines_to_info <- function(lines) {
  # Accepts either a character vector of lines or the single newline-joined
  # string dta_handler_fields() produces (and the textarea hands back), so a
  # fields -> set round trip cannot fold several entries into one value.
  lines <- .dta_split_lines(lines)
  if (length(lines) == 0) {
    return(NULL)
  }
  lapply(lines, function(line) {
    # POSIX classes, not \\s: inside a bracket expression R's default engine
    # reads \\s as the literal characters, so [^:\\s] would also exclude "s"
    # and a key like "class" would never match.
    m <- regmatches(
      line,
      regexec("^([^:[:space:]]+):[[:space:]]+(.*)$", line)
    )[[1]]
    if (length(m) == 3) stats::setNames(list(m[3]), m[2]) else line
  })
}

# Editable fields of a single handler, by index. NULL when out of bounds.
dta_handler_fields <- function(dta, dataset, index) {
  hs <- dta_handlers(dta_get_dataset(dta, dataset))
  index <- suppressWarnings(as.integer(index))[1]
  if (is.na(index) || index < 1 || index > length(hs)) {
    return(NULL)
  }
  h <- hs[[index]]
  fn <- tryCatch(h@filename, error = function(e) character(0)) %||% character(0)
  mn <- handler_min(h)
  mx <- handler_max(h)
  exact <- !is.na(mn) && !is.na(mx) && mn == mx
  info <- tryCatch(h@info, error = function(e) NULL)
  list(
    filename = paste(fn, collapse = "\n"),
    type = dta_handler_type(h),
    pattern = handler_is_pattern(h),
    count_mode = if (exact) "exact" else "range",
    number_of_files = if (exact) as.integer(mn) else 1L,
    min_number_of_files = if (is.na(mn)) 1L else as.integer(mn),
    max_number_of_files = if (is.na(mx)) 1L else as.integer(mx),
    pattern_description = tryCatch(h@pattern_description, error = function(e) NULL) %||% "",
    info = paste(.dta_info_to_lines(info), collapse = "\n"),
    extensions = paste(tryCatch(h@extensions, error = function(e) NULL) %||% character(0), collapse = ", "),
    container = handler_container(h),
    # Every reader setting the handler carries, in one nested list rather than
    # one field each. The form has controls for two of them; the rest are
    # invisible in the editor and are handed straight back to dta_set_handler()
    # on save, so editing a file name cannot silently re-read the file a
    # different way. A handler being ADDED has no prefill, which is what leaves
    # a new one on the constructor defaults.
    reader_settings = .dta_handler_reader_settings(h)
  )
}

# Add (index = NULL) or replace (index = i) one file handler.
#
# The count arguments mirror DTAFile's own contract, which this validates BEFORE
# constructing so the editor can report a sentence rather than surface a class
# validator's abort: a non-pattern handler matches exactly one literal name and
# must therefore expect exactly 1 file, and `number_of_files` may never be
# combined with a min/max range. Returns dta_try().
dta_set_handler <- function(dta, dataset, index = NULL, filename, type = "csv",
                            pattern = FALSE, count_mode = "exact",
                            number_of_files = 1, min_number_of_files = 1,
                            max_number_of_files = 1, pattern_description = NULL,
                            info = NULL, extensions = NULL, dataset_type = "tabular",
                            reader_settings = list(), container = NULL) {
  dta_try({
    # One name or pattern per line, so a multi-name handler survives the
    # fields -> form -> set round trip as several names rather than one.
    fn <- .dta_split_lines(filename)
    if (length(fn) == 0) stop("A file name or pattern is required.")

    type <- tolower(trimws(as.character(type %||% "")[1]))
    allowed <- dta_handler_types(dataset_type)
    if (!type %in% allowed) {
      # A file dataset has exactly one legal type, so "must be one of: any"
      # would state the rule without explaining it. Say why instead.
      if (identical(dataset_type, "file")) {
        stop(
          "A file dataset does not parse its files, so its file type is always 'any'."
        )
      }
      stop(sprintf(
        "File type must be one of: %s.",
        paste(allowed, collapse = ", ")
      ))
    }

    pattern <- isTRUE(pattern)
    exact <- identical(count_mode, "exact")
    as_count <- function(x, what) {
      v <- suppressWarnings(as.numeric(x))[1]
      if (is.na(v) || v < 0 || v != round(v) || v > .Machine$integer.max) stop(sprintf("%s must be a whole number of 0 or more.", what))
      as.integer(v)
    }

    if (exact) {
      n <- as_count(number_of_files, "The number of files")
      if (!pattern && n != 1) {
        stop(
          "A handler that is not a pattern matches one exact file name, so it must expect exactly 1 file. Tick 'Filename is a pattern' to accept several."
        )
      }
      args <- list(number_of_files = n)
    } else {
      if (!pattern) {
        stop(
          "A range of files only makes sense for a pattern. Tick 'Filename is a pattern', or switch to an exact count of 1."
        )
      }
      mn <- as_count(min_number_of_files, "The minimum number of files")
      mx <- as_count(max_number_of_files, "The maximum number of files")
      if (mn > mx) stop("The minimum number of files cannot exceed the maximum.")
      args <- list(min_number_of_files = mn, max_number_of_files = mx)
    }

    if (!pattern && length(fn) > 1) {
      stop("Only a pattern handler can carry more than one file name.")
    }

    pd <- trimws(as.character(pattern_description %||% "")[1])

    # Parse extensions: split on newlines AND commas, trim, drop empties.
    ext <- .dta_split_lines(gsub(",", "\n", as.character(extensions %||% "")))
    ext <- if (length(ext) == 0) NULL else ext

    factory_args <- c(
      list(
        type = type,
        filename = fn,
        pattern = pattern,
        pattern_description = if (nzchar(pd)) pd else NULL,
        info = .dta_lines_to_info(info)
      ),
      args
    )

    # Only add extensions when type is "any" (csv/tsv do not accept this arg).
    if (identical(type, "any") && !is.null(ext)) {
      factory_args$extensions <- ext
    }

    # Reader settings arrive as one named list rather than as an argument each,
    # because the form shows controls for only two of them (see
    # dta_handler_fields()). Anything the target constructor does not accept is
    # DROPPED rather than forwarded: do.call() would abort with "unused
    # argument", and the editor would report a message about an argument the
    # user was never shown -- the same reason `extensions` is gated above.
    settings <- if (is.list(reader_settings)) reader_settings else list()
    snames <- names(settings) %||% character(0)
    settings <- settings[nzchar(snames)]
    probe <- .dta_handler_probe(type)
    accepted <- if (is.null(probe)) {
      character(0)
    } else {
      tryCatch(names(formals(S7::S7_class(probe))), error = function(e) character(0))
    }
    settings <- settings[names(settings) %in% setdiff(accepted, names(factory_args))]
    # An empty string means "say nothing about it", not "set it to nothing":
    # the free-text encoding control comes back blank when it is cleared, and
    # `encoding = ""` fails the class validator with a message about a property
    # the form calls something else. Leaving the key out restores the default.
    settings <- settings[!vapply(settings, function(v) {
      is.null(v) || length(v) == 0 || (is.character(v) && !nzchar(v[1]))
    }, logical(1))]
    factory_args <- c(factory_args, settings)

    # The .zip / .xpt the file is delivered inside; blank means "none". A value
    # the class refuses (a path, another extension) fails in the DTAFile
    # constructor, and its sentence comes back through dta_try() as the error.
    ct <- trimws(as.character(container %||% "")[1])
    if (!is.na(ct) && nzchar(ct)) factory_args$container <- ct

    handler <- do.call(DTAtools::DTAFileFactory, factory_args)

    ds <- DTAtools::datasets(dta, dataset)
    hs <- dta_handlers(ds)
    if (is.null(index)) {
      hs[[length(hs) + 1L]] <- handler
    } else {
      idx <- suppressWarnings(as.integer(index))[1]
      if (is.na(idx) || idx < 1 || idx > length(hs)) stop("File handler not found.")
      hs[[idx]] <- handler
    }
    ds@files <- unname(hs)
    dta@datasets[[dataset]] <- ds
    dta
  })
}

# Re-point the recorded handler of each bound file after the handlers moved:
# `map` is old index -> new index (dta_handler_index_map(), dta_match_handlers());
# NA, or an entry the map has no row for, leaves the file unknown, which the
# package resolves by name. A record out of step with the paths is dropped.
dta_remap_file_handlers <- function(ds, map) {
  # How a bound item arrived names the entry that took it; the per-entry file
  # count and the packaging of the item are judged by that entry.
  prov <- tryCatch(ds@provenance, error = function(e) NULL)
  if (length(prov) > 0) {
    ds@provenance <- lapply(prov, function(rec) {
      idx <- suppressWarnings(as.integer(rec$handler))[1]
      if (!is.na(idx) && idx >= 1L && idx <= length(map)) {
        rec$handler <- as.integer(unname(map)[idx])
      }
      rec
    })
  }
  if (dta_is_matrix_ds(ds)) {
    # A matrix keeps the handler index of each bound table inside its raw head.
    heads <- ds@heads
    for (nm in names(heads)) {
      idx <- suppressWarnings(as.integer(heads[[nm]][["handler"]]))[1]
      heads[[nm]][["handler"]] <- if (!is.na(idx) && idx >= 1L && idx <= length(map)) {
        as.integer(unname(map)[idx])
      } else {
        NA_integer_
      }
    }
    ds@heads <- heads
    return(ds)
  }
  if (!identical(tryCatch(ds@type, error = function(e) NA_character_), "file")) {
    return(ds)
  }
  fh <- tryCatch(ds@file_handlers, error = function(e) NULL)
  if (length(fh) != length(ds@file_paths) || length(fh) == 0L) {
    ds@file_handlers <- integer(0)
    return(ds)
  }
  fh <- as.integer(fh)
  ok <- !is.na(fh) & fh >= 1L & fh <= length(map)
  out <- rep(NA_integer_, length(fh))
  out[ok] <- as.integer(unname(map)[fh[ok]])
  ds@file_handlers <- out
  ds
}

# Remove one file handler by index. Removing the LAST handler is allowed: the
# dataset then declares no expected files, which the reader and the app both
# handle, and is the only way back out of a handler added by mistake.
dta_remove_handler <- function(dta, dataset, index) {
  dta_try({
    ds <- DTAtools::datasets(dta, dataset)
    hs <- dta_handlers(ds)
    idx <- suppressWarnings(as.integer(index))[1]
    if (is.na(idx) || idx < 1 || idx > length(hs)) stop("File handler not found.")
    ds <- dta_remap_file_handlers(ds, dta_handler_index_map(length(hs), "remove", index = idx))
    hs[[idx]] <- NULL
    ds@files <- unname(hs)
    dta@datasets[[dataset]] <- ds
    dta
  })
}

# Move a handler one position up or down. A move past either end is a no-op.
# Order is not cosmetic: the exported DTA document lists the expected files in
# this order. Returns dta_try().
dta_move_handler <- function(dta, dataset, index, direction) {
  dta_try({
    ds <- DTAtools::datasets(dta, dataset)
    hs <- dta_handlers(ds)
    n <- length(hs)
    idx <- suppressWarnings(as.integer(index))[1]
    target <- if (identical(direction, "up")) idx - 1L else idx + 1L
    if (!is.na(idx) && idx >= 1L && idx <= n && target >= 1L && target <= n) {
      ds <- dta_remap_file_handlers(ds, dta_handler_index_map(n, "move", index = idx, direction = direction))
      hs[c(idx, target)] <- hs[c(target, idx)]
      ds@files <- unname(hs)
      dta@datasets[[dataset]] <- ds
    }
    dta
  })
}

# The index each handler of `dataset` ends up at after a mutation, as a map from
# the OLD 1-based index to the new one (NA = the handler is gone). The app's
# upload records are keyed by handler POSITION, so every mutation that shifts
# positions has to re-key them or bound files are orphaned: still in the dataset,
# no longer reachable from any slot.
dta_handler_index_map <- function(n, action = c("add", "remove", "move"),
                                  index = NULL, direction = NULL) {
  action <- match.arg(action)
  map <- stats::setNames(seq_len(n), as.character(seq_len(n)))
  if (n == 0 || identical(action, "add")) {
    return(map)
  }
  idx <- suppressWarnings(as.integer(index))[1]
  if (is.na(idx) || idx < 1 || idx > n) {
    return(map)
  }
  if (identical(action, "remove")) {
    map[idx] <- NA_integer_
    later <- seq_len(n) > idx
    map[later] <- map[later] - 1L
    return(map)
  }
  target <- if (identical(direction, "up")) idx - 1L else idx + 1L
  if (target >= 1L && target <= n) {
    map[c(idx, target)] <- map[c(target, idx)]
  }
  map
}

# Match a dataset's OLD file handlers against its NEW ones, by identity rather
# than by position: returns old index -> new index, NA where the old handler is
# not in the new list at all.
#
# The Edit-files dialog knows which operation it performed and can say exactly
# where every handler went (dta_handler_index_map()). A re-parsed document
# cannot: the user may have reordered the `files:` entries, inserted one in the
# middle, or rewritten one in place, and only the handlers themselves say which
# is which. Keeping upload records at their old POSITION would then show a file
# under a slot that expects something else entirely.
#
# First the entries that say the same, on their serialised form; then, of what
# is left, those that name the same files (filename, pattern): the same slot
# with another reading option, count or container, as the Edit-files dialog
# treats it. Each time an entry that is still in its place keeps it before equal
# ones are matched elsewhere, so a file does not move to the entry edited beside
# its own. An entry left over shares one that names the same files: a file is
# unloaded only when no entry names it.
dta_match_handlers <- function(old_ds, new_ds) {
  old <- lapply(dta_handlers(old_ds), dta_handler_to_list)
  new <- lapply(dta_handlers(new_ds), dta_handler_to_list)
  names_files <- function(h) h[c("filename", "pattern")]

  map <- rep(NA_integer_, length(old))
  taken <- rep(FALSE, length(new))
  for (part in list(identity, names_files)) {
    sig <- function(h) yaml::as.yaml(part(h))
    new_sigs <- vapply(new, sig, character(1))
    for (in_place in c(TRUE, FALSE)) {
      for (i in which(is.na(map))) {
        hit <- which(!taken & new_sigs == sig(old[[i]]))
        if (in_place) hit <- hit[hit == i]
        if (length(hit) > 0) {
          map[i] <- hit[1]
          taken[hit[1]] <- TRUE
        }
      }
    }
  }
  sig <- function(h) yaml::as.yaml(names_files(h))
  new_sigs <- vapply(new, sig, character(1))
  for (i in which(is.na(map))) {
    map[i] <- which(new_sigs == sig(old[[i]]))[1]
  }
  stats::setNames(map, as.character(seq_along(old)))
}

# ---- Metadata: transmission + generic scalar fields ----------------------

dta_transmission <- function(dta) {
  md <- tryCatch(DTAtools::metadata(dta), error = function(e) NULL)
  if (is.null(md)) {
    return(list())
  }
  tr <- tryCatch(S7::prop(md, "transmission"), error = function(e) NULL)
  if (is.null(tr)) list() else tr
}

# Update one transmission field. Empty string / NULL removes it. A logical is
# stored as-is (flags); Date/character dates are stored as-is (both accepted).
dta_set_transmission_field <- function(dta, field, value) {
  dta_try({
    md <- DTAtools::metadata(dta)
    tr <- tryCatch(S7::prop(md, "transmission"), error = function(e) NULL) %||% list()
    drop <- is.null(value) ||
      (is.character(value) && (length(value) == 0 || !any(nzchar(trimws(value)))))
    if (drop) tr[[field]] <- NULL else tr[[field]] <- value
    S7::prop(md, "transmission") <- tr
    dta@metadata <- md
    dta
  })
}

# Map a stored transmission FLAG (logical / character / NULL) to the tri-state
# dropdown choice shown in the metadata editor ("undefined" / "yes" / "no").
# An unset flag (NULL / NA / absent) is "undefined".
dta_flag_to_choice <- function(v) {
  if (is.null(v) || length(v) == 0 || (length(v) == 1 && is.na(v))) {
    return("undefined")
  }
  if (is.logical(v)) {
    return(if (isTRUE(v[1])) "yes" else "no")
  }
  vs <- tolower(trimws(as.character(v)[1]))
  if (vs %in% c("true", "yes", "1")) {
    "yes"
  } else if (vs %in% c("false", "no", "0")) {
    "no"
  } else {
    "undefined"
  }
}

# Inverse of dta_flag_to_choice: dropdown choice -> stored flag.
# "yes" -> TRUE, "no" -> FALSE, "undefined" -> NULL (field is left UNSET).
# Whether a form field reports what the document already holds, absent and
# blank being the same thing to a form. A freshly rendered field reports its
# value, which is no edit.
dta_form_unchanged <- function(stored, value) {
  norm <- function(v) {
    v <- as.character(unlist(v))
    trimws(gsub("
", "", paste(v[!is.na(v)], collapse = "
"), fixed = TRUE))
  }
  identical(norm(stored), norm(value))
}

dta_choice_to_flag <- function(x) {
  if (identical(x, "yes")) TRUE else if (identical(x, "no")) FALSE else NULL
}

# ---- Contacts: read one + update in place --------------------------------

dta_contact_at <- function(dta, side, index) {
  cs <- dta_contacts(dta, side)
  if (index < 1 || index > length(cs)) {
    return(NULL)
  }
  cs[[index]]
}
# Update fields of one contact, preserving any fields not in `fields`. An empty
# string removes that field. Returns dta_try() (value = updated DTA).
dta_update_contact <- function(dta, side, index, fields) {
  dta_try({
    md <- DTAtools::metadata(dta)
    side_list <- tryCatch(S7::prop(md, side), error = function(e) NULL) %||% list()
    contacts <- side_list$contacts %||% list()
    if (index < 1 || index > length(contacts)) stop("Contact index out of range.")
    person <- contacts[[index]] %||% list()
    for (k in names(fields)) {
      v <- fields[[k]]
      if (is.null(v) || (is.character(v) && !nzchar(v))) person[[k]] <- NULL else person[[k]] <- v
    }
    contacts[[index]] <- person
    side_list$contacts <- contacts
    S7::prop(md, side) <- side_list
    dta@metadata <- md
    dta
  })
}

# ---- Raw-YAML apply reconciliation (handler / spec diff + data transfer) --
# When the editable Raw YAML is applied, the app must NOT blindly discard bound
# uploads. These helpers let the server compare the OLD and NEW dataset shapes
# so it can: keep uploads whose file handlers are unchanged, re-key uploads of
# a dataset whose handlers changed (dta_match_handlers(); only files whose
# handler vanished are unloaded), drop deleted datasets, and clear only the
# affected dataset's validation when its columns/rules changed.

# In both signatures, what cannot be written out stands as tempfile(), which
# equals nothing: a failure counts as a change and no verdict is kept over it.

# A stable string signature of a dataset's file handlers (for equality tests).
dta_handlers_signature <- function(ds) {
  hs <- lapply(dta_handlers(ds), dta_handler_to_list)
  tryCatch(yaml::as.yaml(hs), error = function(e) tempfile())
}

# A stable string signature of a dataset's columns + rules (for equality tests).
dta_specs_signature <- function(ds) {
  cols <- lapply(
    tryCatch(ds@specs@columns, error = function(e) list()) %||% list(),
    dta_column_to_list
  )
  rules <- lapply(
    tryCatch(ds@specs@rules, error = function(e) list()) %||% list(),
    function(rule) dta_rule_to_list(rule) %||% tempfile()
  )
  tryCatch(
    {
      sig <- list(columns = unname(cols), rules = unname(rules))
      if (dta_is_matrix_ds(ds)) sig$matrix <- as.list(ds@matrix)
      # Every digit: as.yaml() writes 7 by default, under which a bound changed
      # from 0.12345672 to 0.12345671 compares equal and keeps its verdict.
      yaml::as.yaml(sig, precision = 17)
    },
    error = function(e) tempfile()
  )
}

# What reading a file converts its values by: the reading options of the file
# entry that takes it and, per column, its name and type (a matrix: also the
# type of its cells). A table read under
# another signature is not what its file holds under this specification.
# NA when the dataset has no entry `hi`.
dta_read_signature <- function(ds, hi) {
  handlers <- dta_handlers(ds)
  if (is.na(hi) || hi < 1 || hi > length(handlers)) {
    return(NA_character_)
  }
  pick <- function(x, keys) x[intersect(names(x), keys)]
  tryCatch(
    {
      entry <- dta_handler_to_list(handlers[[hi]])
      # These say which files an entry takes, not how they are read.
      entry[c(
        "filename", "pattern", "pattern_description", "number_of_files",
        "min_number_of_files", "max_number_of_files", "info", "container"
      )] <- NULL
      columns <- lapply(ds@specs@columns, function(col) {
        pick(dta_column_to_list(col), c("id", "header", "type", "format"))
      })
      # A table's columns are matched by name (a file without a header line has
      # the reader's own), so their order changes nothing; in a matrix it is
      # the layout.
      if (!dta_is_matrix_ds(ds)) {
        columns <- columns[order(vapply(columns, function(x) x$id, character(1)), method = "radix")]
      }
      # Of a matrix's own block only the cells' type converts anything. Ranges,
      # permitted labels, counts, the row key and descriptions are judged by
      # check(), and reading the file again for them would change nothing.
      cells <- if (dta_is_matrix_ds(ds)) pick(as.list(ds@matrix)$cells, c("type", "format"))
      yaml::as.yaml(list(entry = entry, columns = unname(columns), cells = cells))
    },
    error = function(e) tempfile()
  )
}

# Read a bound table again from the file its upload record names, keeping how
# it arrived (dta_set_provenance()'s record). Returns a dta_try() result.
dta_reread <- function(dta, dataset, record, hi) {
  if (!file.exists(record$path %||% "")) {
    return(list(ok = FALSE, value = NULL, error = "the uploaded file is no longer kept"))
  }
  arrived <- dta_get_dataset(dta, dataset)@provenance[[record$table]]
  res <- dta_load_file(dta,
    dataset = dataset, file = record$path, handler_index = hi,
    name = record$table, display_name = record$file
  )
  if (res$ok && !is.null(arrived)) {
    ds <- res$value@datasets[[dataset]]
    ds@provenance[[record$table]] <- arrived
    res$value@datasets[[dataset]] <- ds
  }
  res
}

# Copy bound data (tables / file paths) from an old dataset onto the freshly
# parsed dataset of the same name in `dta`. keep_validation carries the
# validation index/store too (only when the specs are unchanged).
dta_transfer_bound_data <- function(dta, dataset, old_ds, keep_validation = TRUE) {
  dta_try({
    new_ds <- dta@datasets[[dataset]]
    ty <- tryCatch(old_ds@type, error = function(e) NA_character_)
    if (identical(ty, "file")) {
      new_ds@file_paths <- tryCatch(old_ds@file_paths, error = function(e) character(0)) %||% character(0)
      fh <- tryCatch(old_ds@file_handlers, error = function(e) NULL)
      # Each file keeps the entry that took it, wherever the YAML put that entry.
      new_ds@file_handlers <- if (length(fh) == length(new_ds@file_paths)) as.integer(fh) else integer(0)
    } else {
      new_ds@tables <- tryCatch(old_ds@tables, error = function(e) list()) %||% list()
    }
    # How each bound item arrived (delivered file, container chain) travels with
    # it; an object that predates the property has nothing to carry.
    prov <- tryCatch(old_ds@provenance, error = function(e) list()) %||% list()
    bound <- if (identical(ty, "file")) new_ds@file_paths else names(new_ds@tables)
    try(new_ds@provenance <- prov[intersect(names(prov), bound)], silent = TRUE)
    # Raw heads (matrix only) travel with their tables the same way.
    old_heads <- tryCatch(old_ds@heads, error = function(e) NULL)
    if (!is.null(old_heads) && "heads" %in% S7::prop_names(new_ds)) {
      new_ds@heads <- old_heads[intersect(names(old_heads), bound)]
    }
    new_ds <- dta_remap_file_handlers(new_ds, dta_match_handlers(old_ds, new_ds))
    if (isTRUE(keep_validation)) {
      new_ds@validation_index <- tryCatch(old_ds@validation_index, error = function(e) list()) %||% list()
      new_ds@validation_store <- tryCatch(old_ds@validation_store, error = function(e) list()) %||% list()
      attr(new_ds, "last_validation_summary") <- attr(old_ds, "last_validation_summary")
    } else {
      new_ds@validation_index <- list()
      new_ds@validation_store <- list()
    }
    dta@datasets[[dataset]] <- new_ds
    dta
  })
}

# ---- Session persistence (saveRDS-safe) ----------------------------------
# Bound tables are `arrow::Table` objects, i.e. external pointers to C++ memory.
# saveRDS() serializes them as NULL pointers, so a restored DTA has tables that
# throw "Invalid <Table>, external pointer to null" the moment they are touched
# (e.g. clicking a validation message -> inspect() -> as.data.frame(table)).
# The DTADataSetTabular validator also REQUIRES every @tables element to inherit
# "Table", so we cannot simply stash data.frames inside the object. Instead we
# collect the tables to plain data.frames OUTSIDE the DTA (and empty the object's
# tables/validation slots, in an order the validator accepts) for saving, then
# rebuild real arrow tables on restore.

# Returns list(dta = <tables/validation stripped>, tables, vindex, vstore).
#
# `table_ref`, when given, is called as table_ref(dataset, table_name, table)
# and its return value is stored in place of the collected data.frame -- the
# app passes one that writes each table to an Arrow IPC file ONCE and returns
# the path (see dta_table_store()), so an autosave after a validation run or a
# spec edit no longer re-collects and re-serialises every bound table.
# A lazy table read whole for the autosave, by the package's counted read: one
# that ends early is an error, never a shorter table.
dta_table_in_memory <- function(t) {
  if (!inherits(t, "Dataset")) {
    return(t)
  }
  get("dta_collect_table", envir = asNamespace("DTAtools"))(t)
}

dta_dump_session <- function(dta, table_ref = NULL) {
  tables <- list()
  vindex <- list()
  vstore <- list()
  streamed <- list() # which saved tables were streamed from their files
  ns <- tryCatch(dta_dataset_names(dta), error = function(e) character(0))
  for (nm in ns) {
    ds <- tryCatch(dta@datasets[[nm]], error = function(e) NULL)
    if (is.null(ds)) next
    tb <- tryCatch(ds@tables, error = function(e) NULL)
    if (length(tb) > 0) {
      lazy <- names(tb)[!vapply(tb, inherits, logical(1), "Table")]
      streamed[[nm]] <- lazy
      tables[[nm]] <- lapply(stats::setNames(names(tb), names(tb)), function(tn) {
        t <- tb[[tn]]
        # check() reads a streamed matrix's header line from its file, which
        # is gone after a restore: restore reports such a table as not
        # restored.
        if (tn %in% lazy && dta_is_matrix_ds(ds)) {
          return(NULL)
        }
        # A table_ref that cannot write fails the dump: an autosave that
        # quietly left a table out would replace one that still has it.
        if (is.function(table_ref)) {
          table_ref(nm, tn, t)
        } else {
          tryCatch(as.data.frame(dta_table_in_memory(t)), error = function(e) NULL)
        }
      })
      vindex[[nm]] <- tryCatch(ds@validation_index, error = function(e) list()) %||% list()
      vstore[[nm]] <- tryCatch(ds@validation_store, error = function(e) list()) %||% list()
      # Clear in an order the S7 validator tolerates: index/store (<= tables)
      # first, then the tables themselves.
      ds@validation_index <- list()
      ds@validation_store <- list()
      ds@tables <- list()
      dta@datasets[[nm]] <- ds
    }
  }
  list(dta = dta, tables = tables, vindex = vindex, vstore = vstore, streamed = streamed)
}

# Rebuild a live DTA from dta_dump_session() output: re-materialize each saved
# data.frame as an arrow table and restore its validation index/store. A table
# that was streamed is streamed again, from its saved copy: that holds the
# columns as text, which check() converts only for a streamed table.
#
# `table_dir` is the only directory a table path in the dump may point into:
# the dump comes out of a file on disk, and a copied or planted one must not
# be able to read an arbitrary Arrow file the server can reach.
#
# `copy_dir` takes a copy of each streamed table's file. A streamed table reads
# its file at every check, and the autosave's own is deleted when the table is
# replaced or the autosave discarded, here or in a second tab.
dta_restore_session <- function(dump, table_dir = NULL, copy_dir = tempdir()) {
  if (is.null(dump)) {
    return(NULL)
  }
  dta <- dump$dta
  tables <- dump$tables %||% list()
  vindex <- dump$vindex %||% list()
  vstore <- dump$vstore %||% list()
  for (nm in names(tables)) {
    ds <- tryCatch(dta@datasets[[nm]], error = function(e) NULL)
    if (is.null(ds)) next
    lazy <- dump$streamed[[nm]]
    arrow_tbls <- Map(function(tn, df) {
      if (is.null(df)) {
        return(NULL)
      }
      tryCatch(
        # A path written by dta_table_store(); a data.frame from a dump taken
        # without a table_ref.
        if (is.character(df)) {
          if (is.null(table_dir) || !.dta_path_under(df, table_dir)) {
            return(NULL)
          }
          if (tn %in% lazy) {
            dir.create(copy_dir, recursive = TRUE, showWarnings = FALSE)
            own <- tempfile("restored-", tmpdir = copy_dir, fileext = ".arrow")
            if (!file.copy(df, own)) {
              return(NULL)
            }
            arrow::open_dataset(own, format = "arrow")
          } else {
            # mmap = FALSE: the table must not pin the file, which the store
            # deletes as soon as the table is replaced.
            arrow::read_ipc_file(df, as_data_frame = FALSE, mmap = FALSE)
          }
        } else if (!tn %in% lazy) {
          arrow::as_arrow_table(df)
        },
        error = function(e) NULL
      )
    }, names(tables[[nm]]), tables[[nm]])
    arrow_tbls <- arrow_tbls[!vapply(arrow_tbls, is.null, logical(1))]
    ds@tables <- arrow_tbls
    vi <- vindex[[nm]] %||% list()
    vs <- vstore[[nm]] %||% list()
    # Never let the index/store exceed the tables we actually rebuilt.
    if (length(names(arrow_tbls)) > 0) {
      vi <- vi[intersect(names(vi), names(arrow_tbls))]
      vs <- vs[intersect(names(vs), names(arrow_tbls))]
    } else {
      vi <- list()
      vs <- list()
    }
    ds@validation_index <- vi
    ds@validation_store <- vs
    dta@datasets[[nm]] <- ds
  }
  dta
}

# The datasets of which dta_restore_session() could not rebuild every saved
# table.
dta_restore_lost <- function(dump, dta) {
  as.character(Filter(
    function(nm) length(dta@datasets[[nm]]@tables) < length(dump$tables[[nm]]),
    names(dump$tables)
  ))
}

# What a snapshot is stamped with: restore reads back only a snapshot written
# by the version that is running.
dta_snapshot_version <- function() {
  as.character(utils::packageVersion("DTAtools"))
}

# The name the autosave slot is filed under. The browser's localStorage id is
# a bearer secret that any other content served from the same origin can read
# -- and on Posit Connect every published app, report and page shares one
# origin -- so whenever the platform authenticates the viewer the key is bound
# to that user too: a stolen id used while signed in as someone else names a
# different file, and restore_session re-checks the user stored inside it.
# Without authentication (session$user NULL) the id alone is all there is.
dta_session_key <- function(client_id, user = NULL) {
  if (is.null(user) || length(user) != 1L || is.na(user) || !nzchar(user)) {
    return(client_id)
  }
  rlang::hash(c(user, client_id))
}

# Write an autosave snapshot beside its final name and move it into place, so a
# write that dies half-way (a full disk, a killed worker) leaves the previous
# snapshot whole. The temporary file keeps the snapshot's name as its prefix:
# the retention sweep takes an orphaned one, and nothing reads it back.
dta_write_snapshot <- function(object, path) {
  tmp <- tempfile(paste0(basename(path), "."), tmpdir = dirname(path), fileext = ".tmp")
  on.exit(unlink(tmp), add = TRUE)
  saveRDS(object, tmp)
  # A write can lose its tail without an error (the flush at close, on a full
  # disk), so the file is read back before it may replace anything.
  if (!tryCatch(
    {
      readRDS(tmp)
      TRUE
    },
    error = function(e) FALSE
  )) {
    stop("The snapshot was not written completely.", call. = FALSE)
  }
  if (!isTRUE(file.rename(tmp, path))) {
    stop("The snapshot was written but could not be moved into place.", call. = FALSE)
  }
  invisible(path)
}

# Per-session writer for dta_dump_session(table_ref = ). Each bound table is
# written to `dir` ONCE, as an Arrow IPC file, and that file is re-used for as
# long as the same table object stays bound -- identical() on the R6 object is
# a reference comparison -- so an autosave that changed no data writes no data.
# A table that was replaced or unbound has its file deleted by the dump that
# no longer sees it.
#
# Superseded files are only queued by dump() and deleted by commit(), which
# the caller runs once the autosave that stops referring to them is safely on
# disk -- until then the previous autosave still points at them.
dta_table_store <- function(dir) {
  seen <- new.env(parent = emptyenv()) # "dataset\001table" -> list(obj, path)
  used <- character(0)
  stale <- character(0)
  ref <- function(ds, tn, t) {
    key <- paste(ds, tn, sep = "\001")
    used <<- c(used, key)
    hit <- seen[[key]]
    if (!is.null(hit) && identical(hit$obj, t) && file.exists(hit$path)) {
      return(hit$path)
    }
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    path <- tempfile("table-", tmpdir = dir, fileext = ".arrow")
    tryCatch(arrow::write_ipc_file(dta_table_in_memory(t), path), error = function(e) {
      unlink(path)
      stop(e)
    })
    if (!is.null(hit)) stale <<- c(stale, hit$path)
    seen[[key]] <- list(obj = t, path = path)
    path
  }
  list(
    dump = function(dta) {
      used <<- character(0)
      out <- dta_dump_session(dta, table_ref = ref)
      for (k in setdiff(ls(seen, all.names = TRUE), used)) {
        stale <<- c(stale, seen[[k]]$path)
        rm(list = k, envir = seen)
      }
      out
    },
    commit = function() {
      unlink(stale)
      stale <<- character(0)
      # The sweep ages files by mtime; the table files are written once, so
      # the directory is touched with every saved autosave to keep it as
      # fresh as the .rds that refers to it.
      if (dir.exists(dir)) Sys.setFileTime(dir, Sys.time())
      invisible(NULL)
    },
    # After a restore: the files the dump points at back the tables just
    # rebuilt from them, so the next autosave need not write them again.
    adopt = function(dta, dump) {
      for (nm in names(dump$tables)) {
        for (tn in names(dump$tables[[nm]])) {
          p <- dump$tables[[nm]][[tn]]
          t <- tryCatch(dta@datasets[[nm]]@tables[[tn]], error = function(e) NULL)
          if (is.character(p) && !is.null(t)) {
            seen[[paste(nm, tn, sep = "\001")]] <- list(obj = t, path = p)
          }
        }
      }
      invisible(NULL)
    },
    clear = function() {
      rm(list = ls(seen, all.names = TRUE), envir = seen)
      unlink(dir, recursive = TRUE, force = TRUE)
    }
  )
}

# ---- Retention of session files ---------------------------------------------
# Everything this app writes that carries a user's data -- the autosave slot
# and its table files, the staged copy of every upload, every export -- lives
# in tempdir() so that 'Restore previous session' can outlive a reload. None of
# it may outlive that purpose: dta_sweep_session_files() deletes whatever is
# older than the retention window, except paths a live session still owns.
# Each session registers what it owns here, keyed by session$token.
.dta_live_session_paths <- new.env(parent = emptyenv())

# Retention window in seconds, from DTATOOLS_SESSION_TTL_HOURS (default 24).
dta_session_ttl_seconds <- function() {
  h <- suppressWarnings(as.numeric(Sys.getenv("DTATOOLS_SESSION_TTL_HOURS", "")))
  if (length(h) != 1L || is.na(h) || h <= 0) h <- 24
  h * 3600
}

dta_sweep_session_files <- function(dir = tempdir(), ttl = dta_session_ttl_seconds(),
                                    keep = unlist(as.list(.dta_live_session_paths), use.names = FALSE),
                                    now = Sys.time(), package_copies = FALSE) {
  # The package's own copies (a transcoded file, an error spill) belong to
  # whichever object still streams from them, and this process cannot tell
  # which; they are swept only for a worker known to be dead. Inside a session
  # they sit in a dta_scratch_* directory, which is swept whole.
  prefixes <- c("dtatools_app_session_", "dta_upload_", "dta-export-", "dta_scratch_")
  if (isTRUE(package_copies)) prefixes <- c(prefixes, "dta_transcode_", "dta_error_spill_")
  paths <- list.files(dir,
    pattern = paste0("^(", paste(prefixes, collapse = "|"), ")"),
    full.names = TRUE, all.files = TRUE
  )
  norm <- function(p) normalizePath(p, winslash = "/", mustWork = FALSE)
  paths <- paths[!norm(paths) %in% norm(keep %||% character(0))]
  age <- as.numeric(difftime(now, file.mtime(paths), units = "secs"))
  old <- paths[!is.na(age) & age > ttl]
  unlink(old, recursive = TRUE, force = TRUE)
  invisible(old)
}

# The sweep above only sees the temp directory of the process that runs it, and
# a worker that is killed (or recycled, or loses its host) never runs it again:
# its temp directory, with the autosave, staged uploads and extractions in it,
# stays behind. So every worker that runs this app leaves a heartbeat file in
# its temp directory, touched when a session starts and hourly while one is
# open, and the sweep also visits the sibling temp directories (`Rtmp*` next to
# this one) that hold such a file. A sibling whose heartbeat is older than the
# retention window belongs to a worker that has not been serving a session for
# that long, and is swept like this process's own: whatever carries the app's
# prefixes and is older than the window goes; a directory left with nothing but
# the heartbeat goes too. A running process, or one the platform cannot tell
# about, is never touched, and neither are directories without the heartbeat.
dta_worker_heartbeat_name <- "dtatools_worker.heartbeat"

dta_worker_heartbeat <- function(dir = tempdir()) {
  f <- file.path(dir, dta_worker_heartbeat_name)
  if (file.exists(f)) {
    Sys.setFileTime(f, Sys.time())
  } else {
    writeLines(as.character(Sys.getpid()), f)
  }
  invisible(f)
}

# TRUE/FALSE when the platform can say whether process `pid` is running (a
# /proc file system), NA when it cannot.
dta_pid_alive <- function(pid) {
  pid <- suppressWarnings(as.integer(pid))
  if (length(pid) != 1L || is.na(pid) || !dir.exists("/proc/self")) {
    return(NA)
  }
  dir.exists(file.path("/proc", pid))
}

# How often a session refreshes the heartbeat: hourly, and at least four times
# per retention window, so a short window cannot outrun it.
dta_heartbeat_interval_ms <- function(ttl = dta_session_ttl_seconds()) {
  max(1, min(3600, ttl / 4)) * 1000
}

dta_sweep_dead_workers <- function(root = dirname(tempdir()), self = tempdir(),
                                   ttl = dta_session_ttl_seconds(), now = Sys.time(),
                                   alive = dta_pid_alive) {
  norm <- function(p) normalizePath(p, winslash = "/", mustWork = FALSE)
  dirs <- list.dirs(root, recursive = FALSE, full.names = TRUE)
  dirs <- dirs[grepl("^Rtmp", basename(dirs)) & norm(dirs) != norm(self)]
  swept <- character(0)
  for (d in dirs) {
    hb <- file.path(d, dta_worker_heartbeat_name)
    age <- as.numeric(difftime(now, file.mtime(hb), units = "secs"))
    if (!file.exists(hb) || is.na(age) || age <= ttl) next
    # A process that is still running is idle, not dead, and one the platform
    # cannot tell about (NA) may be too: only a positively dead one is swept.
    pid <- tryCatch(readLines(hb, n = 1L, warn = FALSE), error = function(e) NA_character_)
    if (!identical(alive(pid), FALSE)) next
    dta_sweep_session_files(dir = d, ttl = ttl, keep = character(0), now = now, package_copies = TRUE)
    if (!length(setdiff(list.files(d, all.files = TRUE, no.. = TRUE), dta_worker_heartbeat_name))) {
      unlink(d, recursive = TRUE, force = TRUE)
    }
    swept <- c(swept, d)
  }
  invisible(swept)
}

# Format the date/time suffix of an export file name as "%Y-%m-%d_%H-%M".
# Colons are illegal in Windows file names, so the clock uses a hyphen. A bare
# Date carries no clock, so it renders as midnight rather than silently
# borrowing the current time.
.dta_export_stamp <- function(when = Sys.time()) {
  if (inherits(when, "Date")) {
    when <- as.POSIXct(as.character(when), tz = "UTC")
  }
  format(when, "%Y-%m-%d_%H-%M")
}

# Build the stem of an exported document's file name: the DTA title, then the
# document version when one is set, then the date and time -- e.g.
# "Clinical_Data_Transfer-v0.2-2026-08-14_14-07". Kept in one place because the
# modal preview and the two export branches (markdown, Word) must agree -- the
# preview is a promise about the file the user is about to download.
dta_export_stem <- function(dta, when = Sys.time()) {
  stamp <- .dta_export_stamp(when)

  md <- tryCatch(DTAtools::metadata(dta), error = function(e) NULL)
  get_prop <- function(nm) {
    tryCatch(
      {
        if (is.null(md)) {
          return(NULL)
        }
        v <- as.character(S7::prop(md, nm))
        if (length(v) == 0) NULL else v[1]
      },
      error = function(e) NULL
    )
  }

  ttl <- get_prop("title")
  base <- if (!is.null(ttl) && !is.na(ttl) && nzchar(ttl)) {
    gsub("[^A-Za-z0-9]+", "_", ttl)
  } else {
    "DTA"
  }

  ver <- get_prop("version")
  if (is.null(ver) || is.na(ver) || !nzchar(ver)) {
    return(paste0(base, "_", stamp))
  }

  # Dots are kept so the version reads as authored ("v0.2", not "v0_2"); any
  # other separator a version may legitimately carry ("1.0 draft") is folded to
  # an underscore so the name stays file-system safe.
  ver_safe <- gsub("(^_+|_+$)", "", gsub("[^A-Za-z0-9.]+", "_", ver))
  if (!nzchar(ver_safe)) {
    return(paste0(base, "_", stamp))
  }

  paste0(base, "-v", ver_safe, "-", stamp)
}

# ---- Container deliveries ---------------------------------------------------
# A delivery is one drop that holds a .zip or .xpt (loose files next to them are
# routed with it): DTAtools::load_delivery() matches every file, and every file
# inside an archive, to the dataset entries that name it. The helpers below
# keep the app's limits, the extracted files on disk and the wording around
# that one call.

# The limits the app puts on what one load may inflate, for the call that sets
# them (options() with on.exit, never the R session). An operator's value for
# either option wins. `bytes_left` is the room the caller has for bytes written.
# Without them a gzip file the package judged only by size on disk -- a
# transport library read in place, a .csv.gz or .sas7bdat.gz read whole, a
# non-UTF-8 text copy -- runs under the package defaults (1e13 bytes: off).
dta_app_container_options <- function(bytes_left = Inf) {
  c(
    list(
      DTAtools.container_max_bytes = min(getOption("DTAtools.container_max_bytes", 1e10), bytes_left),
      DTAtools.container_max_member_bytes = getOption("DTAtools.container_max_member_bytes", 2e9)
    ),
    dta_scratch_options()
  )
}

# The directory the package writes its large working copies to for this
# session (the UTF-8 copy of a non-UTF-8 file, spilled error rows): one per
# session, named so that the retention sweep ages it out, and registered with
# the session's owned paths so that "Start over" deletes it and the sweep spares
# it while the session lives. Outside a session (tests, scripts) there is none
# and the package uses tempdir().
dta_session_scratch_path <- function(token, base = tempdir()) {
  file.path(base, paste0("dta_scratch_", substr(token, 1L, 16L)))
}

dta_scratch_options <- function() {
  token <- tryCatch(shiny::getDefaultReactiveDomain()$token, error = function(e) NULL)
  if (!is.character(token) || length(token) != 1L || !nzchar(token)) {
    return(list())
  }
  dir <- dta_session_scratch_path(token)
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  list(DTAtools.temp_dir = dir)
}

# Load a delivery into a copy of `dta`, under the app's own limits, for this
# call only: they are never set for the R session, so a run_dta_app() inside a
# user's session leaves its options alone. `bytes_left` is the session's room
# for extracted files, `held` the bytes of extracted files it already holds.
# `route` (named list: file name -> dataset id, or character(0) for "do not load")
# answers the files that match several datasets; `datasets` limits the delivery to
# those datasets. Both are passed on to load_delivery() as they are.
dta_load_delivery <- function(dta, paths, exdir, bytes_left, held = 0, route = NULL, datasets = NULL) {
  # TRUE when the session's remaining room, not the app's cap, is the byte
  # limit of this call AND the session holds extracted files it could free:
  # dta_app_reason() then names the remedy the user has. With nothing held (a
  # small session budget set by the administrator) neither remedy exists, so
  # the refusal names the administrator's limit instead.
  budget_limited <- held > 0 && bytes_left < getOption("DTAtools.container_max_bytes", 1e10)
  op <- options(c(list(cli.width = Inf), dta_app_container_options(bytes_left)))
  on.exit(options(op), add = TRUE)
  missing <- character(0)
  # A delivery that binds nothing aborts with its routing table attached; a
  # table with `ambiguous` rows is a question for the user, not a failure.
  failed_plan <- NULL
  rows_missing <- list()
  res <- dta_try(withCallingHandlers(
    DTAtools::load_delivery(dta,
      files = paths, exdir = exdir, on_error = "skip",
      route = route, datasets = datasets
    ),
    warning = function(w) {
      if (inherits(w, "dta_xpt_rows_missing")) rows_missing <<- c(rows_missing, list(w))
      if (inherits(w, c("dta_delivery_refused", "dta_xpt_rows_missing"))) invokeRestart("muffleWarning")
    },
    message = function(m) {
      if (inherits(m, "dta_delivery_summary")) missing <<- m$missing %||% character(0)
      if (inherits(m, c("dta_delivery_summary", "dta_sas7bdat_in_memory"))) invokeRestart("muffleMessage")
    },
    dta_delivery_nothing_loaded = function(e) failed_plan <<- e$plan
  ))
  res$plan <- failed_plan
  res$missing <- missing
  res$rows_missing <- if (isTRUE(res$ok)) {
    dta_delivery_warnings(rows_missing, attr(res$value, "last_delivery"))
  } else {
    character(0)
  }
  res$budget_limited <- budget_limited
  res
}

# The messages of warnings about delivered files, each file named as a refusal
# of load_delivery() names it: with what it arrived in ("sdtm.zip > ae.xpt").
dta_delivery_warnings <- function(warnings, plan) {
  norm <- function(p) normalizePath(as.character(p), winslash = "/", mustWork = FALSE)
  # unique(): a file bound to two datasets is read, and warns, once for each.
  unique(vapply(warnings, function(w) {
    msg <- conditionMessage(w)
    row <- which(plan$status == "loaded" & norm(plan$path) == norm(w$path))
    if (!length(row) || is.na(plan$container[row[1]])) {
      return(msg)
    }
    sub(basename(w$path), paste(plan$container[row[1]], plan$name[row[1]], sep = " > "), msg, fixed = TRUE)
  }, character(1)))
}

# The most bytes of extracted deliveries one session may hold, from the
# environment variable DTATOOLS_SESSION_DELIVERY_BYTES (default 2e10). A value
# that is not a positive number, 0 included, means the default.
dta_session_delivery_budget <- function() {
  b <- suppressWarnings(as.numeric(Sys.getenv("DTATOOLS_SESSION_DELIVERY_BYTES", "2e10")))
  if (is.na(b) || b <= 0) 2e10 else b
}

# Bytes of every file below those of `dirs` that are delivery directories
# ("dta_upload_delivery_*"); staged uploads ("dta_upload_<random>") do not
# count. Called after dta_delivery_cleanup(), it counts exactly the files the
# upload records name. na.rm: a file deleted between listing and sizing must
# not turn the budget into NA.
dta_session_delivery_bytes <- function(dirs) {
  dirs <- dirs[startsWith(basename(dirs), "dta_upload_delivery_")]
  files <- list.files(dirs, recursive = TRUE, full.names = TRUE, all.files = TRUE)
  sum(file.size(files), na.rm = TRUE)
}

# `paths` without those another live session (any token but `token`) owns.
dta_not_owned_elsewhere <- function(paths, token) {
  others <- as.list(.dta_live_session_paths)
  others <- unlist(others[setdiff(names(others), token)], use.names = FALSE)
  norm <- function(p) normalizePath(as.character(p), winslash = "/", mustWork = FALSE)
  paths[!norm(paths) %in% norm(others)]
}

# Deletes every file under the session's delivery directories that no upload
# record names as its `path`, then every delivery directory left without a
# file. The unit of bookkeeping is the bound file, not the delivery directory:
# one delivery can fill several datasets, and removing or discarding the files
# of one of them must free exactly those files. On Windows a file an Arrow scan
# still holds is not deleted; the 24-hour sweep is the fallback.
dta_delivery_cleanup <- function(dirs, uploads, token = shiny::getDefaultReactiveDomain()$token) {
  dirs <- dirs[startsWith(basename(dirs), "dta_upload_delivery_")]
  # A second tab that restored the autosave owns the same directory and may
  # still read its files; whichever session ends or frees files first must not
  # delete them. The last owner (or the 24-hour sweep) frees the directory.
  dirs <- dta_not_owned_elsewhere(dirs, token)
  paths <- unlist(lapply(unlist(uploads, recursive = FALSE), `[[`, "path"), use.names = FALSE)
  keep <- normalizePath(as.character(paths), winslash = "/", mustWork = FALSE)
  files <- list.files(dirs, recursive = TRUE, full.names = TRUE, all.files = TRUE)
  unlink(files[!normalizePath(files, winslash = "/", mustWork = FALSE) %in% keep])
  for (d in dirs) {
    if (!length(list.files(d, recursive = TRUE, all.files = TRUE))) unlink(d, recursive = TRUE)
  }
  invisible()
}

# The staging directories ("dta_upload_<random>" directly below `base`) of the
# loose uploads the records name as their `path`. As in dta_delivery_roots(), a
# record naming anything else (a forged session file) yields nothing.
dta_staged_dirs <- function(uploads, base = tempdir()) {
  paths <- unlist(lapply(unlist(uploads, recursive = FALSE), `[[`, "path"), use.names = FALSE)
  paths <- as.character(paths)
  paths <- paths[!is.na(paths) & nzchar(paths)]
  norm <- function(p) normalizePath(p, winslash = "/", mustWork = FALSE)
  dirs <- unique(dirname(norm(paths)))
  staged <- startsWith(basename(dirs), "dta_upload_") &
    !startsWith(basename(dirs), "dta_upload_delivery_")
  dirs[staged & dirname(dirs) == norm(base)]
}

# The delivery directories ("dta_upload_delivery_*" directly below `base`) that
# the `path` of an upload record lies under. A restored session re-reads files
# from them, so it must own them again: the 24-hour sweep spares what a live
# session owns, and cleanup and the budget only look at owned directories. A
# record naming a path anywhere else (a staged upload, a forged session file)
# yields nothing.
dta_delivery_roots <- function(uploads, base = tempdir()) {
  paths <- unlist(lapply(unlist(uploads, recursive = FALSE), `[[`, "path"), use.names = FALSE)
  paths <- as.character(paths)
  paths <- paths[!is.na(paths) & nzchar(paths)]
  norm <- function(p) normalizePath(p, winslash = "/", mustWork = FALSE)
  roots <- vapply(norm(paths), function(p) {
    while (!startsWith(basename(p), "dta_upload_delivery_") && dirname(p) != p) p <- dirname(p)
    p
  }, character(1), USE.NAMES = FALSE)
  roots <- roots[startsWith(basename(roots), "dta_upload_delivery_") & dirname(roots) == norm(base)]
  unique(roots)
}

# The rows of a delivery plan that would replace a table already loaded:
# data frame with the columns `dataset` and `item`, zero rows when none.
dta_delivery_replaced <- function(dta, plan) {
  loaded <- plan[plan$status == "loaded", , drop = FALSE]
  hit <- vapply(seq_len(nrow(loaded)), function(i) {
    loaded$item[i] %in% dta_dataset_table_names(dta_get_dataset(dta, loaded$dataset[i]))
  }, logical(1))
  data.frame(dataset = loaded$dataset[hit], item = loaded$item[hit], stringsAsFactors = FALSE)
}

# Datasets whose slots hold more files than their entry declares as a maximum,
# as "ae (3 files, at most 1)". load_delivery() routes every file by design and
# check() reports the excess; the delivery note says so up front.
dta_slots_over_max <- function(dta, uploads) {
  out <- character(0)
  for (k in names(uploads)) {
    id <- sub("\\|\\|.*$", "", k)
    hi <- suppressWarnings(as.integer(sub("^.*\\|\\|", "", k)))
    h <- tryCatch(dta_handlers(dta_get_dataset(dta, id))[[hi]], error = function(e) NULL)
    mx <- if (is.null(h)) NA_real_ else handler_max(h)
    n <- length(uploads[[k]])
    if (!is.na(mx) && n > mx) out <- c(out, sprintf("%s (%d files, at most %d)", id, n, as.integer(mx)))
  }
  out
}

# The one notification a committed delivery shows, as list(type, text). Plain
# text: Shiny escapes it.
dta_delivery_note <- function(plan, n_replaced = 0L, missing = character(0), budget_limited = FALSE,
                              over = character(0)) {
  cap <- function(v, sep = ", ") {
    if (length(v) > 5) paste0(paste(v[1:5], collapse = sep), ", and ", length(v) - 5, " more") else paste(v, collapse = sep)
  }
  why <- function(rows) {
    paste0(rows$name, " (", vapply(rows$reason, dta_app_reason, character(1), budget_limited = budget_limited, USE.NAMES = FALSE), ")")
  }
  # A plan from before the routing columns (or a hand-made one) lacks them: the
  # rows are then read as having none of what they describe.
  if (!"conformant" %in% names(plan)) plan$conformant <- rep(NA, nrow(plan))
  loaded <- plan[plan$status == "loaded", , drop = FALSE]
  text <- sprintf(
    "%s: loaded %d file(s) into %d dataset(s)",
    paste(unique(plan$delivered), collapse = ", "), nrow(loaded), length(unique(loaded$dataset))
  )
  if (n_replaced > 0) text <- paste0(text, sprintf(" (%d replaced)", n_replaced))
  text <- paste0(text, ".")
  if (length(missing) > 0) text <- paste0(text, " Not in the delivery: ", cap(missing), ".")
  unused <- plan[plan$status == "unused", , drop = FALSE]
  # A file the route sent to no dataset was left out because the user chose so:
  # it is listed with the files not loaded, not as "Not used".
  unrouted <- !is.na(unused$reason) & unused$reason == "route sends it to no dataset"
  chosen_none <- unused$name[unrouted]
  unused <- unused[!unrouted, , drop = FALSE]
  if (nrow(unused) > 0) {
    shown <- ifelse(
      is.na(unused$reason) | unused$reason == "matches no file entry of the specification",
      unused$name, paste0(unused$name, " (", unused$reason, ")")
    )
    text <- paste0(text, " Not used: ", cap(shown), ".")
  }
  # Matches several datasets and the user chose none of them (or the call
  # carried no answer): the file was not loaded.
  ambiguous <- plan[plan$status == "ambiguous", , drop = FALSE]
  not_chosen <- unique(c(ambiguous$name, chosen_none))
  if (length(not_chosen) > 0) {
    text <- paste0(text, " Not loaded (no dataset chosen): ", cap(not_chosen), ".")
  }
  # Loaded, but not inside the container its entry requires; the finding is on
  # the document (check() reports it).
  misfit <- loaded[!is.na(loaded$conformant) & !loaded$conformant, , drop = FALSE]
  if (nrow(misfit) > 0) {
    text <- paste0(text, " Not inside its required container: ", cap(unique(misfit$name)), ".")
  }
  refused <- plan[plan$status == "refused", , drop = FALSE]
  if (nrow(refused) > 0) text <- paste0(text, " Refused: ", cap(why(refused), "; "), ".")
  # An archive bound as a file whose contents could not be opened (skip mode):
  # the file loaded, nothing inside it was checked.
  failed <- plan[plan$status == "opened" & !is.na(plan$reason), , drop = FALSE]
  failed$reason <- sub("^could not be opened: ", "", failed$reason)
  if (nrow(failed) > 0) text <- paste0(text, " Could not open: ", cap(why(failed), "; "), ".")
  # A deliverable archive kept closed because a `type: any` entry takes it as
  # one file: loaded, its contents unchecked.
  kept <- unique(loaded$name[!is.na(loaded$reason) & startsWith(loaded$reason, "kept as one file")])
  if (length(kept) > 0) {
    text <- paste0(text, " Kept closed: ", cap(kept), " (a deliverable; to have its files checked, name it as the container of their entries).")
  }
  if (length(over) > 0) text <- paste0(text, " More files than a slot accepts: ", cap(over), ".")
  text <- paste0(text, " Run Check to validate.")
  list(
    type = if (nrow(refused) + nrow(failed) + nrow(ambiguous) + nrow(misfit) + length(over) > 0) "warning" else "message",
    text = text
  )
}

# The one place a package message that names an R option is turned into app
# wording. It rewrites only the phrases that name an option, so everything else
# (file names, the sizes, the other reasons of a failed delivery) is kept. cli
# wraps long lines, so a phrase may span a line break: the text is judged as one
# line.
dta_app_reason <- function(text, budget_limited = FALSE) {
  if (!grepl("DTAtools.container_", text, fixed = TRUE)) {
    return(text)
  }
  app <- "it is larger than this application accepts; deliver it in smaller parts or ask the application's administrator to raise the limit."
  # The byte limit is the session's remaining room when that is the smaller one.
  room <- if (budget_limited) {
    "it is larger than the room this session has left for extracted deliveries; remove or discard files loaded from a delivery and drop again, or use Start over."
  } else {
    app
  }
  text <- gsub("\\s+", " ", text)
  # The R hint goes, with its bullet symbol.
  text <- gsub("\\S+ Raise the limit with `options\\(.*?\\)` in R if this delivery is genuine\\.", "", text, perl = TRUE)
  text <- gsub("it exceeds `DTAtools.container_max_bytes`.", room, text, fixed = TRUE)
  # One file over the cap cannot be delivered "in smaller parts".
  text <- gsub(
    "it exceeds `DTAtools.container_max_member_bytes`.",
    "it is larger than this application accepts for one file; load it in R with load_delivery(), or ask the application's administrator to raise the limit.",
    text,
    fixed = TRUE
  )
  # More entries than the cap: smaller parts do cure it, but it is not a size.
  text <- gsub(
    "it exceeds `DTAtools.container_max_members`.",
    "it holds more files than this application accepts; deliver it in smaller parts or ask the application's administrator to raise the limit.",
    text,
    fixed = TRUE
  )
  # Smaller parts do not cure a compression ratio.
  text <- gsub(
    "it exceeds `DTAtools.container_max_ratio`.",
    "it is compressed far more than any genuine delivery and is refused as unsafe.",
    text,
    fixed = TRUE
  )
  text <- gsub("it exceeds `DTAtools\\.container_[a-z_]+`\\.", app, text)
  # The routing's own reason for a member over the cap.
  text <- gsub("than DTAtools\\.container_[a-z_]+ \\(([^)]*)\\)", "than this application accepts (\\1 bytes)", text)
  trimws(text)
}

# `uploads` without the records whose table or file `dta` does not have bound.
dta_bound_uploads <- function(dta, uploads) {
  for (key in names(uploads)) {
    bound <- dta_dataset_table_names(dta_get_dataset(dta, sub("\\|\\|.*$", "", key)))
    uploads[[key]] <- Filter(function(r) isTRUE(r$table %in% bound), uploads[[key]])
  }
  uploads
}

# The elements of `uploads` whose key's dataset is a file dataset of `dta`. Only
# those extracted files outlive a session: "Restore previous session" re-reads
# file datasets from their files, while tables come back from the autosave's
# own copies.
dta_file_dataset_uploads <- function(dta, uploads) {
  keys <- names(uploads) %||% character(0)
  is_file <- vapply(keys, function(k) {
    id <- sub("\\|\\|.*$", "", k)
    identical(tryCatch(dta_get_dataset(dta, id)@type, error = function(e) NA), "file")
  }, logical(1), USE.NAMES = FALSE)
  uploads[is_file]
}
