# -----------------------------------------------------------------------------
# The diff engine, and the three-way rebase built on top of it.
#
# "Rebase" here means: a DTA was created from template T@1.0, T has since
# gained a 1.1, and the document's author wants to move onto 1.1 WITHOUT
# discarding whatever they themselves edited by hand since creation. That
# needs three documents, not two:
#
#   ancestor   what T@1.0 would produce with the selections read back from the
#              document (rebase_derive_selections()) -- its starting point,
#              reconstructed rather than kept around as a copy.
#   current    the document as it stands today (ancestor + every hand edit).
#   target     what T@1.1 would produce with the SAME selections.
#
# A key that differs between ancestor and current is a USER edit. A key that
# differs between ancestor and target is a TEMPLATE edit. Comparing all three
# is what tells "the template moved this field" apart from "the user moved
# this field" -- a plain two-way diff (current vs. target) cannot, because it
# has no way to know which of the two documents is the one that changed.
#
# This file provides:
#   dta_metadata_leaves() / dta_dataset_leaves()   flatten a DTA's metadata/
#                                                   datasets to dotted-path
#                                                   leaves, the unit both the
#                                                   diff and the rebase work
#                                                   in.
#   dta_diff()                                     a plain two-way diff over
#                                                   those leaves (added/
#                                                   removed/changed).
#   materialise_template()                         rebuilds the DTA a
#                                                   template ref WOULD
#                                                   produce -- how ancestor
#                                                   and target are obtained.
#   dta_template_provenance()                      reads back the
#                                                   metadata.template record
#                                                   template_provenance()
#                                                   (template_create.R)
#                                                   wrote.
#   rebase_plan() / rebase_apply()                 the three-way classifier
#                                                   and the (metadata-only)
#                                                   writer that acts on it.
#
# `%||%`, `dta_try()`, `list_get_path()`/`list_set_path()`,
# `apply_template_metadata_path()`, `template_provenance()`,
# `load_template_definition()`, `create_dta_from_template()`,
# `dta_metadata_machine_fields()`, `dta_dataset_names()`, `dta_get_dataset()`,
# `dta_dataset_to_list()`, `dta_template_index_cached()` and
# `load_template_definition()`'s own resolver are all bound elsewhere in the
# app helper environment (utils_dta.R, template_core.R, template_create.R,
# template_index.R) -- none of it is redefined here, same convention every
# other template file in this directory follows.
#
# Dataset-level rebase is explicitly OUT OF SCOPE for rebase_apply(): only
# metadata is three-way classified and written. dta_diff() still reports
# dataset-level differences in full (so a user reviewing a rebase can SEE
# that a dataset changed), and rebase_plan() carries that comparison on the
# plan as `dataset_changes`, flagged `datasets_reportable_only = TRUE` so a
# caller cannot mistake "reported" for "applied".
# -----------------------------------------------------------------------------

# ---- Flattening: DTA structure -> dotted-path leaves ------------------------

# Recursively flatten a (possibly nested) list to dotted-path leaves.
#
# A LIST is walked one level at a time: a NAMED list contributes its own
# names as the next path segment; a list with no names (or with any blank
# name) is treated as an ARRAY and contributes 1-based positions instead --
# this is what turns `version_history[[1]]$version` into the dotted key
# "version_history.1.version".
#
# Anything that is NOT a list (character, numeric, logical, Date, or an
# atomic vector of length > 1) is a LEAF, stored as-is -- not stringified
# here. Keeping the raw value is what lets rebase_plan()'s three-way compare
# use identical() directly (a Date, or a multi-value character vector,
# compares correctly that way); stringifying is display-only and happens at
# the point something is written into a data frame (see
# dta_diff_display_value()), never before.
#
# A NULL leaf (an unset scalar property, e.g. metadata$header when nothing
# set it) is dropped rather than stored: "key absent" and "key present with
# value NULL" would otherwise be indistinguishable from a caller's
# perspective, and "absent" is the only one of the two that ever actually
# occurs on a real DTAMetaData/DTADataSet (as.list()/dta_dataset_to_list()
# both already omit anything they consider empty -- this guard is what keeps
# that contract intact through the recursion, for any value that reaches
# here as an explicit NULL some other way).
.dta_leaf_flatten <- function(x, prefix = NULL) {
  out <- list()
  if (is.null(x)) {
    return(out)
  }
  if (!is.list(x)) {
    if (is.null(prefix) || !nzchar(prefix)) {
      # A bare non-list value with no path to hang it on cannot occur from a
      # real call (every caller here starts from a named top-level list or a
      # column dict), but returning nothing rather than guessing a key keeps
      # this function total instead of assuming its own callers' shapes.
      return(out)
    }
    out[[prefix]] <- x
    return(out)
  }
  if (length(x) == 0) {
    return(out)
  }

  nms <- names(x)
  named <- !is.null(nms) && all(nzchar(nms))
  for (i in seq_along(x)) {
    seg <- if (named) nms[[i]] else as.character(i)
    key <- if (is.null(prefix) || !nzchar(prefix)) seg else paste(prefix, seg, sep = ".")
    out <- c(out, .dta_leaf_flatten(x[[i]], key))
  }
  out
}

# Flatten a DTAMetaData to a named, dotted-path-keyed list of leaf values.
#
# Built from as.list(md) (R/DTAMetaData-helpers.R) -- the ONE canonical
# metadata -> list mapping -- rather than walking @properties by hand, so
# this automatically follows whatever that method decides to include/rename/
# reshape, instead of drifting from it over time.
#
# dta_metadata_machine_fields() (import_issues, template, dtatools_version) are stripped at the
# TOP level before any recursion: provenance is not user content, and must
# never surface as a leaf a rebase could classify as changed/conflicting --
# a document's OWN @template is rewritten by rebase_apply() itself (see
# below), never diffed as if it were a fact about the document's subject
# matter.
#
# Sections are ONE ordered collection value. Flattening their title/text
# records would miss order-only changes and create invalid intermediate
# records when a rebase adds or removes a section. Comparing the whole list
# preserves order and requires an explicit current/target collection choice
# on conflict; ordinary template inheritance still merges named clauses.
dta_metadata_leaves <- function(md) {
  lst <- as.list(md)
  lst <- lst[!(names(lst) %in% dta_metadata_machine_fields())]
  sections <- lst$sections
  lst$sections <- NULL
  leaves <- .dta_leaf_flatten(lst)
  if (length(sections) > 0) {
    leaves$sections <- sections
  }
  leaves
}

# Flatten every dataset of a DTA to dotted-path leaves.
#
# Two shapes, by design:
#   "<dataset>.<field>"                      every non-column field of
#                                             dta_dataset_to_list()'s output
#                                             (name/type/description/
#                                             template_source/
#                                             template_version/
#                                             template_date/files/rules),
#                                             flattened generically.
#   "<dataset>.columns.<COLUMN_ID>.<field>"  each column, keyed by its OWN
#                                             `id`, never by its position in
#                                             the list (`row_labels` instead
#                                             of `columns` for a matrix).
#
# Keying columns by id (not position) is the whole point: dta_column_to_list()
# always includes `id`, so build the key from THAT rather than from the
# column's index. A positional key would report every column after an
# inserted one as "changed" (it moved from slot i to i+1), burying whatever
# the real edit was under a wall of false positives -- see the column-
# insertion-stability test in tests/testthat/test-shinyapp-template-
# rebase.R.
#
# A column with no `id` (should not occur -- DTAColumnSpec requires one) is
# skipped rather than falling back to a positional key: a fallback here would
# silently reintroduce the exact bug this function exists to avoid, for
# whichever column happens to be missing one.
dta_dataset_leaves <- function(dta) {
  out <- list()
  for (nm in dta_dataset_names(dta)) {
    ds <- dta_get_dataset(dta, nm)
    # An entry's OWN container reference, resolved to its file name (`none` as
    # `none`), the default container NOT applied: ticking the default would
    # otherwise mark every dataset changed, and an implied container made
    # explicit (file name -> id) is no change at all.
    lst <- dta_dataset_to_list(ds, dta, apply_default = FALSE)

    # A matrix keeps its row labels under `row_labels`; keyed by id the same way.
    key <- dta_dataset_spec_key(lst)
    cols <- lst[[key]]
    lst[[key]] <- NULL
    out <- c(out, .dta_leaf_flatten(lst, nm))

    for (col in cols) {
      cid <- as.character(col$id %||% "")
      if (!nzchar(cid)) {
        next
      }
      col$id <- NULL
      out <- c(out, .dta_leaf_flatten(col, paste(nm, key, cid, sep = ".")))
    }
  }
  out
}

# The document's explicit containers as leaves keyed by id:
# "<id>.filename", "<id>.description" and "<id>.default" (each when set).
dta_container_leaves <- function(dta) {
  out <- stats::setNames(list(), character(0))
  for (ct in .ctr_list(dta)) {
    out[[paste0(ct@id, ".filename")]] <- ct@filename
    if (!is.null(ct@description)) out[[paste0(ct@id, ".description")]] <- ct@description
    # Only when set: an unset flag is the default, and a leaf for it would make
    # every new container two changes.
    if (isTRUE(ct@default)) out[[paste0(ct@id, ".default")]] <- TRUE
  }
  out
}

# ---- Rendering a leaf value for display -------------------------------------

# Collapse one leaf value into a single, stable display string for a diff
# data frame cell -- NEVER via print()/dput(), which are for a console, not a
# value a user or a test is meant to read back.
#
# A leaf is normally already a scalar (see .dta_leaf_flatten()'s own
# contract), but a column's `values`/`examples` fields are exactly the kind
# of atomic vector of length > 1 that reaches here in practice (e.g. a
# column's declared value set); a bare Date needs ISO formatting rather than
# its internal numeric-days representation. A list-valued leaf (the ordered
# sections collection) is displayed as YAML in its declared order.
dta_diff_display_value <- function(x) {
  if (is.null(x) || length(x) == 0) {
    return(NA_character_)
  }
  if (inherits(x, "Date")) {
    return(format(x, "%Y-%m-%d"))
  }
  if (is.list(x)) {
    txt <- yaml::as.yaml(x, line.sep = "\n")
    return(paste(trimws(strsplit(txt, "\n", fixed = TRUE)[[1]]), collapse = "; "))
  }
  if (length(x) > 1) {
    return(paste(as.character(x), collapse = ", "))
  }
  as.character(x)
}

# ---- Two-way diff over a pair of leaf maps -----------------------------------

# The empty frame dta_diff_two_way() promises, shared by every early-return so
# a zero-difference comparison is never NULL.
.dta_diff_empty_change_frame <- function() {
  data.frame(
    key = character(0), change = character(0),
    from = character(0), to = character(0),
    stringsAsFactors = FALSE
  )
}

# Plain two-way diff of two leaf maps (as produced by dta_metadata_leaves()/
# dta_dataset_leaves()): every key in either map is classified "added"
# (right only), "removed" (left only) or "changed" (both, different values);
# a key present and identical(...) on both sides is OMITTED -- the "diff"
# only ever lists what actually differs.
#
# Sorted with method = "radix": this machine collates under German, CI does
# not, and a diff whose row order depends on which machine produced it would
# be a needless, previously-bitten difference (see the locale-collation
# lesson elsewhere in this codebase's history).
#
# as.character(): an empty leaf map has NULL names, so two of them union to
# NULL, which sort(method = "radix") rejects ("not a vector").
dta_diff_two_way <- function(a_leaves, b_leaves) {
  keys <- sort(as.character(union(names(a_leaves), names(b_leaves))), method = "radix")

  rows <- list()
  for (k in keys) {
    has_a <- k %in% names(a_leaves)
    has_b <- k %in% names(b_leaves)

    if (has_a && has_b) {
      if (identical(a_leaves[[k]], b_leaves[[k]])) {
        next
      }
      rows[[length(rows) + 1L]] <- data.frame(
        key = k, change = "changed",
        from = dta_diff_display_value(a_leaves[[k]]),
        to = dta_diff_display_value(b_leaves[[k]]),
        stringsAsFactors = FALSE
      )
    } else if (has_a) {
      rows[[length(rows) + 1L]] <- data.frame(
        key = k, change = "removed",
        from = dta_diff_display_value(a_leaves[[k]]), to = NA_character_,
        stringsAsFactors = FALSE
      )
    } else {
      rows[[length(rows) + 1L]] <- data.frame(
        key = k, change = "added",
        from = NA_character_, to = dta_diff_display_value(b_leaves[[k]]),
        stringsAsFactors = FALSE
      )
    }
  }

  if (length(rows) == 0) {
    return(.dta_diff_empty_change_frame())
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

# The full diff between two DTAs: metadata, container and dataset leaves,
# compared independently (a document can differ in any of them).
dta_diff <- function(a, b) {
  containers <- dta_diff_two_way(dta_container_leaves(a), dta_container_leaves(b))
  # Leaves are compared by container id (a rename keeps its identity), but a
  # change is named by the file name the user sees: the new one, else the old.
  fns <- function(dta) vapply(.ctr_list(dta), function(ct) ct@filename, character(1))
  fa <- fns(a)
  fb <- fns(b)
  fa[names(fb)] <- fb
  id <- sub("[.](filename|description|default)$", "", containers$key)
  prop <- substring(containers$key, nchar(id) + 2L)
  if (nrow(containers) > 0) containers$key <- paste0(ifelse(id %in% names(fa), fa[id], id), ".", prop)
  list(
    metadata = dta_diff_two_way(
      dta_metadata_leaves(DTAtools::metadata(a)),
      dta_metadata_leaves(DTAtools::metadata(b))
    ),
    containers = containers,
    datasets = dta_diff_two_way(
      dta_dataset_leaves(a),
      dta_dataset_leaves(b)
    )
  )
}

# ---- Rebuilding a template's own output --------------------------------------

# The option answers to rebuild ancestor and target with. A document records
# none (template_provenance() leaves them out of the YAML), so they are read
# back from the document itself: each option that writes one metadata field
# takes that field's CURRENT value, and a value-keyed option the key its
# effects still match (rebase_option_answer()). Ancestor and target then both
# carry the document's own value there, so the field classifies as unchanged
# and the author's answer survives the rebase. An option whose answer cannot be
# told falls back to its default. The variant comes from the recorded
# `variant` block.
rebase_derive_selections <- function(current, prov, defs) {
  md <- as.list(DTAtools::metadata(current))
  variant <- prov$variant
  variant_sel <- list()
  if (!is.null(variant$id) && !is.null(variant$value)) {
    variant_sel[[as.character(variant$id)]] <- variant$value
  }
  out <- list()
  for (def in defs) {
    if (is.null(def)) next
    # A variant choice can add or override options, so read the options of
    # the variant this document was built with, not the unresolved family.
    if (!is.null(def$variants)) {
      def <- tryCatch(resolve_template_variant(def, variant_sel), error = function(e) def)
    }
    for (opt in def$options %||% list()) {
      oid <- as.character(opt$id %||% "")
      if (!nzchar(oid) || oid %in% names(out)) next
      v <- rebase_option_answer(opt, md)
      if (!is.null(v)) out[[oid]] <- v
    }
  }
  c(out, variant_sel)
}

# One option's answer, read back from the document's metadata list `md`, or
# NULL when it cannot be told (the option then falls back to its default).
#
# A single-path option (`target:` or a `__selection__` effect) answers with the
# field's current scalar value. An option whose `effects:` are keyed by value
# (`yes:`/`no:`, or one key per choice) answers with the key whose every
# checkable operation the document still matches -- the inverse of
# collect_option_effects().
rebase_option_answer <- function(opt, md) {
  doc_value <- function(path) {
    keys <- strsplit(as.character(path %||% ""), ".", fixed = TRUE)[[1]]
    if (length(keys) < 2 || !identical(keys[[1]], "metadata")) {
      return(NULL)
    }
    list_get_path(md, keys[-1])
  }
  path <- dta_template_option_path(opt)
  if (nzchar(path)) {
    v <- doc_value(path)
    if (is.atomic(v) && length(v) == 1L && !is.na(v)) {
      return(v)
    }
    return(NULL)
  }

  eff <- opt[["effects"]] %||% list()
  for (k in setdiff(names(eff), c("", "__selection__", "path", "set", "value"))) {
    ops <- eff[[k]]
    if (!is.list(ops)) next
    if (!is.null(ops$path) || !is.null(ops$set)) ops <- list(ops)
    checked <- 0L
    matches <- TRUE
    for (op in ops) {
      pairs <- if (is.list(op$set)) op$set else stats::setNames(list(op$value), as.character(op$path %||% ""))
      for (p in names(pairs)) {
        want <- pairs[[p]]
        if (is.character(want) && identical(want, "__selection__")) next
        got <- doc_value(p)
        if (is.null(got) && !grepl("^metadata\\.", p)) next # not a metadata field: cannot check
        checked <- checked + 1L
        if (!identical(as.character(unlist(got)), as.character(unlist(want)))) matches <- FALSE
      }
    }
    if (checked > 0L && matches) {
      if (identical(tolower(as.character(opt$type %||% "")), "boolean")) {
        if (k %in% c("TRUE", "yes", "true", "1")) {
          return(TRUE)
        }
        if (k %in% c("FALSE", "no", "false", "0")) {
          return(FALSE)
        }
      }
      return(k)
    }
  }
  NULL
}

# Rebuild the DTA that `ref` ("id", "id@version" or "id@latest") WOULD
# produce, given `selections` and `index` -- i.e. load_template_definition()
# followed by create_dta_from_template(), exactly the pair every "Create new
# from template" flow already calls, just without a Shiny session around it.
#
# This is how rebase_plan() reconstructs the ancestor (from the recorded
# version and rebase_derive_selections()) and the target (from
# the version being rebased TO, with the SAME selections) -- both are, by
# definition, "what this template ref would build", nothing more specific
# than that.
#
# `carry_over` is accepted and threaded straight through to
# create_dta_from_template() for symmetry with that function's own contract
# and for any FUTURE caller that wants a materialised template merged with an
# ancestor's carried-over fields; rebase_plan() itself always calls this with
# no carry-over, because ancestor/target reconstruction must reproduce
# exactly what the template alone would build, not a document blended with
# something else.
materialise_template <- function(ref, index, selections, carry_over = NULL, study_fallback = NULL) {
  dta_try({
    loaded <- load_template_definition(ref, index = index)
    if (!isTRUE(loaded$ok)) {
      stop(loaded$error)
    }

    built <- create_dta_from_template(
      loaded$value$def, loaded$value$path,
      selections = selections %||% list(),
      index = index,
      carry_over = carry_over,
      study_fallback = study_fallback,
      # Slots that must be filled are filled the way validate_template() fills
      # them: a vocabulary slot's `min:` from the head of its terms, a required
      # party slot with the first suitable profile. rebase_plan() keeps what the
      # party stand-in wrote out of the plan (dta_template_required_party_
      # prefixes()); the vocabulary one only ever reaches a dataset, which a
      # rebase never writes.
      vocab_selections = template_history_vocab_selections(loaded$value$def, index),
      party_selections = dta_template_party_dry_selections(loaded$value$def, index)
    )
    if (!isTRUE(built$ok)) {
      stop(built$error)
    }

    built$value
  })
}

# The metadata.template provenance record template_provenance()
# (template_create.R) wrote onto `dta`, or NULL when it never was: a document
# created before this feature, or created without going through a template at
# all, carries an empty @template (its declared default) and has no ancestor
# to rebase from.
#
# Every field access below guards for a partial record (a hand-edited
# document, or one written by a future/older version of this feature) rather
# than assuming the shape template_provenance() currently produces --
# rebase_plan() is what turns "partial" into a named, specific error; this
# function's job is only to hand back whatever is actually there.
dta_template_provenance <- function(dta) {
  md <- tryCatch(DTAtools::metadata(dta), error = function(e) NULL)
  if (is.null(md)) {
    return(NULL)
  }
  prov <- tryCatch(S7::prop(md, "template"), error = function(e) NULL)
  if (is.null(prov) || length(prov) == 0) {
    return(NULL)
  }
  prov
}

# ---- Three-way (and degraded two-way) classification ------------------------

# The empty frames rebase_plan() promises for `changes`/`conflicts`, shared by
# every branch so "nothing to report" is a zero-row frame with the right
# columns, never NULL.
.rebase_empty_changes_frame <- function() {
  data.frame(
    key = character(0), resolution = character(0),
    ancestor = character(0), current = character(0), target = character(0),
    stringsAsFactors = FALSE
  )
}

.rebase_empty_conflicts_frame <- function() {
  data.frame(
    key = character(0),
    ancestor = character(0), current = character(0), target = character(0),
    stringsAsFactors = FALSE
  )
}

.rebase_leaf_present <- function(leaves, key) {
  key %in% names(leaves)
}

# Are two (presence, value) pairs the SAME state? Two absences are equal (a
# field neither side has is not a difference); one present and one absent
# never are, regardless of what the present one holds; two present values are
# compared with identical(), on the RAW leaf value, never the display string
# -- a Date or a multi-value vector must compare by content, not by whatever
# dta_diff_display_value() happens to render it as.
.rebase_leaf_equal <- function(a_present, a_value, b_present, b_value) {
  if (!a_present && !b_present) {
    return(TRUE)
  }
  if (a_present != b_present) {
    return(FALSE)
  }
  identical(a_value, b_value)
}

# Three-way classification of every leaf key across ancestor/current/target,
# by the following rule table:
#
#   changed in target only (current == ancestor)  -> "take_template"
#   changed in current only (target == ancestor)  -> "keep_user"
#   changed in both, to the SAME value            -> "agree" (not a conflict)
#   changed in both, to DIFFERENT values          -> conflict
#   changed in neither                            -> omitted entirely
#
# "Changed" and "value" both include PRESENCE as part of the state (see
# .rebase_leaf_equal()): a key the template REMOVES (present in ancestor,
# absent from target) is "target changed" exactly like a key whose value it
# edited, so removing a field classifies take_template/keep_user/agree/
# conflict identically to editing one -- there is no separate "removal" case
# to special-case here.
.rebase_classify_three_way <- function(ancestor_leaves, current_leaves, target_leaves) {
  # as.character(): see dta_diff_two_way() -- all-empty maps have NULL names.
  keys <- sort(
    as.character(union(union(names(ancestor_leaves), names(current_leaves)), names(target_leaves))),
    method = "radix"
  )

  change_rows <- list()
  conflict_rows <- list()

  for (k in keys) {
    a_present <- .rebase_leaf_present(ancestor_leaves, k)
    c_present <- .rebase_leaf_present(current_leaves, k)
    t_present <- .rebase_leaf_present(target_leaves, k)
    a_val <- ancestor_leaves[[k]]
    c_val <- current_leaves[[k]]
    t_val <- target_leaves[[k]]

    cur_changed <- !.rebase_leaf_equal(a_present, a_val, c_present, c_val)
    tgt_changed <- !.rebase_leaf_equal(a_present, a_val, t_present, t_val)

    if (!cur_changed && !tgt_changed) {
      next # unchanged relative to the ancestor on both sides -- omitted.
    }

    row <- data.frame(
      key = k,
      ancestor = dta_diff_display_value(a_val),
      current = dta_diff_display_value(c_val),
      target = dta_diff_display_value(t_val),
      stringsAsFactors = FALSE
    )

    if (tgt_changed && !cur_changed) {
      row$resolution <- "take_template"
      change_rows[[length(change_rows) + 1L]] <- row[c("key", "resolution", "ancestor", "current", "target")]
    } else if (cur_changed && !tgt_changed) {
      row$resolution <- "keep_user"
      change_rows[[length(change_rows) + 1L]] <- row[c("key", "resolution", "ancestor", "current", "target")]
    } else if (.rebase_leaf_equal(c_present, c_val, t_present, t_val)) {
      row$resolution <- "agree"
      change_rows[[length(change_rows) + 1L]] <- row[c("key", "resolution", "ancestor", "current", "target")]
    } else {
      conflict_rows[[length(conflict_rows) + 1L]] <- row
    }
  }

  changes <- if (length(change_rows) > 0) do.call(rbind, change_rows) else .rebase_empty_changes_frame()
  conflicts <- if (length(conflict_rows) > 0) do.call(rbind, conflict_rows) else .rebase_empty_conflicts_frame()
  rownames(changes) <- NULL
  rownames(conflicts) <- NULL

  list(changes = changes, conflicts = conflicts)
}

# The degraded path for when the ancestor cannot be materialised (its version
# was pruned from the template source after this document was created): a
# straight current-vs-target comparison with NO three-way classification,
# because without the ancestor there is no way to tell "the template changed
# this" apart from "the user changed this" -- EVERY differing key becomes a
# conflict requiring an explicit human choice, never a guess. `changes` is
# therefore always empty in this mode; every actionable row lives in
# `conflicts`, with `ancestor` reported as NA (genuinely unknown, not merely
# absent) rather than guessed at from either side.
.rebase_classify_two_way <- function(current_leaves, target_leaves) {
  # as.character(): see dta_diff_two_way() -- empty maps have NULL names.
  keys <- sort(as.character(union(names(current_leaves), names(target_leaves))), method = "radix")

  conflict_rows <- list()
  for (k in keys) {
    c_present <- .rebase_leaf_present(current_leaves, k)
    t_present <- .rebase_leaf_present(target_leaves, k)
    c_val <- current_leaves[[k]]
    t_val <- target_leaves[[k]]

    if (.rebase_leaf_equal(c_present, c_val, t_present, t_val)) {
      next
    }

    conflict_rows[[length(conflict_rows) + 1L]] <- data.frame(
      key = k,
      ancestor = NA_character_,
      current = dta_diff_display_value(c_val),
      target = dta_diff_display_value(t_val),
      stringsAsFactors = FALSE
    )
  }

  conflicts <- if (length(conflict_rows) > 0) do.call(rbind, conflict_rows) else .rebase_empty_conflicts_frame()
  rownames(conflicts) <- NULL

  list(changes = .rebase_empty_changes_frame(), conflicts = conflicts)
}

# Which of the dotted `keys` are one of `prefixes` or lie below one.
dta_key_under_prefix <- function(keys, prefixes) {
  vapply(
    as.character(keys),
    function(k) any(k == prefixes | startsWith(k, paste0(prefixes, "."))),
    logical(1),
    USE.NAMES = FALSE
  )
}

# ---- rebase_plan() -----------------------------------------------------------

# Build a rebase plan moving `current` from its recorded template version
# onto `to_version` of the SAME template.
#
# dta_try()-wrapped internally, but NOT returned as dta_try()'s own
# list(ok=, value=, error=) envelope: like read_template_header()
# (template_index.R), this reshapes the result into ONE flat list that always
# carries the same field names whether it succeeded or not (`ok` sitting
# ALONGSIDE from_version/to_version/... rather than nested under `value`), so
# a caller never has to branch on shape before reading e.g. `plan$to_version`.
#
# Steps:
#   1. Read provenance from `current`.
#   2. Materialise the ancestor at the recorded version, derived selections.
#   3. Materialise the target at `to_version`, same selections.
#   4. Three-way classify (or, if the ancestor did not materialise, degrade to
#      the two-way "everything is a conflict" comparison -- see
#      .rebase_classify_two_way()).
rebase_plan <- function(current, to_version, index = NULL) {
  res <- dta_try({
    index <- index %||% dta_template_index_cached()
    to_version_chr <- as.character(to_version)

    prov <- dta_template_provenance(current)
    if (is.null(prov)) {
      stop(paste(
        "This document has no template provenance ('metadata.template') and cannot be rebased.",
        "Documents created before this feature was added, or created without a template,",
        "have no recorded ancestor to compare against."
      ))
    }

    tpl_id <- as.character(prov$id %||% "")
    from_version <- as.character(prov$version %||% "")

    missing_fields <- c(
      if (!nzchar(tpl_id)) "id",
      if (!nzchar(from_version)) "version"
    )
    if (length(missing_fields) > 0) {
      stop(sprintf(
        paste(
          "This document's template provenance is missing required field%s (%s) and cannot be",
          "rebased. A partial provenance record predates this feature, or was hand-edited."
        ),
        if (length(missing_fields) > 1) "s" else "",
        paste(missing_fields, collapse = ", ")
      ))
    }

    ancestor_ref <- paste0(tpl_id, "@", from_version)
    target_ref <- paste0(tpl_id, "@", to_version_chr)

    # The TARGET must resolve and build: without it there is nothing to
    # rebase ONTO, which is a hard failure -- unlike a missing ancestor
    # (below), there is no reduced-confidence mode for "the version being
    # rebased to does not exist".
    target_loaded <- load_template_definition(target_ref, index = index)
    if (!isTRUE(target_loaded$ok)) {
      stop(sprintf("Could not resolve target template '%s': %s", target_ref, target_loaded$error))
    }
    ancestor_loaded <- load_template_definition(ancestor_ref, index = index)
    selections <- rebase_derive_selections(
      current, prov,
      list(
        target_loaded$value$def,
        if (isTRUE(ancestor_loaded$ok)) ancestor_loaded$value$def
      )
    )
    # Ancestor and target resolve ${study.id} / ${study.protocol_id} to the
    # document's OWN study identity when no option answers it (an option's
    # answer is already read back from the document, above), so a dataset
    # value or filename built from it is the same on all three sides and is
    # never reported as a template change -- nor does the rebuild fail for a
    # template that settled its study identity by carry-over.
    current_study <- DTAtools::metadata(current)@study
    target_built <- create_dta_from_template(
      target_loaded$value$def, target_loaded$value$path,
      selections = selections, index = index,
      study_fallback = current_study,
      vocab_selections = template_history_vocab_selections(target_loaded$value$def, index),
      party_selections = dta_template_party_dry_selections(target_loaded$value$def, index)
    )
    if (!isTRUE(target_built$ok)) {
      stop(sprintf("Could not build target template '%s': %s", target_ref, target_built$error))
    }
    target <- target_built$value

    # The provenance record rebase_apply() will stamp onto the rebased
    # document if this plan is applied: id/version/source/content_hash all
    # describe the TARGET (computed from the SAME definition target_built
    # was built from, so the two can never disagree) -- except `lineage`,
    # which is deliberately the CURRENT document's own lineage, not
    # whatever the target version's `extends:` chain looks like today. That
    # is what "preserving lineage" means: the
    # document's inheritance trail is a fact about ITS history, unaffected
    # by which template version it happens to be rebased onto. The same goes
    # for `mixins`, the document's other record of what it was composed from.
    target_provenance <- template_provenance(
      target_loaded$value$def, target_loaded$value,
      lineage = prov$lineage %||% character(0),
      mixins = prov$mixins %||% character(0)
    )

    # A missing ancestor -- e.g. 1.0 was pruned from the source after this
    # document was created -- degrades to the two-way, everything-is-a-
    # conflict comparison; see .rebase_classify_two_way() for why silently
    # guessing is never acceptable here.
    ancestor_res <- materialise_template(ancestor_ref, index, selections, study_fallback = current_study)
    ancestor_available <- isTRUE(ancestor_res$ok)
    ancestor <- if (ancestor_available) ancestor_res$value else NULL

    current_leaves <- dta_metadata_leaves(DTAtools::metadata(current))
    target_leaves <- dta_metadata_leaves(DTAtools::metadata(target))

    classified <- if (ancestor_available) {
      ancestor_leaves <- dta_metadata_leaves(DTAtools::metadata(ancestor))
      .rebase_classify_three_way(ancestor_leaves, current_leaves, target_leaves)
    } else {
      .rebase_classify_two_way(current_leaves, target_leaves)
    }

    # version_history is NEVER rebased, for its MEANING: it records what
    # happened to THIS document. A rebase is a new event in that history, so
    # it APPENDS an entry (see rebase_apply()); rewriting the existing entries
    # would restate the past to match a template the document did not come
    # from. Every template that stamps `version: "${version}"` into
    # base.metadata.version_history -- the packaged one does -- produces a
    # `version_history.1.version` leaf on any version-to-version rebase.
    #
    # (It used to be excluded for a second reason too: list_set_path() indexed
    # a list by name, so that positional key appended a stub entry named "1".
    # It addresses positions now, as the contacts of a supplier need.)
    #
    # They are moved to `not_rebased` rather than dropped, so the UI can still
    # show that the template's own history block differs and nothing vanishes
    # silently.
    #
    # What a REQUIRED party slot fills is not rebased either, for the opposite
    # reason: the template cannot say what was written there. Ancestor and
    # target were built with a stand-in profile (see
    # dta_template_party_dry_selections()), while the document carries the one
    # its author chose, so a comparison of the three is a comparison with the
    # stand-in -- it would report "you changed the supplier" on every field
    # the author's profile differs in, hand a supplier to a document made
    # before the slot existed, and replace the author's choice when the
    # allow-list moved the stand-in from one profile to another.
    party_prefixes <- dta_template_required_party_prefixes(
      target_loaded$value$def,
      if (isTRUE(ancestor_loaded$ok)) ancestor_loaded$value$def
    )
    is_not_rebased <- function(keys) {
      grepl("^version_history(\\.|$)", keys) | dta_key_under_prefix(keys, party_prefixes)
    }
    vh_cols <- c("key", "ancestor", "current", "target")
    not_rebased <- rbind(
      classified$changes[is_not_rebased(classified$changes$key), vh_cols, drop = FALSE],
      classified$conflicts[is_not_rebased(classified$conflicts$key), vh_cols, drop = FALSE]
    )
    classified$changes <- classified$changes[!is_not_rebased(classified$changes$key), , drop = FALSE]
    classified$conflicts <- classified$conflicts[!is_not_rebased(classified$conflicts$key), , drop = FALSE]
    rownames(classified$changes) <- NULL
    rownames(classified$conflicts) <- NULL
    rownames(not_rebased) <- NULL

    list(
      not_rebased = not_rebased,
      from_version = from_version,
      to_version = to_version_chr,
      ancestor_available = ancestor_available,
      changes = classified$changes,
      conflicts = classified$conflicts,
      ancestor = ancestor,
      target = target,
      target_provenance = target_provenance,
      # Dataset-level rebase is out of scope for rebase_apply() (see this
      # file's header comment) -- this flag says so on the plan itself, and
      # `dataset_changes` is included purely so a caller CAN show it; nothing
      # here acts on it.
      datasets_reportable_only = TRUE,
      dataset_changes = dta_diff(current, target)$datasets
    )
  })

  if (!isTRUE(res$ok)) {
    return(list(
      ok = FALSE,
      from_version = NA_character_,
      to_version = as.character(to_version %||% NA_character_),
      ancestor_available = NA,
      changes = NULL,
      conflicts = NULL,
      not_rebased = NULL,
      ancestor = NULL,
      target = NULL,
      target_provenance = NULL,
      datasets_reportable_only = TRUE,
      dataset_changes = NULL,
      error = res$error
    ))
  }

  c(list(ok = TRUE), res$value, list(error = NA_character_))
}

# The order to write dotted metadata `keys` in. What the target has is written
# in the order the target lists it -- dta_metadata_leaves() lists a record's
# fields as the template declares them and the records of an array by ascending
# position -- so a record is appended before the next one and keeps its fields
# in the template's order. What the target no longer has (`removal`) is removed
# afterwards, from the highest position down, so that removing one record does
# not shift the next one into the place about to be removed; a segment of digits
# sorts by its number there (`contacts.2` before `contacts.10`), which a plain
# string sort does not do.
.rebase_write_order <- function(keys, removal, target_order) {
  written <- keys[!removal]
  written <- written[order(match(written, target_order))]
  removed <- keys[removal]
  if (length(removed) > 0) {
    padded <- vapply(strsplit(removed, ".", fixed = TRUE), function(parts) {
      digits <- grepl("^[0-9]+$", parts)
      parts[digits] <- formatC(as.numeric(parts[digits]), width = 15, flag = "0", format = "f", digits = 0)
      paste(parts, collapse = ".")
    }, character(1))
    removed <- rev(removed[order(padded, method = "radix")])
  }
  c(written, removed)
}

# ---- rebase_apply() -----------------------------------------------------------

# Apply a rebase_plan() to `current`, given a resolution ("current" or
# "target") for every conflict. Returns dta_try() (value = the rebased DTA).
#
# Metadata-only: this writes `changes` (take_template rows, from `plan
# $target`) and resolved `conflicts` onto `current`'s metadata, appends a
# version_history entry, and updates metadata.template -- and NOTHING about
# any dataset, even though dta_diff()/rebase_plan() report dataset
# differences for display (see `datasets_reportable_only` above).
# Reconciling a dataset structurally (columns, rules, files) is a
# substantially different problem than merging scalar/nested metadata
# fields and is left for a future iteration; this function only ever touches
# `current@metadata`.
rebase_apply <- function(current, plan, resolutions = list()) {
  dta_try({
    if (!isTRUE(plan$ok)) {
      stop(plan$error %||% "Cannot apply a rebase plan that failed to build.")
    }

    conflicts <- plan$conflicts
    conflict_keys <- if (is.data.frame(conflicts) && nrow(conflicts) > 0) conflicts$key else character(0)

    resolved_names <- names(resolutions)
    valid_choice <- vapply(
      resolutions,
      function(x) identical(x, "current") || identical(x, "target"),
      logical(1)
    )
    resolved_keys <- if (is.null(resolved_names)) character(0) else resolved_names[valid_choice]

    # Every conflict needs an explicit, valid resolution -- an invalid value
    # (anything other than the literal strings "current"/"target") is treated
    # exactly like a missing one, never coerced or guessed at.
    unresolved <- setdiff(conflict_keys, resolved_keys)
    if (length(unresolved) > 0) {
      # Nothing below this point may run before every conflict is resolved:
      # `current` must come out of a failed call byte-for-byte what it went
      # in as, never half-rebased.
      stop(sprintf(
        "The following rebase conflict%s must be resolved (choose 'current' or 'target' for each) before applying: %s.",
        if (length(unresolved) > 1) "s" else "",
        paste(sort(unresolved, method = "radix"), collapse = ", ")
      ))
    }

    target <- plan$target
    target_leaves <- dta_metadata_leaves(DTAtools::metadata(target))

    # Write the TARGET's value for `key` onto `dta`'s metadata. Reuses
    # apply_template_metadata_path() (template_core.R) rather than
    # hand-rolling the scalar-vs-nested-path branch again: that function
    # already merges into an existing nested container (list_set_path())
    # instead of replacing it wholesale, so a sibling field the user set
    # under the SAME top-level property (e.g. a different key.path under
    # "supplier" than the one being resolved) survives untouched.
    apply_from_target <- function(dta, key) {
      value <- target_leaves[[key]]
      # An absent sections leaf means remove the optional collection. Its S7
      # property represents absence as list(), not NULL. Leave all other
      # scalar/list removal semantics unchanged.
      if (identical(key, "sections") && is.null(value)) {
        value <- list()
      }
      apply_template_metadata_path(dta, paste0("metadata.", key), value)
    }

    result <- current

    # What the TARGET's value is written over: the take_template rows, and every
    # conflict resolved to "target" ("current" leaves `result` untouched at the
    # key). "keep_user" rows already hold the user's value, and "agree" rows
    # current's equals target's.
    changes <- plan$changes
    take_keys <- if (is.data.frame(changes) && nrow(changes) > 0) {
      changes$key[changes$resolution == "take_template"]
    } else {
      character(0)
    }
    target_keys <- c(
      take_keys,
      Filter(function(k) identical(resolutions[[k]], "target"), conflict_keys)
    )

    # ONE pass in an order that keeps the positions right: a key such as
    # `supplier.contacts.2.email` addresses an element of an array, and writing
    # position 3 before position 2 exists would leave a gap (list_set_path()),
    # while removing position 2 before position 3 would shift the later one
    # into its place. So additions and changes go in the target's own order
    # (ascending positions), then removals in descending order.
    for (k in .rebase_write_order(
      target_keys,
      removal = vapply(target_keys, function(k) is.null(target_leaves[[k]]), logical(1)),
      target_order = names(target_leaves)
    )) {
      result <- apply_from_target(result, k)
    }

    md <- DTAtools::metadata(result)

    # A synthesised entry recording THIS rebase event on THIS document's own
    # history -- never copied from the target's version_history, which
    # describes the TEMPLATE's history, not the document's.
    new_entry <- list(
      version = plan$to_version,
      date = Sys.Date(),
      changes = sprintf(
        "Rebased from template version %s to %s.",
        plan$from_version, plan$to_version
      )
    )
    S7::prop(md, "version_history") <- c(S7::prop(md, "version_history"), list(new_entry))

    # metadata.template becomes the TARGET's own provenance record --
    # rebase_plan() already built this with `lineage` carried over from the
    # CURRENT document rather than re-derived from the target definition
    # (see the comment there) -- so this assignment both "updates ... to the
    # target's provenance" and "preserves lineage" in one write.
    S7::prop(md, "template") <- plan$target_provenance

    result@metadata <- md
    result
  })
}
