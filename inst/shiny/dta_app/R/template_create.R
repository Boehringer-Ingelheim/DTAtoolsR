# -----------------------------------------------------------------------------
# The keystone: joins every already-finished template piece into one creation
# path.
#
# Before this file, template_core.R, template_index.R, template_inherit.R,
# dataset_template.R and party_profiles.R each worked on their own but had no
# caller that used them TOGETHER: an `extends:`-resolved definition never
# reached create_dta_from_template(), a `template:` dataset entry had nowhere
# to be built, and there was no single place that decided "carry-over, then
# party slots, then options, then provenance -- in that order, every time."
# This file is that place.
#
# Two entry points do the joining:
#
#   load_template_definition(ref, index)   ref ("id"/"id@version"/"id@latest")
#                                           -> a fully `extends:`-merged
#                                           definition, ready to build from.
#   build_template_datasets(def, index, ...) def$datasets -> built DTADataSet
#                                           objects, resolving `template:`
#                                           entries through the dataset-
#                                           template machinery in
#                                           dataset_template.R.
#
# create_dta_from_template() (template_core.R) is extended, not replaced, to
# call these when it has an `index` -- supplied by the caller or built on demand
# when a `template:` entry or vocabulary slot needs one. A template using only
# the legacy dataset forms, with no index, takes the exact code path that
# predates this file, byte-identical.
#
# `%||%` and `dta_try()` are already bound in the app helper environment (see
# utils_dta.R) -- not redefined here, same convention as every other template
# file.
# -----------------------------------------------------------------------------

# ---- Index-backed inheritance resolver --------------------------------------

# A `resolve_ref` function for resolve_template_inheritance() (template_
# inherit.R), backed by the template index instead of a test's hand-written
# stub. `extends:` always names another CREATION template -- a dataset
# template or a party profile has no inheritance chain of its own -- so the
# kind is fixed here, not parameterised.
#
# Returns NULL for "not in the index at all" (an ordinary, expected failure
# that resolve_template_inheritance() itself turns into its own "extends
# unresolvable reference" message, naming the child and the ref). A row that
# IS in the index but whose file cannot actually be read is a sharper, more
# specific problem -- the index and the file it points at disagree -- and
# gets its own cli_abort() naming the file, rather than being folded into the
# same generic "unresolvable" message.

# Why the file of index row `row` could not be read, naming it by its source and
# the path below it: the picker shows this to people who cannot see the server.
template_read_error <- function(row, error) {
  path <- row$path[[1]]
  # validate_template() looks references up in one directory, without a source.
  sprintf(
    "%s%s/%s could not be read: %s", if (is.null(row$source_name)) "" else paste0(row$source_name[[1]], ": "),
    basename(dirname(path)), basename(path),
    gsub(path, basename(path), error, fixed = TRUE)
  )
}

template_index_resolver <- function(index) {
  function(ref) {
    row <- resolve_template_ref(index, ref, kind = "dta_creation_template")
    if (is.null(row)) {
      return(NULL)
    }

    read <- read_dta_creation_template(row$path[[1]])
    if (!isTRUE(read$ok)) {
      why <- template_read_error(row, read$error)
      cli::cli_abort("Template {.val {ref}} is indexed, but {why}")
    }

    list(def = read$value, id = row$id[[1]], version = row$version[[1]])
  }
}

# ---- Loading one creation template by reference -----------------------------

# Resolve `ref` ("id", "id@version" or "id@latest") in `index` to a fully
# `extends:`-merged creation-template definition.
#
# `index` defaults to the memoised, process-wide index (dta_template_index_
# cached()) so a caller does not have to build one just to load a template --
# but every test in this suite passes its own, freshly-built index instead, so
# that DTATOOLS_TEMPLATE_SOURCES fixtures never depend on (or leak into) the
# shared cache.
#
# `kind` governs only which kind THIS ref is resolved as; the inheritance
# CHAIN it may then walk is always "dta_creation_template" (see
# template_index_resolver()) -- a creation template can only extend another
# creation template.
load_template_definition <- function(ref, index = NULL, kind = "dta_creation_template") {
  dta_try({
    index <- index %||% dta_template_index_cached()

    row <- resolve_template_ref(index, ref, kind = kind)
    if (is.null(row)) {
      stop(sprintf("Could not resolve template reference '%s'.", as.character(ref %||% "")))
    }

    read <- read_dta_creation_template(row$path[[1]])
    if (!isTRUE(read$ok)) {
      stop(template_read_error(row, read$error))
    }

    resolved <- resolve_template_inheritance(read$value, template_index_resolver(index))
    def <- dta_template_finalize_def(resolved$def)

    # Abstract exists ONLY to be extended: a family's shared base/options/
    # datasets live there so every concrete descendant states just its own
    # deviation via `extends:`. Instantiating the abstract definition itself
    # would produce a document with no author's actual choices behind it --
    # caught once, here, rather than left for whichever downstream consumer
    # first trips over a half-specified template.
    if (isTRUE(def$abstract)) {
      stop(sprintf(
        "Template '%s' is abstract and exists to be extended (see 'extends:'), not instantiated directly.",
        as.character(def$id %||% row$id[[1]])
      ))
    }

    list(
      def = def,
      lineage = resolved$lineage,
      mixins = resolved$mixins,
      kind = row$kind[[1]],
      path = row$path[[1]],
      source_name = row$source_name[[1]],
      source_kind = row$source_kind[[1]],
      resolved_commit = row$resolved_commit[[1]],
      id = row$id[[1]],
      version = row$version[[1]]
    )
  })
}

# ---- Classifying one `datasets:` entry --------------------------------------

# Which of the four accepted shapes is one `datasets:` entry?
#
#   "path"     a bare character, e.g. "gf_dataset.yaml"
#   "source"   a list carrying {source: ...}
#   "template" a list carrying a non-empty {template: ...} -- checked BEFORE
#              "source" so a (currently hypothetical) entry naming both is
#              resolved as a template reference, not silently read as a plain
#              file source
#   "inline"   anything else list-shaped: a full inline dataset definition
#
# `is.character(ref)` alone decides "path", with no nzchar() guard -- matching
# create_dta_from_template()'s ORIGINAL branch exactly, including its exact
# failure mode for an empty string (resolve_template_dataset_path("", ...)
# returns "", so it fails downstream with the same "Could not resolve dataset
# source ''" message it always has, not a new/different one from a stricter
# check added here).
template_dataset_entry_kind <- function(ref) {
  if (is.character(ref)) {
    return("path")
  }
  if (is.list(ref)) {
    # `[[`, not `$`: `$` would read `templatex:` as `template:`.
    if (nzchar(as.character(ref[["template"]] %||% ""))) {
      return("template")
    }
    if (nzchar(as.character(ref[["source"]] %||% ""))) {
      return("source")
    }
    return("inline")
  }
  "inline"
}

# ---- Building every dataset entry -------------------------------------------

# Build every `datasets:` entry of `def` into a DTADataSet, resolving a
# `template:` entry through the dataset-template machinery (dataset_
# template.R) and reproducing the three legacy forms exactly as create_dta_
# from_template() has always built them.
#
# `selections` resolves a structural variant before building its datasets.
# Dataset-template options still come only from each entry's static `options:`
# map, not from implicit propagation of creation metadata options. What a
# creation option does write here arrives as `dataset_effects`, the
# `datasets.<id>.files…` operations create_dta_from_template() collected.
# `template_path` locates the `path:`/`source:` dataset files relative to the
# template file. It defaults to NULL, under which
# resolve_template_dataset_path() skips the relative-to-template-file lookup
# and only the package-extdata lookup by bare name can succeed (there is no
# absolute-path branch to fall back on).
#
# Returns list(datasets = <list of DTADataSet objects>, provenance = <list,
# one entry per "template" dataset entry, in encounter order>). The legacy
# forms contribute NOTHING to `provenance` -- they carry no template identity
# to record, unlike an entry built from a dataset template.
build_template_datasets <- function(def, index, selections, source_label = NULL, template_path = NULL,
                                    vocab_overrides = list(), token_env = NULL, dataset_effects = list()) {
  def <- resolve_template_variant(def, selections)
  # The tokens every plain dataset body is resolved with, last, just before it
  # becomes S7 objects -- so a value a `patch:`, a dataset option or a
  # vocabulary slot wrote is resolved too. create_dta_from_template() passes
  # the study identity it settled; without one, a body using a study token is
  # an error (resolve_dataset_tokens()).
  token_env <- token_env %||% dta_template_dataset_env()
  # Mirrors create_dta_from_template()'s own ${today} handling of `base`
  # (which carries the legacy `base.datasets` fallback). The preferred
  # top-level `datasets:` is resolved per body below, by the token pass every
  # plain body goes through.
  today_env <- dta_template_today_env()
  base <- resolve_template_expressions(def$base %||% list(), today_env)
  ds_refs <- def$datasets %||% base$datasets %||% list()

  ds_list <- list()
  provenance <- list()

  # One resolver for the whole document, not one per dataset: its cache is what
  # stops a template whose datasets all bind to the same vocabulary from
  # re-reading (and, for a `git:` source, re-resolving) the same file once per
  # column.
  resolve_vocab <- vocabulary_resolver(index)

  # Ids of the datasets a vocabulary slot could actually have reached. Only
  # the two branches that hold a PLAIN dataset list contribute: a `path:`/
  # `source:` entry reads a finished DTA spec straight into S7 objects, and a
  # slot cannot write into one of those. Checked after the loop so a slot whose
  # target names a dataset that is not in this document fails loudly instead of
  # silently doing nothing.
  built_names <- character(0)

  for (i in seq_along(ds_refs)) {
    ref <- ds_refs[[i]]
    dta_template_check_entry(ref)
    entry_kind <- template_dataset_entry_kind(ref)
    ds <- NULL

    if (identical(entry_kind, "template")) {
      tpl_ref <- as.character(ref[["template"]])
      row <- resolve_template_ref(index, tpl_ref, kind = "dta_dataset_template")
      if (is.null(row)) {
        cli::cli_abort(
          "Could not resolve dataset template {.val {tpl_ref}} referenced by template {.val {as.character(def$id %||% def$label %||% '')}}."
        )
      }

      read <- read_dataset_template(row$path[[1]])
      if (!isTRUE(read$ok)) {
        why <- template_read_error(row, read$error)
        cli::cli_abort("Dataset template {.val {tpl_ref}} is indexed, but {why}")
      }

      dta_template_check_entry_options(ref[["options"]], read$value)
      built <- build_dataset_from_template(
        read$value,
        selections = ref[["options"]] %||% list(),
        patch = ref[["patch"]],
        as_name = ref[["as"]],
        source_label = source_label,
        resolve_vocab = resolve_vocab
      )
      if (!isTRUE(built$ok)) {
        cli::cli_abort("Dataset template {.val {tpl_ref}} could not be built: {built$error}")
      }

      ds_plain <- apply_vocabulary_slot_overrides(built$value$dataset, vocab_overrides)
      ds_plain <- apply_dataset_files_effects(ds_plain, dataset_effects)
      ds_plain <- resolve_dataset_tokens(ds_plain, token_env, ds_plain$id)
      dta_template_check_counts(ds_plain)
      ds <- DTAtools::dta_dataset_from_list(ds_plain)
      built_names <- c(built_names, as.character(ds_plain$id %||% ""))
      provenance[[length(provenance) + 1L]] <- built$value$provenance
    } else if (identical(entry_kind, "path")) {
      # Verbatim from create_dta_from_template()'s original character branch.
      src <- ref
      p <- resolve_template_dataset_path(src, template_path)
      if (!nzchar(p)) {
        stop(sprintf("Could not resolve dataset source '%s' for template '%s'.", src, def$label %||% ""))
      }
      ds <- DTAtools::read_dataset_from_yaml(p)
    } else if (identical(entry_kind, "source")) {
      # Verbatim from create_dta_from_template()'s original {source: ...} branch.
      src <- as.character(ref[["source"]] %||% "")
      p <- resolve_template_dataset_path(src, template_path)
      if (!nzchar(p)) {
        stop(sprintf("Could not resolve dataset source '%s' for template '%s'.", src, def$label %||% ""))
      }
      ds <- DTAtools::read_dataset_from_yaml(p)
    } else if (identical(entry_kind, "inline") && is.list(ref)) {
      # Verbatim from create_dta_from_template()'s original inline branch. The
      # extra is.list(ref) guard (template_dataset_entry_kind() documents only
      # four kinds, but its own fallback for a value that is NEITHER character
      # NOR list also reads "inline") keeps that one truly unclassifiable case
      # falling through to the generic "Invalid dataset definition" check
      # below, matching the ORIGINAL code's if/else-if chain exactly: a
      # `datasets:` entry that is neither a string nor a list never matched
      # any of its three branches either, and `ds` was left NULL.
      #
      # The one addition to that verbatim branch: an inline dataset may bind a
      # column to a vocabulary too, and the binding has to be expanded BEFORE
      # the list is serialised. read_dataset_from_yaml() builds real
      # DTAColumnSpec objects, which know nothing of `values_from` -- an
      # unexpanded binding would reach specs_from_list() and be refused there
      # as an unknown column field (dta_column_unknown_field), naming the key
      # rather than the template.
      ref <- expand_column_vocabularies(ref, resolve_vocab, dataset_name = ref$id)
      ref <- apply_vocabulary_slot_overrides(ref, vocab_overrides)
      ref <- apply_dataset_files_effects(ref, dataset_effects)
      ref <- resolve_dataset_tokens(ref, token_env, ref$id)
      built_names <- c(built_names, as.character(ref$id %||% ""))
      ds <- dta_template_inline_dataset(ref)
    }

    if (is.null(ds)) {
      stop(sprintf("Invalid dataset definition at index %s in template '%s'.", i, def$label %||% ""))
    }
    ds_list[[length(ds_list) + 1L]] <- ds
  }

  unreached <- setdiff(
    unique(vapply(vocab_overrides, function(o) as.character(o$dataset), character(1))),
    built_names
  )
  if (length(unreached) > 0) {
    cli::cli_abort(c(
      "Vocabulary slot target{?s} name{?s/} dataset{?s} this template does not build: {.val {unreached}}.",
      "i" = "Datasets built here: {.val {built_names}}."
    ))
  }

  # Every effect must have landed: a typo, a path outside `files`, a `path:`/
  # `source:` entry or a variant without the dataset would otherwise be ignored.
  lost <- Filter(
    function(effect) !any(vapply(built_names, dta_template_files_effect_hits, logical(1), path = effect$path)),
    dataset_effects
  )
  if (length(lost) > 0) {
    paths <- unique(vapply(lost, function(effect) effect$path, character(1)))
    cli::cli_abort(
      c(
        "Option effect path{?s} {?matches/match} no dataset files here: {.val {paths}}.",
        "i" = "Write {.code datasets.<id>.files} or {.code datasets.<id>.files.<field>}, for a dataset given inline or by {.field template:}.",
        "i" = "Datasets built here: {.val {built_names}}."
      ),
      class = "dta_template_effect_unmatched"
    )
  }

  list(datasets = ds_list, provenance = provenance)
}

# ---- Party profiles reachable through the index -----------------------------

# Every kind = "dta_party_profile" row of `index`, read via read_party_
# profile(). A row that fails to parse is skipped with a warning naming its
# path, rather than aborting the whole document creation over an unrelated
# party profile some other author broke -- the same "one bad file never takes
# the whole picker down" philosophy build_template_index() already applies to
# the index itself.
template_party_profiles <- function(index) {
  if (is.null(index) || nrow(index) == 0) {
    return(list())
  }
  rows <- index[index$kind == "dta_party_profile", , drop = FALSE]
  if (nrow(rows) == 0) {
    return(list())
  }

  profiles <- list()
  for (i in seq_len(nrow(rows))) {
    read <- read_party_profile(rows$path[[i]])
    if (isTRUE(read$ok)) {
      profiles[[length(profiles) + 1L]] <- read$value
    } else {
      cli::cli_warn("Skipping unreadable party profile {.path {rows$path[[i]]}}: {read$error}")
    }
  }
  profiles
}

# ---- Metadata carry-over (rebase) -------------------------------------------

# The metadata fields carried over from an ancestor document BY DEFAULT when a
# caller does not state its own list.
#
# receiver/supplier/transmission/error_handling/authorized_for_corrections/study
# describe the RELATIONSHIP the document is about, which does not change just
# because a new version is being drafted from a template.
#
# sections can be carried over when a caller names them in `fields`, but they
# are NOT in this default list: old clauses must not silently overwrite a
# revised template's agreement text.
#
# title/version/date/version_history are DELIBERATELY excluded: they are the
# ancestor document's own identity and revision history, not properties of
# the relationship. A new document must state its OWN title and start its OWN
# version_history -- carrying the old one's forward would make the new
# document impersonate the old one instead of superseding it.
carry_over_default_fields <- function() {
  c("receiver", "supplier", "transmission", "error_handling", "authorized_for_corrections", "study")
}

# Copy `fields` of `source_meta` (a DTAMetaData) onto `dta`.
#
# `dta_metadata_machine_fields()` (import_issues, template, dtatools_version) are silently
# dropped from `fields` before anything else runs -- NEVER an error, so that
# carry_over_default_fields() (or any future default list) stays safe to
# extend without every caller having to remember to exclude them by hand.
# Provenance describes the document being CREATED NOW, not the one it was
# carried over from; copying the ancestor's @template would make the new
# document falsely claim the ancestor's lineage, which is exactly the forgery
# dta_metadata_machine_fields() exists to rule out (see template_core.R).
#
# Anything else NOT in dta_template_metadata_fields() is a genuine mistake --
# a typo'd field name -- and DOES abort, naming it.
apply_metadata_carry_over <- function(dta, source_meta, fields) {
  requested <- setdiff(as.character(fields %||% character(0)), dta_metadata_machine_fields())

  unknown <- setdiff(requested, dta_template_metadata_fields())
  if (length(unknown) > 0) {
    cli::cli_abort("Unknown metadata field{?s} for carry-over: {.field {unknown}}.")
  }

  for (field in requested) {
    value <- tryCatch(S7::prop(source_meta, field), error = function(e) NULL)
    if (is.null(value) || length(value) == 0) {
      next # nothing on the ancestor to carry -- leave the new document's own default
    }
    dta <- apply_template_metadata_path(dta, paste0("metadata.", field), value)
  }
  dta
}

# ---- Provenance -------------------------------------------------------------

# Is `x` empty for provenance-omission purposes? A plain length-0 check is not
# enough: an unresolved index field (resolved_commit for a "dir"/"builtin"
# source, for instance) is NA_character_ -- length 1, but nothing worth
# writing into a document either.
.template_provenance_is_empty <- function(x) {
  is.null(x) || length(x) == 0 || (length(x) == 1 && is.character(x) && is.na(x))
}

# Build the `metadata.template` provenance record.
#
# `def` is the FULLY `extends:`-merged definition (what was actually built
# from) -- content_hash is computed over exactly this, so two documents built
# from the same effective definition (whatever the `extends:` chain that
# produced it) hash identically, and a document built from a definition that
# has since been edited hashes differently. `meta` is the sibling metadata
# load_template_definition() returns alongside `def` (source_name,
# source_kind, resolved_commit, path, id, version) -- kept as a separate
# argument rather than folded into `def` because it describes WHERE the
# template came from, not what it says.
#
# `content_hash` is prefixed "hash:", not "sha256:": rlang::hash() is xxhash128,
# a fast CHANGE DETECTOR, not a cryptographic digest -- labelling it as one
# would overstate what it actually guarantees.
#
# Option answers (selections, vocabulary selections) are deliberately NOT
# recorded: they are already visible as the field values they produced, and
# repeating them under metadata.template is noise in the user's document.
# rebase_plan() (template_diff.R) re-derives them from the document itself.
#
# Every field is omitted rather than written empty (see
# .template_provenance_is_empty()), so a document built from a plain local
# "dir:" source -- no lineage, no dataset-template entries, no ancestor -- gets
# a clean, minimal provenance block instead of a wall of NA/empty keys.
# `lineage` defaults to whatever `meta` already carries, rather than to
# character(0).
#
# `meta` is load_template_definition()'s own return value, which resolves the
# `extends:` chain and reports it as `$lineage` -- so the right answer is
# already sitting in the argument next door. Defaulting to character(0) meant a
# caller who simply forgot the argument silently produced provenance with NO
# inheritance trail, and nothing downstream could tell that apart from a
# template that genuinely extends nothing. An explicit `lineage =` still wins,
# which is what rebase_plan() relies on to keep a document's OWN trail rather
# than adopting the target template's.
template_provenance <- function(def, meta,
                                lineage = meta$lineage %||% character(0),
                                mixins = meta$mixins %||% character(0),
                                ds_provenance = list(), carried_over_from = NULL) {
  # The date of THIS template version (its own `date:`, never inherited --
  # see resolve_template_inheritance()). yaml reads an unquoted date as Date.
  date <- def$date
  if (inherits(date, "Date")) date <- format(date)
  full <- list(
    id = as.character(meta$id %||% def$id %||% ""),
    label = def$label,
    version = as.character(meta$version %||% def$version %||% ""),
    date = if (is.null(date)) NULL else as.character(date),
    source = meta$source_name,
    source_kind = meta$source_kind,
    source_ref = template_provenance_source_ref(meta),
    resolved_commit = meta$resolved_commit,
    content_hash = paste0("hash:", rlang::hash(def)),
    created = Sys.Date(),
    lineage = if (length(lineage) > 0) as.character(lineage) else NULL,
    mixins = if (length(mixins) > 0) as.character(mixins) else NULL,
    datasets = if (length(ds_provenance) > 0) ds_provenance else NULL,
    carried_over_from = carried_over_from
  )

  protected <- c("id", "version", "created", "content_hash")
  keep <- vapply(
    names(full),
    function(nm) nm %in% protected || !.template_provenance_is_empty(full[[nm]]),
    logical(1)
  )
  full[keep]
}

# Which file, exactly. A full path only means something for a `dir:` source
# the user configured themselves; a git clone, an installed package or the
# bundled templates sit at a machine-specific path, so those record the file's
# path within the source: <kind folder>/<file name> (templates/, parties/,
# vocabulary/), because a library keeps each kind in its own folder and scans
# it non-recursively (build_template_index()). `meta$kind` is the template's
# kind; a `meta` without one (hand-built) is a creation template.
template_provenance_source_ref <- function(meta) {
  path <- meta$path
  if (.template_provenance_is_empty(path)) {
    return(NULL)
  }
  user_dir <- identical(meta$source_kind, "dir") && !identical(meta$source_name, "builtin")
  if (user_dir) {
    path
  } else {
    file.path(
      dta_template_kind_subdir(meta$kind %||% "dta_creation_template"),
      basename(path)
    )
  }
}
