# -----------------------------------------------------------------------------
# Dataset templates: "add a dataset from a reusable template" on top of the
# per-DTA creation templates in template_core.R.
#
# A creation template (template_core.R) builds a whole NEW DTA. A dataset
# template builds ONE dataset -- so it can be dropped into an existing DTA
# (add a second dataset to a study that already has one), not only used at
# creation time. The two files therefore share machinery (dta_try(),
# list_get_path()/list_set_path(), resolve_template_expressions(),
# collect_option_effects(), dta_template_default()) but keep separate entry
# points, because "which DTA object does this write into" differs: a creation
# template calls apply_template_metadata_path() against a whole DTA; a dataset
# template works entirely on a PLAIN LIST dataset spec, the same shape
# read_dataset_from_yaml()/dta_dataset_from_list() accept, right up until it is
# handed to the S7 layer.
#
# File kind (kind: dta_dataset_template):
#
#   kind: dta_dataset_template
#   id: gf_smrnaseq
#   version: "3.0"
#   label: GF domain smrnaseq
#   description: Genomic Findings data table
#   date: 2024-12-17
#   options:
#     - id: vendor_name
#       label: Vendor name
#       type: text
#       target: dataset.columns.GFNAM.values
#   dataset:
#     id: gf_data_specs_pattern
#     type: tabular
#     name: Genomic Findings data table
#     files: { filename: gf.tsv, type: tsv }
#     columns:
#       - { id: STUDYID, label: Study Identifier, type: SAS Char }
#       - { id: GFNAM, label: Vendor Name, type: SAS Char }
#     rules: []
#   A matrix dataset uses `type: matrix` and `row_labels:` instead of
#   `columns:` (see the supported paths further down).
# -----------------------------------------------------------------------------

# Message for a missing 'dataset:' section, with a hint when the file
# instead carries 'datasets:' (plural) -- the obvious slip when converting a
# creation template into a dataset template, or the reverse. Shared by the two
# guards below (read_dataset_template(), build_dataset_from_template()) so the
# wording -- and the hint condition -- cannot drift between them.
.dataset_template_missing_dataset_msg <- function(def) {
  hint <- if (!is.null(def[["datasets"]])) {
    " Found 'datasets:' (plural) instead -- that belongs to a dta_creation_template; a dta_dataset_template needs the singular 'dataset:'."
  } else {
    ""
  }
  paste0("Dataset template must contain a 'dataset' section.", hint)
}

# Read and minimally validate a dataset-template YAML.
#
# Kept deliberately close to read_dta_creation_template()'s shape (same
# dta_try() wrapping, same "normalise the optional pieces" tail) so the two
# template kinds read the same way to app code that only cares that it got
# back list(ok=, value=, error=).
read_dataset_template <- function(path) {
  dta_try({
    if (is.null(path) || !nzchar(path) || !file.exists(path)) {
      stop("Dataset template file not found.")
    }
    def <- dta_template_read_yaml(path)
    if (!is.list(def)) stop("Dataset template YAML must be a mapping/object.")

    kind <- as.character(def$kind %||% "")
    if (!identical(kind, "dta_dataset_template")) {
      stop("Dataset template 'kind' must be 'dta_dataset_template'.")
    }

    id <- as.character(def$id %||% "")
    if (!nzchar(id)) {
      stop("Dataset template must define a non-empty 'id'.")
    }

    # version is required and is ALWAYS normalised to character below, but the
    # presence check has to happen first against the raw value: is.null()/
    # nzchar() on a not-yet-coerced numeric like 3.0 both do the right thing,
    # whereas testing nzchar(as.character(NULL)) would not (character(0)).
    if (is.null(def$version) || length(def$version) == 0 || !nzchar(as.character(def$version))) {
      stop("Dataset template must define a non-empty 'version'.")
    }

    # `def[["dataset"]]`, NOT `def$dataset` -- see the `$` vs `[[` rule in
    # utils_dta.R. 'dataset' is a strict PREFIX of 'datasets' (a creation
    # template's own top-level key), so a dta_dataset_template file that was
    # slipped a 'datasets:' array instead -- the obvious mistake when
    # converting one kind of template into the other -- used to have
    # `def$dataset` silently return that array. `is.list()` on it was still
    # TRUE (it's a list of dataset entries), so this guard passed, and the
    # only visible symptom was the unrelated-looking "'dataset' section must
    # contain an 'id'" error a few lines below.
    if (!is.list(def[["dataset"]])) {
      stop(.dataset_template_missing_dataset_msg(def))
    }
    if (is.null(def[["dataset"]][["id"]]) || !nzchar(as.character(def[["dataset"]][["id"]]))) {
      stop("Dataset template's 'dataset' section must contain an 'id'.")
    }

    def$id <- id
    # WHY the version needs care: it is stamped straight onto a plain-list
    # dataset spec as `template_version`, which do.call(DTADataSetFactory, x)
    # forwards to DTADataSet@template_version -- a class_character_or_null S7
    # property. A raw double trips that validator the moment the dataset is
    # actually constructed, far away from this read function.
    #
    # Read it from the file TEXT rather than coercing what a plain parse
    # produced: as.character(3.0) is "3", and an unquoted `version: 1.10` is
    # already the double 1.1 before any R code sees it, which no coercion can
    # undo. Only the `dataset:` body below needs its real numeric types, so the
    # header field is re-read on its own -- the shared reader in template_core.R
    # is the single place that knows which libyaml tags preserve source text.
    exact <- dta_template_read_field_exact(path, "version")
    def$version <- if (!is.na(exact) && nzchar(exact)) {
      exact
    } else {
      dta_template_version_string(def$version, what = id)
    }
    def$label <- dta_values_as_text(def$label %||% def$id)
    def$description <- dta_values_as_text(def$description %||% "")
    def$options <- def$options %||% list()
    dta_template_check_options(def)

    # `date` is the same story as `version`: the YAML reader parses an
    # unquoted 2024-12-17 as a Date, but the dataset's own template_date
    # property is a plain character, and formatting HERE means every later
    # consumer (build_dataset_from_template(), a UI label) can treat
    # def$date as "character or NULL" without re-deriving this branch.
    if (!is.null(def$date)) {
      def$date <- if (inherits(def$date, "Date")) format(def$date) else as.character(def$date)
    }

    def
  })
}

# Split a `dataset.`-rooted dotted path into its tail parts, validating the
# root along the way. Pulled out of apply_dataset_template_path() as its own
# function because the "wrong root" failure mode (a stray metadata.* path
# reused by copy-paste from a creation template) deserves one clear message,
# not a generic "field not found" three calls deep.
dataset_template_path_parts <- function(path) {
  parts <- strsplit(as.character(path %||% ""), "\\.")[[1]]
  if (length(parts) < 2 || !identical(parts[[1]], "dataset")) {
    cli::cli_abort("Dataset template path must be rooted at 'dataset.', got '{path}'.")
  }
  parts[-1]
}

# Is a dataset's `files:` block a single file handler (a named list, the
# shape a YAML mapping parses to) rather than several (an unnamed list of
# lists, the shape a YAML sequence parses to)?
#
# Mirrors the exact same fully-named/fully-unnamed test dta_file_handlers_from_
# list() (R/00_helpers.R) uses to tell the two apart -- length is deliberately
# NOT the deciding factor, because `files: [{...}]` is a sequence of one and is
# just as ambiguous under `dataset.files.<key>` as a sequence of two: a bare
# key still does not say which entry it belongs to.
dataset_files_is_single_map <- function(files) {
  if (!is.list(files) || length(files) == 0) {
    return(TRUE) # nothing to disambiguate; treat an absent/empty block as a map
  }
  nms <- names(files)
  !is.null(nms) && all(nzchar(nms))
}

# Locate an item (a column or a rule) by its `id` field within a list of
# specs, aborting with the id and the full known-id list when it is missing.
#
# Addressing by id rather than position is the entire point of this file's
# path model: a positional reference breaks the moment a patch inserts or
# removes an entry ahead of it, and would then silently edit the wrong column
# instead of failing loudly.
dataset_item_index_by_id <- function(items, id, kind, ds_name) {
  items <- items %||% list()
  ids <- vapply(items, function(it) as.character(it$id %||% ""), character(1))
  idx <- which(ids == id)
  if (length(idx) == 0) {
    cli::cli_abort(
      "Unknown {kind} id '{id}' in dataset '{ds_name}'. Known ids: {paste(ids, collapse = ', ')}."
    )
  }
  idx[[1]]
}

# Resolve the id at the head of a path tail against the ids that are declared.
#
# `segs` is what follows `columns` / `row_labels` / `rules` in a dotted path,
# already split on ".", and at least one segment must remain for the field. An
# id may itself contain a dot (`Subject.ID`, `Wt. (kg)`, `Dose No.`), so the id
# is not simply the first segment. This is the writer's half of the rule
# dta_template_path_get() reads by, and for a well-formed path the two agree. (A
# path with an empty piece -- a trailing dot, or ".." inside -- is not one: the
# reader keeps the piece as part of an id like `Dose No.`, while the writer's
# own split of the path on dots, which is older than this, drops a trailing one.)
#
# * columns and row labels: the LONGEST run of leading segments that spells a
#   declared id AND is followed by a column FIELD (dta_template_column_fields()).
#   A shorter id is tried only when the longer ones do not qualify, so a dataset
#   that declares both `X` and `X.values` reads `columns.X.values` as the field
#   `values` of column `X`, and reaches the column `X.values` through one of its
#   own fields (the author is warned about that pair by lint_dta()).
# * rules: the one-segment id, when it is declared -- what every earlier release
#   read -- and otherwise the longest declared run, so a dotted rule id with no
#   declared shorter prefix (`age.range`) resolves. A dotted id whose first
#   segment is also a declared id cannot be reached by a path with a field
#   behind it: the one-segment id is read first. That is the accepted
#   limitation (earlier releases could not address a dotted id at all).
#
# "Everything between the first segment and the last" is NOT the id: a column
# field is not flat (`values_from` is a mapping, rule fields are nested).
# `columns.Wt. (kg)` with columns `Wt` and `Wt. (kg)` declared is therefore not
# the field " (kg)" of the column `Wt` -- it is a path with no field at all, and
# refusing it here is what keeps it from being written into `Wt` and failing
# later, somewhere else, as an unused argument.
#
# Returns list(idx = <position of the item>, rest = <the field path segments>),
# or aborts. When no declared id fits, with the message dataset_item_index_by_id()
# gives, naming the whole leading text as the id; when a column id is there but
# no field follows it, saying so. Values are interpolated, never pasted into the
# format string: an id may contain braces.
dataset_item_split_path <- function(items, segs, kind, ds_name) {
  ids <- vapply(items %||% list(), function(it) as.character(it$id %||% ""), character(1))
  is_column <- kind %in% c("column", "row label")
  fields <- if (is_column) dta_template_column_fields()
  ks <- rev(seq_len(length(segs) - 1L))
  if (!is_column) {
    ks <- c(1L, ks[ks != 1L])
  }
  for (k in ks) {
    hit <- which(ids == paste(segs[seq_len(k)], collapse = "."))
    if (length(hit) > 0 && (!is_column || segs[[k + 1L]] %in% fields)) {
      return(list(idx = hit[[1]], rest = segs[-seq_len(k)]))
    }
  }
  if (is_column) {
    # A declared id is there, but no field after it: not an unknown id.
    whole <- paste(segs, collapse = ".")
    if (whole %in% ids) {
      cli::cli_abort(
        c(
          "'{whole}' is a {kind} id of dataset '{ds_name}'; a path into a {kind} must end in one of its fields.",
          i = "Fields: {paste(fields, collapse = ', ')}."
        ),
        class = "dta_template_path_no_field"
      )
    }
    for (k in rev(seq_len(length(segs) - 1L))) {
      if (paste(segs[seq_len(k)], collapse = ".") %in% ids) {
        id <- paste(segs[seq_len(k)], collapse = ".")
        next_segment <- segs[[k + 1L]]
        cli::cli_abort(
          c(
            "'{id}' is a {kind} id of dataset '{ds_name}', but '{next_segment}' is not one of its fields.",
            i = "Fields: {paste(fields, collapse = ', ')}."
          ),
          class = "dta_template_path_no_field"
        )
      }
    }
  }
  id <- paste(segs[-length(segs)], collapse = ".")
  cli::cli_abort(
    "Unknown {kind} id '{id}' in dataset '{ds_name}'. Known ids: {paste(ids, collapse = ', ')}."
  )
}

# Apply one dotted-path update to a PLAIN LIST dataset spec, returning the
# (also plain list) result. `ds` is never an S7 object here: this operates on
# the same list shape read_dataset_from_yaml() reads and dta_dataset_from_
# list() eventually converts, so a template's edits compose with a patch's
# edits using nothing but list operations, right up until the final
# do.call(DTADataSetFactory, ds) at the very end of the pipeline.
#
# Supported paths:
#   dataset.<field>                     -- a top-level scalar field
#   dataset.files.<key>                 -- only when `files` is a single map
#   dataset.columns.<id>.<field>        -- column located by id, not position
#                                          (`row_labels` for a matrix dataset)
#   dataset.rules.<id>.<field>          -- rule located by id, not position
#
# <id> is the whole declared id, dots and spaces included, the longest declared
# one winning (see dataset_item_split_path()).
apply_dataset_template_path <- function(ds, path, value) {
  parts <- dataset_template_path_parts(path)
  ds_name <- as.character(ds$id %||% "?")

  # A single tail part is a bare top-level field -- `dataset.description`.
  # There is no allow-list here: dta_dataset_from_list() refuses a name no
  # dataset has (dta_dataset_unknown_key), and validate_template() reports such
  # a target before a creation reaches it.
  if (length(parts) == 1) {
    return(list_set_path(ds, parts, value))
  }

  root <- parts[[1]]

  if (identical(root, "files")) {
    if (!dataset_files_is_single_map(ds$files)) {
      cli::cli_abort(
        "Path '{path}' is ambiguous: dataset '{ds_name}' has multiple 'files' entries, so a bare key does not identify which one to update."
      )
    }
    ds$files <- list_set_path(ds$files %||% list(), parts[-1], value)
    return(ds)
  }

  if (root %in% c("columns", "row_labels")) {
    key <- dta_dataset_spec_key(ds)
    if (!identical(root, key)) {
      cli::cli_abort(c(
        "Path '{path}' addresses '{root}', but dataset '{ds_name}' keeps its column specs under '{key}'.",
        i = "Use 'dataset.{key}.<id>.<field>'."
      ))
    }
    if (length(parts) < 3) {
      cli::cli_abort("Column path must be 'dataset.{key}.<id>.<field>', got '{path}'.")
    }
    hit <- dataset_item_split_path(ds[[key]], parts[-1], if (identical(key, "row_labels")) "row label" else "column", ds_name)
    ds[[key]][[hit$idx]] <- list_set_path(ds[[key]][[hit$idx]], hit$rest, value)
    return(ds)
  }

  if (identical(root, "rules")) {
    if (length(parts) < 3) {
      cli::cli_abort("Rule path must be 'dataset.rules.<id>.<field>', got '{path}'.")
    }
    hit <- dataset_item_split_path(ds$rules, parts[-1], "rule", ds_name)
    ds$rules[[hit$idx]] <- list_set_path(ds$rules[[hit$idx]], hit$rest, value)
    return(ds)
  }

  # Any other multi-part root has no id-keyed addressing rule of its own, so a
  # plain nested set is exactly right -- list_set_path() already handles an
  # arbitrarily deep key chain.
  list_set_path(ds, parts, value)
}

# The lengths and counts of a plain dataset that are no R integer, one sentence
# each. The classes hold them as doubles, so without this a length such as
# 4915112345678, most likely a slip, would pass unseen.
dta_template_count_problems <- function(ds) {
  entries <- function(x) if (dta_template_is_mapping(x)) list(x) else Filter(is.list, as.list(x))
  found <- list()
  for (key in c("columns", "row_labels")) {
    for (col in entries(ds[[key]])) {
      found[[paste0(key, ".", paste(col[["id"]], collapse = " "), ".length")]] <- col[["length"]]
    }
  }
  for (file in entries(ds[["files"]])) {
    for (key in c("number_of_files", "min_number_of_files", "max_number_of_files")) {
      if (!is.null(file[[key]])) found[[paste0("files.", key)]] <- c(found[[paste0("files.", key)]], file[[key]])
    }
  }
  for (path in c("matrix.columns.count", "matrix.rows.count", "matrix.cells.length")) {
    found[[path]] <- list_get_path(ds, strsplit(path, ".", fixed = TRUE)[[1]])
  }
  large <- vapply(found, function(x) {
    # One that no double holds exactly is the text that was written.
    any(suppressWarnings(as.numeric(unlist(x))) > .Machine$integer.max, na.rm = TRUE)
  }, logical(1))
  sprintf(
    "%s is %s, but a length or a count is a whole number of at most 2147483647.",
    names(found)[large], vapply(found[large], dta_template_shown_text, character(1))
  )
}

dta_template_check_counts <- function(ds) {
  problems <- dta_template_count_problems(ds)
  if (length(problems) > 0) {
    cli::cli_abort("{problems}", class = "dta_template_count_invalid")
  }
  invisible(NULL)
}

# The keys a `datasets:` entry that refers to a dataset template or a file may
# write, and those of a `patch:`. Any other entry is a dataset body (or a
# child's override of an inherited entry), whose keys the package checks.
dta_template_entry_keys <- list(
  template = c("template", "as", "options", "patch", "remove"),
  source = c("source", "as", "remove")
)
dta_template_patch_keys <- c("columns", "remove_columns", "add_columns", "modify_columns", "set")

# Aborts when `x` is not a mapping, writes a key twice or holds one outside
# `accepted`. An absent or empty `x` is fine. Names keys, never a value.
dta_template_check_keys <- function(x, accepted, what) {
  if (is.null(x) || length(x) == 0) {
    return(invisible(NULL))
  }
  given <- if (is.list(x) && !is.null(names(x))) names(x) else rep("", length(x))
  bad <- unique(c(given[!given %in% accepted], given[duplicated(given)]))
  if (length(bad) == 0) {
    return(invisible(NULL))
  }
  shown <- paste(ifelse(nzchar(bad), bad, "(no name)"), collapse = ", ")
  allowed <- if (length(accepted) == 0) "no key" else paste(accepted, collapse = ", ")
  cli::cli_abort(
    c("Unknown or repeated key(s) in {what}: {shown}.", i = "Accepted, each once: {allowed}."),
    class = "dta_template_unknown_key", keys = bad
  )
}

# An entry without the keys it writes as `~` to take an inherited one away: one
# of an entry of any kind, or of `also`. A name no entry has stays, whatever it
# holds.
dta_template_drop_unset <- function(entry, also = character()) {
  if (!is.list(entry) || is.null(names(entry))) {
    return(entry)
  }
  known <- c(unlist(dta_template_entry_keys), "options", "patch", also)
  entry[!(vapply(entry, is.null, logical(1)) & names(entry) %in% known)]
}

# The keys of one `datasets:` entry that is not a dataset body. `also` are keys
# a `~` may take away beyond those of an entry.
dta_template_check_entry <- function(entry, also = character()) {
  kind <- template_dataset_entry_kind(entry)
  if (is.list(entry) && kind %in% names(dta_template_entry_keys)) {
    dta_template_check_keys(
      dta_template_drop_unset(entry, also),
      dta_template_entry_keys[[kind]], paste("a", kind, "entry of datasets")
    )
  }
}

dta_template_check_patch <- function(patch) {
  dta_template_check_keys(patch, dta_template_patch_keys, "a dataset patch")
}

# An entry's `options:` answers the options of its dataset template, by id.
dta_template_check_entry_options <- function(options, def) {
  ids <- vapply(def[["options"]] %||% list(), function(o) as.character(o[["id"]] %||% ""), character(1))
  dta_template_check_keys(
    options, ids[nzchar(ids)], paste0("the options given to dataset template '", def[["id"]], "'")
  )
}

# A patch entry is addressed by its `id`. Without one, the names of the keys it
# does write are given, which shows a misspelt `id`.
dta_template_abort_without_id <- function(spec, op, ds_name) {
  keys <- as.character(names(spec))
  written <- if (length(keys) > 0) paste(keys, collapse = ", ") else "no key"
  cli::cli_abort(
    "Each entry in '{op}' for dataset '{ds_name}' must have an 'id'; it writes: {written}.",
    class = "dta_template_patch_without_id", keys = keys
  )
}

# The shape of a creation-option effect path that writes a dataset's files,
# capturing the dataset id and the field, for readers that hold no dataset ids.
# An id may contain dots; a path running through `.columns.`, `.row_labels.` or
# `.rules.` is about a column or rule, even one called "files".
dta_template_files_path_pattern <- function() {
  "^datasets\\.(?!.*\\.(?:columns|row_labels|rules)\\.)(.+)\\.files(?:\\.([^.]+))?$"
}

# Does the creation-option effect path `path` write the files of dataset `id`
# (`datasets.<id>.files` or `datasets.<id>.files.<field>`)? Matched against the
# id rather than split on dots, because an id may contain them.
dta_template_files_effect_hits <- function(path, id) {
  root <- paste0("datasets.", id, ".files")
  identical(path, root) || startsWith(path, paste0(root, "."))
}

# Apply the operations among `effects` (each a list(path =, value =)) that write
# the files of the plain-list dataset `ds`. A NULL value removes the field; an
# operation marked `unanswered` writes nothing.
apply_dataset_files_effects <- function(ds, effects) {
  id <- as.character(ds$id %||% "")
  for (effect in effects) {
    if (!isTRUE(effect$unanswered) && dta_template_files_effect_hits(effect$path, id)) {
      path <- sub(paste0("datasets.", id, "."), "dataset.", effect$path, fixed = TRUE)
      ds <- apply_dataset_template_path(ds, path, dta_template_as_text(effect$value, sub(".*\\.", "", path)))
    }
  }
  ds
}

# Apply a patch (add/remove/modify columns, plus a general `set:` map) to a
# plain-list dataset spec. Returns list(dataset = <plain list>, deviations =
# <list of list(op=, target=)>) so the caller (and eventually a UI "what did
# this patch actually change" summary) has a record of every edit, not just
# the final state.
#
# The FOUR ops run in this fixed order, and the order is load-bearing, not
# incidental:
#
#   1. remove_columns -- shrink first. A column a later step (modify_columns,
#      set) is about to address must already be gone if it was marked for
#      removal, rather than momentarily still present and then fought over.
#   2. add_columns    -- grow second. New columns join the list before
#      anything below tries to address them by id, and before modify_columns
#      could otherwise mistake "doesn't exist yet" for "absent id, abort".
#   3. modify_columns -- adjust existing THIRD, once the column list has its
#      final MEMBERSHIP (the right ids present, the wrong ones gone). An
#      id targeted here can therefore only be a genuinely pre-existing or
#      newly-added column, never one this same patch is still about to
#      remove.
#   4. set            -- general field sets LAST, so a `set:` path against
#      `columns.<id>.<field>` always resolves against the FINAL column list,
#      never a stale id an earlier op in this same patch was still going to
#      invalidate.
#
# An absent/empty patch is a no-op: the dataset comes back unchanged (not even
# copied) and deviations is an empty list. A key that is none of these, or one
# written twice, aborts (dta_template_unknown_key): it would change nothing.
apply_dataset_patch <- function(ds, patch) {
  if (is.null(patch) || length(patch) == 0) {
    return(list(dataset = ds, deviations = list()))
  }
  dta_template_check_patch(patch)

  ds_name <- as.character(ds$id %||% "?")
  # The key the dataset keeps its column specs under ("row_labels" for a matrix).
  key <- dta_dataset_spec_key(ds)
  spec_noun <- if (identical(key, "row_labels")) "row label" else "column"
  deviations <- list()

  # 0) columns: the same four ops written in the SHARED collection vocabulary
  # -- inherit/remove/add/modify/order -- that `options:` and `datasets:` use,
  # so a template author learns one set of words instead of three. The
  # `remove_columns:`/`add_columns:`/`modify_columns:` spellings below are the
  # original names for three of these and keep working unchanged; this form
  # additionally expresses the two things they cannot, `inherit: [ids]` (keep
  # only a named subset) and `inherit: none` (replace the column list
  # wholesale), plus `order:`.
  #
  # It runs BEFORE the named ops for the same reason remove_columns runs first
  # among them: it settles MEMBERSHIP, and everything after addresses columns
  # by id.
  if (!is.null(patch$columns)) {
    parsed <- dta_template_parse_collection(patch$columns, "columns")
    if (!identical(parsed$form, "verbs")) {
      verbs <- paste(dta_template_collection_verbs, collapse = "/")
      cli::cli_abort(c(
        "{.field columns} in the patch for dataset {.val {ds_name}} must be a mapping of {verbs}.",
        i = "A bare list of column specs belongs in {.field add_columns} or {.field modify_columns}."
      ))
    }
    id_of <- function(x) as.character(x$id %||% "")
    before <- vapply(ds[[key]] %||% list(), id_of, character(1))
    ds[[key]] <- dta_template_apply_collection_verbs(
      ds[[key]] %||% list(), parsed$verbs, "columns", dta_template_option_key
    )
    after <- vapply(ds[[key]] %||% list(), id_of, character(1))
    # Deviations stay in the `*_columns` vocabulary the UI already reads: the
    # verbs are a second spelling of these ops, not a second set of them.
    for (id in setdiff(before, after)) {
      deviations[[length(deviations) + 1L]] <- list(op = "remove_columns", target = id)
    }
    for (entry in parsed$verbs$add) {
      deviations[[length(deviations) + 1L]] <- list(op = "add_columns", target = id_of(entry))
    }
    for (entry in parsed$verbs$modify) {
      deviations[[length(deviations) + 1L]] <- list(op = "modify_columns", target = id_of(entry))
    }
  }

  # 1) remove_columns: a character vector of ids. An id that is not present is
  # a hard abort, never a silent no-op -- a caller relying on a column being
  # gone must be told when it never existed to begin with.
  for (id in (patch$remove_columns %||% character(0))) {
    idx <- dataset_item_index_by_id(ds[[key]], id, spec_noun, ds_name)
    ds[[key]][[idx]] <- NULL
    deviations[[length(deviations) + 1L]] <- list(op = "remove_columns", target = id)
  }

  # 2) add_columns: a list of column specs, each carrying its own `id`.
  # Tracked against `existing_ids` (rather than re-deriving it from ds[[key]]
  # on every iteration) so two entries in the SAME add_columns list that
  # collide with each other are caught too, not just a collision with a
  # column that already existed before the patch.
  existing_ids <- vapply(ds[[key]] %||% list(), function(x) as.character(x$id %||% ""), character(1))
  for (spec in (patch$add_columns %||% list())) {
    new_id <- as.character(spec[["id"]] %||% "")
    if (!nzchar(new_id)) {
      dta_template_abort_without_id(spec, "add_columns", ds_name)
    }
    if (new_id %in% existing_ids) {
      cli::cli_abort("Cannot add column '{new_id}' to dataset '{ds_name}': a column with that id already exists.")
    }
    ds[[key]][[length(ds[[key]]) + 1L]] <- spec
    existing_ids <- c(existing_ids, new_id)
    deviations[[length(deviations) + 1L]] <- list(op = "add_columns", target = new_id)
  }

  # 3) modify_columns: a list of specs, each `id` plus the fields to change.
  # The spec states only what is changing, and anything it omits is left
  # untouched on the existing column. `id` itself is stripped from the merge
  # operand first so a patch cannot use modify_columns to silently rename a
  # column's own identity out from under later steps of the SAME patch.
  #
  # dta_template_merge_value() (template_inherit.R), not utils::modifyList():
  # one definition of "merge" for the whole engine. The two agree on every
  # shape a column actually holds today -- scalars, an atomic `values:`, a
  # `values_from:` mapping -- and on `field: null` meaning "delete this
  # property". They part on a sequence of MAPPINGS, where modifyList() recurses
  # into two unnamed lists, finds no names to walk, and returns the parent
  # untouched: the child's value is discarded in silence. Nothing shipped hits
  # that shape, which is exactly why it would have gone unnoticed.
  for (spec in (patch$modify_columns %||% list())) {
    mod_id <- as.character(spec[["id"]] %||% "")
    if (!nzchar(mod_id)) {
      dta_template_abort_without_id(spec, "modify_columns", ds_name)
    }
    idx <- dataset_item_index_by_id(ds[[key]], mod_id, spec_noun, ds_name)
    ds[[key]][[idx]] <- dta_template_merge_value(ds[[key]][[idx]], spec[names(spec) != "id"])
    deviations[[length(deviations) + 1L]] <- list(op = "modify_columns", target = mod_id)
  }

  # 4) set: a named list whose names are DATASET-RELATIVE dotted paths
  # (description, files.filename, columns.GFNAM.values) -- prefixed with
  # "dataset." here and delegated to apply_dataset_template_path(), so this
  # op reuses the exact same id-addressing and files-ambiguity rules as a
  # template's own option effects, rather than a second implementation of
  # them.
  set_map <- patch$set %||% list()
  for (key in names(set_map)) {
    ds <- apply_dataset_template_path(ds, paste0("dataset.", key), set_map[[key]])
    deviations[[length(deviations) + 1L]] <- list(op = "set", target = key)
  }

  list(dataset = ds, deviations = deviations)
}

# The effective value of every option in a dataset template: the caller's
# selection when one was made, else the option's own default. Returns a named
# list keyed by option id.
#
# Deliberately thin: dta_template_default() (template_core.R) already knows
# how to fall back from an explicit `default:` to nothing (dataset templates
# have no `base.metadata` equivalent to inherit from, so the second argument
# is always NULL here) -- this just applies that, per option, across a whole
# template rather than reimplementing option-default resolution a second
# time. A `default:` that lists several values is taken whole.
dataset_template_selection_values <- function(def, selections = list()) {
  opts <- def$options %||% list()
  vals <- list()
  for (opt in opts) {
    oid <- as.character(opt$id %||% "")
    if (!nzchar(oid)) next
    vals[[oid]] <- if (!is.null(selections[[oid]])) {
      selections[[oid]]
    } else {
      dta_template_default(opt, NULL)
    }
  }
  vals
}

# Build a new dataset (as a plain list, ready for dta_dataset_from_list()/
# DTADataSetFactory) from a dataset template + selected option values + an
# optional patch. Returns dta_try()'s list(ok=, value=, error=) where value is
# list(dataset = <plain list>, deviations = <list>, provenance = <list>).
build_dataset_from_template <- function(def, selections = list(), patch = NULL, as_name = NULL, source_label = NULL,
                                        resolve_vocab = NULL) {
  dta_try({
    if (!is.list(def)) stop("Dataset template definition is invalid.")
    # Same `[[` vs `$` hazard as read_dataset_template()'s guard above -- this
    # second check exists because a caller (a test, a future direct build
    # path) may hand build_dataset_from_template() a `def` that never went
    # through read_dataset_template()'s own validation.
    if (!is.list(def[["dataset"]])) stop(.dataset_template_missing_dataset_msg(def))

    # 1) ${today} must be resolved before anything else touches the dataset --
    # mirroring create_dta_from_template()'s ${today} pass over `base` -- since
    # an option effect or the patch below may read or overwrite a field that
    # still held a raw token, and there is no later pass here to catch one
    # that survived unresolved into the final dataset.
    today_env <- dta_template_today_env()
    ds <- resolve_template_expressions(def[["dataset"]], today_env)
    opts <- resolve_template_expressions(def$options %||% list(), today_env)

    # 2) Option-driven effects. dataset_template_selection_values() decides
    # WHAT value each option contributes (selection or default);
    # collect_option_effects() decides WHAT THAT VALUE DOES (one path, several
    # paths via a set: map, or nothing at all) -- both reused as-is from
    # template_core.R rather than re-derived here. The "__selection__"
    # sentinel is honoured exactly as create_dta_from_template() honours it
    # for metadata effects: it means "substitute the option's chosen value at
    # this point", not the literal string.
    sel_values <- dataset_template_selection_values(list(options = opts), selections)
    for (opt in opts) {
      oid <- as.character(opt$id %||% "")
      if (!nzchar(oid)) next
      chosen <- sel_values[[oid]]
      effects <- collect_option_effects(opt, chosen)
      if (length(effects) == 0) next

      for (op in effects) {
        if (!is.list(op)) next

        if (!is.null(op$set) && is.list(op$set)) {
          for (p in names(op$set)) {
            val <- op$set[[p]]
            if (is.character(val) && identical(val, "__selection__")) {
              # No selection and no default: a write of NULL would delete the key.
              if (is.null(chosen)) next
              val <- chosen
            }
            ds <- apply_dataset_template_path(ds, p, val)
          }
        } else {
          p <- as.character(op$path %||% "")
          if (!nzchar(p)) next
          val <- op$value
          if (is.character(val) && identical(val, "__selection__")) {
            if (is.null(chosen)) next
            val <- chosen
          }
          ds <- apply_dataset_template_path(ds, p, val)
        }
      }
    }

    # 3) The free-form patch: column add/remove/modify, then general field
    # sets, in the fixed order documented on apply_dataset_patch().
    patched <- apply_dataset_patch(ds, patch)
    ds <- patched$dataset
    deviations <- patched$deviations

    # 4) Expand every `values_from:` binding into a plain `values:` vector.
    #
    # AFTER the patch, deliberately and load-bearingly: add_columns may
    # introduce a binding, modify_columns may re-bind or unbind one, and a
    # `set:` path may address `columns.<id>.values_from`. Expanding earlier
    # would resolve bindings the patch was still going to change, and would
    # leave any binding the patch itself added unexpanded -- reaching
    # DTAColumnSpec as an unused `values_from` argument.
    #
    # BEFORE the rename in step 5, though nothing depends on that ordering
    # today: expansion addresses columns by id, never by dataset name.
    # A caller that passed no resolver but whose template needs one gets it
    # built on demand from the cached index, rather than an error. This is the
    # SAME reasoning create_dta_from_template() gives for building an index on
    # demand when a `template:` dataset entry needs one: requiring every call
    # site to learn about the resolver so that a template AUTHOR can bind a
    # column to a vocabulary is the wrong coupling, and would break every
    # existing caller the moment a shipped template started using the feature.
    #
    # A template with no bindings never reaches this, so nobody pays the index
    # scan for a feature they are not using.
    if (is.null(resolve_vocab) && dataset_has_vocabulary_binding(ds)) {
      resolve_vocab <- vocabulary_resolver(dta_template_index_cached())
    }
    if (!is.null(resolve_vocab)) {
      ds <- expand_column_vocabularies(ds, resolve_vocab, dataset_name = ds$id)
    }

    # 5) Re-id, if the caller asked for an id different from the template's
    # own -- e.g. adding a second dataset built from the same template to one
    # DTA, where both cannot keep the template's literal dataset id. The
    # template's `name` (label) is left alone: two datasets may share a label.
    if (!is.null(as_name) && is.character(as_name) && nzchar(as_name)) {
      ds$id <- as_name
    }

    # 6) Stamp provenance as PLAIN LIST KEYS on `ds`, not as an S7 property
    # write -- `ds` is still a plain list at this point, and
    # dta_dataset_from_list() (R/DTADataSet-class.R) does
    # do.call(DTADataSetFactory, x) on exactly this list, so any key present
    # becomes a constructor argument. That is what lets provenance ride
    # through to DTADataSet@template_source/@template_version/@template_date
    # without a bespoke setter of its own.
    #
    # template_version MUST be as.character() again here: DTADataSet@
    # template_version is class_character_or_null, and def$version, while
    # already coerced once by read_dataset_template(), is read fresh from
    # `def` -- a caller that builds `def` by hand (as tests do) may not have
    # gone through that coercion at all.
    ds$template_source <- if (is.null(source_label) || !nzchar(as.character(source_label %||% ""))) {
      as.character(def$id)
    } else {
      sprintf("%s (%s)", def$id, source_label)
    }
    ds$template_version <- as.character(def$version)
    if (!is.null(def$date)) {
      ds$template_date <- def$date # already character, from read_dataset_template()
    }

    list(
      dataset = ds,
      deviations = deviations,
      provenance = list(
        id = ds$id,
        template = def$id,
        version = as.character(def$version),
        deviations = deviations
      )
    )
  })
}
