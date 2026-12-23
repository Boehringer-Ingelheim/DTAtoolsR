# -----------------------------------------------------------------------------
# `extends:` inheritance and `mixins:` composition for creation templates.
#
# A template may also list `mixins:` -- abstract, flat, add-only templates folded
# into the effective parent with any overlap an error (see "Mixins" below).
#
# Purpose: let a supplier- or study-specific DEVIATION template state only
# what differs from a standard parent, instead of copy-pasting the whole
# parent and drifting from it the moment the parent is fixed. A child names
# its parent with `extends:`; this file resolves the chain and deep-merges
# child over parent, nearest ancestor last.
#
# Design constraint: this file does NOT know how to look a reference up. A
# `resolve_ref` function is INJECTED into resolve_template_inheritance() by
# the caller. The template INDEX (which directories to search, which file
# matches an id, which version is "latest") is a separate concern (see
# template_index.R and template_index_resolver() in template_create.R);
# keeping it out of this file means the merge logic here is pure list
# arithmetic, unit-testable with plain R lists and a stub resolver, and the
# index is wired in without touching a single merge rule.
#
# `%||%` and `dta_try()` are already bound in the app helper environment (see
# utils_dta.R) -- not redefined here. `resolve_template_inheritance()`
# deliberately does NOT use dta_try(): its failures (cycle, depth, unresolvable
# reference) are real conditions the caller is meant to see via expect_error()/
# tryCatch(), not a swallowed $ok/$error outcome.
# -----------------------------------------------------------------------------

# How many `extends:` hops a chain may take before it is almost certainly a
# mistake (or a cycle that the id@version comparison below did not happen to
# catch on a coincidental miss). A real template family is at most a handful
# of levels deep -- standard -> region -> supplier, say -- so 8 is generous
# headroom, not a tight budget.
dta_template_max_inheritance_depth <- 8L

# Is `x` a YAML MAPPING (every element named) rather than a YAML SEQUENCE
# (every element unnamed) or a scalar? An empty list() is treated as neither:
# YAML collapses an empty mapping and an empty sequence to the same R shape,
# so there is nothing here to recurse into either way, and callers fall
# through to plain replacement -- which, for an empty parent, produces the
# same result a key-by-key merge would have.
dta_template_is_mapping <- function(x) {
  is.list(x) && length(x) > 0 && !is.null(names(x)) && all(nzchar(names(x)))
}

# Recursive deep merge of two values, CHILD wins.
#
# The one non-obvious rule is what an explicit YAML null means. Verified
# empirically (see the "removes a key" test in the accompanying test file)
# that `yaml::yaml.load("a: ~")` and `yaml.load("a: null")` both parse to a list
# where "a" IS present in names() with element value NULL -- the exact same
# shape as writing `list(a = NULL, b = 1)` directly in R. That is what makes
# the check below correct: iterating `names(child)` and reading `child[[k]]`
# sees a real NULL for a key the author explicitly nulled out, and never sees
# a key that was simply never written (such a key never appears in
# names(child) at all, so the loop never visits it and `result[[k]]` -- copied
# from `parent` -- is left exactly as the parent had it). Assigning
# `result[[k]] <- NULL` then does what a child author means by "cancel this
# inherited field": in base R, `[[<-` with a NULL value REMOVES the element,
# so the key disappears from the merged result rather than surviving as a
# null-valued no-op.
dta_template_merge_value <- function(parent, child) {
  if (dta_template_is_mapping(parent) && dta_template_is_mapping(child)) {
    result <- parent
    for (k in names(child)) {
      cv <- child[[k]]
      if (is.null(cv)) {
        # Explicit `key: null` in the child cancels whatever the parent had.
        result[[k]] <- NULL
      } else {
        result[[k]] <- dta_template_merge_value(result[[k]], cv)
      }
    }
    return(result)
  }
  # Anything else -- a YAML sequence, a scalar, or a mapping paired with a
  # non-mapping parent -- is a wholesale replacement. This is deliberate for
  # sequences in particular: element-wise merging a list of column specs by
  # position would silently splice unrelated columns together the moment a
  # child's list is a different length than the parent's.
  child
}

# -----------------------------------------------------------------------------
# Collection verbs.
#
# A keyed collection -- `options:`, `datasets:`, `party_slots:`,
# `vocabulary_slots:`, and a dataset patch's columns -- may be written two ways.
#
# The BARE form is a plain sequence of entries and carries its intent
# IMPLICITLY: an entry whose key matches the parent's modifies it, an entry
# with a key the parent does not have is an addition, and `remove: true` on an
# entry drops it. That form is unchanged and stays fully supported.
#
# The VERB form states the same intents explicitly, and expresses three the
# bare form cannot:
#
#   datasets:
#     inherit: all          # all (default) | none | [ids]
#     remove: [gf_legacy]
#     add:    [{template: acme_extra@1.0}]
#     modify: [{id: gf_smrnaseq, options: {vendor_name: Acme}}]
#     order:  [gf_smrnaseq, acme_extra]
#
#   * `inherit: [ids]` takes only a named subset -- otherwise a child that wants
#     two of twenty inherited entries has to write eighteen removals.
#   * `inherit: none` replaces the parent's set wholesale.
#   * `add:`/`modify:` are checked against what is actually inherited, so a
#     mistyped id is an error. In the bare form the same typo silently becomes
#     an extra entry instead of the modification that was meant -- the failure
#     mode that motivated the explicit form.
#
# The two shapes are told apart at no syntactic cost: a sequence of entries is
# an unnamed list, a verb mapping is a fully named one, and
# dta_template_is_mapping() already draws exactly that line.
dta_template_collection_verbs <- c("inherit", "add", "remove", "modify", "order")

# Coerce one verb's payload to a list of entries. A single entry written as a
# bare mapping (`add: {id: x}` rather than `add: [{id: x}]`) is the obvious
# beginner's slip and means one unambiguous thing, so accept it rather than
# fail on a distinction YAML barely surfaces.
dta_template_verb_entries <- function(x) {
  if (is.null(x)) {
    return(list())
  }
  if (dta_template_is_mapping(x)) {
    return(list(x))
  }
  as.list(x)
}

# Identity key for an id-keyed entry (`options:`, `party_slots:`,
# `vocabulary_slots:`). The dataset sections key differently -- see
# dta_template_dataset_key() -- which is exactly why the verb machinery takes
# the key function as an argument rather than reaching for `$id` itself.
dta_template_option_key <- function(entry) {
  value <- if (is.list(entry)) entry$id else NULL
  if (is.character(value) && length(value) == 1 && nzchar(value)) {
    return(value)
  }
  NA_character_
}

# Split a collection section into the verb form's five parts, or report that it
# is the bare sequence form. `section` names the field for error messages.
dta_template_parse_collection <- function(spec, section) {
  if (!dta_template_is_mapping(spec)) {
    return(list(form = "list", items = spec %||% list()))
  }

  unknown <- setdiff(names(spec), dta_template_collection_verbs)
  if (length(unknown) > 0) {
    n <- length(unknown)
    keys <- paste(unknown, collapse = ", ")
    verbs <- paste(dta_template_collection_verbs, collapse = "/")
    cli::cli_abort(c(
      "{n} unknown key{?s} in {.field {section}}: {keys}.",
      i = "A collection is either a sequence of entries, or a mapping of {verbs}."
    ))
  }

  # `all`/`none` are reserved words here, so an entry whose id is literally
  # "all" or "none" cannot be named in `inherit:`. Renaming that entry is the
  # remedy; reserving two words buys a form that reads as prose everywhere else.
  # NOT `spec$inherit %||% "all"`: this file's `%||%` (utils_dta.R) treats a
  # ZERO-LENGTH left operand as absent too, so `inherit: []` would come back
  # "all" -- the exact opposite of what an author writing an empty id list
  # means, and silently, since inheriting everything looks like success. Ask
  # names(spec) whether the key was written, then let an empty list say none.
  inherit <- if ("inherit" %in% names(spec)) as.character(spec$inherit) else "all"
  if (length(inherit) == 0) {
    inherit <- "none"
  }

  list(
    form = "verbs",
    verbs = list(
      inherit = inherit,
      remove = as.character(spec$remove %||% character(0)),
      add = dta_template_verb_entries(spec$add),
      modify = dta_template_verb_entries(spec$modify),
      order = as.character(spec$order %||% character(0))
    )
  )
}

# Apply the verb form to a parent collection. `key_of` extracts an entry's
# identity (an id for options, the dataset identity key for datasets) and
# returns NA for an entry that has none.
#
# The verbs run in a fixed order -- inherit, remove, add, modify, order -- and
# it is the same order apply_dataset_patch() already uses, for the same
# reasons: shrink before growing so an `add:` may reuse a key the parent had,
# and adjust last so `modify:` can address an entry `add:` just introduced.
dta_template_apply_collection_verbs <- function(parent_items, verbs, section, key_of) {
  parent_items <- parent_items %||% list()
  keys_of <- function(items) vapply(items, key_of, character(1))

  # 1) inherit -- what the parent contributes before any verb runs.
  parent_keys <- keys_of(parent_items)
  if (identical(verbs$inherit, "none")) {
    result <- list()
  } else if (identical(verbs$inherit, "all")) {
    result <- parent_items
  } else {
    missing <- setdiff(verbs$inherit, parent_keys[!is.na(parent_keys)])
    if (length(missing) > 0) {
      # A NUMERIC quantity has to be in the message for cli to pluralise: with
      # only `section` and the id list -- two length-1 strings -- cli cannot
      # tell which drives `{?s}` and aborts with "Multiple quantities for
      # pluralization" instead of the message you meant to raise. Same trap as
      # the one documented on dta_template_drop_unidentified() below.
      n <- length(missing)
      ids <- paste(missing, collapse = ", ")
      cli::cli_abort("{n} unknown id{?s} in {.field {section}} inherit: {ids}.")
    }
    result <- parent_items[!is.na(parent_keys) & parent_keys %in% verbs$inherit]
  }

  # 2) remove.
  if (length(verbs$remove) > 0) {
    keys <- keys_of(result)
    missing <- setdiff(verbs$remove, keys[!is.na(keys)])
    if (length(missing) > 0) {
      n <- length(missing)
      ids <- paste(missing, collapse = ", ")
      cli::cli_abort("{n} unknown id{?s} in {.field {section}} remove: {ids}.")
    }
    result <- result[is.na(keys) | !(keys %in% verbs$remove)]
  }

  # 3) add -- required to be NEW, which is the whole point of writing it out.
  for (entry in verbs$add) {
    k <- key_of(entry)
    if (is.na(k)) {
      cli::cli_abort("An entry in {.field {section}.add} has no identifying key.")
    }
    keys <- keys_of(result)
    if (k %in% keys[!is.na(keys)]) {
      cli::cli_abort(c(
        "Cannot add {.val {k}} to {.field {section}}: it is already inherited.",
        i = "Use {.field modify} to change an inherited entry."
      ))
    }
    result[[length(result) + 1L]] <- entry
  }

  # 4) modify -- required to be PRESENT, for the same reason.
  for (entry in verbs$modify) {
    k <- key_of(entry)
    keys <- keys_of(result)
    idx <- if (is.na(k)) integer(0) else which(!is.na(keys) & keys == k)
    if (length(idx) == 0) {
      shown <- if (is.na(k)) "<unkeyed>" else k
      cli::cli_abort(c(
        "Cannot modify {.val {shown}} in {.field {section}}: no such entry is inherited.",
        i = "Use {.field add} to introduce a new entry."
      ))
    }
    result[[idx[[1]]]] <- dta_template_merge_value(result[[idx[[1]]]], entry)
  }

  # 5) order.
  if (length(verbs$order) > 0) {
    result <- dta_template_reorder_by_id(result, verbs$order, key_of = key_of)
  }

  result
}

# Which of the four states a child expressed for one section.
#
# This takes the child MAPPING and the key name rather than the extracted
# value, and that is the whole point: `def$base` collapses "never written" and
# "written as null" into the same NULL the moment it is evaluated, and only
# `"base" %in% names(def)` can tell them apart. Every section is read through
# here so the four states mean the same thing in all of them -- the asymmetry
# this replaces was an accident of one section being normalised at read time
# and another not.
#
#   absent -- key not written        -> inherit the parent's value
#   value  -- key written, non-empty -> override (mappings merge, sequences replace)
#   empty  -- `{}` / `[]`            -> present but blank (`""` is a value)
#   drop   -- `null` / `~`           -> gone from the template and from the output
dta_template_section_state <- function(def, key) {
  if (!(key %in% names(def))) {
    return("absent")
  }
  value <- def[[key]]
  if (is.null(value)) {
    return("drop")
  }
  if (length(value) == 0) {
    return("empty")
  }
  "value"
}

# Drop options (or party_slots -- see below) with no id / an empty id, from
# ONE side, warning once with a count rather than once per item. An id is how
# every other rule here identifies an entry -- same-id merge, `remove:`,
# `order:` -- so an entry without one cannot participate in any of them, and
# silently discarding it would be a debugging nightmare no one could diagnose
# from the merged output alone.
dta_template_drop_unidentified <- function(items, side) {
  has_id <- vapply(
    items,
    function(it) is.list(it) && is.character(it$id) && length(it$id) == 1 && nzchar(it$id),
    logical(1)
  )
  if (any(!has_id)) {
    # cli's `{?y/ies}` pluralisation only tracks a plain variable reference,
    # not an inline expression -- `{sum(!has_id)}` measured 2 and still
    # printed "entry", verified empirically -- hence binding `n` first.
    n <- sum(!has_id)
    cli::cli_warn(
      "Dropping {n} {side} entr{?y/ies} with a missing or empty {.field id}."
    )
  }
  items[has_id]
}

# Reorder a list of id-bearing items to match a requested id order. Ids named
# in `order` that do not exist are ignored (with a warning); items not named
# in `order` keep their existing relative order and follow the ones that are.
dta_template_reorder_by_id <- function(items, order,
                                       key_of = function(it) as.character(it$id)) {
  ids <- vapply(items, key_of, character(1))
  unknown <- setdiff(order, ids)
  n <- length(unknown)
  if (n > 0) {
    cli::cli_warn(
      "Ignoring {n} unknown id{?s} in {.field order}: {paste(unknown, collapse = ', ')}."
    )
  }
  known_order <- order[order %in% ids]
  c(items[match(known_order, ids)], items[!(ids %in% known_order)])
}

# Merge two unnamed lists of id-keyed maps (creation-template `options:`, and
# -- reused as-is -- `party_slots:`).
#
# `parent_opts`/`child_opts` are both allowed to be missing/empty; `order`, if
# supplied, is a character vector of ids the RESULT should end up sorted by.
dta_template_merge_options <- function(parent_opts, child_opts, order = NULL,
                                       section = "options") {
  parent_opts <- dta_template_drop_unidentified(parent_opts %||% list(), "parent")

  parsed <- dta_template_parse_collection(child_opts, section)
  if (identical(parsed$form, "verbs")) {
    result <- dta_template_apply_collection_verbs(
      parent_opts, parsed$verbs, section, dta_template_option_key
    )
    # A top-level `order:` still applies when the verb form carries none of its
    # own: the two spellings are the same instruction, not two competing ones.
    if (length(parsed$verbs$order) == 0 && length(order %||% character(0)) > 0) {
      result <- dta_template_reorder_by_id(result, order, key_of = dta_template_option_key)
    }
    return(dta_template_assert_unique_keys(result, section, dta_template_option_key))
  }

  child_opts <- dta_template_drop_unidentified(parsed$items, "child")
  # Checked on the CHILD's own entries, before the merge: setNames() below
  # keys them by id, so a repeated id shadows its twin and the earlier entry
  # vanishes without trace. Asserting on the merged result alone would never
  # see it -- there is only one entry left by then.
  dta_template_assert_unique_keys(child_opts, section, dta_template_option_key)

  parent_ids <- vapply(parent_opts, function(o) as.character(o$id), character(1))
  child_ids <- vapply(child_opts, function(o) as.character(o$id), character(1))
  child_by_id <- stats::setNames(child_opts, child_ids)

  # 1) Walk the parent in its own order. A same-id child entry either merges
  # in place (keeping the parent's position -- that is what "inherited" means
  # for ordering purposes) or, with `remove: true`, drops out entirely.
  result <- list()
  for (i in seq_along(parent_opts)) {
    id <- parent_ids[[i]]
    c_opt <- child_by_id[[id]]
    if (is.null(c_opt)) {
      result[[length(result) + 1L]] <- parent_opts[[i]]
    } else if (!isTRUE(c_opt$remove)) {
      merged <- dta_template_merge_value(parent_opts[[i]], c_opt)
      merged$remove <- NULL # a merge instruction, not template content
      result[[length(result) + 1L]] <- merged
    }
    # remove: true and matched -> dropped, nothing appended.
  }

  # 2) Append genuinely new child ids, in the order the child declared them.
  # `child_ids` is already in child order, so filtering it (rather than
  # `names(child_by_id)`, which setNames() does not reorder but which is one
  # extra indirection to reason about) keeps that order visible here.
  new_ids <- child_ids[!(child_ids %in% parent_ids)]
  for (id in unique(new_ids)) {
    c_opt <- child_by_id[[id]]
    if (isTRUE(c_opt$remove)) next # nothing inherited to remove
    c_opt$remove <- NULL
    result[[length(result) + 1L]] <- c_opt
  }

  if (!is.null(order) && length(order) > 0) {
    result <- dta_template_reorder_by_id(result, order)
  }

  dta_template_assert_unique_keys(result, section, dta_template_option_key)
}

# Identity key for one `datasets:` entry, by precedence: `as:`, else
# `template:` (with any `@version` pin stripped -- `gf@3.0` and `gf@4.0` name
# the SAME slot in a template family, just different pinned revisions of it,
# so a deviation that bumps the pin must still match and override, not
# duplicate), else `source:`, else `id:`, else, for a bare character entry,
# the string itself. NA when none of these apply,
# which marks the entry as unkeyable: it can never be matched against anything
# and is always appended as-is.
dta_template_dataset_key <- function(entry) {
  if (is.character(entry) && length(entry) == 1 && nzchar(entry)) {
    return(entry)
  }
  if (!is.list(entry)) {
    return(NA_character_)
  }
  for (field in c("as", "source", "id")) {
    v <- entry[[field]]
    if (!is.null(v) && is.character(v) && length(v) == 1 && nzchar(v)) {
      return(v)
    }
    # `as:` must beat `template:`, so `template:` cannot be folded into this
    # same loop -- handle it in between explicitly.
    if (identical(field, "as")) {
      tpl <- entry[["template"]]
      if (!is.null(tpl) && is.character(tpl) && length(tpl) == 1 && nzchar(tpl)) {
        return(sub("@.*$", "", tpl))
      }
    }
  }
  NA_character_
}

# Merge two unnamed lists of dataset entries by the identity key above.
dta_template_merge_datasets <- function(parent_ds, child_ds, section = "datasets") {
  parent_ds <- parent_ds %||% list()

  parsed <- dta_template_parse_collection(child_ds, section)
  if (identical(parsed$form, "verbs")) {
    return(dta_template_assert_unique_keys(
      dta_template_apply_collection_verbs(
        parent_ds, parsed$verbs, section, dta_template_dataset_key
      ),
      section, dta_template_dataset_key
    ))
  }

  child_ds <- parsed$items
  # Same reason as `options:` above, and the route that actually defeated a
  # seal: two child entries under one key, the first leaving the sealed value
  # alone and the second carrying the value the author really wanted.
  dta_template_assert_unique_keys(child_ds, section, dta_template_dataset_key)

  parent_keys <- vapply(parent_ds, dta_template_dataset_key, character(1))
  child_keys <- vapply(child_ds, dta_template_dataset_key, character(1))

  result <- list()
  matched_child_idx <- logical(length(child_ds))

  # 1) Walk parent entries; an unkeyable parent entry (key NA) can never match
  # anything below and simply survives untouched, same as one with no matching
  # child entry.
  for (i in seq_along(parent_ds)) {
    key <- parent_keys[[i]]
    hit <- if (!is.na(key)) which(!is.na(child_keys) & child_keys == key) else integer(0)
    if (length(hit) == 0) {
      result[[length(result) + 1L]] <- parent_ds[[i]]
      next
    }
    j <- hit[[1]]
    matched_child_idx[[j]] <- TRUE
    c_entry <- child_ds[[j]]
    # `[[`, not `$`: `$` would read `removed:` as `remove:`.
    if (is.list(c_entry) && isTRUE(c_entry[["remove"]])) {
      next # dropped: the child cancels this inherited dataset entirely
    }
    merged <- dta_template_merge_value(parent_ds[[i]], c_entry)
    if (is.list(merged)) merged$remove <- NULL
    result[[length(result) + 1L]] <- merged
  }

  # 2) Append child entries that never matched a parent entry -- new keys, and
  # every unkeyable child entry (which, by construction, never set
  # matched_child_idx above) -- in the child's own order.
  for (j in seq_along(child_ds)) {
    if (matched_child_idx[[j]]) next
    c_entry <- child_ds[[j]]
    if (is.list(c_entry) && isTRUE(c_entry[["remove"]])) next # nothing to remove
    if (is.list(c_entry)) c_entry$remove <- NULL
    result[[length(result) + 1L]] <- c_entry
  }

  dta_template_assert_unique_keys(result, section, dta_template_dataset_key)
}

# -----------------------------------------------------------------------------
# The governance axis: sealed and required.
#
# The merge vocabulary says what a child MAY express. These two say what an
# ancestor may FORBID and DEMAND. That is a permissions concern rather than a
# merge one, which is why neither is a merge rule and why they are checked at
# different moments:
#
#   sealed:   at MERGE. A descendant changing a sealed path is wrong the moment
#             the chain resolves, whatever route the change came in by --
#             including an `options:`/`party_slots:` entry whose `target:` or
#             `effects:` writes the sealed metadata field at INSTANTIATION,
#             not just a direct edit of the definition tree itself.
#   required: at INSTANTIATION (see template_core.R). An abstract parent is
#             ALLOWED to leave a required path unset -- being required of
#             someone further down is the entire point -- so a merge-time check
#             would fire on exactly the templates meant to defer it.
#
# Both accumulate as a UNION down the chain and are never subtractive: a child
# cannot unseal what an ancestor sealed, nor drop an inherited requirement. A
# template's own `sealed:` binds its DESCENDANTS and not itself, since a seal
# that bound its declarer would forbid it from writing the very field it seals.

# The identity of one collection entry, whichever collection it came from.
# `options:`/`party_slots:`/`vocabulary_slots:` key on `id`, `datasets:` on the
# `as:`/`template:`/`source:`/`id:` precedence -- so try the id first and fall
# back, rather than making every caller know which collection it is holding.
dta_template_entry_key <- function(entry) {
  key <- dta_template_option_key(entry)
  if (is.na(key)) {
    key <- dta_template_dataset_key(entry)
  }
  key
}

# Read the value at a dotted path in a template definition, or NULL.
#
# list_get_path() (template_core.R) already walks a nested MAPPING, but a
# template is not all mappings: `options.header.default` addresses a field of an
# entry inside an unnamed SEQUENCE. This walks both, and resolves a sequence
# segment with the same identity function the merge and the verbs use, so a path
# names exactly what `modify:` would name. Any miss at any depth is NULL, which
# is what makes a path that matches nothing a silently dead seal -- the case
# validate_template() warns about.
#
# A key may itself contain a dot -- a column `Subject.ID` or `Wt. (kg)`, a
# rule `chk.1`, a dataset `v2.1` -- so at a sequence a RUN of segments may spell
# one entry key. Every earlier release took exactly the FIRST segment as the key,
# and a path that reading could address keeps its meaning -- with one deliberate
# exception, a path that ENDS WITH A DOT. It is read whole now, so that an id like
# `Dose No.` resolves: an old `version.` read '1.0' and is NULL now, `required:
# [options.]` fails and `sealed: [options.]` warns as dead -- loud, not silent.
# So:
#
# In a dataset's `columns` / `row_labels`:
#   1. the LONGEST run that is a declared key AND is followed by a column field
#      (the known names, see dta_template_column_fields());
#   2. only if there is none, the longest run that is a declared key, which may
#      end the path at the entry itself: that is how a whole column is sealed.
#   A column field name is the one thing that tells a column's field from the
#   rest of a longer id, so with columns `X` and `X.values` both declared,
#   `columns.X.values` is the field `values` of `X`, and lint_dta() warns about
#   the pair (column_id_shadows_field).
#
# In every other sequence (datasets, options, rules, ...), which have no list of
# field names to tell a field from the rest of an id:
#   1. the one-segment key, when it is declared and a segment remains after it
#      -- exactly what every earlier release read;
#   2. otherwise the longest declared run that leaves a segment, so that a dotted
#      key with no declared shorter prefix (`age.range`, `vit.v2`) resolves;
#   3. otherwise the declared run that ends the path at the entry.
#   So with rules `chk` and `chk.description` declared, `rules.chk.description`
#   is ALWAYS the field `description` of `chk`, present or not: when `chk` lacks
#   it a `required:` on the path fails and a seal on it is dead, rather than
#   either one silently reading the sibling rule. The accepted limitation: a
#   dotted key whose first segment is itself a declared key of the same list
#   cannot be reached by a path at all, with or without a field behind it: the
#   one-segment key is read first and the path is dead when that leads nowhere.
#
# A mapping takes one segment per key. There is no backtracking: when the chosen
# reading leads to nothing, the path is dead.
dta_template_path_get <- function(def, path) {
  path <- as.character(path)
  keys <- strsplit(path, ".", fixed = TRUE)[[1]]
  # strsplit() drops ONE trailing empty piece, which would turn the id
  # `Dose No.` into `Dose No`; put it back.
  # isTRUE(): a `sealed: [.na]` entry arrives as NA, which is no path and must
  # stay a dead seal rather than abort the reader.
  if (isTRUE(endsWith(path, "."))) {
    keys <- c(keys, "")
  }
  current <- def
  i <- 1L
  holder <- NA_character_ # the mapping key whose value `current` is
  while (i <= length(keys)) {
    if (!is.list(current) || length(current) == 0) {
      return(NULL)
    }
    if (dta_template_is_mapping(current)) {
      holder <- keys[[i]]
      current <- current[[holder]]
      i <- i + 1L
      next
    }
    # Every run of the remaining segments that spells an entry key, longest first.
    entry_keys <- vapply(current, dta_template_entry_key, character(1))
    remaining <- length(keys) - i + 1L
    runs <- rev(seq_len(remaining))
    run_key <- vapply(runs, function(run) paste(keys[i:(i + run - 1L)], collapse = "."), character(1))
    hit <- which(run_key %in% entry_keys)
    if (holder %in% c("columns", "row_labels")) {
      before_field <- hit[keys[i + runs[hit]] %in% dta_template_column_fields()]
      if (length(before_field) > 0) {
        hit <- before_field
      }
    } else {
      one_key <- hit[runs[hit] == 1L]
      leaves_segment <- hit[runs[hit] < remaining]
      if (remaining > 1L && length(one_key) > 0) {
        hit <- one_key
      } else if (length(leaves_segment) > 0) {
        hit <- leaves_segment
      }
    }
    if (length(hit) == 0) {
      return(NULL)
    }
    current <- current[[match(run_key[[hit[[1]]]], entry_keys)]]
    i <- i + runs[[hit[[1]]]]
    holder <- NA_character_
  }
  current
}

# The keys a column (or row label) spec can carry besides its `id`:
# dta_column_field_names() in the package. The app files are not part of the
# package namespace, so it is fetched from there -- the same way utils_dta.R
# reaches dta_dataset_spec_key() -- which keeps ONE list of what a column field
# is, shared with lint_dta() and with this path reader.
dta_template_column_fields <- function() {
  get("dta_column_field_names", envir = asNamespace("DTAtools"))()
}

# The union of a chain-accumulated path list, with an empty result normalised
# back to absent so a template that seals nothing carries no empty key around.
dta_template_union_paths <- function(parent_paths, child_paths) {
  merged <- union(
    as.character(parent_paths %||% character(0)),
    as.character(child_paths %||% character(0))
  )
  if (length(merged) == 0) {
    return(NULL)
  }
  merged
}

# Every path ONE options:/party_slots: entry could write once the template is
# instantiated (metadata, or a dataset's files) -- its `target:` where that is
# written (dta_template_target_applies(), template_core.R), and every `path:`
# and every name of a `set:` map inside `effects:` (the "__selection__"
# catch-all and the direct single-map form included) and inside `effects_all:`. This mirrors
# collect_option_effects() and dta_template_option_path() (template_core.R)
# structurally rather than reading either helper's return value, because both
# of those resolve to what ONE selected value does -- a seal has to hold for
# every value an author could ever pick, not just whichever one happens to be
# selected at merge time, so every branch of `effects:` is walked regardless
# of key. A party_slots: entry has no `effects:`, so it falls straight through
# to its `target:` -- the only path such an entry can ever write (see
# party_slot_target_valid(), party_profiles.R).
dta_template_entry_metadata_paths <- function(entry) {
  if (!is.list(entry)) {
    return(character(0))
  }

  ops <- list()
  # `[[` rather than `$`: `$effects` partially matches `effects_all`, which
  # would hide a `target:` declared next to an `effects_all:` block.
  eff <- entry[["effects"]] %||% list()
  if (dta_template_target_applies(entry)) {
    ops <- list(list(path = as.character(entry[["target"]])))
  }
  if (length(eff) > 0) {
    if (dta_template_is_op(eff)) {
      # The whole `effects:` block is ONE operation, not keyed by value.
      ops <- c(ops, list(eff))
    } else {
      for (block in eff) {
        if (is.list(block)) ops <- c(ops, dta_template_op_list(block))
      }
    }
  }
  if (length(entry[["effects_all"]] %||% list()) > 0) {
    ops <- c(ops, dta_template_op_list(entry[["effects_all"]]))
  }

  paths <- character(0)
  for (op in ops) {
    if (!is.list(op)) next
    if (!is.null(op$set) && is.list(op$set)) {
      paths <- c(paths, names(op$set))
    } else {
      p <- as.character(op$path %||% "")
      if (nzchar(p)) paths <- c(paths, p)
    }
  }
  unique(paths)
}

# Map one of the paths above into the address space `sealed:` paths use: a
# "metadata.…" path becomes "base.metadata.…" (`base:` is the metadata seed --
# dta_template_check_required() makes exactly this same correspondence in the
# other direction), and a "datasets.…" path is already in it. Anything else is
# not something an option effect could apply, so it maps to NA and is filtered
# out. As with vocabulary slots, a dataset seal matches only a path naming the
# dataset by the same id as the definition does.
dta_template_entry_seal_paths <- function(entry) {
  doc_paths <- dta_template_entry_metadata_paths(entry)
  seal_paths <- vapply(doc_paths, function(p) {
    if (identical(p, "metadata") || startsWith(p, "metadata.")) {
      paste0("base.", p)
    } else if (startsWith(p, "datasets.")) {
      p
    } else {
      NA_character_
    }
  }, character(1))
  unname(seal_paths[!is.na(seal_paths)])
}

# Do two dotted paths overlap -- equal, or one a dot-segment prefix of the
# other? A sealed "base.metadata.supplier" and a write path of
# "base.metadata.supplier.affiliation" name the same protected ground even
# though neither string equals the other, and a party slot always writes at
# exactly that coarser level (see party_slot_target_valid()).
dta_template_paths_overlap <- function(a, b) {
  if (is.na(a) || is.na(b)) {
    return(FALSE)
  }
  identical(a, b) || startsWith(a, paste0(b, ".")) || startsWith(b, paste0(a, "."))
}

# The ground ONE vocabulary slot writes once the template is instantiated, in
# the address space `sealed:` paths use: the column's `values:` and its
# `values_from:` binding (the slot drops the binding as well as writing the
# list -- apply_vocabulary_slot_overrides(), vocabulary.R), and every path that
# CONTAINS the column (the column itself, its dataset's column list, the
# dataset, `datasets`), because sealing any of those protects the values too.
#
# Kept as an explicit set and matched whole, not as a prefix comparison like
# dta_template_paths_overlap(): a column id may contain dots and spaces, and
# `...columns.Wt` is a prefix of `...columns.Wt. (kg).values` as a string
# without being any part of it. NULL for a target the slot grammar rejects --
# normalise_vocabulary_slots() reports that, with the slot's id.
dta_template_vocabulary_slot_paths <- function(entry) {
  if (!is.list(entry)) {
    return(list())
  }
  parts <- vocabulary_slot_target_parts(as.character(entry[["target"]] %||% ""))
  if (is.null(parts)) {
    return(list())
  }
  column <- paste("datasets", parts$dataset, parts$segment, parts$column, sep = ".")
  list(
    containing = c(
      "datasets",
      paste("datasets", parts$dataset, sep = "."),
      paste("datasets", parts$dataset, parts$segment, sep = "."),
      column
    ),
    fields = paste0(column, c(".values", ".values_from"))
  )
}

# Does a seal protect anything a vocabulary slot (see above) writes? Its own
# fields, or anything below them, or anything that contains the column.
dta_template_vocabulary_slot_hits_seal <- function(paths, sealed_path) {
  if (is.na(sealed_path)) {
    return(FALSE)
  }
  sealed_path %in% c(paths$containing, paths$fields) ||
    any(startsWith(sealed_path, paste0(paths$fields, ".")))
}

# Abort if the child changed anything the PARENT CHAIN sealed.
#
# Two routes are checked, both against the SAME `parent_def`/`merged` pair:
#
#   1) One comparison per sealed path, of the value before and after the
#      merge, rather than a guard inside each merge rule. A child can reach a
#      field by a `base:` override, a `modify:` verb, a `remove:`, an
#      explicit `null`, or a whole-section replacement, and comparing
#      resolved values catches every one of them without the seal knowing
#      which route was taken -- including routes added to the merge after
#      this was written.
#   2) Every `options:`/`party_slots:`/`vocabulary_slots:` entry in the merged
#      result whose *effect* -- not its own definition path -- reaches a
#      sealed field: a metadata field for an option or a party slot, a
#      column's `values:`/`values_from:` for a vocabulary slot. Route (1)
#      alone misses this: a child can ADD a brand-new option targeting
#      `metadata.title`, or MODIFY an inherited one that does, and the
#      definition VALUE at `base.metadata.title` never moves, because
#      `base:` itself was never touched -- the field only changes once
#      create_dta_from_template() applies the option's effect, far past
#      where route (1) looks. A vocabulary slot is the same: it rewrites the
#      column's permitted values at creation and leaves the definition tree
#      as it was. An entry survives this only when it is, key for key and
#      value for value, the SAME entry the parent chain already declared: a
#      template's own seals still do not bind itself, so a parent that
#      declares such an entry (and a child that leaves it untouched) is not a
#      violation.
dta_template_check_sealed <- function(parent_def, merged, child_id) {
  sealed_paths <- as.character(parent_def$sealed %||% character(0))
  if (length(sealed_paths) == 0) {
    return(invisible(NULL))
  }

  # The class is what validate_template() classifies on: cli wraps the
  # rendered message at the console width, so matching its text breaks for
  # some id/path lengths.
  abort_sealed <- function(path) {
    cli::cli_abort(
      c(
        "Template {.val {child_id}} changes {.field {path}}, which an ancestor sealed.",
        i = "A sealed path is fixed for every descendant. Drop the override here, or
             unseal it in the template that declares the seal."
      ),
      class = "dta_template_sealed_violation"
    )
  }

  for (path in sealed_paths) {
    before <- dta_template_path_get(parent_def, path)
    after <- dta_template_path_get(merged, path)
    if (!identical(before, after)) {
      abort_sealed(path)
    }
  }

  for (section in c("options", "party_slots", "vocabulary_slots")) {
    parent_items <- parent_def[[section]] %||% list()
    for (entry in merged[[section]] %||% list()) {
      write_paths <- if (identical(section, "vocabulary_slots")) {
        dta_template_vocabulary_slot_paths(entry)
      } else {
        dta_template_entry_seal_paths(entry)
      }
      if (length(write_paths) == 0) {
        next
      }
      for (sealed_path in sealed_paths) {
        overlaps <- if (identical(section, "vocabulary_slots")) {
          dta_template_vocabulary_slot_hits_seal(write_paths, sealed_path)
        } else {
          any(vapply(
            write_paths, dta_template_paths_overlap, logical(1),
            b = sealed_path
          ))
        }
        if (!overlaps) {
          next
        }
        key <- dta_template_entry_key(entry)
        parent_entry <- NULL
        if (!is.na(key)) {
          hit <- Filter(function(it) identical(dta_template_entry_key(it), key), parent_items)
          if (length(hit) > 0) {
            parent_entry <- hit[[1]]
          }
        }
        if (is.null(parent_entry) || !identical(parent_entry, entry)) {
          abort_sealed(sealed_path)
        }
      }
    }
  }

  invisible(NULL)
}

# Is the value at a required path actually filled?
#
# A blank is NOT a fill. The four states let an author write `key: ""` to mean
# "present but blank", which is a legitimate answer everywhere else -- but the
# point of `required:` is that somebody made a real choice, so an empty string
# fails it exactly as an absent key does. `NA` is not treated as blank: a
# scalar `NA` counts as filled.
dta_template_path_is_filled <- function(value) {
  if (is.null(value) || length(value) == 0) {
    return(FALSE)
  }
  # Recurse into a list rather than calling any non-empty one filled. The
  # metadata fields most worth requiring -- `supplier`, `receiver`,
  # `transmission` -- are lists, so a bare length check would accept
  # `supplier: {affiliation: ""}` as a real answer: present, structurally
  # non-empty, and carrying no information whatsoever.
  if (is.list(value)) {
    return(any(vapply(value, dta_template_path_is_filled, logical(1))))
  }
  if (is.character(value)) {
    return(any(nzchar(value)))
  }
  TRUE
}

# A collection must not end up holding two entries under the same identity key.
#
# This is not a tidiness rule. Every rule in this file addresses an entry BY its
# key and takes the FIRST match -- same-key merge, `remove:`, `order:`, and the
# path a seal is compared on. A duplicate therefore makes every entry after the
# first unreachable, and turns a seal into theatre: a child can leave the sealed
# entry untouched, append a second one under the same key carrying the value it
# actually wanted, and the before/after comparison sees only the first and
# passes. Verified reachable through `datasets:` in the bare list form, whose
# append step matches each child entry to at most one parent entry and appends
# the rest unconditionally.
dta_template_assert_unique_keys <- function(items, section, key_of) {
  keys <- vapply(items %||% list(), key_of, character(1))
  keys <- keys[!is.na(keys)]
  duplicates <- unique(keys[duplicated(keys)])
  if (length(duplicates) > 0) {
    n <- length(duplicates)
    shown <- paste(duplicates, collapse = ", ")
    cli::cli_abort(c(
      "{n} duplicated entr{?y/ies} in {.field {section}}: {shown}.",
      i = "Entries are addressed by identity, so all but the first would be unreachable."
    ))
  }
  invisible(items)
}

# Apply the four states to one COLLECTION section, deferring the actual merge
# to `merge_fn(parent_items, child_spec)`.
#
# An ABSENT section hands the parent's items back through `merge_fn` with an
# empty child rather than returning them raw: that keeps the parent running
# through dta_template_drop_unidentified() exactly as it always has, so a
# malformed parent entry is still reported at the same point it used to be.
#
# An EMPTY one returns nothing, the same way `base: {}` does. The two used to
# disagree -- an empty collection inherited while an empty mapping replaced --
# which is the asymmetry this whole vocabulary exists to remove. To keep the
# parent's entries, omit the section; to take a subset of them, use
# `inherit: [ids]`.
dta_template_merge_collection_section <- function(def, key, parent_items, merge_fn) {
  parent_items <- parent_items %||% list()
  state <- dta_template_section_state(def, key)

  if (identical(state, "drop")) {
    return(NULL)
  }
  if (identical(state, "empty")) {
    return(list())
  }
  if (identical(state, "absent")) {
    return(merge_fn(parent_items, list()))
  }
  merge_fn(parent_items, def[[key]])
}

# -----------------------------------------------------------------------------
# Mixins.
#
# `extends:` is single inheritance, so a template that wants a privacy block AND
# an assay block has to pick one as its parent and copy the other. `mixins:`
# composes reusable pieces instead, and stays auditable by being deliberately
# weaker than inheritance: a mixin is ABSTRACT, FLAT (it extends and mixes in
# nothing), and ADD-ONLY. Its content is folded into the effective parent and
# ANY overlap with the chain or another mixin is an error, so nothing depends
# on the order mixins are listed, there is no precedence to explain, and no
# diamond can form. The child then merges over the folded parent with the
# ordinary rules, so it can still modify or remove what a mixin supplied.

# The only sections a mixin contributes (its header fields never travel).
dta_template_mixin_sections <- c("options", "datasets", "party_slots", "vocabulary_slots")

# The `mixins:` list of a definition as a character vector (character(0) when
# absent). A bare string is a one-element list. Presence is read off names():
# `mixins: null` is an absent list, but `mixins: 7` or `[a, a]` is an error.
dta_template_mixin_refs <- function(def) {
  raw <- if ("mixins" %in% names(def)) def[["mixins"]] else NULL
  if (is.null(raw)) {
    return(character(0))
  }
  is_string <- function(x) is.character(x) && length(x) == 1 && !is.na(x) && nzchar(x)
  valid <- if (is.character(raw)) {
    all(vapply(as.list(raw), is_string, logical(1)))
  } else {
    is.list(raw) && is.null(names(raw)) && all(vapply(raw, is_string, logical(1)))
  }
  if (!valid) {
    cli::cli_abort(
      c(
        "{.field mixins} must be a list of non-empty template references.",
        i = "Write it as {.code mixins: [id@1.0, other@latest]}."
      ),
      class = "dta_template_mixin_invalid"
    )
  }
  refs <- as.character(unlist(raw))
  duplicated_refs <- paste(unique(refs[duplicated(refs)]), collapse = ", ")
  if (nzchar(duplicated_refs)) {
    cli::cli_abort(
      "{.field mixins} lists the same reference more than once: {duplicated_refs}.",
      class = "dta_template_mixin_invalid"
    )
  }
  refs
}

# Does `x` contain a NULL anywhere inside it? (A key written as `k: null`.)
dta_template_has_null <- function(x) {
  is.list(x) && any(vapply(seq_along(x), function(i) {
    is.null(x[[i]]) || dta_template_has_null(x[[i]])
  }, logical(1)))
}

# M2: is `mdef` a legal mixin? Aborts "dta_template_mixin_invalid" listing every
# problem at once, so an author fixes the mixin in one pass. Keys are detected
# with names(), because a key written as `null` is still present.
dta_template_check_mixin_shape <- function(mdef, ref_key, child_id) {
  present <- names(mdef)
  problems <- character(0)
  if (!isTRUE(mdef[["abstract"]])) {
    problems <- c(problems, "it is not abstract")
  }
  forbidden <- intersect(c("extends", "mixins", "sealed", "required", "variants", "order"), present)
  if (length(forbidden) > 0) {
    problems <- c(problems, paste0("it must not contain ", paste(forbidden, collapse = ", ")))
  }
  for (section in dta_template_mixin_sections) {
    if (!(section %in% present)) next
    value <- mdef[[section]]
    if (is.null(value)) {
      problems <- c(problems, paste0(section, " is null"))
    } else if (dta_template_is_mapping(value)) {
      problems <- c(problems, paste0(section, " uses the verb form, only a plain sequence is allowed"))
    } else if (any(vapply(value, function(e) is.list(e) && "remove" %in% names(e), logical(1)))) {
      problems <- c(problems, paste0(section, " contains an entry with remove"))
    }
  }
  if ("base" %in% present) {
    base <- mdef[["base"]]
    if (is.null(base)) {
      problems <- c(problems, "base is null")
    } else {
      if (length(base) > 0 && !dta_template_is_mapping(base)) {
        problems <- c(problems, "base is not a mapping")
      }
      if (dta_template_has_null(base)) {
        problems <- c(problems, "base contains a null value")
      }
      if (is.list(base) && "datasets" %in% names(base)) {
        problems <- c(problems, "base.datasets is not allowed, use a top-level datasets")
      }
    }
  }
  if (length(problems) > 0) {
    why <- paste(problems, collapse = "; ")
    cli::cli_abort(
      c(
        "Template {.val {child_id}} mixes in {.val {ref_key}}, which is not a valid mixin: {why}.",
        i = "A mixin is abstract, flat and add-only."
      ),
      class = "dta_template_mixin_invalid"
    )
  }
  invisible(mdef)
}

# Every leaf path of a nested mapping, dotted. A non-mapping value (scalar,
# sequence, or an empty {}) is one leaf.
dta_template_leaf_paths <- function(x, prefix = character(0)) {
  if (!dta_template_is_mapping(x)) {
    return(if (length(prefix) > 0) paste(prefix, collapse = ".") else character(0))
  }
  unlist(lapply(names(x), function(k) dta_template_leaf_paths(x[[k]], c(prefix, k))),
    use.names = FALSE
  ) %||% character(0)
}

# Disjoint deep merge of `add` into `acc`: two mappings under one key recurse,
# ANY other collision is a conflict. Returns list(value, conflict) where
# `conflict` is the dotted path of the first collision, or NULL.
dta_template_merge_disjoint <- function(acc, add, prefix = character(0)) {
  result <- acc
  for (k in names(add)) {
    here <- c(prefix, k)
    if (!(k %in% names(result))) {
      result[[k]] <- add[[k]]
      next
    }
    a <- result[[k]]
    b <- add[[k]]
    if (!(dta_template_is_mapping(a) && dta_template_is_mapping(b))) {
      return(list(value = NULL, conflict = paste(here, collapse = ".")))
    }
    sub <- dta_template_merge_disjoint(a, b, here)
    if (!is.null(sub$conflict)) {
      return(sub)
    }
    result[[k]] <- sub$value
  }
  list(value = result, conflict = NULL)
}

# Fold the mixins named by `refs` into `chain_def` (the resolved `extends:`
# chain, or list()). Returns list(def, keys): the folded definition and the
# resolved "id@version" of each mixin, in listed order.
#
# `inherited_mixins` are the "id@version" the chain already mixed in. Re-listing
# one is its own error rather than a collision, because the collision message
# ("section X key Y") would send the author hunting for a clash that is really
# a redundant line.
dta_template_fold_mixins <- function(chain_def, refs, resolve_ref, child_id,
                                     inherited_mixins = character(0)) {
  folded <- chain_def
  chain_label <- "the extends chain"

  # Who supplied what, so a conflict can name BOTH sides: a named character
  # vector per collection (key -> contributor), and one for base leaf paths.
  key_fns <- list(
    options = dta_template_option_key, party_slots = dta_template_option_key,
    vocabulary_slots = dta_template_option_key, datasets = dta_template_dataset_key
  )
  owners <- lapply(names(key_fns), function(section) {
    keys <- vapply(chain_def[[section]] %||% list(), key_fns[[section]], character(1))
    keys <- keys[!is.na(keys)]
    stats::setNames(rep(chain_label, length(keys)), keys)
  })
  names(owners) <- names(key_fns)
  base_owners <- stats::setNames(
    rep(chain_label, length(dta_template_leaf_paths(chain_def$base))),
    dta_template_leaf_paths(chain_def$base)
  )

  abort_conflict <- function(mixin_key, section, where, earlier) {
    cli::cli_abort(
      c(
        "Template {.val {child_id}} cannot mix in {.val {mixin_key}}: {.field {section}} {.val {where}} is already provided by {earlier}.",
        i = "Mixins are add-only, so what they provide must not overlap. Remove one of them, or resolve the overlap in the template that lists them."
      ),
      class = "dta_template_mixin_conflict"
    )
  }

  keys <- character(0)
  for (ref in refs) {
    m <- resolve_ref(ref)
    if (is.null(m)) {
      cli::cli_abort(
        "Template {.val {child_id}} mixes in unresolvable reference {.val {ref}}.",
        class = "dta_template_mixin_unresolved"
      )
    }
    mixin_key <- paste0(m$id, "@", m$version)
    dta_template_check_mixin_shape(m$def, mixin_key, child_id)

    if (mixin_key %in% inherited_mixins) {
      cli::cli_abort(
        "Template {.val {child_id}} mixes in {.val {mixin_key}}, which is already mixed in by an ancestor.",
        class = "dta_template_mixin_conflict"
      )
    }
    if (mixin_key %in% keys) {
      cli::cli_abort(
        "Template {.val {child_id}} mixes in {.val {mixin_key}} more than once.",
        class = "dta_template_mixin_conflict"
      )
    }
    contributor <- paste0("mixin ", mixin_key)

    # base: disjoint deep merge.
    madd <- m$def$base
    if (length(madd) > 0) {
      merged_base <- dta_template_merge_disjoint(folded$base %||% list(), madd)
      if (!is.null(merged_base$conflict)) {
        path <- merged_base$conflict
        hit <- which(names(base_owners) == path | startsWith(names(base_owners), paste0(path, ".")))
        earlier <- if (length(hit) > 0) base_owners[[hit[[1]]]] else chain_label
        abort_conflict(mixin_key, "base", path, earlier)
      }
      folded$base <- merged_base$value
      new_paths <- dta_template_leaf_paths(madd)
      base_owners <- c(base_owners, stats::setNames(rep(contributor, length(new_paths)), new_paths))
    }

    # Collections: key disjointness, appended after what is already there.
    for (section in names(key_fns)) {
      items <- m$def[[section]] %||% list()
      if (length(items) == 0) next
      dta_template_assert_unique_keys(items, section, key_fns[[section]])
      acc <- folded[[section]] %||% list()
      for (entry in items) {
        k <- key_fns[[section]](entry)
        if (!is.na(k)) {
          if (k %in% names(owners[[section]])) {
            abort_conflict(mixin_key, section, k, owners[[section]][[k]])
          }
          owners[[section]][[k]] <- contributor
        }
        acc[[length(acc) + 1L]] <- entry
      }
      folded[[section]] <- acc
    }
    keys <- c(keys, mixin_key)
  }
  list(def = folded, keys = keys)
}

# Resolve a template's `extends:` chain into one fully-merged definition.
#
# `resolve_ref` is `function(ref) -> list(def = <parent definition list>, id =
# <chr>, version = <chr>)`, or NULL when `ref` cannot be resolved. Injected
# rather than hard-coded so this file never has to know how a reference is
# looked up (see the file banner). `.depth`/`.seen` are recursion bookkeeping,
# not meant to be supplied by an external caller.
resolve_template_inheritance <- function(def, resolve_ref, .depth = 0L, .seen = character(0)) {
  # Every template -- the original child, and every def a resolver hands
  # back -- must declare its own id/version (never inherited, see below), so
  # this identity is always available to check against the lineage visited so
  # far. Comparing on the RESOLVED id@version rather than the raw `extends:`
  # string means "parent" and "parent@1.0" are recognised as the same node,
  # and a cycle is caught the moment the SAME node is reached twice, however
  # it was spelled at each hop.
  own_key <- paste0(as.character(def$id %||% ""), "@", as.character(def$version %||% ""))
  if (own_key %in% .seen) {
    cli::cli_abort(
      "Template inheritance cycle detected: {paste(c(.seen, own_key), collapse = ' -> ')}."
    )
  }

  ref <- def$extends
  has_extends <- !(is.null(ref) || !nzchar(as.character(ref)))
  mixin_refs <- dta_template_mixin_refs(def)
  if (!has_extends && length(mixin_refs) == 0) {
    return(list(def = def, lineage = character(0), mixins = character(0)))
  }

  if (has_extends) {
    if (.depth >= dta_template_max_inheritance_depth) {
      cli::cli_abort(
        "Template inheritance chain exceeds the depth limit of {dta_template_max_inheritance_depth}: {paste(c(.seen, own_key), collapse = ' -> ')}."
      )
    }

    parent <- resolve_ref(as.character(ref))
    if (is.null(parent)) {
      cli::cli_abort(
        "Template {.val {as.character(def$id %||% '<unknown>')}} extends unresolvable reference {.val {as.character(ref)}}."
      )
    }

    # Recurse into the PARENT first, so a grandparent is merged into the parent
    # before the parent (now fully resolved) is merged into this child -- that
    # ordering is what makes "the parent overrides the grandparent" hold no
    # matter how many levels away the grandparent is.
    parent_resolved <- resolve_template_inheritance(
      parent$def, resolve_ref,
      .depth = .depth + 1L, .seen = c(.seen, own_key)
    )
    parent_def <- parent_resolved$def
    lineage <- c(paste0(parent$id, "@", parent$version), parent_resolved$lineage)
    inherited_mixins <- parent_resolved$mixins %||% character(0)
  } else {
    # Mixins without `extends:`: the child merges over an EMPTY parent that the
    # mixins then fill, so the merge code below needs no second code path.
    parent_def <- list()
    lineage <- character(0)
    inherited_mixins <- character(0)
  }

  # Mixins are folded into the parent BEFORE the child merges over it, so the
  # child sees mixin content exactly as it sees inherited content (it may modify
  # or remove it) and a mixin can never override the child. Mixins do not count
  # toward the depth limit and cannot cycle: they are flat (see the shape check).
  own_mixins <- character(0)
  if (length(mixin_refs) > 0) {
    child_id <- as.character(def$id %||% "<unknown>")
    folded <- dta_template_fold_mixins(
      parent_def, mixin_refs, resolve_ref, child_id, inherited_mixins
    )
    # A mixin is not exempt from an ancestor's seal: content it adds that
    # reaches a sealed path, directly or through an option's effects, is a
    # violation. The mixin's own contribution is judged against the chain alone.
    dta_template_check_sealed(parent_def, folded$def, paste0(child_id, " (via its mixins)"))
    parent_def <- folded$def
    own_mixins <- folded$keys
  }

  merged <- parent_def

  # `base:` is a mapping and the rest are keyed sequences, but every one of
  # them reads the SAME four states off the child. That uniformity is the
  # point: absent inherits, a value overrides, `{}`/`[]` is empty, `null`
  # drops -- in every section, at every depth.
  merged$base <- switch(dta_template_section_state(def, "base"),
    absent = parent_def$base %||% list(),
    drop = NULL,
    empty = list(),
    value = dta_template_merge_value(parent_def$base %||% list(), def$base)
  )

  merged$options <- dta_template_merge_collection_section(
    def, "options", parent_def$options,
    function(parent_items, child_spec) {
      dta_template_merge_options(
        parent_items, child_spec,
        order = def$order, section = "options"
      )
    }
  )
  merged$datasets <- dta_template_merge_collection_section(
    def, "datasets", parent_def$datasets,
    function(parent_items, child_spec) {
      dta_template_merge_datasets(parent_items, child_spec, section = "datasets")
    }
  )
  # Vocabulary slots merge by id exactly as party slots do, and for the same
  # reason: a deviation template overriding one slot's default (or dropping it
  # with `remove: true`) must not have to restate the others.
  merged$vocabulary_slots <- dta_template_merge_collection_section(
    def, "vocabulary_slots", parent_def$vocabulary_slots,
    function(parent_items, child_spec) {
      dta_template_merge_options(parent_items, child_spec, section = "vocabulary_slots")
    }
  )
  # party_slots have no `remove:` requirement in the spec, but reusing the
  # options merge costs nothing and honours `remove:` there too if a template
  # author ever writes one -- harmless, not a feature anyone has to maintain
  # separately.
  merged$party_slots <- dta_template_merge_collection_section(
    def, "party_slots", parent_def$party_slots,
    function(parent_items, child_spec) {
      dta_template_merge_options(parent_items, child_spec, section = "party_slots")
    }
  )

  # The scalars read the same four states, so `label: ""` (blank but present)
  # and `label: null` (gone) stop being the same instruction.
  for (field in c("label", "description", "kind", "variants")) {
    state <- dta_template_section_state(def, field)
    if (identical(state, "absent")) {
      next
    }
    merged[[field]] <- if (identical(state, "drop")) NULL else def[[field]]
  }

  # id/version are NEVER inherited: every template file must declare its own,
  # and the merged result always keeps the CHILD's. A child that inherited its
  # parent's id would shadow the parent in the template
  # index and make `metadata$template` provenance a lie -- the very thing
  # dta_metadata_machine_fields() in template_core.R exists to prevent from
  # the other direction.
  merged$id <- def$id
  merged$version <- def$version
  # The date belongs to a version, so it is the child's own or none at all.
  merged$date <- def$date
  # `abstract` is not inherited either. It says that THIS file exists only to
  # be extended; a child of an abstract base is concrete unless it says
  # otherwise. Inheriting the flag would make every deviation of an abstract
  # standard uninstantiable until it wrote `abstract: false` -- a trap nothing
  # in the schema hints at, and the opposite of what an abstract base is for.
  merged$abstract <- def$abstract
  # `extends`/`order` are merge INSTRUCTIONS consumed above, not template
  # content -- neither belongs in the merged shape.
  # `mixins` is a merge instruction too: descendants inherit the CONTENT, and
  # their own `mixins:` apply at their own level.
  merged$extends <- NULL
  merged$mixins <- NULL
  merged$order <- NULL

  # Sealed is checked against `merged` while it still carries only the PARENT's
  # seals -- the child's own are unioned in below, and binding a template to its
  # own seal would forbid it from writing the field it is sealing.
  dta_template_check_sealed(parent_def, merged, as.character(def$id %||% "<unknown>"))
  if (length(parent_def$sealed %||% character(0)) > 0 && !is.null(merged$variants)) {
    dta_template_validate_variants(merged)
    for (choice in merged$variants$choices) {
      selection <- stats::setNames(list(choice$value), merged$variants$id)
      parent_effective <- parent_def
      # An ancestor may vary its own sealed fields. Preserve that exemption
      # only for the same selector/value, comparing fully effective definitions
      # so shared child options cannot change an inherited choice indirectly.
      if (identical(parent_def$variants$id, merged$variants$id) &&
        any(vapply(parent_def$variants$choices, function(it) {
          identical(it$value, choice$value)
        }, logical(1)))) {
        parent_effective <- resolve_template_variant(parent_def, selection)
      }
      dta_template_check_sealed(
        parent_effective, resolve_template_variant(merged, selection),
        as.character(def$id %||% "<unknown>")
      )
    }
  }
  merged$sealed <- dta_template_union_paths(parent_def$sealed, def$sealed)
  merged$required <- dta_template_union_paths(parent_def$required, def$required)

  list(
    def = merged,
    lineage = lineage,
    mixins = c(own_mixins, inherited_mixins)
  )
}
