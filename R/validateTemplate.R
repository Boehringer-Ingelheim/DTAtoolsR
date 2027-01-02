# -----------------------------------------------------------------------------
# validate_template(): CI-friendly linting for DTA templates, WITHOUT starting
# the Shiny app.
#
# The path is a library ROOT: dta-app.yaml directly in it, and one folder per
# file kind -- templates/ (creation + dataset templates), parties/,
# vocabulary/ and export-templates/ (Word templates). There is no
# fallback layout; a template file in the wrong folder is reported.
#
# The template engine (reading/normalising a template, merging an `extends:`
# chain, resolving a metadata/dataset target, applying a dataset patch,
# building a whole DTA from a creation template) lives entirely in
# inst/shiny/dta_app/R/*.R. Those files are auto-sourced by Shiny at launch and
# are NOT part of this package's namespace -- package code in R/ cannot call
# them directly. That split is a historical accident of where the template
# feature grew up, not a design choice: the engine ought to live in R/ proper,
# reachable from both the app and the package namespace without a private
# loader like the one below. Moving it is a larger refactor, deliberately not
# done here, because it touches every file the app sources and the app's own
# test harness (tests/testthat/helper-shinyapp.R) that already assumes the
# current split.
#
# .dta_template_engine() below is this file's OWN, package-side version of
# exactly the technique tests/testthat/helper-shinyapp.R's app_env() already
# uses to reach that same code from a test: source every helper file into a
# private environment and call into it. This file deliberately does NOT
# reimplement any of the engine's own logic (what a target resolves to,
# how an `extends:` chain merges, how a dataset patch applies) -- every check
# below either (a) calls straight into the sourced engine and turns a thrown
# condition into a reported row, or (b) consults a small, already-derived fact
# the engine itself exposes (e.g. `dta_template_metadata_fields()`). A second,
# hand-rolled copy of any of that logic would drift from the real one over
# time and end up validating something other than what the app actually does
# -- worse than not validating it at all.
#
# RULE: every list parsed from (or copied out of) a template author's YAML --
# `def`, a column, an option, an effect operation, a dataset entry, a
# vocabulary definition, and so on -- is read with `[[` (exact match), never
# `$`. `$` on a list falls back to PARTIAL name matching when there is no
# exact key, so `x$foo` silently returns `x$foobar` when `foo` is absent and
# `foobar` is the only key starting with `foo`. On YAML with real, adjacent
# field names (`values`/`values_from`, `dataset`/`datasets`,
# `effects`/`effects_all`), that turns "this field is absent" into "this
# field is present, with a different field's value" -- see the
# `col[["values"]]` and `def[["dataset"]]` call sites below for two field
# collisions this already bit. `$` stays fine for a list this file's OWN code
# constructs with a fixed, known key set (an internal record, a `dta_try()`
# result, the result/index data frames) -- those names are ours, so the hazard
# does not apply.
# -----------------------------------------------------------------------------

# ---- Engine access -----------------------------------------------------

# File-local cache: the app's R files are parsed once per R session, not once
# per validate_template() call.
.dta_template_engine_cache <- new.env(parent = emptyenv())

# Locate, source, and cache the app's template-engine code.
#
# The environment's parent is the PACKAGE namespace (not shiny's, unlike
# app_env() in the test harness): every .R file in inst/shiny/dta_app/R is
# sourced, and every function this file actually calls (from template_core.R,
# template_index.R, template_inherit.R, dataset_template.R, party_profiles.R,
# vocabulary.R) resolves everything it needs either from its own sibling
# file in the same sourced environment, or via a namespaced `pkg::fn()` call --
# none of them call an unqualified shiny/htmltools UI function at the TOP
# level of the file (only inside function bodies belonging to the UI-only
# files, which are sourced but never invoked here), so there is nothing in
# this environment's lookup chain that needs to reach shiny's namespace.
.dta_template_engine <- function() {
  if (!is.null(.dta_template_engine_cache$env)) {
    return(.dta_template_engine_cache$env)
  }

  app_dir <- system.file("shiny", "dta_app", package = "DTAtools")
  if (!nzchar(app_dir) || !dir.exists(app_dir)) {
    cli::cli_abort(c(
      "Could not locate the bundled Shiny app directory ({.file inst/shiny/dta_app}).",
      "i" = "validate_template() reuses the template engine that lives there; a
        development checkout missing {.file inst/} or a broken installation
        are the usual causes."
    ))
  }
  r_dir <- file.path(app_dir, "R")
  if (!dir.exists(r_dir)) {
    cli::cli_abort("Found {.file {app_dir}} but it has no {.file R/} directory of engine code.")
  }
  files <- sort(enc2utf8(list.files(r_dir, pattern = "[.][Rr]$", full.names = TRUE)), method = "radix")
  if (length(files) == 0) {
    cli::cli_abort("Found {.file {r_dir}} but it contains no {.file .R} files.")
  }

  env <- new.env(parent = asNamespace("DTAtools"))
  # THE TRAP this line closes (identical to app_env()'s in
  # tests/testthat/helper-shinyapp.R): several engine helpers locate bundled
  # assets with an UNQUALIFIED system.file(package = "DTAtools")
  # (resolve_template_dataset_path() in template_core.R, in particular, which
  # the instantiate-dry-run check below exercises). Under pkgload::load_all(),
  # only pkgload's own shim -- installed on the GLOBAL SEARCH PATH -- knows how
  # to resolve inst/ to the right place; an environment parented on a
  # namespace, like this one, never consults the search path. Binding the
  # caller's own (possibly shimmed) system.file() directly into this
  # environment closes that gap under both devtools::test()/load_all() and a
  # fully installed package, at zero cost either way.
  env$system.file <- system.file

  for (f in files) {
    sys.source(f, envir = env, keep.source = FALSE)
  }
  .dta_template_engine_cache$env <- env
  env
}

# Fetch one function from the engine environment by name, failing loudly (not
# with a confusing "attempt to apply non-function") if the engine has been
# renamed or reshuffled out from under this file.
.dta_template_engine_get <- function(name) {
  fn <- get0(name, envir = .dta_template_engine(), inherits = FALSE)
  if (!is.function(fn)) {
    cli::cli_abort(
      "Template engine function {.fn {name}} was not found in {.file inst/shiny/dta_app/R}."
    )
  }
  fn
}

# ---- Result shape -------------------------------------------------------

.dta_template_validation_columns <- function() {
  c("file", "kind", "id", "version", "severity", "code", "message")
}

# A zero-row data frame with the full column set -- never NULL, so "nothing to
# report" and "some issues found" share exactly one shape all the way through
# rbind()/order() below. Mirrors dta_template_index_empty()'s idiom in
# template_index.R.
.dta_template_validation_empty <- function() {
  cols <- .dta_template_validation_columns()
  as.data.frame(
    stats::setNames(lapply(cols, function(x) character(0)), cols),
    stringsAsFactors = FALSE
  )
}

# One issue row. `file`/`id`/`version` fall back to NA (never ""), the
# idiomatic R "missing" for a character column, so a caller can tell "declared
# as empty string" (were that ever possible) from "not present at all".
.dta_template_row <- function(file, kind, id, version, severity, code, message) {
  data.frame(
    file = as.character(file %||% NA_character_),
    kind = as.character(kind %||% NA_character_),
    id = as.character(id %||% NA_character_),
    version = as.character(version %||% NA_character_),
    severity = as.character(severity),
    code = as.character(code),
    message = as.character(message %||% NA_character_),
    stringsAsFactors = FALSE
  )
}

.dta_template_bind_rows <- function(rows) {
  if (length(rows) == 0) {
    return(.dta_template_validation_empty())
  }
  do.call(rbind, rows)
}

# ---- File discovery -------------------------------------------------------

# Listing of the library ROOT `dir` for one or more kinds, matching the
# engine's own convention (build_template_index() in template_index.R): each
# kind is read from its own folder directly below the root
# (dta_template_kind_dir()), non-recursively, by its per-kind suffix
# (dta_template_kind_pattern()) rather than a bare "*.yaml" glob, which would
# also sweep up unrelated YAML a folder happens to contain (a rules fixture, a
# dataset spec used by `source:`).
.dta_template_list_dir <- function(dir, kinds) {
  kind_dir <- .dta_template_engine_get("dta_template_kind_dir")
  kind_pattern <- .dta_template_engine_get("dta_template_kind_pattern")
  files <- unlist(
    lapply(
      kinds,
      function(k) {
        list.files(
          kind_dir(dir, k),
          pattern = kind_pattern(k), ignore.case = TRUE, full.names = TRUE, recursive = FALSE
        )
      }
    ),
    use.names = FALSE
  )
  # method = "radix" rather than the locale-dependent default: this file's
  # output (which file "wins" a duplicate-id@version, which file the strict
  # abort lists first) must not depend on which machine ran it. See the
  # project's own "locale collation diverges from CI" lesson.
  sort(enc2utf8(unique(files)), method = "radix")
}

# Recursive counterpart to .dta_template_list_dir(), used ONLY to find files the
# per-kind scan misses (.dta_template_check_placement(), below) -- never for
# anything that resolves a cross-file reference, where "the directory being
# validated is flat" is the documented contract.
#
# Same per-kind patterns as the non-recursive scan, so the two listings stay
# comparable by exact path, but with `recursive = TRUE` and a filter dropping
# any hit under a dot-led directory component (`.git`, `renv`, `.Rproj.user`,
# or any other dotfile-style directory a clone or an IDE leaves behind) --
# none of those ever holds an authored template, and `.git` in particular can
# be large enough that walking it on every call would be a real cost for no
# benefit.
.dta_template_list_nested <- function(dir, kinds) {
  hits <- lapply(kinds, function(k) {
    pat <- .dta_template_engine_get("dta_template_kind_pattern")(k)
    rel <- list.files(dir, pattern = pat, ignore.case = TRUE, recursive = TRUE)
    if (length(rel) == 0) {
      return(NULL)
    }
    data.frame(rel = rel, kind = k, stringsAsFactors = FALSE)
  })
  hits <- hits[!vapply(hits, is.null, logical(1))]
  if (length(hits) == 0) {
    return(data.frame(
      file = character(0), kind = character(0), rel = character(0),
      stringsAsFactors = FALSE
    ))
  }
  out <- do.call(rbind, hits)

  # `rel` is relative to `dir`, so its OWN directory components -- never
  # anything above `dir` -- are what decide "is this file inside a dot
  # directory"; a `dir` argument that itself sits below a dotfile must not
  # disqualify every file it contains.
  parts <- strsplit(out$rel, "[/\\]")
  under_dotdir <- vapply(parts, function(p) any(grepl("^[.]", utils::head(p, -1L))), logical(1))
  out <- out[!under_dotdir, , drop = FALSE]

  data.frame(
    file = file.path(dir, out$rel), kind = out$kind, rel = out$rel,
    stringsAsFactors = FALSE
  )
}

# ---- Reading one file exactly, without engine-level normalisation ------

# Parse ONE candidate file with the version-preserving handlers
# (dta_template_yaml_handlers(), template_core.R) so `version` survives as the
# literal text the author wrote, not a lossily-coerced double. This is
# deliberately a raw yaml::read_yaml() call, not one of the engine's own
# read_dta_creation_template()/read_dataset_template()/read_party_profile() --
# those enforce shape requirements (a `base:` section, a non-empty
# `datasets:`) that would turn "this file has a bad target path" into an
# opaque "template must contain a 'base' section" instead, for a file that is
# otherwise perfectly checkable. The engine's own readers are still used
# below, but only where their specific requirements are exactly what is being
# tested (the instantiate dry-run, an `extends:` parent lookup).
.dta_template_read_raw <- function(path) {
  handlers <- .dta_template_engine_get("dta_template_yaml_handlers")()
  # Borrowed from the engine like every other read here, and for one reason
  # beyond consistency: it muffles the connection warning a file that cannot be
  # opened raises BEFORE the error, which tryCatch(error = ) never intercepted.
  # A validator that returns findings must not also signal them.
  read <- .dta_template_engine_get("dta_template_read_yaml_quiet")(path, handlers = handlers)
  if (!read$ok) {
    return(list(
      ok = FALSE, kind = NA_character_, id = NA_character_, version = NA_character_,
      def = NULL, error = read$error
    ))
  }
  def <- read$value
  if (!is.list(def)) {
    return(list(
      ok = FALSE, kind = NA_character_, id = NA_character_, version = NA_character_,
      def = NULL, error = "Template YAML must be a mapping/object."
    ))
  }
  list(
    ok = TRUE,
    kind = .dta_template_scalar_chr(def[["kind"]]),
    id = .dta_template_scalar_chr(def[["id"]]),
    version = .dta_template_scalar_chr(def[["version"]]),
    def = def,
    error = NA_character_
  )
}

.dta_template_scalar_chr <- function(x) {
  if (is.null(x) || length(x) == 0) {
    return(NA_character_)
  }
  as.character(x[[1]])
}

# Was `version:` quoted as written? Re-reads the file WITHOUT the
# version-preserving handlers -- an unquoted numeric-looking scalar parses to
# a double there, a quoted one stays character -- which is exactly
# dta_template_version_is_exact()'s own contract (template_core.R). A second
# read is cheap and keeps this file from having to reverse-engineer "was it
# quoted" out of the handler-preserved text, which cannot be done: the
# handlers hand back the same string either way.
.dta_template_version_plain_is_exact <- function(path) {
  raw <- .dta_template_engine_get("dta_template_read_yaml_quiet")(path)$value
  if (!is.list(raw)) {
    return(TRUE) # cannot tell; do not manufacture a false positive
  }
  .dta_template_engine_get("dta_template_version_is_exact")(raw[["version"]])
}

# ---- Cross-file index (extends / datasets[].template / party profile ids) --

# A minimal id/version index, restricted to files that parsed and declared a
# recognised kind + non-empty id + non-empty version -- the only files that
# could ever legitimately be the TARGET of a reference. Handed straight to the
# engine's own resolve_template_ref() (template_index.R) for `extends:` and
# `datasets[].template` lookups, so "which version is latest" is decided by
# the exact same numeric_version() ranking the real app uses, not a
# hand-rolled comparison here.
.dta_template_build_index_df <- function(records) {
  paths <- names(records)
  all_kinds <- .dta_template_engine_get("dta_template_all_kinds")()

  kind <- vapply(paths, function(p) records[[p]]$kind %||% NA_character_, character(1))
  id <- vapply(paths, function(p) records[[p]]$id %||% NA_character_, character(1))
  version <- vapply(paths, function(p) records[[p]]$version %||% NA_character_, character(1))
  ok <- vapply(paths, function(p) isTRUE(records[[p]]$ok), logical(1))

  df <- data.frame(kind = kind, id = id, version = version, path = paths, stringsAsFactors = FALSE)
  keep <- ok & !is.na(df$kind) & !is.na(df$id) & !is.na(df$version) & df$kind %in% all_kinds
  df[keep, , drop = FALSE]
}

# `resolve_ref` for resolve_template_inheritance() (template_inherit.R):
# looks a reference up in the LOCAL library index only (never the app's own
# multi-root dta_creation_template_dirs()/dta_template_source_roots()) -- a
# private repo's CI runs against exactly the directory it checked out, and
# "resolved within the directory being validated" is the documented contract
# for extends_unresolved/extends_cycle.
.dta_template_extends_resolver <- function(index_df) {
  function(ref) {
    hit <- .dta_template_engine_get("resolve_template_ref")(index_df, ref, kind = "dta_creation_template")
    if (is.null(hit) || nrow(hit) == 0) {
      return(NULL)
    }
    parent <- .dta_template_engine_get("read_dta_creation_template")(hit$path[[1]])
    if (!isTRUE(parent$ok)) {
      return(NULL)
    }
    list(def = parent$value, id = hit$id[[1]], version = hit$version[[1]])
  }
}

# `resolve_ref` for resolve_vocabulary_inheritance() (vocabulary.R). Same
# local-directory-only contract as the creation-template resolver above, but a
# different return shape: that one feeds resolve_template_inheritance(), which
# wants list(def=, id=, version=), while the vocabulary resolver hands back the
# parent definition directly.
.dta_template_vocab_resolver <- function(index_df) {
  function(ref) {
    hit <- .dta_template_engine_get("resolve_template_ref")(index_df, ref, kind = "dta_vocabulary")
    if (is.null(hit) || nrow(hit) == 0) {
      return(NULL)
    }
    parent <- .dta_template_engine_get("read_vocabulary")(hit$path[[1]])
    if (!isTRUE(parent$ok)) {
      return(NULL)
    }
    parent$value
  }
}

# The same lookup, but returning a vocabulary whose `extends:` chain is
# resolved -- what every consumer that reads `terms` needs.
#
# The two are deliberately separate. resolve_vocabulary_inheritance() must be
# handed the RAW resolver above, because it owns the `.seen`/`.depth` recursion
# that detects a cycle; a resolver that resolved inheritance itself would reset
# that bookkeeping at every hop. Anything that then wants the terms -- a
# `values_from:` include list, a slot's offered menu -- must use THIS one, or a
# child vocabulary's inherited terms are invisible to the check and a perfectly
# valid `include:` gets reported as naming an unknown code.
.dta_template_vocab_resolved <- function(index_df) {
  lookup <- .dta_template_vocab_resolver(index_df)
  function(ref) {
    raw <- lookup(ref)
    if (is.null(raw)) {
      return(NULL)
    }
    .dta_template_engine_get("resolve_vocabulary_inheritance")(raw, lookup)
  }
}

# ---- Target-path extraction (shared by metadata and dataset targets) -----

# Every literal path an option could write, across EVERY branch of its
# `effects:`/`effects_all:` -- not just whichever branch a default selection
# would currently pick. This is deliberate and is the whole reason
# target_machine_owned exists as a standalone check rather than relying on the
# instantiate dry-run alone: a forged-provenance target hidden behind an
# option's non-default branch would never be exercised by a dry run using
# default selections, and would otherwise ship undetected.
.dta_template_option_targets <- function(opt) {
  if (!is.list(opt)) {
    return(character(0))
  }
  paths <- character(0)

  target <- as.character(opt[["target"]] %||% "")
  if (nzchar(target)) {
    paths <- c(paths, target)
  }

  # `opt[["effects"]]`, NOT `opt$effects`: 'effects' is a strict prefix of the
  # sibling key 'effects_all', read separately two lines down. An option
  # authored with ONLY 'effects_all:' (no 'effects:') would have `opt$effects`
  # partial-match onto 'effects_all', handing this branch a plain
  # list-of-operations where it expects either a single {path:,value:} map or
  # a list keyed by option value -- silently wrong input shape, currently
  # harmless only by accident (an unnamed list has no "path" name and no
  # names() to iterate, so this branch happens to contribute zero paths either
  # way), not by design.
  eff <- opt[["effects"]] %||% list()
  if (.dta_template_engine_get("dta_template_is_op")(eff)) {
    # A single operation written directly as a map, not keyed by value --
    # mirrors collect_option_effects()'s own direct-map branch
    # (template_core.R).
    paths <- c(paths, .dta_template_effect_op_paths(eff))
  } else if (is.list(eff)) {
    for (key in names(eff)) {
      paths <- c(paths, .dta_template_effect_op_paths(eff[[key]]))
    }
  }

  paths <- c(paths, .dta_template_effect_op_paths(opt[["effects_all"]] %||% list()))
  unique(paths[nzchar(paths)])
}

# What an option can write to the document metadata, over every branch: a list of
# values named by their top-level metadata field. An option's label, description
# and choice labels are shown to the author and written nowhere.
.dta_template_option_metadata <- function(opt) {
  if (!is.list(opt)) {
    return(list())
  }
  engine <- .dta_template_engine_get
  op_list <- engine("dta_template_op_list")
  eff <- opt[["effects"]] %||% list()
  branches <- if (engine("dta_template_is_op")(eff)) list(eff) else unname(as.list(eff))
  ops <- unlist(lapply(c(branches, list(opt[["effects_all"]])), op_list), recursive = FALSE)
  if (engine("dta_template_target_applies")(opt)) {
    ops <- c(ops, list(list(path = opt[["target"]], value = "__selection__")))
  }
  out <- list()
  for (op in ops) {
    pairs <- if (!is.list(op)) {
      list()
    } else if (is.list(op[["set"]])) {
      op[["set"]]
    } else {
      stats::setNames(list(op[["value"]]), as.character(op[["path"]] %||% "")[1])
    }
    for (path in grep("^metadata\\.[^.]", names(pairs), value = TRUE)) {
      value <- pairs[[path]]
      if (identical(value, "__selection__")) {
        value <- c(opt[["default"]], unname(engine("dta_template_choices")(opt)))
      }
      field <- strsplit(path, ".", fixed = TRUE)[[1]][[2]]
      out <- c(out, stats::setNames(list(value), field))
    }
  }
  out
}

# The path(s) named by one branch of an `effects:`/`effects_all:` list -- each
# entry is either `{path:, value:}` or `{set: {<path>: <value>, ...}}`, the
# same two shapes collect_option_effects() (template_core.R) reads.
.dta_template_effect_op_paths <- function(ops) {
  paths <- character(0)
  if (!is.list(ops)) {
    return(paths)
  }
  for (op in .dta_template_engine_get("dta_template_op_list")(ops)) {
    if (!is.list(op)) next
    if (!is.null(op[["set"]]) && is.list(op[["set"]])) {
      paths <- c(paths, names(op[["set"]]))
    } else if (!is.null(op[["path"]])) {
      paths <- c(paths, as.character(op[["path"]]))
    }
  }
  paths
}

# Classify a `metadata.*`-rooted target against the engine's own allowed/
# machine-owned field lists (template_core.R). Deliberately just a name
# lookup, not a call into apply_template_metadata_path() against a throwaway
# DTA: dta_template_metadata_fields()/dta_metadata_machine_fields() ARE the
# engine's single source of truth for this decision, so consulting them
# directly is already full reuse, not a parallel copy of it.
.dta_template_classify_metadata_target <- function(path, allowed, machine) {
  parts <- strsplit(as.character(path %||% ""), "\\.")[[1]]
  if (length(parts) < 2 || !identical(parts[[1]], "metadata")) {
    return("invalid")
  }
  top <- parts[[2]]
  if (top %in% machine) {
    return("machine")
  }
  if (top %in% allowed && .dta_template_metadata_tail_known(top, parts[-(1:2)])) {
    return("ok")
  }
  "invalid"
}

# Whether the keys a target names below a metadata field are ones that field's
# nested mappings have.
.dta_template_metadata_tail_known <- function(top, tail) {
  keys <- .dta_metadata_keys
  if (length(tail) == 0L) {
    return(TRUE)
  }
  if (top %in% c("receiver", "supplier")) {
    below <- tail[-1]
    return(switch(tail[[1]],
      affiliation = length(below) == 0L || (length(below) == 1L && below %in% keys$affiliation),
      # A contact is addressed by its position in the list, counted from 1.
      contacts = length(below) == 0L || (grepl("^[0-9]*[1-9][0-9]*$", below[[1]]) &&
        (length(below) == 1L || (length(below) == 2L && below[[2]] %in% keys$contact))),
      FALSE
    ))
  }
  top != "transmission" || (length(tail) == 1L && tail[[1]] %in% keys$transmission)
}

# The message of an engine key check that aborts for a key, NULL when it passes.
# Any other error is a malformed shape, which the dry run below reports.
.dta_template_key_problem <- function(check) {
  tryCatch(
    {
      check
      NULL
    },
    dta_template_unknown_key = function(e) conditionMessage(e),
    error = function(e) NULL
  )
}

# ---- Per-file checks --------------------------------------------------

.dta_template_check_file <- function(path, rec, index_df, resolve_extends) {
  rows <- list()
  add <- function(kind, id, version, severity, code, message) {
    rows[[length(rows) + 1L]] <<- .dta_template_row(path, kind, id, version, severity, code, message)
  }

  if (!isTRUE(rec$ok)) {
    add(NA_character_, NA_character_, NA_character_, "error", "parse_failed", rec$error)
    return(.dta_template_bind_rows(rows))
  }

  def <- rec$def
  kind <- rec$kind
  id <- rec$id
  version <- rec$version
  all_kinds <- .dta_template_engine_get("dta_template_all_kinds")()
  kind_known <- !is.na(kind) && kind %in% all_kinds

  # The app picks a file's kind from its NAME, never from `kind:`, so a file
  # whose suffix names another kind is loaded as that other kind (or, for a
  # party profile in templates/, rejected by its reader). Only a basename that
  # matches exactly one kind pattern is judged for that; an unsuffixed one is a
  # different problem (it is never loaded) and not this rule's business.
  kind_pattern <- .dta_template_engine_get("dta_template_kind_pattern")
  by_name <- all_kinds[vapply(
    all_kinds, function(k) grepl(kind_pattern(k), basename(path), ignore.case = TRUE), logical(1)
  )]
  # A file that carries a template suffix is one the app means to load. If its
  # header cannot be trusted (an unknown kind, no id, no version) the app does
  # not offer it: build_template_index() sets it aside and the picker names it
  # among the skipped files, so a template its author wrote is not there to
  # choose, and that is an error; a file with no such suffix is only a warning,
  # as it is never offered anyway.
  header_severity <- if (length(by_name) > 0L) "error" else "warning"

  if (!kind_known) {
    add(
      kind, id, version, header_severity, "kind_unknown",
      sprintf("kind '%s' is not one of the known template kinds (%s).", kind, paste(all_kinds, collapse = ", "))
    )
  } else {
    if (length(by_name) == 1L && !identical(by_name, kind)) {
      add(
        kind, id, version, "error", "kind_suffix_mismatch",
        sprintf(
          "File name says kind '%s' but the file declares kind '%s'; the app picks the kind from the file name, so it is loaded as '%s'. Rename the file or correct `kind:`.",
          by_name, kind, by_name
        )
      )
    }
  }

  if (is.na(id) || !nzchar(id)) {
    add(kind, id, version, header_severity, "id_missing", "Template is missing a non-empty 'id' field.")
  }

  version_present <- !is.na(version) && nzchar(version)
  if (!version_present) {
    add(kind, id, version, header_severity, "version_missing", "Template is missing a non-empty 'version' field.")
  } else {
    if (!.dta_template_version_plain_is_exact(path)) {
      add(
        kind, id, version, "error", "version_unquoted",
        sprintf(
          "version %s was not quoted in the YAML; an unquoted numeric version can silently lose precision (1.10 reads as 1.1). Quote it as \"%s\".",
          version, version
        )
      )
    }
    version_ok <- tryCatch(
      {
        numeric_version(version, strict = TRUE)
        TRUE
      },
      error = function(e) FALSE
    )
    if (!version_ok) {
      add(
        kind, id, version, "warning", "version_unparseable",
        sprintf("version '%s' does not parse as a numeric_version().", version)
      )
    }
  }

  if (!kind_known) {
    return(.dta_template_bind_rows(rows))
  }

  # An option whose id or target is a list or a number cannot be judged further,
  # and no template holding one is read by the app. Asked of the values as YAML
  # types them, which `def` no longer shows.
  if (kind %in% c("dta_creation_template", "dta_dataset_template")) {
    typed <- tryCatch(suppressWarnings(.dta_template_engine_get("dta_template_read_yaml")(path)), error = function(e) def)
    problems <- .dta_template_engine_get("dta_template_option_problems")(typed)
    for (problem in problems) {
      add(kind, id, version, "error", "option_invalid", problem)
    }
    if (length(problems) > 0) {
      return(.dta_template_bind_rows(rows))
    }
  }

  # A ${...} token the engine does not know is never substituted: it reaches
  # the document as literal text, and in a filename pattern it makes the
  # pattern match nothing. A misspelt ${studyid} is the case this catches.
  if (kind %in% c("dta_creation_template", "dta_dataset_template")) {
    known <- .dta_template_engine_get("dta_template_known_tokens")()
    for (tok in .dta_template_unknown_tokens(def, known)) {
      add(
        kind, id, version, "warning", "token_unknown",
        sprintf(
          "Placeholder %s is not one the template engine fills in, so it stays in the document as literal text. Known placeholders: %s.",
          tok, paste(known, collapse = ", ")
        )
      )
    }
    # Known is not the same as known everywhere: ${version} is filled in only
    # in the document metadata, never in a dataset body nor in the study
    # identity.
    bodies <- if (identical(kind, "dta_dataset_template")) {
      def[["dataset"]]
    } else {
      list(
        def[["datasets"]], def[["base"]][["datasets"]],
        lapply(def[["variants"]][["choices"]] %||% list(), function(ch) ch[["datasets"]]),
        def[["base"]][["metadata"]][["study"]],
        lapply(def[["options"]] %||% list(), function(opt) {
          written <- .dta_template_option_metadata(opt)
          written[names(written) == "study"]
        })
      )
    }
    if ("${version}" %in% .dta_template_unknown_tokens(bodies, setdiff(known, "${version}"))) {
      add(
        kind, id, version, "warning", "token_unknown",
        "Placeholder ${version} is filled in only in the document metadata outside `study:`, so in a dataset or in the study identity it stays literal text."
      )
    }
  }

  kind_rows <- if (identical(kind, "dta_creation_template")) {
    .dta_template_check_creation(path, id, version, def, index_df, resolve_extends)
  } else if (identical(kind, "dta_dataset_template")) {
    .dta_template_check_dataset_tpl(path, id, version, def, index_df)
  } else if (identical(kind, "dta_vocabulary")) {
    .dta_template_check_vocabulary(path, id, version, index_df)
  } else if (identical(kind, "dta_party_profile")) {
    .dta_template_check_party(path, id, version)
  } else {
    list()
  }

  .dta_template_bind_rows(c(rows, kind_rows))
}

# Every distinct ${...} token in the parsed template's text values that is not
# in `known`, in order of appearance. Keys and YAML comments are not scanned:
# only a value is ever substituted.
.dta_template_unknown_tokens <- function(def, known) {
  # unlist() makes every leaf text as soon as one is; with none, there is no
  # token to find.
  values <- unlist(def, use.names = FALSE)
  if (!is.character(values)) {
    return(character(0))
  }
  found <- unlist(regmatches(values, gregexpr("\\$\\{[^}]*\\}", values)), use.names = FALSE)
  setdiff(unique(found), known)
}

# A party profile is validated by the reader the app itself uses; a file it
# rejects never appears in the party picker.
.dta_template_check_party <- function(path, id, version) {
  # A validator must not also signal its findings (cf. the note on
  # .dta_template_read_raw()), so every warning of the reader is muffled. One
  # of them is also reported as a finding: the reader drops a malformed contact
  # with a warning of its own class and goes on, so the profile is accepted
  # without that contact, which the author has to be told. Any other warning
  # (an incomplete last line, say) says nothing about the profile.
  dropped <- character(0)
  read <- withCallingHandlers(
    .dta_template_engine_get("read_party_profile")(path),
    warning = function(w) {
      if (inherits(w, "dta_party_contact_dropped")) {
        dropped <<- c(dropped, conditionMessage(w))
      }
      invokeRestart("muffleWarning")
    }
  )
  rows <- lapply(dropped, function(message) {
    .dta_template_row(path, "dta_party_profile", id, version, "warning", "party_contact_dropped", message)
  })
  if (!isTRUE(read$ok)) {
    rows <- c(rows, list(.dta_template_row(
      path, "dta_party_profile", id, version, "error", "party_profile_invalid", read$error
    )))
  }
  # The values as the file has them: the reader drops a malformed contact, which
  # would shift the positions named here.
  typed <- tryCatch(suppressWarnings(.dta_template_engine_get("dta_template_read_yaml")(path)), error = function(e) NULL)
  found <- if (is.list(typed)) {
    c(
      .dta_template_judge_unquoted(typed[["affiliation"]], "affiliation"),
      .dta_template_judge_unquoted(typed[["contacts"]], "contacts")
    )
  }
  c(rows, lapply(unname(found), function(f) {
    .dta_template_row(path, "dta_party_profile", id, version, f[[1]], f[[2]], f[[3]])
  }))
}

# Every structural + dry-run-build check specific to a creation template.
.dta_template_check_creation <- function(path, id, version, def, index_df, resolve_extends) {
  rows <- list()
  add <- function(severity, code, message) {
    rows[[length(rows) + 1L]] <<- .dta_template_row(path, "dta_creation_template", id, version, severity, code, message)
  }
  variants_valid <- tryCatch(
    {
      .dta_template_engine_get("dta_template_validate_variants")(def)
      TRUE
    },
    error = function(e) e
  )
  if (inherits(variants_valid, "condition")) {
    add("error", "variant_invalid", conditionMessage(variants_valid))
    return(rows)
  }

  allowed_fields <- .dta_template_engine_get("dta_template_metadata_fields")()
  machine_fields <- .dta_template_engine_get("dta_metadata_machine_fields")()

  # ---- target_invalid / target_machine_owned ------------------------------
  opts <- .dta_template_own_entries(def[["options"]])
  variant_choices <- def[["variants"]][["choices"]] %||% list()
  if (is.list(variant_choices)) {
    opts <- c(opts, unlist(lapply(variant_choices, function(choice) {
      if (is.list(choice)) .dta_template_own_entries(choice[["options"]]) else list()
    }), recursive = FALSE))
  }
  rows <- c(rows, .dta_template_check_entry_ids(path, "dta_creation_template", id, version, list(
    option = opts,
    `party slot` = .dta_template_own_entries(def[["party_slots"]]),
    `vocabulary slot` = .dta_template_own_entries(def[["vocabulary_slots"]])
  )))
  if (is.list(opts)) {
    for (opt in opts) {
      for (p in .dta_template_option_targets(opt)) {
        # A dataset's files; whether that dataset exists, and whether the value
        # builds, is for the dry run below.
        if (startsWith(p, "datasets.")) {
          if (!grepl(.dta_template_engine_get("dta_template_files_path_pattern")(), p, perl = TRUE)) {
            add("warning", "target_invalid", sprintf(
              "target '%s' is not a dataset's files: of a dataset, only datasets.<id>.files or datasets.<id>.files.<field> can be written.", p
            ))
          }
          next
        }
        cls <- .dta_template_classify_metadata_target(p, allowed_fields, machine_fields)
        if (identical(cls, "machine")) {
          add(
            "error", "target_machine_owned",
            sprintf("target '%s' names a machine-owned metadata field; a template may never set it.", p)
          )
        } else if (identical(cls, "invalid")) {
          add("warning", "target_invalid", sprintf("target '%s' does not resolve to a known metadata field.", p))
        }
      }
    }
  }

  # ---- prior_versions_invalid ----------------------------------------------
  # The same reader, and the same bound, the picker's history uses -- every
  # entry must precede the template's OLDEST version in the directory, since
  # that one and every later one have their changes computed -- so a malformed
  # entry fails CI rather than showing up as an error line in the app.
  rank <- .dta_template_engine_get("template_version_rank")
  own_versions <- index_df$version[index_df$kind == "dta_creation_template" & index_df$id == id]
  own_versions <- c(own_versions[!is.na(rank(own_versions))], if (!is.na(version) && nzchar(version)) version)
  oldest <- if (length(own_versions) > 0) own_versions[order(rank(own_versions))][[1]]
  prior <- .dta_template_engine_get("template_prior_versions")(path, before = oldest)
  for (problem in prior$problems) {
    add("error", "prior_versions_invalid", problem)
  }

  # The definition as merged with everything it inherits. Read here, once,
  # because the slot checks below need it as much as the dry run further down.
  read_res <- .dta_template_engine_get("read_dta_creation_template")(path)
  resolved <- if (isTRUE(read_res$ok)) {
    tryCatch(
      .dta_template_engine_get("resolve_template_inheritance")(read_res$value, resolve_extends),
      error = function(e) e
    )
  }
  # The slots this FILE writes, as they stand after the merge. Its own section
  # cannot be checked as written: a child may use the verb form, or a bare
  # entry that only changes one field of an inherited slot, and neither is a
  # complete slot until merged. Slots it merely inherits are checked in the
  # file that wrote them, not again in every descendant.
  own_slots <- function(section) {
    spec <- def[[section]]
    # A template with no `extends:` and no mixins never reaches
    # dta_template_merge_options(), so resolved$def[[section]] is `spec`
    # itself, verbatim -- no id-matching has anything inherited to tell
    # itself apart from, and an id-less entry here was never passed through
    # dta_template_drop_unidentified() (that only runs inside the merge).
    no_merge <- length(resolved$lineage) == 0 && length(resolved$mixins) == 0
    if (is.null(resolved) || inherits(resolved, "error") || no_merge) {
      # Nothing merged to read (the failure is reported below, or there was
      # nothing to merge), so check what is complete as written: a bare
      # list's entries, or the verb form's add: entries. A modify: entry is
      # only a fragment until merged.
      if (.dta_template_engine_get("dta_template_is_mapping")(spec)) {
        return(.dta_template_engine_get("dta_template_verb_entries")(spec[["add"]]))
      }
      return(spec %||% list())
    }
    own_ids <- vapply(
      .dta_template_own_entries(spec),
      .dta_template_engine_get("dta_template_option_key"),
      character(1)
    )
    Filter(
      function(s) {
        key <- .dta_template_engine_get("dta_template_option_key")(s)
        !is.na(key) && key %in% own_ids
      },
      resolved$def[[section]] %||% list()
    )
  }

  # ---- target_ignored -------------------------------------------------------
  # Judged on the merged option, since a child may add the `effects:` to an
  # option whose `target:` it inherits; a variant choice is merged the same way.
  merged_options <- own_slots("options")
  for (choice in if (is.list(variant_choices)) variant_choices else list()) {
    if (!is.list(choice) || !is.list(choice[["options"]])) next
    option_key <- .dta_template_engine_get("dta_template_option_key")
    mine <- vapply(.dta_template_own_entries(choice[["options"]]), option_key, character(1))
    # Unresolved, `def` is the file as written, which may use the verb form.
    base_options <- if (is.null(resolved) || inherits(resolved, "error")) {
      .dta_template_own_entries(def[["options"]])
    } else {
      resolved$def[["options"]]
    }
    merged <- tryCatch(
      .dta_template_engine_get("dta_template_merge_options")(base_options %||% list(), choice[["options"]]),
      error = function(e) list()
    )
    merged_options <- c(merged_options, Filter(function(o) isTRUE(option_key(o) %in% mine), merged))
  }
  for (message in unique(unlist(lapply(merged_options, .dta_template_target_ignored)))) {
    add("warning", "target_ignored", message)
  }

  # ---- party_slot_invalid --------------------------------------------------
  norm_slots <- tryCatch(
    .dta_template_engine_get("normalise_party_slots")(own_slots("party_slots")),
    error = function(e) e
  )
  if (inherits(norm_slots, "error")) {
    add("warning", "party_slot_invalid", conditionMessage(norm_slots))
  } else {
    local_profile_ids <- index_df$id[index_df$kind == "dta_party_profile"]
    for (slot in norm_slots) {
      unknown <- setdiff(slot[["profiles"]], local_profile_ids)
      if (length(unknown) > 0) {
        add(
          "warning", "party_slot_invalid",
          sprintf("party slot '%s' names unknown profile id(s): %s.", slot[["id"]], paste(unknown, collapse = ", "))
        )
      }
    }
  }

  # ---- vocab_slot_invalid / vocab_slot_unresolved -------------------------
  rows <- c(rows, .dta_template_check_vocab_slots(path, id, version, own_slots("vocabulary_slots"), index_df))

  # ---- dataset_template_unresolved / patch_incoherent ---------------------
  # Variant choices cannot use the verb form (dta_template_validate_variants()
  # rejects it), so their entries are taken as written.
  ds_entries <- .dta_template_own_entries(def[["datasets"]] %||% def[["base"]][["datasets"]])
  if (is.list(variant_choices)) {
    ds_entries <- c(ds_entries, unlist(lapply(variant_choices, function(choice) {
      if (is.list(choice)) choice[["datasets"]] %||% list() else list()
    }), recursive = FALSE))
  }
  if (is.list(ds_entries)) {
    for (entry in ds_entries) {
      if (!is.list(entry)) next
      tpl_ref <- as.character(entry[["template"]] %||% "")
      # Each of these keys is refused when a document is created from the
      # template. An entry that names neither a template nor a file is a
      # dataset body or a child's override of an inherited entry.
      bad_entry <- .dta_template_key_problem(
        if (identical(.dta_template_engine_get("template_dataset_entry_kind")(entry), "inline")) {
          .dta_template_engine_get("dta_template_check_keys")(
            .dta_template_engine_get("dta_template_drop_unset")(entry, dta_dataset_keys()),
            c(dta_dataset_keys(), "remove", "as", "options", "patch"), "an entry of datasets"
          )
        } else {
          .dta_template_engine_get("dta_template_check_entry")(entry, dta_dataset_keys())
        }
      )
      if (!is.null(bad_entry)) {
        add("error", "dataset_entry_unknown_key", bad_entry)
      }
      bad_patch <- .dta_template_key_problem(
        .dta_template_engine_get("dta_template_check_patch")(entry[["patch"]])
      )
      if (!is.null(bad_patch)) {
        add("error", "patch_unknown_key", bad_patch)
      }
      if (!nzchar(tpl_ref)) {
        # An INLINE dataset body, authored in the creation template itself. Its
        # columns can carry a vocabulary binding exactly as a dataset
        # template's can, and nothing else in this function would look at them.
        # Nothing but the body itself can supply its id, so a missing one is
        # an error -- and an abstract template never reaches the dry-run below.
        identity <- .dta_template_dataset_identity_issue(entry)
        if (!is.null(identity)) {
          add("error", identity$code, paste0("Inline dataset: ", identity$message))
        }
        rows <- c(rows, .dta_template_check_bindings(
          path, id, version, entry, index_df,
          kind = "dta_creation_template"
        ))
        next
      }

      hit <- .dta_template_engine_get("resolve_template_ref")(index_df, tpl_ref, kind = "dta_dataset_template")
      if (is.null(hit) || nrow(hit) == 0) {
        add(
          "warning", "dataset_template_unresolved",
          sprintf("datasets[].template '%s' does not resolve to a dataset template in this directory.", tpl_ref)
        )
        next
      }

      if (!is.null(entry[["options"]]) || !is.null(entry[["patch"]])) {
        ds_read <- .dta_template_engine_get("read_dataset_template")(hit$path[[1]])
        if (isTRUE(ds_read$ok)) {
          bad_option <- .dta_template_key_problem(
            .dta_template_engine_get("dta_template_check_entry_options")(entry[["options"]], ds_read$value)
          )
          if (!is.null(bad_option)) {
            add("error", "dataset_option_unknown", bad_option)
          }
        }
        if (isTRUE(ds_read$ok) && !is.null(entry[["patch"]]) && is.null(bad_patch)) {
          patch_res <- tryCatch(
            .dta_template_engine_get("apply_dataset_patch")(ds_read$value[["dataset"]], entry[["patch"]]),
            error = function(e) e
          )
          if (inherits(patch_res, "error")) {
            add("warning", "patch_incoherent", conditionMessage(patch_res))
          } else {
            # The PATCHED body, not the template's own: a patch can add a
            # column with a binding, or re-bind an existing one, and the
            # post-patch column list is the only place both are visible.
            rows <- c(rows, .dta_template_check_bindings(
              path, id, version, patch_res$dataset, index_df,
              kind = "dta_creation_template"
            ))
          }
        }
      }
    }
  }

  # ---- extends resolution + instantiate dry-run ---------------------------
  #
  # These two share one pass, because a chain that cannot resolve has no
  # merged definition to build from at all -- both the specific diagnostic
  # (extends_unresolved/extends_cycle, reported at "warning" -- resolution is
  # scoped to just this directory, and a private repo legitimately extending a
  # base template shipped elsewhere, e.g. in this package's own
  # inst/extdata/library, would otherwise show a false positive here every
  # single run) and the blunt, always-authoritative instantiate_failed
  # (reported at "error", since a template that cannot even resolve its own
  # base can never be built, regardless of what lives outside this directory)
  # are raised together.
  abstract <- isTRUE(def[["abstract"]])
  # A malformed `mixins:` value fails inside the READER, whose dta_try() turns
  # the classed condition into a plain string -- so without this check the
  # validator could only say instantiate_failed, and nothing at all for an
  # abstract template. Ask the same shape check directly, on the raw file.
  mixins_shape <- tryCatch(
    {
      .dta_template_engine_get("dta_template_mixin_refs")(def)
      NULL
    },
    error = function(e) e
  )
  if (inherits(mixins_shape, "error")) {
    add("error", "mixin_invalid", conditionMessage(mixins_shape))
  }
  # read_res and resolved were computed above, ahead of the slot checks.
  if (!isTRUE(read_res$ok)) {
    if (!abstract) {
      add("error", "instantiate_failed", read_res$error)
    }
  } else {
    if (inherits(resolved, "error")) {
      msg <- conditionMessage(resolved)
      # Mixin conditions are told apart by CLASS, and first: a mixin message
      # names author-supplied ids, so a text test could be fooled by an id that
      # happens to contain "cycle detected". An unresolvable mixin is a warning
      # for the same reason extends_unresolved is (the library may live
      # elsewhere); an invalid or conflicting one is the author's own error.
      code <- if (inherits(resolved, "dta_template_mixin_unresolved")) {
        "mixin_unresolved"
      } else if (inherits(resolved, "dta_template_mixin_invalid")) {
        "mixin_invalid"
      } else if (inherits(resolved, "dta_template_mixin_conflict")) {
        "mixin_conflict"
      } else if (grepl("cycle detected", msg, fixed = TRUE) || grepl("exceeds the depth limit", msg, fixed = TRUE)) {
        "extends_cycle"
      } else if (inherits(resolved, "dta_template_sealed_violation")) {
        # A seal violation is not an unresolvable reference: the chain resolved
        # fine and the template then broke a rule an ancestor set. Reporting it
        # as extends_unresolved would send the author looking for a missing
        # parent that is sitting right there.
        "sealed_violation"
      } else {
        "extends_unresolved"
      }
      add(if (code %in% c("mixin_invalid", "mixin_conflict")) "error" else "warning", code, msg)
      if (!abstract) {
        add("error", "instantiate_failed", msg)
      }
    } else {
      # A sealed path that matches nothing protects nothing, and it fails
      # SILENTLY: the seal compares the value before and after the merge, and a
      # path that resolves to NULL on both sides is identical, so every
      # descendant passes. Only a typo ever produces that, which is why this is
      # worth a run of the validator rather than being left to be discovered
      # when a supplier overrides the clause it was supposed to protect.
      #
      # Checked on the RESOLVED definition, and for abstract templates too: an
      # abstract parent is the most likely place for a seal to be declared, and
      # it may well be sealing a path it inherited rather than one it wrote.
      path_get <- .dta_template_engine_get("dta_template_path_get")
      for (sealed_path in as.character(resolved$def$sealed %||% character(0))) {
        if (is.null(path_get(resolved$def, sealed_path))) {
          add(
            "warning", "sealed_path_unknown",
            sprintf(
              "Sealed path '%s' matches nothing in this template, so it protects nothing.",
              sealed_path
            )
          )
        }
      }
    }
    if (!inherits(resolved, "error") && !abstract) {
      # Shape defaults are applied to the RESOLVED definition, never to the
      # file as read: an absent key is how a child says "inherit", so filling
      # one in ahead of the merge would turn that into an override. See
      # dta_template_finalize_def() in template_core.R.
      finalized <- tryCatch(
        .dta_template_engine_get("dta_template_finalize_def")(resolved$def),
        error = function(e) e
      )
      if (inherits(finalized, "error")) {
        add("error", "instantiate_failed", conditionMessage(finalized))
        return(rows)
      }
      resolved$def <- finalized
      # `index = index_df`: without it, create_dta_from_template() takes its
      # ORIGINAL dataset-building path, under which a `datasets[].template`
      # entry is simply unreachable (template_core.R's own docstring) and
      # would always fail here regardless of whether the entry -- and any
      # `patch:` on it -- is actually coherent. Passing the local index routes
      # dataset building through build_template_datasets() (template_create.R)
      # instead, so this dry-run exercises the SAME code path a real
      # instantiation would, and patch_incoherent/dataset_template_unresolved
      # stay genuinely distinct signals from a build failure, not a
      # foregone conclusion for every template using this feature.
      spec <- resolved$def[["variants"]]
      selections <- if (is.null(spec)) {
        list(list())
      } else {
        lapply(spec[["choices"]], function(choice) {
          stats::setNames(list(choice[["value"]]), spec[["id"]])
        })
      }
      for (selection in selections) {
        selected_def <- .dta_template_engine_get("resolve_template_variant")(resolved$def, selection)
        prefix <- if (is.null(spec)) "" else paste0("[", selection[[spec[["id"]]]], "] ")
        found <- .dta_template_dry_build(selected_def, path, selection, index_df)
        for (f in found) add(f[[1]], f[[2]], paste0(prefix, f[[3]]))
        # Another answer to an option that writes a dataset's files builds
        # another document, so each is built too; only what the build above did
        # not already report is added.
        for (answer in .dta_template_dataset_answers(selected_def)) {
          again <- .dta_template_dry_build(selected_def, path, c(selection, answer), index_df)
          answered <- paste0(prefix, "[", names(answer), "=", format(answer[[1]]), "] ")
          for (f in setdiff(again, found)) add(f[[1]], f[[2]], paste0(answered, f[[3]]))
        }
      }
    }
  }

  rows
}

# The answers a dry run tries besides the defaults: every listed choice and
# effect key of each option that writes a dataset's files.
# ponytail: one option at a time, so two options that only clash together are
# not seen; a cross product would be the upgrade.
.dta_template_dataset_answers <- function(def) {
  write_paths <- .dta_template_engine_get("dta_template_entry_metadata_paths")
  out <- list()
  for (opt in def[["options"]] %||% list()) {
    id <- as.character(opt[["id"]] %||% "")
    if (!nzchar(id) || !any(startsWith(write_paths(opt), "datasets."))) next
    values <- if (identical(tolower(as.character(opt[["type"]] %||% "")), "boolean")) {
      list(TRUE, FALSE)
    } else {
      listed <- tryCatch(
        unname(.dta_template_engine_get("dta_template_choices")(opt)),
        error = function(e) character(0)
      )
      eff <- opt[["effects"]]
      keys <- if (.dta_template_engine_get("dta_template_is_op")(eff)) {
        character(0)
      } else {
        setdiff(names(eff), c("", "__selection__"))
      }
      # A listed choice in its declared type, as the dialog hands it over.
      typed <- .dta_template_engine_get("dta_template_typed_value")
      lapply(unique(c(listed, keys)), function(text) typed(opt, text))
    }
    for (value in values) out[[length(out) + 1L]] <- stats::setNames(list(value), id)
  }
  out
}

# Why `target:` of `opt` is never written for some answer, or NULL. `effects:`
# that write metadata replace it (dta_template_target_applies()), which is only
# harmless when `effects_all:` or every branch writes the target itself.
.dta_template_target_ignored <- function(opt) {
  if (!is.list(opt)) {
    return(NULL)
  }
  target <- as.character(opt[["target"]] %||% "")
  if (!nzchar(target) || .dta_template_engine_get("dta_template_target_applies")(opt)) {
    return(NULL)
  }
  if (target %in% .dta_template_effect_op_paths(opt[["effects_all"]] %||% list())) {
    return(NULL)
  }
  eff <- opt[["effects"]]
  # A single operation written directly as a map is its own only branch.
  branches <- if (.dta_template_engine_get("dta_template_is_op")(eff)) list(eff) else eff
  if (all(vapply(branches, function(ops) target %in% .dta_template_effect_op_paths(ops), logical(1)))) {
    return(NULL)
  }
  sprintf(
    "option '%s': `target: %s` is not written, because `effects:` replaces it. Write the target in every branch or in `effects_all:`, or drop `target:`.",
    as.character(opt[["id"]] %||% ""), target
  )
}

# An unquoted value written into a text key can be changed (1.10 reads as 1.1,
# 0123 as 83, No as FALSE): each path at or below `path` where `value` has one,
# as c(severity, code, message) named by the path. For a version and the study
# identity that is any number or yes/no, for another text key a yes/no or a
# number that is no R integer. `listed`: the value is one the option offers or a
# boolean option's own, so only the version and the study identity judge it.
.dta_template_judge_unquoted <- function(value, path, key = sub(".*\\.", "", path), listed = FALSE) {
  if (is.list(value)) {
    keys <- names(value) %||% rep(key, length(value))
    at <- names(value) %||% seq_along(value)
    return(unlist(lapply(seq_along(value), function(i) {
      .dta_template_judge_unquoted(value[[i]], paste0(path, ".", at[[i]]), keys[[i]], listed)
    }), recursive = FALSE))
  }
  code <- if (grepl("^metadata\\.study($|\\.)", path)) {
    "study_unquoted"
  } else if (grepl("^metadata\\.(version$|version_history\\..*version$)", path)) {
    "version_unquoted"
  } else {
    "text_unquoted"
  }
  changed <- if (code != "text_unquoted") {
    is.numeric(value) || is.logical(value)
  } else {
    !listed && !key %in% .dta_template_engine_get("dta_template_non_text_keys")() &&
      (is.logical(value) || is.double(value)) && !inherits(value, "Date")
  }
  if (!changed) {
    return(list())
  }
  stats::setNames(list(c("error", code, sprintf(
    "%s is given a number or yes/no that is not quoted in the YAML, so what is written can differ from what was typed (1.10 reads as 1.1, 0123 as 83, No as FALSE). Quote it.",
    path
  ))), path)
}

# Every such value a creation template can write into the metadata or a
# dataset's files, each path once.
.dta_template_unquoted_values <- function(def) {
  # Every list(path, value) an `effects:` block writes, however it is keyed.
  pairs <- function(x) {
    if (!is.list(x)) {
      list()
    } else if (is.character(x[["path"]])) {
      list(list(x[["path"]], x[["value"]]))
    } else if (is.list(x[["set"]])) {
      unname(Map(list, names(x[["set"]]), x[["set"]]))
    } else {
      do.call(c, unname(lapply(x, pairs)))
    }
  }
  base <- def[["base"]][["metadata"]]
  found <- if (length(base) > 0) .dta_template_judge_unquoted(base, "metadata")
  for (opt in def[["options"]] %||% list()) {
    own <- if (.dta_template_engine_get("dta_template_target_applies")(opt)) {
      list(list(opt[["target"]], "__selection__"))
    }
    for (write in c(own, pairs(opt[["effects"]]), pairs(opt[["effects_all"]]))) {
      path <- as.character(write[[1]])
      if (length(path) != 1L || !grepl("^(metadata\\.|datasets\\..*\\.files($|\\.))", path)) next
      value <- write[[2]]
      listed <- FALSE
      if (identical(value, "__selection__")) {
        value <- opt[["default"]]
        offered <- lapply(unname(as.list(opt[["choices"]])), function(x) if (is.list(x)) x[["value"]] else x)
        listed <- identical(tolower(as.character(opt[["type"]] %||% "")), "boolean") ||
          any(vapply(offered, identical, logical(1), value))
        # A decimal that is offered can be picked; a small whole number is
        # written as it stands.
        for (x in Filter(is.double, offered)) found <- c(found, .dta_template_judge_unquoted(x, path, listed = TRUE))
      }
      found <- c(found, .dta_template_judge_unquoted(value, path, listed = listed))
    }
  }
  unname(found[!duplicated(names(found))])
}

# One dry-run build of a resolved creation definition with `selections`, and
# what it finds, each as c(severity, code, message).
.dta_template_dry_build <- function(def, path, selections, index_df) {
  dry_study <- .dta_template_engine_get("dta_template_dry_study")(def)
  # The build reads every party profile it uses, and the reader warns about a
  # contact it drops. That is reported once, as party_contact_dropped, against
  # the profile file (.dta_template_check_party()); the validator does not also
  # signal it here, once more for each template that builds with the profile.
  build_res <- withCallingHandlers(
    .dta_template_engine_get("create_dta_from_template")(
      def, path, selections = selections,
      index = index_df,
      vocab_selections = .dta_template_vocab_dry_selections(def, index_df),
      # Nobody answers the study identity in a dry run, so a dataset body
      # using ${study.id} / ${study.protocol_id} would fail on the
      # unanswered question rather than on anything wrong with it.
      study_fallback = dry_study,
      # The one stand-in the guide, the history and a rebase use too.
      party_selections = .dta_template_engine_get("dta_template_party_dry_selections")(def, index_df)
    ),
    dta_party_contact_dropped = function(w) invokeRestart("muffleWarning")
  )
  study_used <- .dta_template_study_tokens_used(def, index_df)
  found <- .dta_template_unquoted_values(def)
  if (!isTRUE(build_res$ok)) {
    return(c(found, list(c(
      "error", "instantiate_failed",
      paste0(build_res$error, .dta_template_dry_study_hint(build_res$error, dry_study, study_used))
    ))))
  }
  unanswered <- .dta_template_unanswered_study_tokens(def, study_used)
  for (key in names(unanswered)) {
    found[[length(found) + 1L]] <- c(
      "warning", "study_token_unanswered",
      sprintf(
        "The document uses %s, but no option and no base metadata of this template supplies it, so creating a new document fails; only a draft carrying the study identity over from an existing document gets one. Add an option with `target: %s`.",
        unanswered[[key]], paste0("metadata.study.", key)
      )
    )
  }
  if (.dta_template_version_unanswered(def)) {
    found[[length(found) + 1L]] <- c(
      "warning", "version_token_unanswered",
      "The document metadata uses ${version}, but no option and no base metadata of this template sets the version of the document, so the placeholder is replaced with nothing. Set `base.metadata.version`, or add an option with `target: metadata.version`."
    )
  }
  # Lint only what built: a failed build is already instantiate_failed.
  # The class invariant keeps errors out of a built DTA, so in practice
  # these are the linter's warnings.
  lint <- .dta_template_lint_rows(build_res$value)
  for (i in seq_len(if (is.null(lint)) 0L else nrow(lint))) {
    found[[length(found) + 1L]] <- c(
      # A template library must not ship overlapping file names: the
      # linter's warning is an error here (D16).
      if (identical(lint$code[[i]], "file_name_conflict")) "error" else lint$severity[[i]],
      lint$code[[i]],
      .dta_template_lint_message("", lint[i, , drop = FALSE])
    )
  }
  # The BUILT datasets, not the raw `datasets:` entries: a `modify:` or
  # `remove: true` entry, a mixin or an inherited dataset is only part
  # of what is declared, and a patch may add the file. What reaches a
  # person creating a document is the built dataset, so that is judged.
  built <- datasets(build_res$value)
  for (ds_id in names(built)) {
    if (length(built[[ds_id]]@files) == 0L) {
      found[[length(found) + 1L]] <- c("warning", "dataset_no_files", .dta_template_no_files_message(ds_id))
    }
  }
  found
}

# The study tokens (`${study.id}`, `${study.protocol_id}` and their
# `_underscore` forms) a creation template's documents can contain: anywhere in
# its own resolved definition -- base metadata, options, inline datasets,
# patches, mixins and parents already merged in -- or in the body or options of
# a dataset template it imports. Read from the definitions, not the built
# document, so a template that merely contains the stand-in text (a column
# called STUDY-ID) is not taken for one using a token. Every one of these is
# resolved at creation; a `path:`/`source:` dataset file is not, and is not
# read.
#
# One element per token found, named by the study field it comes from (`id` or
# `protocol_id`), so a field used in both forms appears twice.
.dta_template_study_tokens_used <- function(def, index_df) {
  values <- unlist(def, use.names = FALSE)
  resolve_ref <- .dta_template_engine_get("resolve_template_ref")
  read_ds <- .dta_template_engine_get("read_dataset_template")
  entries <- c(def[["datasets"]] %||% list(), def[["base"]][["datasets"]] %||% list())
  for (entry in entries) {
    ref <- if (is.list(entry)) as.character(entry[["template"]] %||% "")[1] else ""
    if (is.na(ref) || !nzchar(ref)) next
    hit <- tryCatch(resolve_ref(index_df, ref, kind = "dta_dataset_template"), error = function(e) NULL)
    if (is.null(hit) || nrow(hit) == 0) next
    rd <- tryCatch(read_ds(hit$path[[1]]), error = function(e) NULL)
    if (isTRUE(rd$ok)) {
      values <- c(values, unlist(rd$value[["dataset"]], use.names = FALSE), unlist(rd$value[["options"]], use.names = FALSE))
    }
  }
  values <- as.character(values)
  tokens <- list(
    id = c("${study.id}", "${study.id_underscore}"),
    protocol_id = c("${study.protocol_id}", "${study.protocol_id_underscore}")
  )
  found <- lapply(tokens, function(ts) {
    ts[vapply(ts, function(t) any(grepl(t, values, fixed = TRUE)), logical(1))]
  })
  stats::setNames(unlist(found, use.names = FALSE), rep(names(found), lengths(found)))
}

# When a dry build failed on the stand-in study identity itself (its text is in
# the error: "values 'STUDY-ID' is not a valid Num"), say so and how to give the
# dry run a value the dataset accepts. "" otherwise. Only the stand-ins of
# tokens the template actually uses (`used`, one element per token, named by
# study field) are looked for, each as that token writes it -- an `_underscore`
# token with its hyphens written as underscores -- and only as a whole word, so
# a short suggestion such as "1" does not match every error containing the
# digit.
.dta_template_dry_study_hint <- function(error, dry_study, used) {
  escape <- .dta_template_engine_get("dta_template_regex_escape")
  seen <- character(0)
  for (i in seq_along(used)) {
    standin <- dry_study[[names(used)[[i]]]]
    if (is.null(standin)) next
    if (grepl("_underscore}", used[[i]], fixed = TRUE)) {
      standin <- chartr("-", "_", standin)
    }
    if (grepl(paste0("(^|[^[:alnum:]_])", escape(standin), "([^[:alnum:]_]|$)"), error, perl = TRUE)) {
      seen <- c(seen, standin)
    }
  }
  if (length(seen) == 0L) {
    return("")
  }
  sprintf(
    paste(
      " (The dry run stood in '%s' for a study identity nobody has entered yet. If a dataset",
      "constrains its shape -- a numeric or narrow column, a pattern -- give the option that asks",
      "for it a realistic first `choices:` suggestion; the dry run uses that instead.)"
    ),
    paste(unique(seen), collapse = "' / '")
  )
}

# Of the study tokens a template uses (`used`, from
# .dta_template_study_tokens_used()), the ones it cannot answer: no option
# writes that study field (.dta_template_option_targets() reads `target:`,
# `effects:` and `set:` alike) and its base metadata does not set it, so a
# fresh document can never get a value.
.dta_template_unanswered_study_tokens <- function(def, used) {
  targets <- unlist(lapply(def[["options"]] %||% list(), .dta_template_option_targets), use.names = FALSE)
  base_study <- def[["base"]][["metadata"]][["study"]]
  out <- character(0)
  for (key in unique(names(used))) {
    base_value <- base_study[[key]]
    answered <- any(targets %in% c(paste0("metadata.study.", key), "metadata.study")) ||
      (is.character(base_value) && length(base_value) == 1L && !is.na(base_value) && nzchar(trimws(base_value)))
    if (!answered) {
      # Named by study field, so the caller can name the target that answers it
      # whichever form of the token the template wrote.
      out[[key]] <- used[[key]]
    }
  }
  out
}

# Whether the metadata a resolved definition writes holds ${version} while nothing
# in it sets the version. A dataset is left out: the token is not filled in there.
.dta_template_version_unanswered <- function(def) {
  metadata <- def[["base"]][["metadata"]]
  options <- def[["options"]] %||% list()
  written <- c(metadata, unlist(lapply(options, .dta_template_option_metadata), recursive = FALSE))
  # The study identity is the source of tokens; none is filled in there.
  used <- any(grepl("${version}", unlist(written[names(written) != "study"], use.names = FALSE), fixed = TRUE))
  version <- as.character(metadata[["version"]] %||% "")
  targets <- unlist(lapply(options, .dta_template_option_targets), use.names = FALSE)
  used && !any(nzchar(version)) && !"metadata.version" %in% targets
}

# The one wording for a dataset that declares no files, shared by the dataset
# template check and the creation template's dry-run so the two cannot drift.
.dta_template_no_files_message <- function(dataset_id) {
  sprintf(
    "Dataset '%s' declares no files, so nothing can be loaded into it. Add a 'files:' entry (filename and type).",
    as.character(dataset_id)[[1]]
  )
}

# lint_dta() over `x`, as findings. A linter that aborts has judged nothing, and
# "nothing" must not read as "no findings": a template whose columns and rules
# were never examined would come back clean and its repository's CI would go
# green. The abort is a finding of its own, an error, carrying the cause.
.dta_template_lint_rows <- function(x) {
  tryCatch(
    lint_dta(x),
    error = function(e) {
      data.frame(
        dataset = "", object = "linter", id = NA_character_,
        severity = "error", code = "lint_failed",
        message = paste0(
          "aborted, so this template's columns and rules were not judged: ",
          conditionMessage(e)
        ),
        stringsAsFactors = FALSE
      )
    }
  )
}

# One lint_dta() row as a template-row message: "[variant] dataset/object id: text".
.dta_template_lint_message <- function(prefix, row) {
  where <- paste(
    c(if (nzchar(row$dataset)) row$dataset, row$object, if (!is.na(row$id)) row$id),
    collapse = " "
  )
  paste0(prefix, where, ": ", row$message)
}

# An option or a slot without a usable `id` is dropped when the template is
# used: what it writes is never written, and a slot marked `required:` is never
# asked for. `entries` is a list of entries per noun.
.dta_template_check_entry_ids <- function(path, kind, id, version, entries) {
  rows <- list()
  for (noun in names(entries)) {
    no_id <- vapply(entries[[noun]], function(entry) {
      !is.list(entry) || length(entry[["id"]]) != 1L || !nzchar(as.character(entry[["id"]]))
    }, logical(1))
    for (i in which(no_id)) {
      rows[[length(rows) + 1L]] <- .dta_template_row(
        path, kind, id, version, "error", "entry_id_missing",
        sprintf("The %s at position %d of those this file writes has no 'id', so it is dropped when the template is used.", noun, i)
      )
    }
  }
  rows
}

# The entries a file itself writes in a keyed collection section (`options:`,
# `datasets:`, `party_slots:`, `vocabulary_slots:`), in either form: the bare
# sequence, or the verb mapping's add: and modify: (the other verbs hold ids,
# not entries; see dta_template_parse_collection()).
.dta_template_own_entries <- function(spec) {
  if (.dta_template_engine_get("dta_template_is_mapping")(spec)) {
    verb_entries <- .dta_template_engine_get("dta_template_verb_entries")
    return(c(verb_entries(spec[["add"]]), verb_entries(spec[["modify"]])))
  }
  if (is.list(spec)) spec else list()
}

# Structural checks for the `vocabulary_slots:` entries `raw` (complete,
# un-normalised slots) of a creation template.
.dta_template_check_vocab_slots <- function(path, id, version, raw, index_df) {
  rows <- list()
  add <- function(severity, code, message) {
    rows[[length(rows) + 1L]] <<- .dta_template_row(path, "dta_creation_template", id, version, severity, code, message)
  }

  if (!is.list(raw) || length(raw) == 0) {
    return(rows)
  }

  slots <- tryCatch(
    .dta_template_engine_get("normalise_vocabulary_slots")(raw),
    error = function(e) e
  )
  if (inherits(slots, "condition")) {
    add("error", "vocab_slot_invalid", conditionMessage(slots))
    return(rows)
  }

  resolver <- .dta_template_vocab_resolved(index_df)
  for (slot in slots) {
    vocab <- tryCatch(resolver(slot[["vocabulary"]]), error = function(e) e)
    if (inherits(vocab, "condition")) {
      add("error", "vocab_slot_invalid", conditionMessage(vocab))
      next
    }
    if (is.null(vocab)) {
      add(
        "warning", "vocab_slot_unresolved",
        sprintf(
          "vocabulary slot '%s' names vocabulary '%s', which does not resolve within the directory being validated.",
          slot[["id"]], slot[["vocabulary"]]
        )
      )
      next
    }

    terms <- tryCatch(
      .dta_template_engine_get("vocabulary_terms")(vocab, include = slot[["include"]], exclude = slot[["exclude"]]),
      error = function(e) e
    )
    if (inherits(terms, "condition")) {
      add("error", "vocab_slot_invalid", conditionMessage(terms))
      next
    }

    # A default the slot does not itself offer is dead on arrival: the picker
    # cannot show it, so the slot silently starts empty.
    codes <- vapply(terms, function(t) as.character(t[["code"]]), character(1))
    stale <- setdiff(slot[["default"]], codes)
    if (length(stale) > 0) {
      add(
        "error", "vocab_slot_invalid",
        sprintf(
          "vocabulary slot '%s' defaults to %s, which this slot does not offer.",
          slot[["id"]], paste(sprintf("'%s'", stale), collapse = ", ")
        )
      )
    }
  }

  rows
}

# Selections to drive the instantiate dry-run with.
#
# Every slot's own `default:`, topped up to its `min:` from the head of the
# offered terms when the default does not reach it. WITHOUT this, a slot that
# legitimately requires a choice (`min: 1`, no default -- "the author must
# pick") would abort the dry run and be reported as instantiate_failed, which
# would be wrong: the template is fine, it simply has not been filled in. The
# dry run stands in for a user who picked the minimum, not for one who
# submitted an empty form.
#
# A slot with no `default:` and no `min:` gets NO entry, so the dry run builds
# its column as the dataset template made it. The options dialog builds that
# slot's column with no permitted values when the author leaves the control
# empty (an empty control is None, whether it was cleared or never filled), so
# for such a slot the dry run judges the bound column, not the one that
# author's document would have.
.dta_template_vocab_dry_selections <- function(def, index_df) {
  raw <- def[["vocabulary_slots"]] %||% list()
  if (!is.list(raw) || length(raw) == 0) {
    return(list())
  }
  slots <- tryCatch(
    .dta_template_engine_get("normalise_vocabulary_slots")(raw),
    error = function(e) NULL
  )
  if (is.null(slots)) {
    return(list())
  }

  resolver <- .dta_template_vocab_resolved(index_df)
  out <- list()
  for (slot in slots) {
    sel <- slot[["default"]]
    if (length(sel) < slot[["min"]]) {
      terms <- tryCatch(
        .dta_template_engine_get("vocabulary_terms")(
          resolver(slot[["vocabulary"]]),
          include = slot[["include"]], exclude = slot[["exclude"]]
        ),
        error = function(e) NULL
      )
      if (!is.null(terms)) {
        codes <- vapply(terms, function(t) as.character(t[["code"]]), character(1))
        sel <- unique(c(sel, utils::head(codes, slot[["min"]])))
      }
    }
    if (length(sel) > 0) {
      out[[slot[["id"]]]] <- sel
    }
  }
  out
}

# Every `values_from:` binding on a dataset body's columns, checked against the
# vocabularies available in the directory being validated.
#
# Split out from .dta_template_check_dataset_tpl() so a creation template's
# inline `datasets:` bodies can be run through the identical checks -- a
# binding is a binding wherever the column was authored.
.dta_template_check_bindings <- function(path, id, version, ds_body, index_df, kind = "dta_dataset_template") {
  rows <- list()
  add <- function(severity, code, message) {
    rows[[length(rows) + 1L]] <<- .dta_template_row(path, kind, id, version, severity, code, message)
  }

  # A matrix body keeps its column specs under `row_labels`.
  columns <- ds_body[[dta_dataset_spec_key(ds_body)]] %||% list()
  if (!is.list(columns) || length(columns) == 0) {
    return(rows)
  }

  resolver <- NULL
  for (col in columns) {
    if (!is.list(col) || is.null(col[["values_from"]])) {
      next
    }
    col_id <- as.character(col[["id"]] %||% "<unnamed>")

    # Authored BOTH in the same literal column. Only detectable here, where the
    # raw per-file YAML is in hand: by build time a `values:` from the base and
    # a `values_from:` from a patch look exactly the same, and that combination
    # is legitimate. A warning, not an error, because the build is still
    # deterministic (the binding wins).
    #
    # `col[["values"]]`, NOT `col$values`: `$` on a list falls back to PARTIAL
    # matching, so `col$values` returns the `values_from` this branch has
    # already established is present whenever no literal `values:` was
    # authored. That made this warning fire for every column that used a
    # vocabulary binding correctly -- six times on this package's own shipped
    # templates, telling the author they had written something they had not.
    # `[[` matches exactly and is the only safe accessor for a name that is a
    # prefix of a sibling.
    if (!is.null(col[["values"]])) {
      add(
        "warning", "values_and_values_from",
        sprintf("column '%s' sets both 'values' and 'values_from'; the binding wins and 'values' is ignored.", col_id)
      )
    }

    if (!is.null(col[["pattern"]])) {
      add(
        "error", "values_from_pattern",
        sprintf("column '%s' combines 'values_from' with 'pattern'; a column takes a permitted-value list or a pattern, never both.", col_id)
      )
      next
    }

    binding <- tryCatch(
      .dta_template_engine_get("normalise_values_from")(col[["values_from"]], col_id),
      error = function(e) e
    )
    if (inherits(binding, "condition")) {
      add("error", "values_from_invalid", conditionMessage(binding))
      next
    }

    if (is.null(resolver)) {
      resolver <- .dta_template_vocab_resolved(index_df)
    }
    vocab <- tryCatch(resolver(binding[["vocabulary"]]), error = function(e) e)
    if (inherits(vocab, "condition")) {
      add("error", "values_from_invalid", conditionMessage(vocab))
      next
    }
    if (is.null(vocab)) {
      add(
        "warning", "values_from_unresolved",
        sprintf(
          "column '%s' binds to vocabulary '%s', which does not resolve within the directory being validated.",
          col_id, binding[["vocabulary"]]
        )
      )
      next
    }

    # include/exclude naming a code the vocabulary does not have is the exact
    # shape a typo takes, and its consequence -- a column whose permitted
    # values quietly omit a term -- only shows up much later, against real
    # data. vocabulary_terms() already aborts on it; surface that as a row.
    err <- tryCatch(
      {
        .dta_template_engine_get("vocabulary_terms")(
          vocab,
          include = binding[["include"]], exclude = binding[["exclude"]]
        )
        NULL
      },
      error = function(e) e
    )
    if (!is.null(err)) {
      add("error", "values_from_terms_invalid", conditionMessage(err))
    }
  }

  rows
}

# Structural checks specific to a dataset template: only its `dataset.*`
# option targets are in scope -- there is no `extends:`/instantiate-dry-run
# equivalent for a lone dataset template (see build_dataset_from_template()'s
# banner in dataset_template.R: it always needs a caller-chosen `as_name`/
# patch context that only exists once it is actually used from a creation
# template, so there is nothing standalone to dry-run build here).
.dta_template_check_dataset_tpl <- function(path, id, version, def, index_df) {
  rows <- list()
  add <- function(severity, code, message) {
    rows[[length(rows) + 1L]] <<- .dta_template_row(path, "dta_dataset_template", id, version, severity, code, message)
  }

  # `def[["dataset"]]`, NOT `def$dataset`: 'dataset' is a strict PREFIX of
  # 'datasets', a DIFFERENT, equally legitimate top-level key -- a
  # dta_dataset_template carries 'dataset:' (singular), a dta_creation_template
  # carries 'datasets:' (plural). `$` on a list falls back to PARTIAL name
  # matching, so a dta_dataset_template file that was slipped a 'datasets:'
  # array instead -- the obvious mistake when converting one kind of template
  # into the other -- had `def$dataset` silently return that array, and every
  # check below then walked it as if it were the dataset body: zero issues
  # reported for a file that has no usable dataset at all.
  ds_body <- def[["dataset"]] %||% list()
  if (length(ds_body) == 0) {
    # "error", not "warning": with no 'dataset:' body there is nothing this
    # template could ever produce -- the same "cannot produce anything"
    # reasoning as vocabulary_invalid/instantiate_failed/no_templates. Further
    # checks below (bindings, option targets) would either no-op silently
    # against an empty body or pile confusing target_invalid rows on top of
    # this same root cause, so this is the only row reported.
    hint <- if (!is.null(def[["datasets"]])) {
      " Found 'datasets:' (plural) instead -- that belongs to a dta_creation_template; a dta_dataset_template needs the singular 'dataset:'."
    } else {
      ""
    }
    add("error", "dataset_missing", paste0("Template is missing a 'dataset' body.", hint))
    return(rows)
  }
  # An error even though an import's `as:` would rename it: the engine's
  # read_dataset_template() refuses an id-less body outright, so the app's
  # picker cannot load this template at all.
  identity <- .dta_template_dataset_identity_issue(ds_body)
  if (!is.null(identity)) {
    add("error", identity$code, identity$message)
  }
  plain <- tryCatch(suppressWarnings(.dta_template_engine_get("dta_template_read_yaml")(path)), error = function(e) NULL)
  plain_ds <- plain[["dataset"]]
  if (is.list(plain_ds)) {
    for (problem in .dta_template_engine_get("dta_template_count_problems")(plain_ds)) {
      add("error", "dataset_field_invalid", problem)
    }
  }
  # A "warning", not an "error": a creation template's patch may still supply
  # the file, so a body without one is not by itself unusable.
  if (length(dta_lint_file_entries(ds_body[["files"]])) == 0L) {
    # The body's own id when it is one usable text, else the template's: an
    # `id: []` gets here too (dataset_field_invalid reports that one) and must
    # not abort the run on the way to naming itself. `%||%` here is rlang's, so
    # it only replaces NULL, never an empty list.
    body_id <- ds_body[["id"]]
    shown <- if (is.character(body_id) && length(body_id) == 1L && !is.na(body_id) && nzchar(body_id)) body_id else id
    add("warning", "dataset_no_files", .dta_template_no_files_message(shown))
  }
  # A dataset template is never instantiated on its own, so a column the
  # DTAColumnSpec constructor rejects (an example longer than its length, a
  # value that does not fit the type, an invalid pattern) would only surface
  # once some creation template imports it. Build each column here instead.
  # `values_from` is dropped (the template engine resolves it elsewhere); any
  # other key the constructor does not take is a column_spec_invalid finding.
  #
  # The columns are read as the app's own read_dataset_template() reads them:
  # `def` was parsed with the version-preserving handlers that turn every integer into text, so `length: 5` would arrive as
  # "5" and be rejected for a reason the app never sees.
  #
  # Columns and rules go through lint_dta() together, so a rule naming an
  # undeclared column is caught here too.
  # Study tokens resolved to the dry-run stand-ins first, as a creation would
  # resolve them: `values: ${study.id}` under `format: SAS $9.` is eleven
  # characters of token, not the id it stands for, and would be judged too long.
  #
  # Even so, the parts of a column built from a study token -- its `values`,
  # `examples` or `pattern` -- are not judged HERE: the generic stand-in may not
  # fit them (a SAS Num column, a narrow format, a hand-written pattern its
  # example must match), and a dataset template has no study option to suggest
  # a realistic one. Those fields are dropped for this lint and judged in the
  # dry run of each creation template that imports the dataset template, with
  # that template's own suggestion. The rest of the column (type, format,
  # length, ...) is still judged here.
  spec_key0 <- if (is.list(plain_ds)) dta_dataset_spec_key(plain_ds) else ""
  if (!identical(spec_key0, "row_labels")) {
    file_entries <- if (is.list(plain_ds)) dta_lint_file_entries(plain_ds[["files"]]) else list()
    for (entry in file_entries) {
      if (!is.list(entry) || is.null(entry[["container"]])) {
        next
      }
      problem <- dta_container_ref_problem(entry[["container"]])
      if (!is.null(problem)) {
        add("error", "file_container_invalid", problem)
      }
    }
  }
  if (nzchar(spec_key0) && is.list(plain_ds[[spec_key0]])) {
    plain_ds[[spec_key0]] <- lapply(plain_ds[[spec_key0]], function(col) {
      if (!is.list(col) || is.null(names(col))) {
        return(col)
      }
      judged <- names(col) %in% c("values", "examples", "pattern")
      tokened <- vapply(col, function(v) any(grepl("${study.", as.character(unlist(v)), fixed = TRUE)), logical(1))
      col[!(judged & tokened)]
    })
  }
  if (is.list(plain_ds)) {
    plain_ds <- tryCatch(
      .dta_template_engine_get("resolve_dataset_tokens")(
        plain_ds,
        .dta_template_engine_get("dta_template_dataset_env")(
          NULL, .dta_template_engine_get("dta_template_dry_study")()
        )
      ),
      error = function(e) plain_ds
    )
  }
  spec_key <- dta_dataset_spec_key(plain_ds)
  cols <- Filter(is.list, plain_ds[[spec_key]] %||% list())
  # `values_from` is the one key a template column carries that the column does
  # not: it binds the column to a vocabulary and is resolved elsewhere. Every
  # other key goes to the lint as written, so a misspelt or abbreviated one is a
  # column_spec_invalid here and not an abort when a creation template imports
  # the dataset.
  cols <- lapply(cols, function(col) col[setdiff(names(col), "values_from")])
  # A matrix template is linted as the dataset it is, so its `matrix:` block is
  # judged too; a tabular one stays a bare columns + rules input.
  lint_input <- if (identical(spec_key, "row_labels")) {
    list(
      id = as.character(plain_ds[["id"]] %||% id), type = "matrix", row_labels = cols,
      columns = plain_ds[["columns"]], files = plain_ds[["files"]],
      rules = plain_ds[["rules"]] %||% list(), matrix = plain_ds[["matrix"]]
    )
  } else {
    list(columns = cols, rules = plain_ds[["rules"]] %||% list())
  }
  lint <- .dta_template_lint_rows(lint_input)
  # Neither input above holds the body's own names, so the two checks that turn
  # on them run here: a name no dataset has, and, on a file dataset, which reads
  # no rows, columns and rules.
  if (is.list(plain_ds)) {
    body_id <- plain_ds[["id"]]
    label <- if (is.character(body_id) && length(body_id) == 1L && !is.na(body_id) && nzchar(body_id)) body_id else id
    lint <- rbind(lint, dta_lint_dataset_names(plain_ds, label))
    if (identical(plain_ds[["type"]], "file")) {
      lint <- rbind(lint, dta_lint_file_keys(plain_ds, label))
    }
  }
  for (i in seq_len(if (is.null(lint)) 0L else nrow(lint))) {
    row <- lint[i, , drop = FALSE]
    add(
      row$severity, row$code,
      if (identical(row$code, "column_spec_invalid")) {
        sprintf("column '%s': %s", row$id, row$message)
      } else {
        .dta_template_lint_message("", row)
      }
    )
  }
  rows <- c(rows, .dta_template_check_bindings(path, id, version, ds_body, index_df))
  opts <- def[["options"]] %||% list()
  if (is.list(opts)) {
    rows <- c(rows, .dta_template_check_entry_ids(path, "dta_dataset_template", id, version, list(option = opts)))
    for (opt in opts) {
      for (p in .dta_template_option_targets(opt)) {
        root <- strsplit(p, "\\.")[[1]][[1]]
        if (!identical(root, "dataset")) {
          add("warning", "target_invalid", sprintf("target '%s' is not rooted at 'dataset.'.", p))
          next
        }
        # The engine sets whatever name follows `dataset.`, and the dataset is
        # only built when a creation template imports it.
        parts <- strsplit(p, ".", fixed = TRUE)[[1]]
        if (length(parts) >= 2L && !parts[[2]] %in% dta_dataset_keys()) {
          add("warning", "target_invalid", sprintf("target '%s' names no dataset key.", p))
          next
        }
        # Delegate resolution FULLY to the engine's own grammar (id-addressed
        # columns/rules, the single-vs-multiple `files:` ambiguity) rather
        # than re-deriving it: apply_dataset_template_path() (dataset_
        # template.R) already throws a specific, well-worded error for every
        # way a path can fail to resolve. `NULL` as the value exercises the
        # resolution/lookup itself without mattering for a check that
        # discards the result either way.
        err <- tryCatch(
          {
            .dta_template_engine_get("apply_dataset_template_path")(ds_body, p, NULL)
            NULL
          },
          error = function(e) e
        )
        if (!is.null(err)) {
          add("warning", "target_invalid", conditionMessage(err))
        }
      }
    }
  }

  rows
}

# A dataset body's identity fields. `id` is the dataset's key in the DTA and in
# every validation message; `name` (label) and `description` (long text) are
# optional. A body with `name:` but no `id:` has no id: `name` is only the
# label, exactly as every reader treats it. Returns NULL or
# list(code =, message =).
.dta_template_dataset_identity_issue <- function(body) {
  is_text <- function(v) is.atomic(v) && length(v) == 1L && !is.na(v)
  for (field in c("id", "name", "description")) {
    v <- body[[field]]
    if (!is.null(v) && !is_text(v)) {
      return(list(
        code = "dataset_field_invalid",
        message = sprintf("dataset field '%s' must be a single, non-missing value.", field)
      ))
    }
  }
  id <- body[["id"]]
  if (is.null(id) || !nzchar(as.character(id))) {
    return(list(code = "dataset_id_missing", message = "dataset has no 'id'."))
  }
  NULL
}

# Structural checks specific to a controlled vocabulary.
#
# The file is RE-READ through the engine's own read_vocabulary() rather than
# checked against the raw `def` the record reader already parsed. That is not
# redundant: read_vocabulary() applies the wider scalar handlers that keep a
# zero-padded or Y/N code intact (see dta_vocabulary_yaml_handlers() in
# vocabulary.R), so checking the plainly-parsed `def` would be checking a
# different, already-mangled document than the one the app will actually use.
.dta_template_check_vocabulary <- function(path, id, version, index_df) {
  rows <- list()
  add <- function(severity, code, message) {
    rows[[length(rows) + 1L]] <<- .dta_template_row(path, "dta_vocabulary", id, version, severity, code, message)
  }

  read <- .dta_template_engine_get("read_vocabulary")(path)
  if (!isTRUE(read$ok)) {
    # "error", not "warning": every other kind can still be USED with a
    # questionable field, but a vocabulary that will not read contributes no
    # terms at all, so any column bound to it produces a spec with no
    # permitted values -- a silently unvalidated column.
    add("error", "vocabulary_invalid", read$error)
    return(rows)
  }

  vocab <- read$value
  ref <- as.character(vocab[["extends"]] %||% "")
  if (!nzchar(ref)) {
    return(rows)
  }

  resolver <- .dta_template_vocab_resolver(index_df)
  if (is.null(resolver(ref))) {
    add(
      "warning", "vocabulary_unresolved",
      sprintf("extends '%s', which does not resolve within the directory being validated.", ref)
    )
    return(rows)
  }

  # Resolution itself can still abort -- a cycle, or a chain past the depth
  # limit -- and those are errors, not warnings: neither produces a usable
  # term list.
  own_key <- paste0(vocab[["id"]], "@", vocab[["version"]])
  err <- tryCatch(
    withCallingHandlers(
      {
        .dta_template_engine_get("resolve_vocabulary_inheritance")(vocab, resolver)
        NULL
      },
      # A code `remove_terms:` misspells stays permitted. The app only warns;
      # here it is an error, of the file that wrote it and not of its children.
      dta_vocabulary_remove_unknown = function(w) {
        if (identical(w$vocabulary, own_key)) {
          add("error", "vocabulary_extends_failed", conditionMessage(w))
        }
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) e
  )
  if (!is.null(err)) {
    add("error", "vocabulary_extends_failed", conditionMessage(err))
  }

  rows
}

# ---- Cross-file: duplicate kind + id + version ---------------------------

.dta_template_check_duplicates <- function(records) {
  rows <- list()
  paths <- names(records)
  keys <- vapply(paths, function(p) {
    r <- records[[p]]
    if (!isTRUE(r$ok) || is.na(r$kind) || is.na(r$id) || is.na(r$version)) {
      return(NA_character_)
    }
    # Newline-joined, not a visible separator: id/version come straight from a
    # template author's YAML and could contain punctuation such as "@" that a
    # visible join character could turn into an accidental collision. Same
    # reasoning as build_template_index()'s own `seen` key (template_index.R).
    paste(r$kind, r$id, r$version, sep = "\n")
  }, character(1))

  seen <- new.env(parent = emptyenv())
  for (p in paths) {
    k <- keys[[p]]
    if (is.na(k)) next
    prior <- seen[[k]]
    if (is.null(prior)) {
      seen[[k]] <- p
      next
    }
    r <- records[[p]]
    rows[[length(rows) + 1L]] <- .dta_template_row(
      p, r$kind, r$id, r$version, "warning", "duplicate_id_version",
      sprintf("Same kind + id + version as %s.", prior)
    )
  }
  .dta_template_bind_rows(rows)
}

# ---- Cross-file: directory scanned has no template files at all ----------

# Fires only when `path` is a DIRECTORY: a single explicitly named file is
# never "empty" by definition. Checked against ALL_FILES (every kind), not
# the `kinds`-filtered report_files -- a directory holding only vocabularies,
# validated with kinds = "dta_creation_template", has nothing to REPORT, not
# nothing IN IT, and must not trip this.
#
# Severity "error", not "warning": inst/extdata/ci/validate-templates.yml's
# CI job is `lint_template_repo(".")`, which runs every check here and by
# default only fails on an error row. Point that job at the wrong path -- a typo, a
# stale working directory, a checkout that put the templates one level down --
# and, without this check, the job goes green having validated nothing:
# exactly the failure a repository linter exists to catch.
#
# `placement_rows` are the rows of .dta_template_check_placement(): when files
# exist but sit in the wrong folder, those error rows already say so and a
# second "nothing found" row would only repeat them.
.dta_template_check_no_templates <- function(path, is_dir, all_files, placement_rows) {
  if (!is_dir || length(all_files) > 0 ||
    any(placement_rows$code %in% c("template_misplaced", "library_subfolder_given"))) {
    return(.dta_template_validation_empty())
  }
  .dta_template_bind_rows(list(.dta_template_row(
    path, NA_character_, NA_character_, NA_character_, "error", "no_templates",
    sprintf(
      "No template files found in %s: looked for *.dta-template.yaml and *.dta-dataset-template.yaml in templates/, *.dta-party.yaml in parties/ and *.dta-vocabulary.yaml in vocabulary/ (and their .yml spellings), with a non-recursive scan of each folder. Point this at the repository ROOT, the directory that contains those folders.",
      path
    )
  )))
}

# ---- Cross-file: template files outside the folder of their kind ---------

# A library keeps each kind in its own folder directly below the root
# (templates/, parties/, vocabulary/). The loaders scan those folders
# non-recursively (.dta_template_list_dir(), mirroring the app's own
# build_template_index() in template_index.R), so a file anywhere else is
# invisible to BOTH this validator and the Shiny app's picker. That is
# consistent, not a bug in either place, but nothing else says so; this turns
# the silence into one row per offending file, so an author notices before
# wondering why a template never shows up in the app.
#
# The scan is recursive (dot directories excluded) and ignores `kinds`:
# whether a file is missed by the loaders does not depend on which kinds the
# caller asked for a report row on. Such files are never part of `all_files`,
# so they never reach parsing, cross-file resolution or the duplicate check.
#
# - in the folder of its kind: loaded, nothing to report
# - below that folder (templates/archive/x.yaml): warning, an archived or
#   work-in-progress file is a legitimate choice and must not turn CI red
# - anywhere else (root, parties/ holding a template, ...): error, the file
#   is certainly meant to be used
.dta_template_check_placement <- function(path, is_dir, all_kinds) {
  if (!is_dir) {
    return(.dta_template_validation_empty())
  }
  hits <- .dta_template_list_nested(path, all_kinds)
  if (nrow(hits) == 0) {
    return(.dta_template_validation_empty())
  }
  hits <- hits[order(enc2utf8(hits$file), method = "radix"), , drop = FALSE]

  # A kind folder passed as `path`: every file in it is "misplaced" relative to
  # a root that is not there. One row naming the real mistake beats N rows.
  all_subdirs <- .dta_template_engine_get("dta_template_kind_subdirs")()
  if (basename(normalizePath(path, winslash = "/")) %in% all_subdirs &&
    !any(dir.exists(file.path(path, all_subdirs)))) {
    return(.dta_template_bind_rows(list(.dta_template_row(
      path, NA_character_, NA_character_, NA_character_, "error", "library_subfolder_given",
      sprintf(
        "%s is a library sub-folder (%s), not a library root. Validate its parent directory instead, and point template sources (dir:/git:) at that parent too. If this is a flat library (files directly in it), move its files into templates/, parties/ and vocabulary/ sub-folders instead (see 'Reorganising an older repository' in the README). Folder names are case-sensitive on the server (Linux): 'Templates/' is not 'templates/', even where your local file system finds it.",
        path, paste0(all_subdirs, "/", collapse = " ")
      )
    ))))
  }

  # `file` is file.path(path, rel); the directory part of `rel` alone decides
  # placement, so a `path` that itself contains the folder names is harmless.
  rel_dir <- dirname(hits$rel)
  subdir <- vapply(hits$kind, .dta_template_engine_get("dta_template_kind_subdir"), character(1))
  below <- startsWith(rel_dir, paste0(subdir, "/"))
  misplaced <- rel_dir != subdir & !below

  rows <- lapply(which(below | misplaced), function(i) {
    if (below[[i]]) {
      return(.dta_template_row(
        hits$file[[i]], hits$kind[[i]], NA_character_, NA_character_,
        "warning", "template_in_subdirectory",
        sprintf(
          "Template file is below '%s/', so it is not validated and the template loader will not see it (the scan is non-recursive) -- move it directly into '%s/'.",
          subdir[[i]], subdir[[i]]
        )
      ))
    }
    raw <- .dta_template_read_raw(hits$file[[i]])
    .dta_template_row(
      hits$file[[i]], raw$kind, raw$id, raw$version, "error", "template_misplaced",
      sprintf(
        "A %s belongs in '%s/' of the repository root; the template loader reads only that folder, so this file is invisible. Move it into '%s/' (or delete it). Folder names are case-sensitive on the server (Linux): 'Templates/' is not 'templates/', even where your local file system finds it.",
        .dta_template_engine_get("dta_template_kind_label")(hits$kind[[i]]), subdir[[i]], subdir[[i]]
      )
    )
  })
  .dta_template_bind_rows(rows)
}

# ---- App configuration (dta-app.yaml) --------------------------------------

# The app's per-library configuration file is not a template (it matches none
# of the four template suffixes), so it gets its own check. It lives directly
# in the library root and nowhere else. It always runs for a directory,
# whatever `kinds` says: `kinds` only narrows template files.
# parse_dta_app_config() is the app's own parser, so what is reported here is
# exactly what the app would do with the file.
.dta_template_check_app_config <- function(path) {
  kind <- "dta_app_config"
  names_cfg <- .dta_template_engine_get("dta_app_config_filenames")()
  in_lib <- file.path(path, names_cfg)
  in_lib <- in_lib[file.exists(in_lib) & !dir.exists(in_lib)]
  rows <- list()
  row <- function(file, severity, code, message) {
    rows[[length(rows) + 1]] <<- .dta_template_row(
      file, kind, NA_character_, NA_character_, severity, code, message
    )
  }

  if (length(in_lib) > 1) {
    for (f in in_lib) {
      row(
        f, "error", "app_config_duplicate",
        sprintf(
          "Both %s are present in the repository root; the app would read only one. Keep a single file.",
          paste(sprintf("'%s'", names_cfg), collapse = " and ")
        )
      )
    }
  }
  parse <- .dta_template_engine_get("parse_dta_app_config")
  for (f in in_lib) {
    problems <- parse(f)$problems
    for (i in seq_len(nrow(problems))) {
      msg <- sprintf("'%s' %s", problems$key[[i]], problems$message[[i]])
      if (problems$severity[[i]] == "error") {
        row(f, "error", "app_config_invalid", msg)
      } else if (identical(problems$type[[i]], "unknown_key")) {
        row(f, "warning", "app_config_unknown_key", msg)
      } else {
        row(f, "warning", "app_config_warning", msg)
      }
    }
  }

  # Anywhere but directly in the root (dot directories excluded, as for the
  # template scan): the app reads only the root, so the file is invisible.
  pattern <- paste0("^(", paste(gsub(".", "[.]", names_cfg, fixed = TRUE), collapse = "|"), ")$")
  rel <- list.files(path, pattern = pattern, recursive = TRUE)
  rel <- rel[dirname(rel) != "."]
  under_dotdir <- vapply(
    strsplit(rel, "[/\\]"),
    function(p) any(grepl("^[.]", utils::head(p, -1L))), logical(1)
  )
  for (f in file.path(path, sort(enc2utf8(rel[!under_dotdir]), method = "radix"))) {
    row(
      f, "error", "app_config_misplaced",
      "App configuration file belongs in the repository root, directly next to templates/, parties/ and vocabulary/; the app reads only the root, so this file is invisible. Move it there (or delete it)."
    )
  }
  .dta_template_bind_rows(rows)
}

# ---- Word templates (export-templates/) --------------------------------------

# The app offers every .docx (with a {PLACEHOLDER} marker) directly in export-templates/ in its export
# dialog. Anything else sitting there (a .doc, a .pdf, a stray .txt) is
# silently ignored by it, which is exactly the kind of thing an author wants to
# hear about; dotfiles, README files and Word's own "~$" lock files are
# ordinary clutter and stay quiet. A .docx with no {PLACEHOLDER} marker (or one
# that is not a readable Word document) is ignored too, so it is reported as
# well, unless dta-app.yaml lists it (the app offers listed files unfiltered).
# Runs for a directory whatever `kinds` says.
.dta_template_check_export_templates <- function(path, is_dir) {
  if (!is_dir) {
    return(.dta_template_validation_empty())
  }
  dir <- file.path(path, .dta_template_engine_get("dta_export_templates_subdir")())
  files <- list.files(dir, full.names = TRUE, recursive = FALSE)
  files <- sort(enc2utf8(files[!dir.exists(files)]), method = "radix")
  base <- basename(files)
  bad <- !grepl("[.]docx$", base, ignore.case = TRUE) &
    !grepl("^README([.](md|txt))?$|^~[$]", base, ignore.case = TRUE)
  rows <- lapply(files[bad], function(f) {
    .dta_template_row(
      f, "dta_export_template", NA_character_, NA_character_,
      "warning", "export_template_invalid",
      "Only .docx Word templates are offered as export templates; this file is ignored."
    )
  })
  docx <- files[grepl("[.]docx$", base, ignore.case = TRUE) & !startsWith(base, "~$")]
  has_placeholders <- .dta_template_engine_get("template_has_placeholders")
  docx <- docx[!vapply(docx, function(f) isTRUE(has_placeholders(f)), logical(1))]
  # The app offers a file dta-app.yaml lists whatever it contains, so a listed
  # one is the author's explicit choice and stays quiet. The paths come from
  # the app's own finder and parser, as in the app-config check above.
  cfg_file <- .dta_template_engine_get("dta_app_config_find")(path)$path
  if (length(docx) > 0 && !is.na(cfg_file)) {
    parsed <- tryCatch(
      .dta_template_engine_get("parse_dta_app_config")(cfg_file),
      error = function(e) NULL
    )
    listed <- parsed$config$exports$word_templates$path
    docx <- docx[!normalizePath(docx, winslash = "/", mustWork = FALSE) %in% listed]
  }
  rows <- c(rows, lapply(docx, function(f) {
    .dta_template_row(
      f, "dta_export_template", NA_character_, NA_character_,
      "warning", "export_template_no_placeholders",
      "This file contains no {PLACEHOLDER} marker or is not a readable Word document, so the app does not offer it unless dta-app.yaml lists it, and exporting through it inserts no DTA content."
    )
  }))
  .dta_template_bind_rows(rows)
}

# ---- strict = TRUE --------------------------------------------------------

.dta_template_strict_check <- function(result) {
  errs <- result[result$severity == "error", , drop = FALSE]
  n <- nrow(errs)
  if (n == 0) {
    return(invisible(NULL))
  }

  preview <- utils::head(errs, 5)
  # file/code/message are template-authored text (a file name, an option
  # target, a sealed path, ...); escape before it becomes bullet content.
  lines <- .cli_escape(sprintf("%s [%s]: %s", preview$file, preview$code, preview$message))
  n_more <- n - nrow(preview)

  body <- stats::setNames(lines, rep("x", length(lines)))
  if (n_more > 0) {
    body <- c(body, "i" = "... and {n_more} more error{?s}.")
  }

  cli::cli_abort(c("Template validation found {n} error{?s}.", body))
}

# ---- Public API -------------------------------------------------------

#' Validate DTA templates against the template engine's own rules
#'
#' @description
#' Runs the structural checks the bundled Shiny app's "Create new from
#' template" picker relies on -- unresolvable `extends:`, an option target
#' that does not resolve to a real metadata field, a party slot naming a
#' profile that does not exist, a dataset patch naming an absent column, a
#' `dta_dataset_template` with no `dataset:` body (code `"dataset_missing"`,
#' also caught when a `datasets:` array was authored instead), a dataset with
#' no `id` (code `"dataset_id_missing"`, an error, for an inline dataset and
#' for a dataset template alike: an import's `as:` renames a dataset but
#' cannot stand in for a missing id) or with a list
#' where its `id`, `name` or `description` should be (code
#' `"dataset_field_invalid"`, which also reports a length or a count above
#' 2147483647 in a dataset template; a dataset with `name:` but no `id:` has no id,
#' since `name` is only its label), a scanned
#' directory with no template files in it at all, a template kept below the
#' scanned directory's folder layout, and (as a final, comprehensive check)
#' actually building a DTA from every non-abstract creation template with its
#' own default selections -- WITHOUT starting the app. This lets a
#' template repository (kept private, on Bitbucket Data Center in production
#' and mirrored to GitHub for CI) run its own continuous integration against
#' the templates it authors, with nothing more than an R installation of
#' DTAtools. See `system.file("extdata", "ci", "validate-templates.yml",
#' package = "DTAtools")` for a ready-to-copy GitHub Actions workflow. For
#' repository CI, [lint_template_repo()] runs these checks plus
#' repository-format checks and prints every finding.
#'
#' @details
#' A template library is a repository root with one folder per file kind:
#' `templates/` (creation and dataset templates), `parties/`, `vocabulary/`
#' and `export-templates/` (Word templates), plus an optional
#' `dta-app.yaml` directly in the root. Every scan of a folder is
#' non-recursive. A template file in the wrong folder is an error (code
#' `template_misplaced`: the template loader reads only the folder of its
#' kind, so the file is invisible), and one nested below the right folder is
#' a warning (code `template_in_subdirectory`). Pointing `path` at one of the
#' kind folders instead of at the repository root is a single error (code
#' `library_subfolder_given`); if that folder is in fact a flat library (files
#' directly in it), move its files into `templates/`, `parties/` and
#' `vocabulary/` sub-folders instead. Folder names are case-sensitive on the server (Linux), so a
#' `Templates/` folder is misplaced there even where your local file system
#' finds it.
#'
#' An otherwise-empty directory is reported as an `"error"` (code
#' `"no_templates"`), not accepted silently: the packaged
#' `validate-templates.yml` workflow's CI job is `lint_template_repo(".")`,
#' which runs every check of this function and by default only fails on
#' an error row. Point that job at the wrong path -- a typo, a stale working
#' directory, a checkout that put the templates one level down -- and, without
#' this check, the job goes green having validated nothing: exactly the
#' failure a repository linter exists to catch.
#'
#' The `code` column takes these values. Errors (these fail `strict = TRUE`):
#' `parse_failed`, `version_unquoted`, `target_machine_owned`,
#' `vocab_slot_invalid`, `instantiate_failed`, `values_from_pattern`,
#' `values_from_invalid`, `values_from_terms_invalid`, `dataset_missing`,
#' `dataset_id_missing`, `dataset_field_invalid`, `entry_id_missing` (an option,
#' a party slot or a vocabulary slot without an `id`, which is dropped when the
#' template is used), `option_invalid` (an option of a creation or dataset
#' template that is not a mapping, or whose `id` or `target` is not one text:
#' a list, a number, a yes/no, an empty `target:`; nothing else in that file is
#' judged then), `column_spec_invalid` (a
#' column of a dataset template that `DTAColumnSpec()` rejects, such as an
#' example longer than its declared length), `vocabulary_invalid`,
#' `vocabulary_extends_failed` (an inheritance cycle or a chain that is too long,
#' or a `remove_terms:` code the parent does not have, reported on the file that
#' wrote it), `no_templates`, `template_misplaced` (a
#' template file outside the folder of its kind), `library_subfolder_given`
#' (`path` is itself one of the kind folders),
#' `dataset_entry_unknown_key` (a creation template's `datasets:` entry writes
#' a key it does not have: a `template:` entry takes `template`, `as`,
#' `options`, `patch` and `remove`, a `source:` entry `source`, `as` and
#' `remove`), `patch_unknown_key` (a `patch:` key other than `columns`,
#' `remove_columns`, `add_columns`, `modify_columns` and `set`),
#' `dataset_option_unknown` (an entry's `options:` answers an option its
#' dataset template does not have),
#' `study_unquoted` (a number or yes/no that is not quoted reaches the study
#' identity of a creation template's document; `version_unquoted` is reported the
#' same way for the version of the document and of its `version_history`; of the
#' `choices:` of an option both report a decimal such as `1.10` only),
#' `text_unquoted` (a yes/no, a decimal or a whole number outside -2147483647 to
#' 2147483647, such as a phone number, that is not quoted, from
#' `base.metadata`, a `default:`, an `effects:` value or the `affiliation` and
#' `contacts` of a party profile, reaches another text field or a file entry; a
#' listed choice and a `type: boolean` option are left out; any other whole
#' number is taken as its text, so quote one such as `0123`),
#' `variant_invalid`, `prior_versions_invalid` (a malformed entry in a
#' creation template's hand-written `prior_versions:`), `mixin_invalid` (a
#' malformed `mixins:` value, or a named template that is not a valid mixin),
#' `mixin_conflict` (a key contributed twice, or a mixin an ancestor already
#' mixes in), `kind_suffix_mismatch` (the file name's kind suffix and the
#' declared `kind:` disagree; the app takes the kind from the name),
#' `party_profile_invalid` (the app's party-profile reader rejects the file,
#' for instance an unknown `role:`; it never appears in the party picker; it
#' may accompany `id_missing` or `version_missing`), `kind_unknown`,
#' `id_missing` and `version_missing` for a file whose name carries a template
#' suffix (the app means to load it and, without a usable header, does not
#' offer it: it only names the file among those it skipped; for a file named
#' explicitly without such a suffix they are warnings, see below), the
#' app-configuration
#' errors `app_config_invalid` (a bad value in `dta-app.yaml`, or a missing
#' logo or Word template it names), `app_config_duplicate` (both
#' `dta-app.yaml` and `dta-app.yml` in the repository root) and
#' `app_config_misplaced` (a `dta-app.yaml` anywhere but directly in the
#' repository root), and the [lint_dta()] errors `rule_invalid`,
#' `rule_id_duplicate`, `rule_column_undeclared`, `rule_range_non_numeric`,
#' `rule_condition_operator_invalid`, `rule_condition_numeric_on_text` (also a
#' warning, see below), `rule_condition_value_unfit` (also a warning, see
#' below), `rule_condition_value_outside_values` (only for `equals`/`in`; the negated
#' operators raise no finding), `group_constraint_unknown_condition`, and
#' `file_name_conflict` (file entries of two datasets could take the same file
#' name; the linter's warning is an error here). Any other [lint_dta()] code
#' (see its Codes section) is passed on with the linter's severity. When the
#' linter itself aborts it has judged nothing, and that is reported as the error
#' `lint_failed`, carrying the cause, rather than as a template without
#' findings.
#' The linter codes come from the columns and rules of a dataset template's
#' body, and from every instantiated variant of a creation template. A variant
#' is also built once for every choice of each option that writes a dataset's
#' files (`datasets.<id>.files…`), one option at a time; what only such a build
#' finds is reported with a leading `[option=value]`.
#' Warnings: the linter's `rules_without_columns`, `rule_not_checkable`,
#' `format_narrower_than_length`, `column_id_shadows_field` (a column `X.<field>`
#' beside a column `X`, where `<field>` is a column field such as `values`) and,
#' in the cases that are not errors, `rule_condition_numeric_on_text` (the column
#' is a date, which a file read holds as text) and `rule_condition_value_unfit`
#' (a number is written where the column holds text, or a date that is not ISO
#' meets a `SAS Date` or `SAS DateTime` column that declares no format, values or
#' pattern), plus `kind_unknown`, `id_missing` and `version_missing` (of a file
#' without a template suffix, see above), `party_contact_dropped` (the party
#' profile reader drops a contact that is not a mapping of named fields, and
#' goes on without it; the message is the reader's own),
#' `version_unparseable`, `target_invalid`, `target_ignored` (an option's
#' `target:` is not written because its `effects:` writes metadata, which takes
#' its place, without writing that field in every branch), `party_slot_invalid`,
#' `vocab_slot_unresolved`, `dataset_template_unresolved`, `patch_incoherent`,
#' `dataset_no_files` (a dataset template body, or a dataset built by a
#' non-abstract creation template, that declares no files, so nothing can be
#' loaded into it; a dataset template's body is judged before any patch, which
#' may still supply the files, hence a warning, whereas a creation template is
#' judged on the dataset it builds, after patching, so a patch there clears it),
#' `token_unknown` (a `${...}` placeholder in a creation or dataset template
#' other than `${today}`, `${version}`, `${study.id}`, `${study.protocol_id}`
#' and their file-name forms `${study.id_underscore}` and
#' `${study.protocol_id_underscore}`, or a `${version}` inside a dataset or in
#' `metadata.study`, either of which is left in the document as literal text),
#' `study_token_unanswered`
#' (a dataset or metadata value uses one of the study tokens but no option and
#' no base metadata of the template supplies that study field, so a new
#' document cannot be created), `version_token_unanswered` (the metadata uses
#' `${version}` but nothing in the template sets the version of the document, so
#' the placeholder is replaced with nothing),
#' `extends_unresolved`, `extends_cycle`, `mixin_unresolved` (a `mixins:`
#' reference that does not resolve within the directory; a warning for the
#' same reason as `extends_unresolved`), `sealed_violation`,
#' `sealed_path_unknown`, `values_and_values_from`, `values_from_unresolved`,
#' `vocabulary_unresolved`, `duplicate_id_version`, `template_in_subdirectory`, plus the
#' app-configuration warnings `app_config_unknown_key` and
#' `app_config_warning`, and `export_template_invalid` (a file in
#' `export-templates/` that is not a `.docx` Word document, and is therefore
#' ignored by the app) and `export_template_no_placeholders` (a `.docx` there
#' with no `{PLACEHOLDER}` marker, or not a readable Word document, which the
#' app does not offer unless `dta-app.yaml` lists it; a listed file is not
#' reported). The app-configuration and `export-templates/` checks
#' run on every directory scan regardless of `kinds`.
#'
#' @param path A template file or a library root (the repository root). For a
#'   directory, templates are read from the folder of their kind directly
#'   below it: `templates/`, `parties/` and `vocabulary/`; each scan is
#'   non-recursive. Files match `*.dta-template.yaml`,
#'   `*.dta-dataset-template.yaml`, `*.dta-party.yaml` or
#'   `*.dta-vocabulary.yaml` (and their `.yml` spellings). `kinds` only narrows
#'   which files get their own report rows, never cross-file resolution.
#'   A template file in another folder is reported as `template_misplaced`
#'   and one below its own folder as `template_in_subdirectory`; neither is
#'   loaded. A single file is checked in isolation.
#' @param strict A single `TRUE`/`FALSE`. When `TRUE`, `validate_template()`
#'   raises an error via [cli::cli_abort()] summarising every row of severity
#'   `"error"` (and stays silent when there are none), instead of just
#'   returning them -- the one line a CI job needs.
#' @param kinds `NULL` (the default: every kind) or a character vector naming
#'   one or more of `"dta_creation_template"`, `"dta_dataset_template"`,
#'   `"dta_party_profile"`, `"dta_vocabulary"`. Restricts which files in a
#'   scanned directory get
#'   their own report row; has no effect when `path` is a single file (an
#'   explicitly named file is always checked).
#' @return A data frame (`stringsAsFactors = FALSE`) with one row per issue
#'   found, and columns `file`, `kind`, `id`, `version`, `severity`
#'   (`"error"` or `"warning"`), `code`, `message`. Zero rows means every
#'   checked file passed every check.
#' @export
#' @examples
#' issues <- validate_template(system.file("extdata", "library", package = "DTAtools"))
#' issues
validate_template <- function(path, strict = FALSE, kinds = NULL) {
  if (!is.character(path) || length(path) != 1 || is.na(path) || !nzchar(path)) {
    cli::cli_abort("{.arg path} must be a single non-empty file or directory path.")
  }
  if (!is.logical(strict) || length(strict) != 1 || is.na(strict)) {
    cli::cli_abort("{.arg strict} must be a single {.code TRUE}/{.code FALSE}.")
  }

  all_kinds <- .dta_template_engine_get("dta_template_all_kinds")()
  if (!is.null(kinds)) {
    kinds <- as.character(kinds)
    unknown <- setdiff(kinds, all_kinds)
    if (length(unknown) > 0) {
      cli::cli_abort(c(
        "Unknown template kind{?s} in {.arg kinds}: {unknown}.",
        "i" = "Known kinds: {all_kinds}."
      ))
    }
  }

  is_dir <- dir.exists(path)
  is_file <- !is_dir && file.exists(path)
  if (!is_dir && !is_file) {
    cli::cli_abort("{.arg path} does not exist: {.file {path}}")
  }

  all_files <- if (is_dir) .dta_template_list_dir(path, all_kinds) else path
  report_files <- if (is_dir && !is.null(kinds)) .dta_template_list_dir(path, kinds) else all_files

  records <- stats::setNames(lapply(all_files, .dta_template_read_raw), all_files)
  index_df <- .dta_template_build_index_df(records)
  resolve_extends <- .dta_template_extends_resolver(index_df)

  file_rows <- lapply(report_files, function(p) {
    .dta_template_check_file(p, records[[p]], index_df, resolve_extends)
  })
  dup_rows <- .dta_template_check_duplicates(records[report_files])
  placement_rows <- .dta_template_check_placement(path, is_dir, all_kinds)
  no_templates_rows <- .dta_template_check_no_templates(path, is_dir, all_files, placement_rows)

  app_rows <- if (is_dir) .dta_template_check_app_config(path) else .dta_template_validation_empty()
  export_rows <- .dta_template_check_export_templates(path, is_dir)

  result <- do.call(rbind, c(
    list(.dta_template_validation_empty()), file_rows,
    list(dup_rows, no_templates_rows, placement_rows, app_rows, export_rows)
  ))
  if (nrow(result) > 0) {
    # Deterministic order across locales/OSes -- see the "locale collation
    # diverges from CI" lesson referenced in .dta_template_list_dir().
    result <- result[order(enc2utf8(result$file), result$code, method = "radix"), , drop = FALSE]
  }
  rownames(result) <- NULL

  if (isTRUE(strict)) {
    .dta_template_strict_check(result)
  }

  result
}
