# -----------------------------------------------------------------------------
# Template core for "Create new from template" on the app landing page.
#
# Purpose:
# - Discover DTA-creation templates (*.dta-template.yaml)
# - Read and validate template definitions
# - Build a NEW DTA object from template base + selected options
# - Apply option effects where one choice can set multiple metadata fields
#
# Design goals:
# - declarative YAML templates (expandable to many template families)
# - deterministic behavior (no hidden side effects)
# - future-friendly option model (select/boolean/text/number)
# -----------------------------------------------------------------------------

# Built-in template library root (inside package extdata): holds templates/,
# parties/ and vocabulary/ folders.
dta_creation_templates_dir <- function() {
  system.file("extdata", "library", package = "DTAtools")
}

# Every library ROOT searched for creation templates, in precedence order
# (creation templates live in <root>/templates/):
#
# 1. getOption("DTAtools.template_dir") -- one or more library roots, so a site
#    or a project can ship its own template family
# 2. ./dta-templates, a library root kept next to the data it describes
# 3. the packaged library
#
# The packaged library sits inside the installed library, which users cannot
# write to and which a reinstall wipes, so it cannot be the only place a
# template may live. Earlier roots win a basename collision.
dta_creation_template_dirs <- function() {
  dirs <- c(
    as.character(getOption("DTAtools.template_dir") %||% character(0)),
    "dta-templates",
    dta_creation_templates_dir()
  )
  dirs <- dirs[nzchar(dirs)]
  dirs <- dirs[dir.exists(dirs)]
  unique(dirs)
}

# Read and minimally validate a creation template YAML.
# Returns dta_try() with value = normalized template list.
read_dta_creation_template <- function(template_path) {
  dta_try({
    if (is.null(template_path) || !nzchar(template_path) || !file.exists(template_path)) {
      stop("Template file not found.")
    }
    def <- dta_template_read_yaml(template_path)
    if (!is.list(def)) stop("Template YAML must be a mapping/object.")
    kind <- as.character(def$kind %||% "")
    if (!identical(kind, "dta_creation_template")) {
      stop("Template 'kind' must be 'dta_creation_template'.")
    }
    # A template that `extends:` another inherits its parent's `base:` and its
    # parent's `datasets:`, so requiring either of its own would make the most
    # useful kind of deviation template impossible to write.
    #
    # This is not hypothetical. Without it, a child that only overrides an
    # option has NO legal way to say "inherit the base verbatim": omitting
    # `base:` fails the check below, and writing `base: {}` is an EXPLICITLY
    # empty child section, which dta_template_merge_section() correctly treats
    # as "replace the parent's with nothing" -- silently wiping every field the
    # parent set. Absent and empty must stay distinguishable, so absent has to
    # be legal here.
    #
    # Listing `mixins:` counts as inheriting for the same reason: the mixins
    # supply the sections. dta_template_mixin_refs() also enforces the list
    # shape here, so a malformed `mixins:` is a read error, not a late surprise.
    inherits_from <- nzchar(as.character(def$extends %||% "")) ||
      length(dta_template_mixin_refs(def)) > 0

    if (!is.list(def$base) && !inherits_from) {
      stop("Template must contain a 'base' section.")
    }
    if (!is.null(def$base) && !is.list(def$base)) {
      stop("Template 'base' must be a mapping/object.")
    }
    # Accept dataset definitions in either base.datasets (legacy) or top-level
    # datasets (preferred, explicit and reusable across templates). Fold the
    # legacy location up ONLY when the top-level key is genuinely absent: to
    # the inheritance merge, writing `datasets:` and writing nothing at all are
    # different instructions, and `%||%` cannot tell them apart.
    if (!("datasets" %in% names(def)) && !is.null(def$base$datasets)) {
      def$datasets <- def$base$datasets
    }
    # Abstract bases may provide only shared metadata. A concrete descendant
    # must still supply or inherit a dataset, checked after resolution below.
    if (length(def$datasets %||% list()) == 0 && is.null(def$variants) &&
      !inherits_from && !isTRUE(def$abstract)) {
      stop("Template must define at least one dataset in datasets or base.datasets.")
    }
    # `id` is the one field that is never inherited -- every template file must
    # carry its own -- so defaulting it from the filename here cannot cost the
    # merge any information. Every OTHER shape default now happens in
    # dta_template_finalize_def(), AFTER inheritance has resolved: filling them
    # in here is what used to destroy the absent/empty distinction for
    # `options:` and `datasets:` before resolve_template_inheritance() ever saw
    # the definition, which is why those two sections behaved unlike `base:`.
    def$id <- as.character(def$id %||% tools::file_path_sans_ext(basename(template_path)))
    dta_template_check_options(def)
    def
  })
}

# Shape defaults for a FULLY RESOLVED creation template, so server/UI code can
# rely on `label`/`description`/`datasets`/`options` being present without
# every reader repeating a `%||%`.
#
# This must run after resolve_template_inheritance(), never before: an absent
# key is how a child says "inherit", and a default written in ahead of the
# merge turns that into an override with the default.
dta_template_finalize_def <- function(def) {
  dta_template_validate_variants(def)
  if (length(def$datasets %||% list()) == 0 && is.null(def$variants) && !isTRUE(def$abstract)) {
    cli::cli_abort("Template must define at least one dataset in datasets or base.datasets.")
  }
  def$label <- dta_values_as_text(def$label %||% def$id %||% "")
  def$description <- dta_values_as_text(def$description %||% "")
  def$datasets <- def$datasets %||% list()
  def$options <- def$options %||% list()
  def
}

# What is wrong with the shape of the options a template file writes: one
# sentence per option that is no mapping, or whose `id` or `target` is there but
# is not one text. A missing or empty id is not judged here: that option is
# dropped, and validate_template() reports it (entry_id_missing).
#
# `target: ~` is an instruction in a template that inherits the option, and in a
# variant choice: it takes the inherited target away. Elsewhere it is an option
# that writes nothing.
dta_template_option_problems <- function(def) {
  inherits <- length(def[["extends"]]) > 0 || length(def[["mixins"]]) > 0
  one_text <- function(x) is.character(x) && length(x) == 1L && !is.na(x)
  judge <- function(spec, where, may_unset) {
    verbs <- dta_template_is_mapping(spec) && any(names(spec) %in% dta_template_collection_verbs)
    if (length(spec) > 0 && !verbs && (!is.list(spec) || dta_template_is_mapping(spec))) {
      return(sprintf("The `options:`%s are not a list of options, each with an `id`.", where))
    }
    entries <- if (verbs) {
      c(dta_template_verb_entries(spec[["add"]]), dta_template_verb_entries(spec[["modify"]]))
    } else {
      spec
    }
    unlist(lapply(seq_along(entries), function(i) {
      opt <- entries[[i]]
      if (!dta_template_is_mapping(opt)) {
        return(sprintf("The option at position %d%s is not a mapping with an `id`.", i, where))
      }
      id <- opt[["id"]]
      name <- if (one_text(id) && nzchar(id)) sprintf("Option '%s'%s", id, where) else sprintf("The option at position %d%s", i, where)
      target <- opt[["target"]]
      c(
        if (length(id) > 0 && !one_text(id)) {
          sprintf("%s has an `id` that is not one text. Write one name, and quote a number or a word YAML reads as yes/no, such as n: id: \"n\".", name)
        },
        if ("target" %in% names(opt) && !(is.null(target) && may_unset) && !(one_text(target) && nzchar(target))) {
          sprintf("%s has a `target` that is not one text. Write one path, such as metadata.title; `effects_all:` writes several.", name)
        }
      )
    }))
  }
  choices <- if (is.list(def[["variants"]])) def[["variants"]][["choices"]]
  c(
    judge(def[["options"]], "", inherits),
    unlist(lapply(seq_along(choices), function(i) {
      if (is.list(choices[[i]])) judge(choices[[i]][["options"]], sprintf(" of variant choice %d", i), TRUE)
    }))
  )
}

dta_template_check_options <- function(def) {
  problems <- dta_template_option_problems(def)
  if (length(problems) > 0) {
    cli::cli_abort("{problems}", class = "dta_template_option_invalid")
  }
  invisible(NULL)
}

# A structural choice is deliberately separate from editable metadata options.
# Every choice supplies a complete dataset list; there is no implicit platform.
dta_template_validate_variants <- function(def) {
  spec <- def$variants
  if (is.null(spec)) {
    return(invisible(NULL))
  }
  scalar <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
  if (!dta_template_is_mapping(spec) ||
    length(setdiff(names(spec), c("id", "label", "choices"))) > 0 ||
    !scalar(spec$id) || is.null(spec$choices) ||
    !is.list(spec$choices) || length(spec$choices) == 0 || !is.null(names(spec$choices))) {
    cli::cli_abort("Template variants must declare an id and a sequence of choices.")
  }
  if (!is.null(spec$label) && !scalar(spec$label)) {
    cli::cli_abort("Template variant {.val {spec$id}} must have a nonempty label.")
  }
  base_options <- def$options %||% list()
  # validate_template() also asks this of a file as written, whose `options:`
  # may use the verb form: its own entries are what there is to compare with,
  # and the mapping of verbs is not a list a choice can be merged into.
  if (dta_template_is_mapping(base_options)) {
    base_options <- c(
      dta_template_verb_entries(base_options[["add"]]),
      dta_template_verb_entries(base_options[["modify"]])
    )
  }
  option_ids <- vapply(base_options, function(opt) as.character(opt$id %||% ""), character(1))
  if (spec$id %in% option_ids) {
    cli::cli_abort("Template variant {.val {spec$id}} conflicts with a metadata option id.")
  }
  values <- character(0)
  for (choice in spec$choices) {
    if (!dta_template_is_mapping(choice) || !scalar(choice$value) ||
      choice$value %in% c("__blank__", "__custom__") ||
      length(setdiff(names(choice), c("value", "label", "source", "base", "options", "datasets"))) > 0) {
      cli::cli_abort("Template variant {.val {spec$id}} contains an invalid choice.")
    }
    if ((!is.null(choice$label) && !scalar(choice$label)) ||
      !is.list(choice$datasets) || length(choice$datasets) == 0 ||
      !is.null(names(choice$datasets)) ||
      (!is.null(choice$base) && !is.list(choice$base)) ||
      (!is.null(choice$options) && !is.list(choice$options)) ||
      (!is.null(choice$source) && !dta_template_is_mapping(choice$source))) {
      cli::cli_abort("Template variant {.val {spec$id}} choice {.val {choice$value}} must supply datasets and valid metadata/options.")
    }
    if (choice$value %in% values) {
      cli::cli_abort("Template variant {.val {spec$id}} repeats choice {.val {choice$value}}.")
    }
    values <- c(values, choice$value)
    merged_options <- dta_template_merge_options(base_options, choice$options %||% list())
    if (spec$id %in% vapply(merged_options, function(opt) as.character(opt$id %||% ""), character(1))) {
      cli::cli_abort("Template variant {.val {spec$id}} conflicts with a metadata option id.")
    }
  }
  invisible(NULL)
}

resolve_template_variant <- function(def, selections = list()) {
  def <- attr(def, "variant_definition") %||% def
  dta_template_validate_variants(def)
  spec <- def$variants
  if (is.null(spec)) {
    return(def)
  }
  value <- selections[[spec$id]]
  values <- vapply(spec$choices, function(choice) choice$value, character(1))
  if (!is.character(value) || length(value) != 1L || is.na(value) || !(value %in% values)) {
    cli::cli_abort(
      "Choose a supported value for template variant {.val {spec$id}}: {paste(values, collapse = ', ')}."
    )
  }
  choice <- spec$choices[[match(value, values)]]
  resolved <- def
  resolved$base <- if ("base" %in% names(choice)) {
    dta_template_merge_value(def$base %||% list(), choice$base)
  } else {
    def$base
  }
  resolved$options <- dta_template_merge_options(def$options %||% list(), choice$options %||% list())
  resolved$datasets <- choice$datasets
  attr(resolved, "variant_definition") <- def
  attr(resolved, "variant_selection") <- list(
    id = spec$id, value = value, source = choice$source
  )
  resolved
}

# yaml handlers that keep every scalar number as the text the author wrote.
#
# THE TRAP this exists to close: an unquoted `version: 1.0` in YAML is a
# double, and R renders a double 1.0 as "1" -- so as.character() silently
# turns version 1.0 into version 1. Worse, an unquoted `version: 1.10` is the
# double 1.1 by the time any R code sees it, and 1.10 and 1.1 are different
# versions; once parsed, nothing can tell them apart.
#
# yaml::read_yaml() can hand the RAW TEXT to a handler before that conversion
# happens -- but ONLY under libyaml's own scalar-subtype tag names. A handler
# registered under the obvious name "float" is NEVER invoked, which makes this
# look impossible if you probe it with the wrong name. The tags that actually
# fire are "int", "float#fix" and "float#exp".
#
#   yaml   1.0   -> "1.0"    exact
#   yaml   1.10  -> "1.10"   exact, and distinct from 1.9
#   yaml  "1.10" -> "1.10"   unchanged
#
# Booleans, dates and strings are untouched, so this is safe to apply to a
# whole header document.
dta_template_yaml_handlers <- function() {
  list(
    "int" = as.character,
    "float#fix" = as.character,
    "float#exp" = as.character
  )
}

# Read a template or party profile whose numbers are needed as numbers.
#
# Plain yaml::read_yaml() reads a whole number outside R's integer range, and a
# number written with a comma, as a missing value, and only a coercion warning
# says so: an unquoted phone number became NA in the document. Here such a whole
# number is a double. One a double cannot hold, and anything else YAML reads as
# missing, stays the text that was written. Every other value is the one
# yaml::read_yaml() gives.
dta_template_read_yaml <- function(path) {
  number <- function(text) {
    value <- suppressWarnings(yaml::yaml.load(text))
    if (!is.na(value)) {
      return(value)
    }
    if (grepl("^[+-]?[1-9][0-9]*$", text) && abs(as.numeric(text)) < 2^53) as.numeric(text) else text
  }
  tags <- c("int", "int#oct", "int#hex", "float#fix", "float#exp")
  yaml::read_yaml(path, handlers = stats::setNames(rep(list(number), length(tags)), tags))
}

# Read a YAML file without signalling anything.
#
# The readers below are all documented as reporting failure by RETURN VALUE --
# "returns NA when the file cannot be read", "cannot tell; do not manufacture a
# false positive" -- and each wrapped its read in tryCatch(error = ) to achieve
# that. tryCatch only intercepts the condition class it names, and a file that
# cannot be opened raises a WARNING from the connection before the error: base
# R's "cannot open file '...': No such file or directory". That warning escaped
# every one of them, so a function designed to signal nothing signalled anyway.
#
# It surfaced in the test suite as an unexplained warning attached to a test
# that deliberately reads a missing file. In the app it would reach the R
# console, untranslated into anything the user asked for, and on a non-English
# session it is not even in English -- which is the other reason not to let it
# out: nothing downstream can match on it.
#
# Errors are still captured and returned, because callers report them with
# their own file name in hand.
dta_template_read_yaml_quiet <- function(path, handlers = NULL) {
  withCallingHandlers(
    tryCatch(
      list(
        ok = TRUE,
        value = yaml::read_yaml(path, handlers = handlers),
        error = NULL
      ),
      error = function(e) list(ok = FALSE, value = NULL, error = conditionMessage(e))
    ),
    warning = function(w) invokeRestart("muffleWarning")
  )
}

# Read one top-level scalar field from a template file EXACTLY as written.
#
# Used where the rest of the document must be parsed normally -- a dataset
# template's `dataset:` body needs its real numeric types -- but a single
# header field must survive verbatim. Re-parsing a small header file twice is
# far cheaper than getting a version number wrong.
#
# Returns NA_character_ when the file cannot be read or the field is absent;
# the caller reports that with its own file name in hand.
dta_template_read_field_exact <- function(path, field) {
  res <- dta_template_read_yaml_quiet(path, handlers = dta_template_yaml_handlers())
  out <- res$value
  if (!is.list(out) || is.null(out[[field]]) || length(out[[field]]) == 0) {
    return(NA_character_)
  }
  as.character(out[[field]][[1]])
}

# Normalise an ALREADY-PARSED `version:` value to a character string.
#
# The reader above is the correct route and loses nothing. This is the fallback
# for a value that has already been through a plain parse -- a definition built
# in R, or a file that could not be re-read -- where the damage is already done
# and only a best effort is possible. It warns rather than guessing silently,
# because at this point 1.10 and 1.1 really are indistinguishable.
#
# `what` names the file or id in the warning so the author can find it.
dta_template_version_string <- function(version, what = "template") {
  if (is.null(version) || length(version) == 0) {
    return(NA_character_)
  }
  v <- version[[1]]
  if (is.character(v)) {
    return(v)
  }
  if (is.numeric(v)) {
    out <- format(v, nsmall = 1L, trim = TRUE, scientific = FALSE)
    cli::cli_warn(c(
      "Unquoted version {.val {v}} in {.field {what}} was read as a number.",
      "i" = "Using {.val {out}}. Quote it as {.code version: \"{out}\"} to be exact.",
      "!" = "An unquoted {.code 1.10} is read as {.code 1.1} and cannot be recovered."
    ))
    return(out)
  }
  as.character(v)
}

# Is this version exact as written, i.e. was it quoted in the YAML?
#
# Split out from dta_template_version_string() so validate_template() can fail
# on an ambiguous version without having to re-parse the file or catch a
# warning.
dta_template_version_is_exact <- function(version) {
  !is.null(version) && length(version) > 0 && is.character(version[[1]])
}

# The DTAMetaData S7 property definitions, keyed by property name.
dta_metadata_properties <- function() {
  attr(DTAtools::DTAMetaData, "properties") %||% list()
}

# Metadata fields the engine owns and a specification author must never set.
#
# `import_issues` records how a file was read; `template` records which template
# produced the document; `dtatools_version` records which DTAtools release last
# saved it (dta_to_list(), utils_dta.R). All three are written by machinery, and
# a template that could set any of them could forge its own provenance -- which
# is exactly what the rebase feature would then trust.
#
# Being listed here is also what keeps `dtatools_version` out of every
# document-to-document comparison: dta_metadata_leaves() strips these fields, so
# a change summary or a rebase never reports the stamp as something the author
# changed, and a carry-over never copies it into a new document.
dta_metadata_machine_fields <- function() {
  c("import_issues", "template", "dtatools_version")
}

# Allowed top-level fields of DTAMetaData for template metadata payloads.
#
# Derived from the S7 class rather than mirrored by hand, so a new DTAMetaData
# property cannot silently become un-settable from a template. The
# machine-owned fields (see dta_metadata_machine_fields()) are excluded
# deliberately: they are written by machinery, not a template author.
dta_template_metadata_fields <- function() {
  setdiff(names(dta_metadata_properties()), dta_metadata_machine_fields())
}

# Which of those fields hold a container, and so accept a nested key path.
#
# Decided from the value a freshly constructed DTAMetaData carries: the
# container properties default to list(), the scalar ones to NULL. Deliberately
# NOT decided by comparing the declared property class against S7::class_list --
# that compares S7 class OBJECTS by identity, which holds under
# pkgload::load_all() (same in-memory instance) but fails once the class comes
# back from an installed package's lazy-load database. The suite passed and
# R CMD check did not, until this stopped touching S7 internals.
#
# authorized_for_corrections defaults to NULL -- it is a union of character,
# list and NULL -- so it is correctly treated as a scalar field.
dta_template_list_fields <- function() {
  md <- DTAtools::DTAMetaData()
  nms <- dta_template_metadata_fields()
  nms[vapply(
    nms,
    function(nm) is.list(tryCatch(S7::prop(md, nm), error = function(e) NULL)),
    logical(1)
  )]
}

# TRUE when `path` resolves to somewhere strictly inside `root`. Both sides are
# normalized first, so ".." components, mixed slash styles and a symlink or
# junction pointing out of `root` are all resolved before the comparison. The
# trailing slash forced onto `root` is what stops a sibling whose name merely
# starts with it -- "<root>2/x" against root "<root>" -- from counting as
# inside. `root` itself is therefore NOT under `root`, which no caller needs:
# a dataset reference always names a file.
.dta_path_under <- function(path, root) {
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  root <- normalizePath(root, winslash = "/", mustWork = FALSE)
  root <- paste0(sub("/+$", "", root), "/")
  startsWith(path, root)
}

# Resolve a dataset reference from template YAML.
#
# A dataset reference is document content, not configuration: it comes
# straight out of a template file that may itself have come from anywhere
# (a git-fetched template repository, a user upload). It may therefore only
# ever name a file inside the directory the template was found in, or a
# bundled file by bare name -- never an arbitrary path elsewhere on disk. An
# absolute ref and any ".." that climbs out of the template directory both
# resolve to nothing: neither to whatever they happen to point at, nor to a
# bundled file that merely has the same name.
#
# Resolution order:
# 1) relative to template file directory, and still inside it
# 2) package extdata root, for a bare file name that the directory does not hold
# source: is relative to the template file's folder (<library root>/templates/);
# supporting files must stay inside that folder too.
resolve_template_dataset_path <- function(ref, template_path) {
  if (is.null(ref) || !nzchar(ref)) {
    return("")
  }
  # 1) relative to template file, and constrained to stay there. A bare
  # relative name must NOT be resolved against the process working directory:
  # the app's cwd is wherever it happened to be launched from, so a packaged
  # template asking for "gf_dataset.yaml" could otherwise silently pick up an
  # unrelated file of that name and quietly build a different DTA.
  td <- dirname(template_path %||% "")
  if (nzchar(td)) {
    p2 <- file.path(td, ref)
    # An entry of that name beside the template is the one meant. Should it
    # lead outside the folder, or nowhere (a link), it is refused: no other
    # file may stand in for it. The listing shows a dangling symlink, which
    # file.exists() does not.
    if (file.exists(p2) || ref %in% list.files(td, all.files = TRUE)) {
      # A folder is no dataset file, and a dangling junction reads as one.
      inside <- file.exists(p2) && !dir.exists(p2) && .dta_path_under(p2, td)
      return(if (inside) normalizePath(p2, winslash = "/", mustWork = TRUE) else "")
    }
  }

  # 2) package extdata root, for a bare name. A reference with a directory part
  # names one particular file; a bundled file of the same name is another one,
  # and building from it would change the document without a word.
  if (!identical(basename(ref), ref)) {
    return("")
  }
  p3 <- system.file("extdata", ref, package = "DTAtools")
  # Not a folder: "." and ".." are bare names too.
  if (nzchar(p3) && !dir.exists(p3)) {
    return(normalizePath(p3, winslash = "/", mustWork = TRUE))
  }

  ""
}

# Convert option definition choices into a named vector for selectInput.
# Supports either:
# - choices: ["yes", "no"]
# - choices:
#   - value: "yes"
#     label: "Yes"
#   - value: "no"
#     label: "No"
# A bare choice may be a number or a boolean too. An entry without a value of one
# text, number or boolean is no choice.
dta_template_choices <- function(opt) {
  ch <- opt$choices %||% list()
  if (length(ch) == 0) {
    return(character(0))
  }
  if (is.character(ch)) {
    return(stats::setNames(ch, ch))
  }
  text <- function(x) {
    if (!is.atomic(x) || length(x) != 1L || is.na(x)) "" else dta_values_as_text(x)
  }
  ch <- unname(as.list(ch))
  vals <- vapply(ch, function(x) text(if (is.list(x)) x[["value"]] else x), character(1))
  labs <- vapply(ch, function(x) text(if (is.list(x)) x[["label"]]), character(1))
  labs <- ifelse(nzchar(labs), labs, vals)
  ok <- nzchar(vals)
  stats::setNames(vals[ok], labs[ok])
}

# A declared value as the one text a control shows: several are listed.
dta_template_shown_text <- function(x) {
  paste(dta_values_as_text(x), collapse = ", ")
}

# A control and a picker row hold text. The value the template declares under
# that text -- a choice's, or the option's default -- with its own type, or
# `value` itself for a text the template does not declare. A default that lists
# several values comes back whole while its text is unchanged.
dta_template_typed_value <- function(opt, value, base_metadata = NULL) {
  if (!is.character(value) || length(value) != 1L || is.na(value) || !nzchar(value)) {
    return(value)
  }
  declared <- lapply(unname(as.list(opt$choices)), function(x) if (is.list(x)) x[["value"]] else x)
  for (x in declared) {
    if (is.atomic(x) && length(x) == 1L && !is.na(x) && identical(dta_values_as_text(x), value)) {
      return(x)
    }
  }
  default <- dta_template_default(opt, base_metadata)
  if (length(default) > 0 && identical(dta_template_shown_text(default), value)) default else value
}

# Is `target:` written? `effects:` takes its place unless every path it writes
# is a dataset's files (`datasets.…`), which add to it. An `effects:` block that
# names no path at all replaces it too. The dot matters: a dataset template's
# own option paths start with `dataset.`.
dta_template_target_applies <- function(opt) {
  if (!nzchar(as.character(opt[["target"]] %||% ""))) {
    return(FALSE)
  }
  if (length(opt[["effects"]] %||% list()) == 0) {
    return(TRUE)
  }
  paths <- dta_template_entry_metadata_paths(list(effects = opt[["effects"]]))
  length(paths) > 0 && all(startsWith(paths, "datasets."))
}

# One operation may be written as the map itself, without a list around it.
dta_template_op_list <- function(x) {
  if (is.list(x) && (is.character(x[["path"]]) || dta_template_is_mapping(x[["set"]]))) list(x) else x
}

# Is the whole `effects:` block one operation, not keyed by option value? "path"
# and "set" may be option values too, so here `path:` counts only as a string and
# `set:` only as a mapping of dotted paths.
dta_template_is_op <- function(eff) {
  if (!is.list(eff)) {
    return(FALSE)
  }
  set <- eff[["set"]]
  is.character(eff[["path"]]) ||
    (dta_template_is_mapping(set) && all(grepl(".", names(set), fixed = TRUE)))
}

# The single metadata path an option writes to, if it has exactly one.
# Returns "" for an option that fans out to several paths -- there is no one
# value for such an option to inherit.
dta_template_option_path <- function(opt) {
  # `[[`, not `$`: `$effects` partially matches `effects_all`, which would
  # stand in for a missing `effects:` and hide the option's `target:`.
  eff <- opt[["effects"]] %||% list()
  if (length(eff) > 0 && !dta_template_target_applies(opt)) {
    # An effects block that replaces `target:` wins in collect_option_effects(),
    # so the inherited default has to follow the same precedence -- otherwise an
    # option could show a default read from one field while writing another.
    sel <- dta_template_op_list(eff[["__selection__"]])
    if (is.list(sel) && length(sel) == 1L && !is.null(sel[[1]]$path)) {
      return(as.character(sel[[1]]$path))
    }
    # A block that fans out to several paths has no single value to inherit.
    return("")
  }
  as.character(opt[["target"]] %||% "")
}

# Default value for one option.
#
# An option that omits `default:` inherits whatever already sits at its target
# path in `base.metadata`, so a template states each value once instead of
# duplicating it between `base` and the option -- a duplication nothing enforced
# and which the option silently won whenever the two drifted apart.
# `base_metadata` is optional so existing callers keep working. Several values
# are returned whole: what takes one value refuses them.
dta_template_default <- function(opt, base_metadata = NULL) {
  d <- opt$default
  if (length(d) > 0) {
    return(if (length(d) > 1L) d else d[[1]])
  }
  if (is.null(base_metadata) || length(base_metadata) == 0) {
    return(NULL)
  }
  keys <- strsplit(dta_template_option_path(opt), "\\.")[[1]]
  if (length(keys) < 2 || !identical(keys[[1]], "metadata")) {
    return(NULL)
  }
  v <- list_get_path(base_metadata, keys[-1])
  if (length(v) == 0) NULL else if (length(v) > 1L) v else v[[1]]
}

# Should a choice-like option allow custom user entries?
dta_template_allow_custom <- function(opt, default = FALSE) {
  v <- opt$allow_custom
  if (is.null(v) || length(v) == 0) {
    return(default)
  }
  isTRUE(v)
}

# Read a nested value from a list by key path; NULL if any level is missing.
# A key of digits is a POSITION in an array (see list_set_path()), so what that
# function writes at `contacts.1.email` is what this one reads back.
list_get_path <- function(x, keys) {
  cur <- x
  for (k in keys) {
    if (!is.list(cur)) {
      return(NULL)
    }
    cur <- if (grepl("^[0-9]+$", k) && dta_list_is_array(cur)) {
      pos <- suppressWarnings(as.integer(k))
      if (!is.na(pos) && pos >= 1L && pos <= length(cur)) cur[[pos]] else NULL
    } else {
      cur[[k]]
    }
    if (is.null(cur)) {
      return(NULL)
    }
  }
  cur
}

# Is this list an ARRAY -- addressed by position -- rather than a mapping? The
# very test .dta_leaf_flatten() (template_diff.R) keys a list by, so a key it
# wrote positionally is read positionally here: a list with no names, or with
# any blank name, is an array (an empty list too, which can still become one).
dta_list_is_array <- function(x) {
  nms <- names(x)
  is.null(nms) || !all(nzchar(nms))
}

# Set nested value in list by key path. If value is NULL, key is removed.
#
# A key of digits addresses a POSITION when the list it is looked up in is an
# array, so `contacts.2.email` (what a rebase flattens a supplier's contacts to)
# changes the email of the second contact instead of appending an element
# literally named "2". In a mapping a digit key is still a name.
#
#   * position n + 1 appends; anything further would leave a gap, which no
#     document can hold, so it aborts (class `dta_list_path_gap`) -- except to
#     remove, which has nothing to remove there;
#   * removing the last field of an element removes the element, so a contact
#     whose every field is gone does not stay behind as `list()`.
list_set_path <- function(x, keys, value) {
  if (!is.list(x)) x <- list()
  if (length(keys) == 0) {
    return(x)
  }
  k <- keys[[1]]
  if (grepl("^[0-9]+$", k) && dta_list_is_array(x)) {
    return(list_set_position(x, k, keys[-1], value))
  }
  if (length(keys) == 1) {
    if (is.null(value)) {
      x[[k]] <- NULL
    } else {
      x[[k]] <- value
    }
    return(x)
  }
  child <- x[[k]]
  child <- list_set_path(child %||% list(), keys[-1], value)
  x[[k]] <- child
  x
}

# The positional half of list_set_path(): write `value` at `rest` inside the
# element of the array `x` that the digits `key` name.
list_set_position <- function(x, key, rest, value) {
  n <- length(x)
  # A number too large for an integer is as far past the end as any other.
  pos <- suppressWarnings(as.integer(key))
  if (is.na(pos) || pos < 1L || pos > n + 1L) {
    if (is.null(value)) {
      return(x)
    }
    cli::cli_abort(
      c(
        "Cannot write position {key}: the list has {n} element{?s}, so the next free position is {n + 1L}.",
        i = "Positions are filled in order; writing past the end would leave a gap."
      ),
      class = "dta_list_path_gap"
    )
  }
  if (length(rest) == 0) {
    if (is.null(value)) {
      x[[pos]] <- NULL
    } else {
      x[[pos]] <- value
    }
    return(x)
  }
  child <- if (pos <= n) x[[pos]] else NULL
  child <- list_set_path(child %||% list(), rest, value)
  if (is.null(value) && length(child) == 0) {
    if (pos <= n) x[[pos]] <- NULL
    return(x)
  }
  x[[pos]] <- child
  x
}

# Read the value at a dotted path in a BUILT DOCUMENT, or NULL.
#
# The document's own vocabulary is rooted at `metadata`, and its top level is
# S7 properties rather than list elements -- so the first hop is S7::prop() and
# only what lies below it is an ordinary nested list. Anything that is not a
# `metadata.…` path returns NULL; a template addresses its own sections through
# dta_template_path_get() (template_inherit.R) instead.
dta_template_document_path_get <- function(dta, path) {
  parts <- strsplit(as.character(path %||% ""), ".", fixed = TRUE)[[1]]
  if (length(parts) == 0 || !identical(parts[[1]], "metadata")) {
    return(NULL)
  }
  md <- DTAtools::metadata(dta)
  # `base.metadata` with no field after it means "the metadata block as a
  # whole". Rejecting it for having too few segments would make such a
  # requirement permanently unsatisfiable rather than merely unusual.
  if (length(parts) == 1) {
    return(as.list(md))
  }
  value <- tryCatch(S7::prop(md, parts[[2]]), error = function(e) NULL)
  if (length(parts) == 2) {
    return(value)
  }
  list_get_path(value, parts[-c(1, 2)])
}

# Warn about a sealed path that matches nothing in the template being built.
#
# A dead seal fails SILENTLY -- the path resolves to NULL before and after the
# merge, so every descendant compares equal and passes -- and only a typo or a
# since-renamed field ever produces one. validate_template() reports it as
# `sealed_path_unknown`, but that is opt-in and lives in the template
# repository's CI; a seal is worth nothing if the guarantee depends on
# remembering to run a linter. This says the same thing at build time, where it
# cannot be skipped.
#
# A WARNING rather than an error, deliberately: an abstract parent may seal a
# path that only its descendants create, so an unresolvable seal is not by
# itself proof of a mistake.
dta_template_warn_dead_seals <- function(template_def) {
  dead <- Filter(
    function(path) is.null(dta_template_path_get(template_def, path)),
    as.character(template_def$sealed %||% character(0))
  )
  if (length(dead) > 0) {
    n <- length(dead)
    shown <- paste(dead, collapse = ", ")
    cli::cli_warn(c(
      "{n} sealed path{?s} match{?es/} nothing in this template: {shown}.",
      i = "A sealed path that resolves to nothing protects nothing, because every descendant compares equal to it."
    ))
  }
  invisible(NULL)
}

# Abort unless every path an ancestor marked `required:` holds a real value.
#
# ONE path vocabulary, two places to look it up. A `base.…` path is resolved
# against the built DOCUMENT with the prefix dropped -- `base.metadata.supplier`
# becomes `metadata.supplier` -- because `base:` is the metadata seed, so a
# field the USER filled through a party or vocabulary slot satisfies the
# requirement exactly as a descendant template setting it would. Anything else
# (`options.…`, `datasets.…`) has no document counterpart and is resolved
# against the resolved template definition.
dta_template_check_required <- function(dta, template_def) {
  paths <- as.character(template_def$required %||% character(0))
  if (length(paths) == 0) {
    return(invisible(NULL))
  }

  filled <- vapply(paths, function(path) {
    value <- if (startsWith(path, "base.")) {
      dta_template_document_path_get(dta, sub("^base\\.", "", path))
    } else {
      dta_template_path_get(template_def, path)
    }
    dta_template_path_is_filled(value)
  }, logical(1))

  if (any(!filled)) {
    n <- sum(!filled)
    shown <- paste(paths[!filled], collapse = ", ")
    template_id <- as.character(template_def$id %||% "<unknown>")
    cli::cli_abort(c(
      "{n} required field{?s} not filled in template {.val {template_id}}: {shown}.",
      i = "An ancestor's {.field required:} names them. Set them in this template, or choose a value for them when creating the document."
    ))
  }
  invisible(NULL)
}

# What a template writes is text, but for these keys of the metadata and of a
# file entry. A number or a boolean for any other key is its text, as the dialog
# shows it (`default: 1` is "1"), so a new field is text until it is named here.
# A map or a list is converted element by element.
dta_template_non_text_keys <- function() {
  c(
    "date", "test_upload", "blinded_transfer", "signature", "reviewer", "backup",
    "pattern", "number_of_files", "min_number_of_files", "max_number_of_files", "has_header"
  )
}

dta_template_as_text <- function(value, key) {
  if (is.list(value)) {
    value[] <- Map(dta_template_as_text, value, names(value) %||% rep(key, length(value)))
  } else if (!key %in% dta_template_non_text_keys() && (is.numeric(value) || is.logical(value))) {
    value <- dta_values_as_text(value)
  }
  value
}

# Apply one metadata path update to DTA object.
# Supported path root is "metadata".
apply_template_metadata_path <- function(dta, path, value) {
  parts <- strsplit(as.character(path %||% ""), "\\.")[[1]]
  if (length(parts) < 2 || !identical(parts[[1]], "metadata")) {
    stop(sprintf("Unsupported effect path '%s'.", path))
  }

  md <- DTAtools::metadata(dta)
  top <- parts[[2]]
  tail_keys <- parts[-c(1, 2)]

  if (!(top %in% dta_template_metadata_fields())) {
    stop(sprintf("Unsupported metadata top-level field '%s' in effect path '%s'.", top, path))
  }

  value <- dta_template_as_text(value, parts[[length(parts)]])

  # The branch turns on the PATH, not on the property's declared type: a nested
  # path is a merge into a container, a bare one is an assignment. That is the
  # distinction that actually matters here, and unlike class introspection it
  # behaves the same under load_all() and under an installed package.
  if (length(tail_keys) > 0) {
    if (!(top %in% dta_template_list_fields())) {
      stop(sprintf(
        "Metadata field '%s' holds a single value, not a nested path ('%s').",
        top, path
      ))
    }
    # An optional identity option left blank means "not supplied", not a
    # supplied invalid ID. Only these leaf effects interpret blank as removal;
    # base.metadata.study and direct constructor/YAML input stay strict.
    if (
      identical(top, "study") && length(tail_keys) == 1L &&
        tail_keys %in% c("id", "protocol_id") &&
        is.character(value) && length(value) == 1L && is.null(dim(value)) &&
        !is.na(value) && !nzchar(trimws(value, whitespace = "[\\h\\v]"))
    ) {
      value <- NULL
    }
    current <- tryCatch(S7::prop(md, top), error = function(e) NULL) %||% list()
    S7::prop(md, top) <- list_set_path(current, tail_keys, value)
  } else {
    val <- value
    if (identical(top, "date") && !is.null(val) && is.character(val)) {
      parsed <- tryCatch(as.Date(val), error = function(e) as.Date(NA))
      if (is.na(parsed)) {
        stop(sprintf("Invalid date value for metadata.date: '%s'", val))
      }
      val <- parsed
    }
    S7::prop(md, top) <- val
  }

  dta@metadata <- md
  dta
}

# Candidate `effects` keys for one selected value, in match order.
#
# YAML 1.1 parses an unquoted `yes:` / `no:` key as a boolean, and R then names
# the resulting list element "TRUE" / "FALSE"; a quoted `"yes":` key stays
# "yes". The app's boolean control hands us a real logical either way, so both
# spellings have to resolve. Building the candidates here keeps the lookup in
# collect_option_effects() a single first-hit-wins scan, rather than the chain
# of fallback branches it used to be -- that chain worked only because
# as.character(TRUE) and the YAML-coerced name happened to agree.
effect_key_candidates <- function(selected_value) {
  if (is.null(selected_value) || length(selected_value) == 0) {
    return(character(0))
  }
  v <- selected_value[[1]]
  keys <- if (isTRUE(v)) {
    c("TRUE", "yes", "true", "1")
  } else if (identical(v, FALSE)) {
    c("FALSE", "no", "false", "0")
  } else {
    # A key `100000:` is read as "100000", a key `100000.0:` as "1e+05".
    unique(c(dta_values_as_text(v), as.character(v)))
  }
  keys[!is.na(keys) & nzchar(keys)]
}

# Extract operations for one selected option value.
# Option `effects` format:
# effects:
#   yes:
#     - path: metadata.transmission.blinded
#       value: true
#     - path: metadata.transmission.blinded_description
#       value: "..."
# Also supports an always-applied list in `effects_all`.
collect_option_effects <- function(opt, selected_value) {
  out <- list()

  # `[[`, not `$`: see dta_template_option_path() above.
  eff <- opt[["effects"]] %||% list()
  # `target:` is shorthand for what almost every option actually wants --
  # "write my selected value to this one field" -- which otherwise costs a
  # four-line effects/__selection__ block per option. It also works for boolean
  # options, because the __selection__ value path passes the logical straight
  # through, which keeps templates clear of the YAML 1.1 yes/no key trap
  # entirely. See dta_template_target_applies() for when `effects:` replaces it.
  if (dta_template_target_applies(opt)) {
    out <- list(list(path = as.character(opt[["target"]]), value = "__selection__"))
  }
  if (length(eff) > 0) {
    hits <- list()
    # Every value of a selection (a `default:` may list several) has its branch.
    for (value in if (length(selected_value) > 0) as.list(selected_value) else list(NULL)) {
      hit <- NULL
      for (k in effect_key_candidates(value)) {
        if (!is.null(eff[[k]])) {
          hit <- eff[[k]]
          break
        }
      }
      if (is.null(hit) && !is.null(eff[["__selection__"]])) {
        # Custom or unlisted values from text and select inputs.
        hit <- eff[["__selection__"]]
      }
      if (is.null(hit) && dta_template_is_op(eff)) {
        # A single operation written directly as a map, not keyed by value.
        hit <- eff
      }
      hits <- c(hits, dta_template_op_list(hit))
    }
    out <- c(out, unique(hits))
  }

  if (length(opt$effects_all %||% list()) > 0) {
    out <- c(out, dta_template_op_list(opt$effects_all))
  }

  out
}

# The expression environment that is knowable before a DTA is built. ${version}
# is deliberately absent: it is not settled until the options have been applied,
# so it is resolved afterwards by apply_template_expressions().
dta_template_today_env <- function() {
  list("${today}" = format(Sys.Date(), "%Y-%m-%d"))
}

# Recursively substitute ${...} tokens through a nested list / character value.
# Anything that is neither a string nor a list (a Date, a logical) is returned
# untouched.
resolve_template_expressions <- function(x, env) {
  if (is.character(x)) {
    for (k in names(env)) {
      x <- gsub(k, env[[k]], x, fixed = TRUE)
    }
    return(x)
  }
  if (is.list(x)) {
    return(lapply(x, resolve_template_expressions, env = env))
  }
  x
}

# ---- Study identity tokens in dataset bodies --------------------------------
#
# ${study.id} and ${study.protocol_id} let a dataset body reuse the study
# identity the person creating the document entered once (metadata.study), e.g.
#
#   files:   { filename: '^s${study.id}_<<yyyyMMddHHmm>>\.csv$', pattern: true }
#   columns: [{ id: STUDYID, values: '${study.id}' }]
#
# ${study.id_underscore} and ${study.protocol_id_underscore} are the same
# identities with every "-" written as "_", for file names, where a hyphenated
# identifier ("1001-0190") would not do. Only the hyphen is replaced.
#
# They are resolved on the PLAIN dataset list, never on the built S7 objects: a
# DTAColumnSpec compiles its `pattern` and checks its examples and values
# against it on construction, so a token still sitting in the body would be
# judged (and usually rejected) before any later pass could replace it.

# Every ${...} token a template may use, wherever it is resolved. The validator
# reports any other one as token_unknown.
dta_template_known_tokens <- function() {
  c(
    "${today}", "${version}", "${study.id}", "${study.protocol_id}",
    "${study.id_underscore}", "${study.protocol_id_underscore}"
  )
}

# The study identity that builds which are not creating a real document (the
# validator's dry run, template history, the template guide) resolve the study
# tokens to when the template itself settles none.
#
# A generic stand-in cannot satisfy every dataset: a SAS Num column, a format
# narrower than eight characters or a hand-written pattern each reject
# "STUDY-ID". So the template's own example wins -- the first `choices:` entry
# of the option that asks for that field. A suggestion, unlike a `default:`, is
# never filled into a real document, so offering one costs the author nothing.
# The generic stand-ins are short and free of regex, cli and markup
# metacharacters.
dta_template_dry_study <- function(def = NULL) {
  out <- list(id = "STUDY-ID", protocol_id = "PROT-ID")
  found <- character(0)
  # What each suggestion WOULD write, asked of the engine's own effect
  # expansion (collect_option_effects()), so `target:`, `effects:` keyed by
  # value, `__selection__` and `set:` maps are all read the way creation reads
  # them. The first suggestion that writes a field wins it.
  for (opt in def[["options"]] %||% list()) {
    if (!is.list(opt)) next
    for (choice in tryCatch(unname(dta_template_choices(opt)), error = function(e) character(0))) {
      for (op in tryCatch(collect_option_effects(opt, choice), error = function(e) list())) {
        if (!is.list(op)) next
        pairs <- if (is.list(op[["set"]])) {
          op[["set"]]
        } else {
          stats::setNames(list(op[["value"]]), as.character(op[["path"]] %||% "")[1])
        }
        for (p in names(pairs)) {
          key <- names(out)[paste0("metadata.study.", names(out)) == p]
          if (length(key) != 1L || key %in% found) next
          v <- pairs[[p]]
          if (identical(v, "__selection__")) v <- choice
          if (is.character(v) && length(v) == 1L && !is.na(v) && nzchar(trimws(v))) {
            out[[key]] <- v
            found <- c(found, key)
          }
        }
      }
    }
  }
  out
}

# Escape every PCRE metacharacter, so a study id is matched literally where it
# is substituted into a regular expression: "1199.187" must not match
# "1199x187".
dta_template_regex_escape <- function(x) {
  gsub("([.\\\\|()\\[\\]{}^$*+?])", "\\\\\\1", x, perl = TRUE)
}

# The tokens a dataset body is resolved with: ${today}, plus the study tokens
# from `md`'s settled study identity, each falling back to `study_fallback`
# (a list(id, protocol_id), or NULL). A study token with no value maps to NULL,
# which resolve_dataset_tokens() turns into an error only if a body uses it; so
# does its `_underscore` form, which is derived from the same settled value.
dta_template_dataset_env <- function(md = NULL, study_fallback = NULL) {
  study <- if (is.null(md)) list() else tryCatch(S7::prop(md, "study"), error = function(e) NULL) %||% list()
  pick <- function(key) {
    for (v in list(study[[key]], study_fallback[[key]])) {
      if (is.character(v) && length(v) == 1L && !is.na(v) && nzchar(trimws(v))) {
        return(v)
      }
    }
    NULL
  }
  id <- pick("id")
  protocol_id <- pick("protocol_id")
  # NULL stays NULL: chartr() would turn it into an error of its own.
  underscored <- function(v) if (is.null(v)) NULL else chartr("-", "_", v)
  c(
    dta_template_today_env(),
    list(
      "${study.id}" = id,
      "${study.protocol_id}" = protocol_id,
      "${study.id_underscore}" = underscored(id),
      "${study.protocol_id_underscore}" = underscored(protocol_id)
    )
  )
}

# Resolve the `env` tokens through one plain dataset list (or, with `what`, any
# other plain value -- the metadata post-pass reuses it).
#
# A string under a `pattern` key (a column's `pattern:`, a rule's `pattern`
# operator) and a `filename` whose files entry says `pattern: true` is a
# regular expression, so it gets the regex-escaped value; everything else
# (`values`, `example`, `equals`, `pattern_description`, ...) gets it as
# entered. A `pattern` key holding a NAMED map is not a regex but a column of
# that name inside a rule condition (`{pattern: {equals: ...}}`), and is walked
# like any other key. A token whose value is NULL is an error: substituting ""
# would make "STUDYID must be empty" and a filename starting "^s_" out of an
# unanswered question, silently.
resolve_dataset_tokens <- function(ds, env, dataset_name = NULL, what = "Dataset") {
  escaped <- lapply(env, function(v) if (is.character(v)) dta_template_regex_escape(v) else v)
  sub_tokens <- function(s, values) {
    for (tok in names(values)) {
      if (!any(grepl(tok, s, fixed = TRUE))) next
      v <- values[[tok]]
      if (is.null(v)) {
        # Interpolated, never pasted: `tok` itself is "${...}" and the name is
        # the template author's text, and cli would evaluate either as glue.
        name <- as.character(dataset_name %||% "")[1]
        cli::cli_abort(
          c(
            "{what} {.val {name}} uses {.code {tok}}, but this document has no value for it.",
            "i" = "Enter the study identity (study ID / protocol ID) before creating the document."
          ),
          class = "dta_template_token_missing"
        )
      }
      # fixed = TRUE keeps the backslashes of an escaped value as they are.
      s <- gsub(tok, v, s, fixed = TRUE)
    }
    s
  }
  walk <- function(node, regex) {
    if (is.character(node)) {
      return(sub_tokens(node, if (regex) escaped else env))
    }
    if (!is.list(node)) {
      return(node)
    }
    keys <- names(node) %||% rep("", length(node))
    # A files entry: its `filename` is a regex only when it says so.
    filename_is_regex <- isTRUE(node[["pattern"]])
    for (i in seq_along(node)) {
      if (is.null(node[[i]])) next
      named_map <- is.list(node[[i]]) && !is.null(names(node[[i]]))
      child_regex <- regex || (identical(keys[[i]], "pattern") && !named_map) ||
        (identical(keys[[i]], "filename") && filename_is_regex)
      node[[i]] <- walk(node[[i]], child_regex)
    }
    node
  }
  walk(ds, FALSE)
}

# Resolve ${version}, ${study.id}, ${study.protocol_id} and their `_underscore`
# forms across the metadata of a freshly built DTA, so a title or an agreement
# clause can name the study as a dataset body can.
#
# This runs as a post-pass because none of them is knowable while base
# metadata is being written -- an option may still change any of them. ${today}
# is handled earlier, before base metadata is applied, since metadata.date is a
# Date property and would reject an unresolved token outright. `study` itself is
# the source of the study tokens, not a user of them, and is left alone.
# `study_fallback` is create_dta_from_template()'s, with the same meaning.
apply_template_expressions <- function(dta, study_fallback = NULL) {
  md <- DTAtools::metadata(dta)
  version <- tryCatch(S7::prop(md, "version"), error = function(e) NULL)
  env <- list("${version}" = as.character(version %||% ""))
  study_env <- dta_template_dataset_env(md, study_fallback)
  study_env <- study_env[startsWith(names(study_env), "${study.")]

  for (nm in setdiff(dta_template_metadata_fields(), "study")) {
    cur <- tryCatch(S7::prop(md, nm), error = function(e) NULL)
    if (is.null(cur)) {
      next
    }
    new <- resolve_template_expressions(cur, env)
    new <- resolve_dataset_tokens(new, study_env, nm, what = "Metadata field")
    if (!identical(new, cur)) {
      S7::prop(md, nm) <- new
    }
  }

  dta@metadata <- md
  dta
}

# One inline dataset body, tokens and bindings already resolved, as a dataset. It
# goes through YAML text so that it is read, and checked, as a dataset file is.
dta_template_inline_dataset <- function(ref) {
  dta_template_check_counts(ref)
  tf <- tempfile(fileext = ".yaml")
  on.exit(unlink(tf), add = TRUE)
  writeLines(dta_as_yaml(ref), tf, useBytes = TRUE)
  DTAtools::read_dataset_from_yaml(tf)
}

dta_template_abort_several <- function(option, path, why) {
  cli::cli_abort(
    c("Option {.val {option}} gives several values to {.field {path}}, which does not take them.", i = "{why}"),
    class = "dta_template_several_values"
  )
}

# Build a new DTA object from a creation template + selected option values.
#
# `selections` is a named list keyed by option id (unchanged from before this
# function grew the six arguments below).
#
# The six other arguments each default to NULL:
#
#   index            when supplied, `datasets:` entries are built via
#                    build_template_datasets() (template_create.R), which
#                    additionally understands a `template:` entry (built from
#                    a dataset template resolved through `index`) on top of
#                    the three legacy forms. When NULL (the default), the
#                    index is built on demand (dta_template_index_cached())
#                    only if a `template:` entry, a vocabulary slot or a
#                    vocabulary binding needs it; a template using just the
#                    legacy forms never builds one and takes the ORIGINAL
#                    inline code path below, verbatim.
#   carry_over       list(metadata = <DTAMetaData>, fields = <character>) --
#                    an ancestor document's metadata to carry onto this one
#                    (see apply_metadata_carry_over(), template_create.R).
#                    NULL (default) carries nothing over.
#   party_selections named list, slot id -> chosen party-profile id. NULL
#                    (default) selects nothing. That leaves an OPTIONAL slot
#                    untouched, but it is NOT harmless for a template that
#                    declares a `required: true` slot:
#                    apply_party_selections() (party_profiles.R) aborts on a
#                    required slot with no selection, so such a template
#                    cannot be built without one. A build nobody answers --
#                    a dry run, the template guide, the template history, a
#                    rebase -- passes dta_template_party_dry_selections()
#                    (party_profiles.R), the same stand-in validate_template()
#                    uses; only a real document creation passes the author's
#                    own choice.
#   provenance       the already-built `metadata.template` record (see
#                    template_provenance(), template_create.R) to stamp onto
#                    the finished document. NULL (default) stamps nothing, so
#                    a document built without one carries no @template at
#                    all -- exactly the pre-existing behaviour, since
#                    @template did not exist as a settable concept before this
#                    file's own history.
#   vocab_selections named list, vocabulary slot id -> the codes chosen for it.
#                    NULL (default) selects nothing, so every slot keeps its
#                    declared default (see resolve_vocabulary_slot_overrides()).
#                    An entry of character(0) is "None": the slot's target
#                    column is built with no permitted values (neither
#                    `values:` nor a `values_from:` binding), and a slot with
#                    `min:` above 0 refuses it. It is NOT the same as leaving
#                    the entry out, which keeps the default.
#   study_fallback   list(id, protocol_id) the ${study.id} /
#                    ${study.protocol_id} tokens (and their `_underscore`
#                    forms) in a dataset body resolve to
#                    when steps 2-5 settle no study identity. It is NEVER
#                    written to the metadata. NULL (default) has no fallback,
#                    so a body using a token the document has no value for is
#                    an error -- what creating a real document wants. Builds
#                    that are not creating one pass dta_template_dry_study(),
#                    and a rebase passes the document's own study identity.
#
# The ORDER these steps run in is the contract, and is deliberately NOT
# "whatever order was easiest to bolt on":
#
#   2. base.metadata   3. carry-over   4. party slots   5. options
#   1. datasets        6. ${version}   7. provenance (LAST)
#
# (a `required:` check on the selections also runs, as 6a, after ${version}.)
#
# Datasets keep the number 1 -- they come first in a template and in every
# record of one -- but are BUILT after the metadata steps 2-5. A dataset body
# may use ${study.id} / ${study.protocol_id} (or their `_underscore` forms),
# which only 2-5 settle, and the
# tokens have to be substituted into the plain dataset list before its column
# objects exist (see resolve_dataset_tokens()). None of 2-5 reads a dataset.
#
# Carry-over (3) runs before party slots (4) and options (5) so that a value
# THIS document's own author actively chooses always beats whatever an
# ancestor document happened to have -- carrying the old value over first and
# letting the current author's choices overwrite it is what makes "the
# current choice wins" true without a separate precedence table anywhere.
# Provenance (7) is last because it is a RECORD of what steps 1-6 decided
# (which dataset templates were used, which party profile was picked, which
# options were chosen) -- it cannot be written before those decisions exist.
create_dta_from_template <- function(template_def, template_path, selections = list(),
                                     index = NULL, carry_over = NULL,
                                     party_selections = NULL, provenance = NULL,
                                     vocab_selections = NULL, study_fallback = NULL) {
  dta_try({
    if (!is.list(template_def)) stop("Template definition is invalid.")
    template_def <- resolve_template_variant(template_def, selections)
    # ${today} is known upfront and has to be resolved BEFORE base metadata is
    # applied: metadata.date is a Date property, so an unresolved token would be
    # rejected as an invalid date long before any post-pass could see it.
    today_env <- dta_template_today_env()
    base <- resolve_template_expressions(template_def$base %||% list(), today_env)

    # Before any step: the index the dataset build (1) and the party slots (4)
    # may need. It is settled here, ahead of 2-5, because 4 already read it
    # from this point when the datasets were still built first.
    #
    # A `template:` dataset entry can only be resolved through the index, so a
    # caller that did not supply one gets it built on demand rather than an
    # error. WHY this is not merely a convenience: the moment ANY template --
    # including a packaged one -- imports a reusable dataset template, every
    # existing caller that legitimately passes no index (the standalone
    # readers, the examples, the pre-existing tests) would otherwise break.
    # Requiring every call site to learn about the index in order for a
    # template AUTHOR to refactor their file is the wrong coupling.
    #
    # A template using only the three legacy dataset forms never triggers this,
    # so no existing caller pays for the index scan.
    ds_refs_probe <- template_def$datasets %||% base$datasets %||% list()
    # An option that writes a dataset's files takes the index path too: only
    # build_template_datasets() applies it.
    writes_datasets <- any(vapply(
      template_def$options %||% list(),
      function(o) any(startsWith(dta_template_entry_metadata_paths(o), "datasets.")),
      logical(1)
    ))
    if (is.null(index) && (length(ds_refs_probe) > 0 || writes_datasets)) {
      needs_index <- writes_datasets || any(vapply(
        ds_refs_probe,
        function(r) identical(template_dataset_entry_kind(r), "template"),
        logical(1)
      )) ||
        # A vocabulary slot, or a column binding inside an inline dataset
        # body, is resolved through the index too -- same reasoning as the
        # `template:` probe above: a template AUTHOR adding one must not break
        # every existing caller that legitimately passes no index.
        length(template_def$vocabulary_slots %||% list()) > 0 ||
        any(vapply(ds_refs_probe, function(r) is.list(r) && dataset_has_vocabulary_binding(r), logical(1)))
      if (needs_index) {
        index <- dta_template_index_cached()
      }
    }

    # Vocabulary slots are resolved BEFORE the datasets are built, because
    # their effect is written into the plain dataset lists on the way through
    # build_template_datasets() -- not onto the finished S7 objects, which
    # would mean column-spec surgery for something the list form expresses
    # directly.
    vocab_slots <- normalise_vocabulary_slots(template_def$vocabulary_slots)
    vocab_overrides <- list()
    if (length(vocab_slots) > 0) {
      if (is.null(index)) {
        stop("This template offers vocabulary slots, which need a template index to resolve.")
      }
      vocab_overrides <- resolve_vocabulary_slot_overrides(
        vocab_slots, vocab_selections %||% list(), vocabulary_resolver(index)
      )
    }

    # Metadata first: steps 2-5 run on a DTA with no datasets yet (a legal,
    # empty document), and step 1 rebuilds it with them through the
    # constructor, which names them by id and normalises their containers.
    dta <- DTAtools::DTA(datasets = list())

    # 2) Apply base metadata defaults.
    md_base <- base$metadata %||% list()
    if (length(md_base) > 0) {
      allowed <- dta_template_metadata_fields()
      unknown <- setdiff(names(md_base), allowed)
      if (length(unknown) > 0) {
        stop(sprintf(
          "Unknown base.metadata field(s): %s. Allowed fields: %s.",
          paste(unknown, collapse = ", "),
          paste(allowed, collapse = ", ")
        ))
      }
      for (k in names(md_base)) {
        v <- md_base[[k]]
        if (k %in% allowed) {
          dta <- apply_template_metadata_path(dta, paste0("metadata.", k), v)
        }
      }
    }

    # 3) Carry over metadata from an ancestor document (rebase), BEFORE party
    # slots and options so that anything THIS creation actively decides
    # (below) overwrites whatever the ancestor had, never the other way round.
    if (!is.null(carry_over)) {
      dta <- apply_metadata_carry_over(dta, carry_over$metadata, carry_over$fields)
    }

    # 4) Party slots: a profile chosen FOR THIS document overrides whatever
    # carry-over (3) just wrote to the same target, for the identical reason
    # options (5) are applied after this -- the current author's active choice
    # always wins over an inherited one.
    party_slots <- normalise_party_slots(template_def$party_slots)
    if (length(party_slots) > 0) {
      party_profiles <- if (!is.null(index)) template_party_profiles(index) else list()
      dta <- apply_party_selections(dta, party_slots, party_selections %||% list(), party_profiles)
    }

    # 5) Apply option-driven effects. A `datasets.…` operation has nothing to
    # write into yet, so it is collected, in order, for step 1.
    opts <- resolve_template_expressions(
      template_def$options %||% list(),
      today_env
    )
    dataset_effects <- list()
    for (opt in opts) {
      oid <- as.character(opt$id %||% "")
      if (!nzchar(oid)) next
      chosen <- if (!is.null(selections[[oid]])) {
        selections[[oid]]
      } else {
        dta_template_default(opt, md_base)
      }
      effects <- collect_option_effects(opt, chosen)
      if (length(effects) == 0) next

      for (op in effects) {
        if (!is.list(op)) next

        # Either explicit path/value pair or a set-map with multiple pairs.
        pairs <- if (!is.null(op$set) && is.list(op$set)) {
          op$set
        } else if (nzchar(as.character(op$path %||% ""))) {
          stats::setNames(list(op$value), as.character(op$path))
        }
        for (k in seq_along(names(pairs))) {
          p <- names(pairs)[[k]]
          val <- pairs[[k]]
          to_dataset <- startsWith(p, "datasets.")
          if (is.character(val) && identical(val, "__selection__")) {
            # An unanswered or blank question leaves a dataset as its body has
            # it; writing it would remove or empty the field. The path is still
            # collected, to be held to matching a dataset like any other.
            blank <- is.null(chosen) || (is.character(chosen) && !any(nzchar(trimws(chosen))))
            if (to_dataset && blank) {
              dataset_effects[[length(dataset_effects) + 1L]] <- list(path = p, unanswered = TRUE)
              next
            }
            val <- chosen
          }
          # Several values for a field that takes one. The document classes
          # refuse them for a text field, and take them for these.
          if (length(val) > 1L && sub(".*[.]", "", p) %in% dta_template_non_text_keys()) {
            dta_template_abort_several(oid, p, "It takes one value.")
          }
          if (to_dataset) {
            # Built with list(), so that a NULL value ("remove this field")
            # stays an element of the operation.
            dataset_effects[[length(dataset_effects) + 1L]] <- list(path = p, value = val)
          } else {
            dta <- tryCatch(
              apply_template_metadata_path(dta, p, val),
              error = function(e) {
                if (length(val) > 1L && is.null(names(val)) && !any(vapply(val, is.list, logical(1)))) {
                  dta_template_abort_several(oid, p, conditionMessage(e))
                }
                stop(e)
              }
            )
          }
        }
      }
    }

    # 1) Build the datasets, now that 2-5 have settled the study identity their
    # bodies may reference (see the order note above this function).
    token_env <- dta_template_dataset_env(DTAtools::metadata(dta), study_fallback)
    if (!is.null(index)) {
      # New path: routes a `template:` dataset entry through the dataset-
      # template machinery, and reproduces the three legacy forms exactly (see
      # build_template_datasets(), template_create.R). `source_label = NULL`:
      # create_dta_from_template() has no notion of "this document was
      # uploaded vs. drawn from a template" the way the standalone "add a
      # dataset from a template" UI flow will -- that label is for THAT flow
      # to supply when it exists, not something this function can infer.
      built <- build_template_datasets(
        template_def, index, selections,
        source_label = NULL, template_path = template_path,
        vocab_overrides = vocab_overrides, token_env = token_env,
        dataset_effects = dataset_effects
      )
      ds_list <- built$datasets
      # Keep the provenance the ACTUAL build produced. Step 7 stamps this over
      # whatever the caller precomputed, so the recorded dataset lineage and
      # deviations can never describe a different build than the one that
      # happened -- see the comment there.
      built_ds_provenance <- built$provenance
    } else {
      # Original path: every pre-existing caller (none of which passes
      # `index`) must keep taking exactly this code, not a reimplementation of
      # it that merely intends to behave the same way. Its one addition is the
      # token pass over an inline body, the same one build_template_datasets()
      # makes, so the two paths cannot disagree on what a body means.
      ds_refs <- template_def$datasets %||% base$datasets %||% list()
      ds_list <- list()
      for (i in seq_along(ds_refs)) {
        ref <- ds_refs[[i]]
        dta_template_check_entry(ref)
        ds <- NULL

        # accepted forms:
        # - "gf_dataset.yaml"
        # - { source: "gf_dataset.yaml" }
        # - full inline dataset object (name/type/columns/...)
        if (is.character(ref)) {
          src <- ref
          p <- resolve_template_dataset_path(src, template_path)
          if (!nzchar(p)) {
            stop(sprintf("Could not resolve dataset source '%s' for template '%s'.", src, template_def$label %||% ""))
          }
          ds <- DTAtools::read_dataset_from_yaml(p)
        } else if (is.list(ref) && nzchar(as.character(ref[["source"]] %||% ""))) {
          src <- as.character(ref[["source"]] %||% "")
          p <- resolve_template_dataset_path(src, template_path)
          if (!nzchar(p)) {
            stop(sprintf("Could not resolve dataset source '%s' for template '%s'.", src, template_def$label %||% ""))
          }
          ds <- DTAtools::read_dataset_from_yaml(p)
        } else if (is.list(ref)) {
          ref <- resolve_dataset_tokens(ref, token_env, ref$id)
          ds <- dta_template_inline_dataset(ref)
        }

        if (is.null(ds)) {
          stop(sprintf("Invalid dataset definition at index %s in template '%s'.", i, template_def$label %||% ""))
        }
        ds_list[[length(ds_list) + 1L]] <- ds
      }
    }

    dta <- DTAtools::DTA(datasets = ds_list, metadata = DTAtools::metadata(dta))

    # 6) Resolve ${version} and the study tokens in the metadata, now that the
    # options have settled what they are.
    dta <- apply_template_expressions(dta, study_fallback)

    # 6a) `required:` -- checked HERE, after every selection has been applied
    # and before provenance records the result. This is the first moment the
    # document is complete, and it is what lets a required field be satisfied
    # either by a descendant template setting it or by the person creating the
    # document choosing it: both have already happened by now, and a check any
    # earlier could not tell a deferred field from an unfilled one.
    dta_template_check_required(dta, template_def)
    dta_template_warn_dead_seals(template_def)

    # 7) Provenance, LAST: it records what steps 1-6 decided, so it cannot be
    # written before they run. Assigned directly onto the property, NOT
    # through apply_template_metadata_path() -- that function validates
    # against dta_template_metadata_fields(), which deliberately EXCLUDES
    # `template` (dta_metadata_machine_fields(), above): that gate exists
    # precisely so a template AUTHOR can never set this field from
    # `base.metadata` or an option effect, and routing the ENGINE's own write
    # through the same gate would defeat the very check it exists to enforce.
    if (!is.null(provenance)) {
      variant <- attr(template_def, "variant_selection")
      if (!is.null(variant)) provenance$variant <- variant
      # The caller assembles the provenance record BEFORE calling this
      # function, which means its `datasets` section was computed from a
      # separate build. Overwrite it with what step 1 actually produced.
      #
      # WHY this matters more than the duplicated work it papers over: the
      # rebase feature reconstructs a document's ancestor from this record. A
      # provenance block describing datasets that were never built is worse
      # than no provenance at all, because rebase would trust it and merge
      # against the wrong ancestor. Making the stamp read from the real build
      # means the two cannot disagree even if a caller passes a stale record.
      if (exists("built_ds_provenance", inherits = FALSE)) {
        provenance$datasets <- built_ds_provenance
        if (length(provenance$datasets) == 0) {
          provenance$datasets <- NULL
        }
      }
      md <- DTAtools::metadata(dta)
      S7::prop(md, "template") <- provenance
      dta@metadata <- md
    }

    dta
  })
}
