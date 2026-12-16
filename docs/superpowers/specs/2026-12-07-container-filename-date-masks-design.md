# Container filename date masks and template variables

## Intent

Container filenames should support the same `<<...>>` date/time masks already
available to file-name patterns, so a ZIP or XPT archive can be checked for a
valid date/time as well as a matching study identity. This applies to explicit
`DTAContainer` definitions and implied `files.container` references, including
references produced by dataset and creation templates.

## Goals

- Match date/time masks in container globs using the existing date-mask token
  grammar and regex fragments.
- Reject malformed masks through constructors, property validators, raw-DTA
  lint, and template validation/dry-run.
- Preserve authored container strings in objects and exported documents.
- Verify matching, conflict detection, delivery routing/reporting, template
  study-token resolution, guide rendering, Shiny archive matching, and
  Word/Markdown/HTML output.
- Update user documentation, focused unit tests, and qualification requirements
  and OQ evidence.

## Non-goals and anti-goals

- Do not add tokens, calendar-aware date checks, a second date-mask parser, or
  new glob escaping syntax.
- Do not expand masks in stored `DTAContainer@filename` or `DTAFile@container`.
- Do not add top-level container support to creation templates if that format
  does not currently support it. Standalone DTA YAML top-level containers
  remain in scope.
- Do not change the existing meaning of `*` and `?` in a container glob. Study
  identifiers are unrestricted text; if either wildcard occurs in a resolved
  study token, it continues to act as a glob operator.

## Approaches

1. **Compile alternating glob and mask segments (selected).** Escape ordinary
   glob text, translate `*` and `?`, and pass each mask interior to
   `dta_date_mask_regex()`. This reuses the established grammar without
   escaping generated regex fragments.
2. **Expand first, then escape.** Rejected because escaping the expanded string
   would treat regex syntax emitted by the date engine as ordinary text and
   break the mask.
3. **Store expanded regex text.** Rejected because it loses the authored mask,
   changes export/display behavior, and diverges from other pattern fields.

## Design

`dta_container_regex()` will be the sole glob-to-regex compiler. It will split
the authored value into ordinary segments and `<<mask>>` segments. Ordinary
segments will escape regex metacharacters before the glob wildcards are
translated; mask segments will be compiled directly by `dta_date_mask_regex()`.
The result remains anchored to the entire archive basename. The existing
`dta_date_pattern_problem()` will validate masks in `dta_container_value_problem()`
before the filename suffix and wildcard-count checks. The wildcard limit counts
only `*` outside masks; mask characters are interpreted by the mask grammar.
The `.zip`/`.xpt` suffix continues to determine container kind.

The shared value validator is used by file-handler references, explicit
container definitions, and `lint_dta()` on raw YAML, so these paths should
report malformed masks consistently without separate parsers. Preserve the
existing public error contracts: constructors and property validators continue
to raise `dta_container_invalid`; `lint_dta()` continues to use
`file_container_invalid` for an implied reference and `container_invalid` for
an explicit definition. `dta_date_pattern_problem()` supplies the reason, not a
new container error class or lint code. Template
validation already scans values for unknown tokens and performs dry builds.
Confirm and test that its study-token scan includes `files.container`, that
tokens in dataset-template and creation-template effects resolve before S7
construction, and that malformed masks become validation findings rather than
being silently accepted.

Standalone dataset-template validation currently builds a reduced lint input
that omits file entries. Add a direct check of its raw `files.container` value
through the shared reference validator so malformed masks are reported when
the dataset template is validated by itself. Creation-template dry runs must
also catch malformed masks after token resolution.

No template-level top-level containers were found in the creation path;
dataset bodies, option effects, and dataset-entry patch `set` paths are the
supported template routes. Study tokens in container globs are substituted as
authored glob text, not regex-escaped. This preserves current glob semantics,
including `*` and `?`.

Conflict detection and delivery matching already consume
`dta_container_regex()`, so they should need no independent compiler. Tests
will cover matching and non-matching dates, including month/day ranges,
month-name tokens, and literal punctuation inside masks; glob overlap examples;
explicit and implied containers in `load_delivery()` and its findings; and
authored-value rendering in container assignments and exports. The template
guide should display study placeholders in descriptions/effects without
rendering artifacts.

The Shiny app has a separate `dv_glob_rx()`/`dv_glob_hits()` implementation
used by the container editor's live match line and delivery view. Replace its
regex construction with a call to the package's internal
`dta_container_regex()` through the existing namespace, rather than duplicating
mask parsing or adding an export. Test that the UI reports matching and
wrong-dated archives consistently with package routing.

The existing date-mask engine has no separate literal-warning helper, so
malformed container masks remain errors; this change adds no warning path.

Update the container roxygen, template skeleton README, authoring skill, and
Shiny container-editor help if present. Add or revise container/template
qualification requirements and OQ tests using specification-derived expected
values. Because the authoring references are under `inst/`, regenerate the
qualification file manifest. Add a changelog entry and regenerate roxygen
output; do not hand-edit generated files or bump the package version.

## Constraints and verification

- Keep all matching behavior case-sensitive, whole-name anchored, and
  compatible with existing compression-suffix handling.
- Malformed masks must retain the existing container-specific error class and
  lint code for their context.
- The raw glob value remains the user-visible representation in exports.
- Run focused tests for container matching/validation, conflicts, delivery,
  template validation/effects/guide, and exports; then run the repository's
  prescribed verification, style, roxygen, and qualification checks.

## Builder decisions

The implementation should verify the existing template traversal and export
escaping before changing those paths, and only modify them where a focused test
demonstrates a gap. It should retain the current `*`/`?` semantics for
interpolated study values and should not introduce template-level container
support as part of this change.
