# Results Q9-2 (second read of unverified minor/nit findings; dev @ 0377271d)

Status: complete. confirmed 16, partly 5, refuted 2, already fixed 0.

Assigned (23): c1-spec-37 c1-spec-39 c1-spec-42 c1-spec-43 c1-spec-44 c1-spec-45 c1-spec-46 c1-spec-50 c1-spec-52 c1-spec-53 c1-spec-56 c1-spec-57 c1-spec-58 c1-spec-59 c1-spec-60 c1-spec-61 t-core-2-07 t-core-2-17 t-core-2-23 t-core-2-24 t-core-2-32 t-core-2-38 t-core-2-39
### F-c1-spec-37 — CONFIRMED [nit]
- Checked: R/DTAColumnSpecCollection-class.R:202-216; R/DTARule-class.R:63-67; R/DTARuleColRange-class.R:134-141; R/DTARuleColUnique-class.R:84-97; R/DTARuleGroupCondition-class.R:370-377; man/print.Rd (value: "Invisibly, x.")
- Why: None of the five methods ends in `invisible(x)`, against the shared help page. One detail is wrong: the result is usually not `NULL` but the id string of the cli container; only the `col_unique` method yielded `NULL`. Either way `print(x) |> ...` does not receive the object.
- Probe: `y <- print(o)` for the five classes: four returned a character ("cli-…"), ColUnique `NULL`, none identical to `o`.
- Fix sketch: add `invisible(x)` to the five methods.

### F-c1-spec-39 — CONFIRMED [minor]
- Checked: R/DTAColumnSpecCollection-class.R:742-744, :785-790; roxygen above `columns_specs_from_word`; tests/testthat/test-columnsSpecsFromWord.R:81-108; REQ-EXPORT-018/019
- Why: Dropping wholly blank rows is tested and sensible, but `keep` looks at the id cell only, so a row with content and a blank id vanishes too. Any non-blank Nullable cell not starting with yes/y/true becomes `FALSE`. Neither behaviour is documented or required; the neighbouring Length cell aborts on unreadable input.
- Probe: table with ids A, "" (description filled), C, D, E and Nullable T, Yes, Ja, 1, Nein: imported A, C, D, E, all `nullable = FALSE`, no warning or message.
- Fix sketch: abort (`dta_word_import_error`) on a non-blank row without an id and on a Nullable cell that is neither a recognised yes nor no.

### F-c1-spec-42 — CONFIRMED [minor]
- Checked: R/DTAMetaData-class.R validator (version_history block) and `.history_date()` (:436 ff.); R/documentData.R `.version_history_df`; R/lintDTA.R:655-668; REQ-META-002/003; tests/testthat/test-DTAMetaData.R:523-546
- Why: Only key presence and `changes` are validated. Tests pin that an unparseable date becomes `NA` in `get_version_history_df()`, but nothing covers recording no import issue, accepting a numeric date, or the trailing words being cut. The lint looks at `metadata.version` only. The exported document table keeps the date string verbatim, so the loss is in `get_version_history_df()`/print, not in the documents.
- Probe: YAML history with `version: 2.0`, `date: 2026-12-31 (pending approval)`, `date: 17.12.2024`, `date: 20241217`: lint 0 rows, 0 import issues; df shows version "2", 2026-12-31, NA, year 57388; document table shows version "2" and the date texts verbatim.
- Fix sketch: run history dates through `.parse_metadata_date(require_date = TRUE)` and lint non-character history versions.

### F-c1-spec-43 — CONFIRMED [minor]
- Checked: R/DTAMetaData-class.R `.split_date_prefix`, `.parse_metadata_date`; DTA_YAML_GUIDE.md:108; REQ-META-008; tests/testthat/test-DTAMetaData.R:107-114
- Why: A bare impossible date takes the free-phrase branch. A test pins "no issue" for `"2026-02-30 rescheduled"` (impossible date with words), which is defensible as a phrase; the bare form is covered by no test, and the guide allows "ISO date or a free phrase", which a mistyped ISO date is not meant to be. The top-level `date` reports the same typo.
- Probe: `date_last_transfer` "2026-02-30" and "2026-13-01": kept as strings, 0 issues, `validate_transmission_dates()$is_valid` TRUE; top-level `date = "2026-02-30"`: 1 issue.
- Fix sketch: record an issue when the whole trimmed string is `\d{4}-\d{2}-\d{2}` and does not parse.

### F-c1-spec-44 — CONFIRMED [minor]
- Checked: R/DTAMetaData-class.R validator (`self@version == ""`, `self@title == ""`; no check of header, error_handling, date)
- Why: Unguarded `==` on a property whose class admits NA, zero length and vectors. No earlier guard in the constructor or the strict-reading checks covers scalar fields.
- Probe: `title = NA_character_` and `version = character(0)`: "missing value where TRUE/FALSE needed"; length-2 version: base coercion error, relayed by lint as `metadata_invalid`; vector header/error_handling/date and `date = as.Date(NA)` accepted.
- Fix sketch: one scalar non-NA check (reuse `.dta_metadata_is_text`) for title, version, header, error_handling, and length-1 for date.

### F-c1-spec-45 — CONFIRMED [minor]
- Checked: R/DTAMetaData-helpers.R `.date_to_iso` and `as.list` (`record$date <- .date_to_iso(record$date)`); validator required_fields
- Why: Assigning `NULL` removes the key the validator requires. Reachable from R only: a YAML history date arrives as text or number, and the app writes history entries with `Sys.Date()` and edits only their changes and version, hence minor.
- Probe: history record with `date = as.Date(NA)`: `as.list()` record has only version and changes; `do.call(DTAMetaData, ...)` fails "missing required fields: date".
- Fix sketch: `record["date"] <- list(...)` and accept a null date, or refuse an NA date in the validator.

### F-c1-spec-46 — PARTLY [nit]
- Checked: R/DTAMetaData-helpers.R `get_receiver_reviewers` and `.dta_metadata_check_nested` / `.dta_metadata_check_mapping`
- Why: The failure scenario with a plain-string receiver contact is gone: constructor and validator now refuse it, so the rewriting `tryCatch` has no known valid-object trigger (the wrapper remains). Still true: with contacts but no reviewer the function returns `list()`, not a character vector.
- Probe: `receiver = list(contacts = list("Jane"))`: `dta_metadata_invalid_shape`; one non-reviewer contact: `get_receiver_reviewers()` returns `list()`.
- Fixed by: #254 (7cb4bb67), string-contact part
- Fix sketch: `vapply(..., character(1))` and drop the whole-body `tryCatch`.

### F-c1-spec-50 — PARTLY [nit]
- Checked: R/DTARule-class.R roxygen of `DTARuleFactory` and the `gsub` (:140-144); DTA_YAML_GUIDE.md:433-435; REQ-SPEC-033 notes; tests/testthat/test-lintDTA.R:1088-1092
- Why: The rewrite is intended: the YAML guide states a space in a rule id is written as an underscore when read (already at the snapshot), a requirement note and a test pin it. What holds: the factory's own help does not mention it, and the duplicate-id lint message names only the rewritten id.
- Probe: `DTARuleFactory("check age", ...)@id` is "check_age"; direct constructor refuses; YAML with "check age" and "check_age": `rule_id_duplicate` for 'check_age'.
- Fix sketch: one sentence in `@param id`.

### F-c1-spec-52 — CONFIRMED [nit]
- Checked: R/DTARule-class.R:23-35, :83-89; `check` methods in the four rule classes; man/check.Rd
- Why: The base constructor has no default for `description` (documented "Character or NULL"; every subclass defaults it). The base `check()` sends the user to a derived class whose `check()` says it is not implemented, and the `check` help page covers DTA and dataset classes only. Cosmetic.
- Probe: `DTARule(id="r1", type="col_unique")`: "argument \"description\" is missing"; both `check()` messages reproduced.
- Fix sketch: `description = NULL`; make the base method raise the same `dta_rule_check_not_implemented`.

### F-c1-spec-53 — PARTLY [minor]
- Checked: R/DTARuleGroupCondition-class.R:57-365; R/DTARuleColCondition-class.R validator; R/evaluateRules.R `evaluate_conditions`
- Why: Gone: assigned `@constraints` are now held to type, key, scope and id grammar (`rule@constraints <- list(list(type="bogus"))` is refused). Still true: a group condition `c1 = list()` is accepted and evaluates as all rows TRUE; a numeric constraint `id` at construction ends in the base `vapply` error; `@condition<-` / `@conditions<-` skip operator and arity checks (a later evaluation error would surface those, so the empty condition is the part that matters).
- Probe: empty condition accepted; `id = 1`: "values must be type 'character'"; assigning an unknown operator, two-value `equals` or an empty group condition accepted; bogus constraint refused.
- Fixed by: #250 (9dbfa0d1), constraint assignment
- Fix sketch: refuse a zero-length condition, require a plain-text id at construction, run `dta_normalize_conditions` in the validators.

### F-c1-spec-56 — CONFIRMED [minor]
- Checked: R/columnSpecChecks.R:183 (maxLength only for `base_type == "string"`), :1156-1216 (denominator and comment); DTA_YAML_GUIDE.md:417
- Why: The guide says `length` applies to text values, so not evaluating it on numbers is documented. Counting such a column under "Length check passed" is not, and the comment's excuse is wrong: a declared numeric column holding numbers passes `type`, so nothing else reports it.
- Probe: `SAS Num` and `SAS Int` with `length = 2`, data 123456 and 7: "Length check passed (1 column)", all checks passed.
- Fix sketch: count `maxLength` only for columns whose schema type is string.

### F-c1-spec-57 — REFUTED [-]
- Checked: R/columnSpecChecks.R:607-650, :1685-1715; R/lintDTA.R:288-295, :981-995; R/DTAColumnSpecCollection-class.R:515-530; R/validationFunctions.R
- Why: The listed fallbacks are defensive and either unreachable or reported elsewhere. `dta_columnspec_errors()` is internal and the public `validate_table()` refuses a non-collection (already at the snapshot). A schema that cannot be compiled warns and becomes an error finding; the `as_r_type` and `as_json_schema_type` fallbacks are commented as reported by that route. `metadata_import_errors()` on an object the lint has just built cannot realistically fail. A rule the lint cannot map to columns is only a warning there, but validation does not pass it.
- Probe: `validate_table("junk"/NULL, df)`: refused; collection with a base rule of type "x": accepted, `validate_table()` reports "Unknown rule type: x".

### F-c1-spec-58 — CONFIRMED [minor]
- Checked: R/00_helpers.R `__extract_prefix_and_rest__`
- Why: Only `parts[1]` of the first element is read, with no scalar or NA guard; strict reading of keys does not cover value shape.
- Probe: YAML column `type: [SAS Char, SAS Num]`: lint 0 rows, column read as SAS `Char`; `type: []`: `column_spec_invalid` "subscript out of bounds"; `.na.character`: "missing value where TRUE/FALSE needed".
- Fix sketch: abort unless `x` is a single non-NA string.

### F-c1-spec-59 — CONFIRMED [minor]
- Checked: R/columnSpecChecks.R:243-262; R/DTAColumnSpec-class.R:274 (compile test only)
- Why: Base `grepl(perl = TRUE)` with no limit of the package's own. R's default PCRE match limit bounds each value (about 0.15-0.2 s for a catastrophic pattern), so nothing hangs on one value, but total time grows linearly with distinct values and the process is blocked meanwhile. A value that trips the limit is reported as a pattern mismatch with a warning, so never as a pass.
- Probe: `^(a+)+$` on 100 distinct near-matches: `validate_table()` 15 s, 100 "match limit exceeded" warnings.
- Fix sketch: use the bounded matcher used for file-name patterns, or stop after the first limit trip per column and report it.

### F-c1-spec-60 — CONFIRMED [nit]
- Checked: R/DTADataSet-class.R:105
- Why: Literal stray `)` in the message.
- Probe: `DTADataSet(id="a", type="tabel")`: "Property 'type' is 'tabel)', ...".
- Fix sketch: delete the character.

### F-c1-spec-61 — CONFIRMED [major]
- Checked: R/DTAMetaData-class.R constructor (import_issues) and property; R/DTAMetaData-helpers.R `as.list`, `metadata_import_errors`; R/DTA-class.R:1329 ff.; inst/shiny/dta_app/R/utils_dta.R `dta_set_metadata_field` (:981-1003), `dta_metadata_import_messages`; app.R `save_md` and the metadata import notice
- Why: Issues are never recomputed after construction. The app edits metadata in place (`S7::prop(md, field) <-`), so a user who corrects a flagged date in the metadata editor, the place that shows the notice, keeps the notice and a failing metadata axis until the document is saved and reloaded, while the saved YAML is already clean. The error is on the strict side. Clearing `@import_issues` by hand is an ordinary property overwrite and the lesser half.
- Probe: R: `date="tbd"`: 1 issue; after `md@date <- as.Date(...)` still 1; after `md@import_issues <- list()` 0. App helpers: YAML with `date: tbd` and a qualified last-transfer date, both corrected through `dta_set_metadata_field()` / `dta_set_transmission_field()`: still 2 messages; after YAML export and re-read: 0.
- Fix sketch: filter issues in `metadata_import_errors()` with the same "unchanged since load" test `as.list()` uses.

### F-t-core-2-07 — CONFIRMED [nit]
- Checked: tests/testthat/test-DTAColumnSpec.R:237-247; R/DTAColumnSpec-class.R:722-731
- Why: `%in%` coerces both sides, so both assertions hold for a numeric or a character enum. The same coercion means such a mutation hardly changes matching, so the test and the code comment overstate what "keeping the YAML representation" protects.
- Probe: none (base R `match()` semantics)
- Fix sketch: `expect_identical(schema$enum, <declared values in their type>)`, or drop the claim.

### F-t-core-2-17 — PARTLY [nit]
- Checked: R/formattingHelpers.R `.format_scalar_value`, `.format_any_value`; callers R/documentData.R:236, :301, :423, R/exportDocuments.R:759; tests/testthat/test-formattingHelpers.R
- Why: Holds: a logical vector renders "No" whatever it holds and `c("A", NA)` renders "A, NA"; the first is reachable through a YAML sequence of booleans nested in free metadata. The list cases are not reachable in output: callers walk lists leaf by leaf through `.format_any_value()`, and the names-only rendering of a named list is a documented, pinned should-not-happen path.
- Probe: `c(TRUE,TRUE)` gives "No"; `.format_any_value(list(flags=c(TRUE,TRUE), l=list("A","B"), n=list(a=1,b=2)))` gives "Flags: No" and shows all list leaves.
- Fix sketch: format vectors element-wise (NA as the missing text) before joining.

### F-t-core-2-23 — CONFIRMED [minor]
- Checked: R/DTAColumnSpecCollection-class.R:785-790; tests/testthat/test-columnsSpecsFromWord.R:81-95
- Why: Same defect as c1-spec-39 (Nullable part). No "no" branch, no error, nothing in the help naming the accepted words; the test has no unknown token. The error direction is strict (empty cells fail), but the imported specification is wrong without notice.
- Probe: Nullable "T", "Ja", "1", "Nein" all imported as `FALSE`, no message.
- Fix sketch: accept explicit yes and no lists, abort otherwise; add an unknown-token test.

### F-t-core-2-24 — CONFIRMED [minor]
- Checked: R/exportFunctions.R:88-93; R/DTAColumnSpecCollection-class.R value split; tests/testthat/test-columnsSpecsFromWord.R `wd_facts` (:32-45); REQ-EXPORT-019
- Why: No quoting or refusal on export, plain split on import, against the requirement to reconstruct the collection from the exported table. `wd_facts()` omits `description`, so the export-then-import tests do not compare it.
- Probe: values `c("Yes; confirmed","No")` exported and read back: `c("Yes","confirmed","No")`, no warning.
- Fix sketch: refuse (or quote and parse quoted) values containing the separator on export; add `description` to `wd_facts()`.

### F-t-core-2-32 — REFUTED [-]
- Checked: DTA_YAML_GUIDE.md:433-435 (present at the snapshot too); REQ-SPEC-033 notes; tests/testthat/test-lintDTA.R:1088-1092; R/DTARule-class.R:140-144
- Why: The rewrite is stated to specification authors in the YAML guide, recorded in a requirement note and pinned by a test including the silent lint; it is a chosen behaviour. A collision of "a b" with "a_b" is reported as a duplicate id. The leftover help-text gap is noted under c1-spec-50.
- Probe: see c1-spec-50.

### F-t-core-2-38 — CONFIRMED [nit]
- Checked: tests/testthat/test-exportValidationReport.R:222-240; R/exportValidationReport.R:70-90, :243-251
- Why: `<h1>` holds the escaped document name; the title feeds only `<title>` and `.report-subtitle`, which the test does not read. The code comment repeats the `<h1>` claim.
- Probe: none (reading only)
- Fix sketch: assert the text of `//title` and the subtitle; correct the comment.

### F-t-core-2-39 — PARTLY [minor]
- Checked: R/exportValidationReport.R:98-142; R/reportRendering.R:1174; tests/testthat/test-exportValidationReport.R:836-868
- Why: Read refusals are now re-thrown, which narrows the finding. Every other error from `inspect()` is still caught twice with neither warning nor error text; the only trace is the per-panel sentence "Detail could not be generated". The per-group isolation is deliberate and tested, the silence is not needed for it.
- Probe: none (reading only; the existing test mocks the failure and runs `quiet = TRUE`)
- Fixed by: #251 (ad5fe271), read refusals now re-thrown
- Fix sketch: `cli::cli_warn()` with `conditionMessage(e2)` for each failed group.
