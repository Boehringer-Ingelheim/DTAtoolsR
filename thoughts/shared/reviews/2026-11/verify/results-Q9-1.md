# Results Q9-1 (second read of unverified minor/nit findings; dev @ 0377271d)

Status: complete. confirmed 18, partly 2, refuted 2, already fixed 1.

Assigned (23): c1-spec-01 c1-spec-04 c1-spec-08 c1-spec-11 c1-spec-13 c1-spec-14 c1-spec-19 c1-spec-20 c1-spec-21 c1-spec-22 c1-spec-23 c1-spec-24 c1-spec-25 c1-spec-30 c1-spec-32 c1-spec-33 c1-spec-34 t-core-1-11 t-core-1-14 t-core-1-17 t-core-1-19 t-core-1-22 t-core-1-36

### F-c1-spec-01 — CONFIRMED [nit]
- Checked: R/00_helpers.R:755-775
- Why: `DTADataSetFactory()` still has the truncated comment, no length/NULL test before `if (!type %in% ...)`, and the "'type' prefix ... must be one of the supported:" text. The sibling `DTAFileFactory()` got a proper check; this one did not. A YAML document is guarded by the lint, so only direct R callers see it.
- Probe: `type = NULL` gives base "argument is of length zero"; a length-2 type gives "the condition has length > 1"; "tabel" gives "'type' prefix 'tabel'must be ...".
- Fix sketch: reuse the `DTAFileFactory()` type test and message.

### F-c1-spec-04 — CONFIRMED [nit]
- Checked: R/00_helpers.R:427-486
- Why: the option is read and compared without any type, length or NA check. Needs a user to set a malformed option, hence nit.
- Probe: 2 kB file with threshold "1e9" returns TRUE (text comparison); `NA` returns `NA`; a length-2 value returns a length-2 logical.
- Fix sketch: validate as the two sibling stream options are validated.

### F-c1-spec-08 — CONFIRMED [nit]
- Checked: R/zzz.R:1-5; word search for `instancePath`, `keyword`, `columnspec` over R/
- Why: `instancePath` occurs nowhere else; most listed names are only argument or `data.frame()` names. Only `Name`, `Role` and `.n` are needed as bare symbols.
- Probe: `codetools::checkUsageEnv()` over the loaded namespace (no suppression) reports, of the listed names, only `Name`, `Role` and `.n`.
- Fix sketch: reduce the list to `c(".n", "Name", "Role")` and confirm with `R CMD check`.

### F-c1-spec-11 — CONFIRMED [minor]
- Checked: R/DTA-class.R:19-20, 44-65
- Why: `@param ...` says the dots go to `DTAMetaData()` "if metadata is not set"; it does not say they are otherwise thrown away, and nothing refuses them. A misspelt `containers` is lost without a word.
- Probe: `DTA(metadata = md, title = "Study 1", contaners = list(1))` returns a DTA; without `metadata` the same typo errors.
- Fix sketch: abort when `metadata` is given and `...length() > 0`.

### F-c1-spec-13 — REFUTED [-]
- Checked: R/DTA-class.R:1246, 1364; R/00_helpers.R:73-78; DESCRIPTION (R >= 4.2.0); `?sum` of the installed R
- Why: base `sum()` of integers does not overflow to `NA`. Since R 3.5.0 the result is integer when possible and double otherwise (stated in `?sum`), and the package requires R >= 4.2.0. The comment cited from the dataset class is about an `as.integer()`d `NA`, a different thing. The counts that are legitimately `NA` sit on "unspecified" or "not_validated" rows whose `ok` is also `NA`, and those are counted as unchecked, so they cannot pass as 0 errors.
- Probe: `sum(c(1200000000L, 1200000000L))` returns the double 2.4e9, no warning (R 4.5.1, also `--vanilla`).

### F-c1-spec-14 — CONFIRMED [minor]
- Checked: R/DTA-class.R:299-322, 377-391, 1138-1160; tests/testthat/test-DTA.R:34-42
- Why: all three behaviours hold. `datasets()` now refuses `NA`, but `[` and `check(datasets = )` do not, and neither refuses fractions or repeats. The duplicate rows need a deliberate `c(1, 1)`.
- Probe: `datasets(dta, 1.9)` and `dta[1.5]` give "demographics"; `dta[NA_integer_]` and `check(dta, datasets = NA_real_)` give "missing value where TRUE/FALSE needed"; `check(dta, datasets = c(1, 1))` yields two summary rows for one dataset.
- Fix sketch: one shared selector helper (whole, non-NA, in range), `unique()` in `check()`.

### F-c1-spec-19 — CONFIRMED [minor]
- Checked: R/DTAColumnSpec-class.R:711-757; R/columnSpecChecks.R:213-225; R/DTAColumnSpecCollection-class.R:430-535; R/lintDTA.R:455-485
- Why: declared doubles on a text or untyped column become text through `as.character()`. Integers are unaffected, so it needs values such as 0.0001 or 100000.0. The lint is silent for column `values`; the only warning skips untyped columns and blames dropped zeros.
- Probe: SAS Char with `values = list(0.0001, 0.001)` compiles to `"1e-04", "0.001"` and data "0.0001" is an enum violation; untyped nullable `list(100000)` rejects data "100000"; `lint_dta()` on such a document returns no row.
- Fix sketch: use `dta_numeric_text()` for numeric values in both the string and the untyped nullable branch.

### F-c1-spec-20 — PARTLY [nit]
- Checked: R/DTAColumnSpec-class.R:25-32, 750-771; R/columnSpecChecks.R:668-720
- Why: `character(0)` survives construction, `as_json_schema()` fails with "subscript out of bounds", the nullable variant yields `c(NA, "")` and rejects every value, and a `pattern` is refused. Does not hold: the failed derivation is no longer a silent skip; `check()` reports `dta_check_not_run` and the table does not pass. Only reachable from R (a YAML `values: []` is a list and becomes `NULL`).
- Probe: as above; `check()` on the non-nullable case gives `ok = FALSE`, "Column 'A' was not checked".
- Fixed by: #246 (the skip consequence only)
- Fix sketch: return `NULL` from `dta_normalise_spec_values()` for any zero-length input.

### F-c1-spec-21 — CONFIRMED [minor]
- Checked: R/DTAColumnSpecStructure-class.R:30-45; R/DTAColumnSpecStructureSAS-class.R:147-175; R/columnSpecChecks.R:180-212
- Why: no validator or lint rule judges the value of `length`, and it is reachable from YAML. A length vector still crashes `check()` itself; #246 does not catch it.
- Probe: `-5` accepted, every value "must NOT have more than -5 characters"; `2.5` accepted and used as the limit; `NA` accepted, no violation; `length: [5, 10]` makes `check()` abort with "'length = 2' in coercion to 'logical(1)'"; `lint_dta()` returns no row for -5, 2.5, [5, 10] or .nan.
- Fix sketch: base-class validator requiring a single non-NA whole number >= 1.

### F-c1-spec-22 — CONFIRMED [nit]
- Checked: R/DTAColumnSpecStructureSAS-class.R:147-175; R/DTAColumnSpecStructureR-class.R:95-149
- Why: the backend message lacks `return()` (harmless for an empty backend, the parent validator still refuses it), but the backend is not pinned and `type` is not tested for length. Both need R code that sets properties or passes vectors.
- Probe: `s@backend <- "R"` on a SAS structure is accepted, emitted format `NULL`, type family `NA`; `type = c("Char", "Num")` gives "the condition has length > 1"; `backend <- ""` is refused.
- Fix sketch: copy the three guards of the R validator.

### F-c1-spec-23 — CONFIRMED [nit]
- Checked: R/DTAColumnSpecStructure-class.R:18-45
- Why: the default `backend = NULL` can never pass the property type, the `is.null` branch is dead, `NA` crashes the validator, and an arbitrary base object is accepted. One consequence is outdated: a column holding it is now reported `dta_check_not_run` (#246) instead of being skipped.
- Probe: `DTAColumnSpecStructure()` gives "@backend must be <character>"; `backend = NA_character_` gives "missing value where TRUE/FALSE needed"; the "Banana" structure is assignable and `check()` returns `ok = FALSE`.
- Fix sketch: validate one non-NA backend among the known ones, or make the base class abstract.

### F-c1-spec-24 — CONFIRMED [nit]
- Checked: R/DTAColumnSpec-class.R:199-315, 774; R/columnSpecChecks.R:249; search for `pattern = NA` in R/, tests, app and qualification (no caller relies on it)
- Why: an `NA` pattern is accepted and never applied; vector `pattern`/`colclass` crash with base errors; `label`, `description` are not held to one string.
- Probe: observed exactly that, including `pattern: ['^a','^b']` read from YAML ("the condition has length > 1").
- Fix sketch: require `NULL` or one non-NA string for the text properties.

### F-c1-spec-25 — CONFIRMED [nit]
- Checked: R/columnSpecChecks.R:1185-1215, 1479
- Why: `out$type` counts every column with a compiled schema, and a schema always has `type`. For an untyped nullable column the all-types list cannot fail. (An untyped non-nullable column can still fail it on a missing value, so the count is wrong only for the nullable ones.)
- Probe: three columns with only `id` and `nullable: true` print "Format check passed (3 columns)" and "All column spec checks passed".
- Fix sketch: count a column for `type` only if it has a structure type or its type list excludes "null".

### F-c1-spec-30 — CONFIRMED [nit]
- Checked: R/DTAColumnSpec-class.R:100-112
- Why: the behaviour holds and the comment shows it was kept deliberately, but nothing justifies accepting a tab. Needs an id with invalid bytes, built in R; practically unreachable.
- Probe: `DTAColumnSpec(id = "a\xff\tb")` is accepted with the tab byte in the id.
- Fix sketch: refuse ids that are not valid UTF-8 (`validUTF8()`).

### F-c1-spec-32 — PARTLY [minor]
- Checked: R/lintDTA.R:759-790, 1010-1100, 1300-1370; R/00_helpers.R `dta_file_handlers_from_list()`
- Why: both named examples are gone: a missing file `type` is `file_type_invalid` and `colums:` is `dataset_field_unknown`. The core still holds: the lint never reports a file entry that cannot be built.
- Probe: `files: {type: csv}`, `has_header: "maybe"`, `files: "a.csv"` and `files: ["a.csv"]` each lint with zero rows and then fail to build; the first with base 'argument "filename" is missing, with no default'.
- Fixed by: #254 (7cb4bb67, file `type`), #250 (bf8d6113, unknown dataset keys)
- Fix sketch: build each file entry in `dta_lint_files_list()` under `tryCatch` and turn the condition into a finding.

### F-c1-spec-33 — CONFIRMED [minor]
- Checked: R/lintDTA.R:1023, 1230, 1269
- Why: unchanged; `lint_dta()` aborts instead of returning findings.
- Probe: `type: [tabular, file]` gives "the condition has length > 1"; a matrix row label with `id: []` gives "subscript out of bounds".
- Fix sketch: test `type` for one string; take the first id only when the vector is non-empty.

### F-c1-spec-34 — ALREADY FIXED [-]
- Checked: R/DTA-class.R:1639-1665 (exact `[[`, unknown top-level keys refused); snapshot tree used `x$datasets`
- Why: true at the snapshot, gone today; no `x$datasets`, `x$metadata` or `x$containers` left in the builder.
- Probe: `metadata:` plus `datasets_old:` is refused with `document_field_unknown`.
- Fixed by: #250 (bf8d6113)

### F-t-core-1-11 — REFUTED [-]
- Checked: R/DTARule-class.R:139-145; DTA_YAML_GUIDE.md:434-435 (same sentence in the snapshot, line 408); tests/testthat/test-lintDTA.R:1088-1092
- Why: the rewrite is documented behaviour: the YAML guide says a space in a rule id "is written as an underscore when the file is read", and a test pins it on purpose. The validator's refusal concerns direct construction. Only the factory's `@param id` and the lint stay silent about it.
- Probe: a `col_unique` rule "age range" lints with no row and builds as `age_range`, as documented.

### F-t-core-1-14 — CONFIRMED [nit]
- Checked: tests/testthat/test-metadata-contract.R:275-283; R/DTA-class.R:86-90 (plain `metadata` property)
- Why: assigning a property without a setter cannot change `datasets`, and the DTA-level `last_validation_*` attributes are never compared. At most the test shows that the assignment passes validation.
- Probe: none (reading only)
- Fix sketch: also compare the `last_validation_*` attributes before and after.

### F-t-core-1-17 — CONFIRMED [nit]
- Checked: R/validationReporting.R:1086-1147; R/evaluateRules.R:1778-1805; R/DTARule-class.R:19-40; tests/testthat/test-validationReporting.R "returns no rows for unsupported rule objects"
- Why: the silent `integer(0)` default holds and is pinned. All four shipped rule classes have a branch, and `apply_rules()` fails an unknown rule type, so today only a hand-built base `DTARule` reaches it; the risk is latent.
- Probe: `dta_rule_failure_row_indices(list(id = "x"), df)` returns `integer(0)`.
- Fix sketch: abort with class `dta_rule_not_applicable` (the caller already reports that as "unknown") and update the test.

### F-t-core-1-19 — CONFIRMED [nit]
- Checked: R/DTADataSetTabular-class.R:728-765
- Why: numeric `switch()` is positional; only index 4 reaches the abort arm.
- Probe: indices 0 and 5 return `NULL`; 4 aborts "No example available".
- Fix sketch: `switch(as.character(index), ...)`, as in the column-spec sibling.

### F-t-core-1-22 — CONFIRMED [minor]
- Checked: R/DTA-class.R:316-322, 381-386; tests/testthat/test-DTA.R:39-41
- Why: same defect as c1-spec-14, still present; the test comment says "Pinned, not endorsed." without the searchable marker or the replacement assertion.
- Probe: `datasets(dta, 1.9)` and `dta[1.5]` return dataset 1; `dta[NA_real_]` raises the base error.
- Fix sketch: fix with c1-spec-14 and turn the pinned assertion into `expect_error()`.

### F-t-core-1-36 — CONFIRMED [minor]
- Checked: R/DTARuleGroupCondition-class.R (constraint `message` never typed); R/evaluateRules.R:244-250, 1743; R/rulePhrasing.R:676-690, 1280-1290; tests/testthat/test-rulePhrasing.R:1075-1145
- Why: both crashes remain, #246 does not turn them into findings. Narrower for dates: it needs Date-class data (in-memory or typed sources); text file reads report an import error instead, and the lint warns (`rule_condition_numeric_on_text`) without refusing. The non-text `message` case is reachable from YAML with a clean lint.
- Probe: `message: [a, b]` and `message: 5` lint with no row, then `check()` aborts with base `vapply()` errors; `greater: "soon"` on a Date-class column aborts "character string is not in a standard unambiguous format"; the same rule on a CSV read does not abort.
- Fix sketch: require one string for `message` in the constraint normaliser; classed abort in `dta_numeric_operands()` for a text bound that is no date.
