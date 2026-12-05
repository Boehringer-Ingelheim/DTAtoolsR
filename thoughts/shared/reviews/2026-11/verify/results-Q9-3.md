# Results Q9-3 (second read of unverified minor/nit findings; dev @ 0377271d)

Status: complete. confirmed 17, partly 5, refuted 3, already fixed 1.

Assigned (26): c2-data-05 c2-data-09 c2-data-12 c2-data-13 c2-data-14 c2-data-17 c2-data-23 c2-data-26 c2-data-30 c2-data-31 c2-data-33 c2-data-34 c2-data-35 c2-data-39 c2-data-42 c2-data-47 c2-data-48 c3-stream-10 c3-stream-20 c3-stream-21 c3-stream-22 c3-stream-24 t-core-3-07 t-core-3-19 t-core-3-26 t-core-3-43

Tree note: HEAD was 5013132c, which differs from 0377271d only by the result stubs under thoughts/; the code is identical.

### F-c2-data-05 — CONFIRMED [nit]
- Checked: R/DTAFile-class.R:159 (no `is.na`), :352 (`if (x@pattern)`); R/DTAFileTabular-class.R:171 (no `is.na`, neighbour :184-190 has it), :1681 (`isTRUE(has_header)`); R/DTADataSet-class.R:103 (`if (!self@type %in% ...)`); R/00_helpers.R `dta_file_handler_from_entry` (passes entry values through).
- Why: Reachable from the API and from a spec entry (`has_header: .na` / `pattern: .na` reach the constructor as logical NA); the strict-reading changes check keys, not these values. A non-logical string is refused by S7, only NA slips through. Needs an author to write `.na` on purpose, and the result is a failure, not a false pass, hence nit.
- Probe: `DTAFile("a.csv", pattern = NA)` constructs, `matches_filename()` stops with base R's untyped condition error. `DTAFileCSV(has_header = NA)` and both `.na` entries construct. Assigning a length-2 `@type` to a dataset stops with base R's "condition has length > 1". A CSV bound with `has_header = NA` gets columns `f0`, `f1`; check() reports every declared column missing and both generated ones as extra.
- Fix sketch: add `|| is.na()` to the two validators and a length-1 character test before the `type` `%in%`.

### F-c2-data-12 — CONFIRMED [minor]
- Checked: R/DTAFileAny-class.R:183-215 (`unlist()` before `is.character()`).
- Why: A mixed list is coerced to character before the guard, which contradicts the comment above it. A list of only non-text members is refused as documented.
- Probe: `extensions = list("pdf", FALSE)` and YAML `extensions: [pdf, no]` both store `c("pdf","false")`; `list(FALSE)` aborts.
- Fix sketch: test `vapply(extensions, is.character, NA)` per element before `unlist()`.

### F-c2-data-13 — CONFIRMED [nit]
- Checked: R/DTADataSetTabular-class.R `create_example_DTADataSetTabular` (numeric `switch()` with a trailing abort).
- Why: Positional dispatch: the abort is only alternative 4. Example helper only.
- Probe: index 0, 5, 7, -1 and 5L return NULL silently; 4 aborts "No example available".
- Fix sketch: `switch(as.character(index), ...)`.

### F-c2-data-23 — REFUTED [-]
- Checked: R/DTAColumnSpecStructureSAS-class.R:150-152; R/DTAColumnSpecStructure-class.R:38-43 (same at snapshot 68408c44).
- Why: The string in the child validator is indeed discarded (dead code), but the parent class validator has the same test as its last expression, and S7 runs parent validators for a child object. An empty `backend` is not accepted, so the failure scenario does not happen. Only leftover: the child's copy of the check is redundant.
- Probe: `s <- DTAColumnSpecStructureSAS(type = "Num"); s@backend <- ""` fails with S7_error_validation_failed "'backend' must be defined and cannot be an empty character."

### F-c2-data-14 — CONFIRMED [nit]
- Checked: R/DTADataSetTabular-class.R:1358-1393 (`validation_errors`: "memory" shares the "auto" branch and falls through to `readRDS`; `table_name[[1]]`).
- Why: The parameter is documented only as one of "auto", "memory", "artifact"; nothing says "memory" may read disk, and "memory" then behaves exactly like "auto". The substituted artifact is the persisted result of the same run and passes the version assert, and the store is only emptied by direct slot edits, so the practical effect is nil.
- Probe: with `@validation_store` emptied after a persisted check, `source = "memory"` answers from the artifact; without an artifact it aborts "Run check() first with persist = TRUE". `table = c(1, 1)` and `table = NULL` answer for one table without a word.
- Fix sketch: abort inside the "memory" branch when the store has no entry; require exactly one table.

### F-c2-data-26 — CONFIRMED [minor]
- Checked: R/evaluateRules.R `dta_equality_bound` (returns `value` unchanged for a non-numeric, non-logical column) and `dta_condition_mask`; R/lintDTA.R (number on a text column is only the warning `rule_condition_value_unfit`); DTA_YAML_GUIDE.md operator table ("numeric compare if both sides are numbers", silent on how a number meets text).
- Why: A real false pass through the full spec route, not just the bare rule. It needs a round number written as a double: an R literal `100000`, or YAML `100000.0`. One detail of the finding is wrong: unquoted YAML `1e5` is read as the string "1e5", and unquoted `100000` is an integer and compares correctly. The `pattern` operator already renders numbers as plain decimal text; equality does not.
- Probe: spec with `condition: SITEID: {equals: 100000.0}` on `SAS Char`, data SITEID "100000" violating the THEN: check() gives ok = TRUE, 0 rule errors. `rule_check_col_condition()` with the R literal and with `in = c(100000, 200000)`: valid = TRUE.
- Fix sketch: against a text column, render a numeric operand with the same plain-decimal formatter `pattern` uses.

### F-c2-data-31 — ALREADY FIXED [-]
- Checked: R/DTARuleGroupCondition-class.R validator (runs `dta_normalize_group_constraints(self@constraints, assigned = TRUE)`); R/evaluateRules.R:1632-1647 (the ignore-unknown-type branch is now unreachable through assignment).
- Why: At the snapshot the validator only checked that `constraints` was a non-empty list. Today assignment applies the construction grammar to types, scopes and keys. Unknown condition names are left to run time on purpose and end in `dta_rule_not_applicable`.
- Probe: assigning type "requries", scope "All", the alias "implies" and a removed type each abort (`dta_group_constraint_unsupported_type` / `..._invalid_scope`).
- Fixed by: PR #250 (bf8d6113, 9dbfa0d1)

### F-c2-data-35 — CONFIRMED [nit]
- Checked: R/DTADataSetFile-class.R `messages` method (`match.arg(source)` and nothing else; reads `@validation_store` only), `inspect` method (passes `source` to `messages` but reads `@validation_store` for details), `validation_errors` (same fall-through as F-c2-data-14); R/validationReporting.R:377-389 (the tabular route does honour `source`); inst/shiny/dta_app/R/utils_dta.R session dump/restore and re-load keep or drop index and store together.
- Why: The argument is accepted and ignored, which contradicts the documented meaning. No package or app path leaves a file dataset with an index and no store, so it takes a manual slot edit to see a wrong answer.
- Probe: failed file target, persisted, store emptied: `messages(source = "artifact")` and `inspect(source = "artifact")` give 0 rows while `validation_errors(source = "artifact")` returns ok = FALSE.
- Fix sketch: build the file messages from `validation_errors(x, target, source)`.

### F-c2-data-48 — PARTLY [minor]
- Checked: R/evaluateRules.R `dta_numeric_operands` (`suppressWarnings(as.numeric(...))`), `dta_check_condition_arity` (counts values only); R/lintDTA.R "needs a numeric bound", which the `DTAColumnSpecCollection` validator also enforces.
- Why: Holds for a bare rule object: constructors accept the bound and `rule_check_col_condition()` passes vacuously. Does not hold for a specification: it is not only an optional lint; building a collection, dataset or DTA that carries the rule on a numeric column is refused. The exposed route is the exported rule function used on its own.
- Probe: `greater = "eighteen"` on a bare rule: IF gives valid = TRUE, THEN flags both rows. The same rule inside `DTADataSetFactory()` with AGE `SAS Num` fails with S7_error_validation_failed "(rule_condition_numeric_on_text) ... needs a numeric bound".
- Fix sketch: refuse a non-numeric text bound for numeric operators in `dta_normalize_conditions()` unless it is an ISO date.

### F-c2-data-17 — CONFIRMED [minor]
- Checked: R/DTADataSetTabular-class.R `write_table_to_file` (both `write.table()` calls without `fileEncoding`; no `useBytes`); DESCRIPTION `R (>= 4.2.0)`.
- Why: Export bytes follow the session locale while the readers default to UTF-8. The finding's R 4.1 example no longer applies (R >= 4.2.0 now), but a C/POSIX locale or a non-UTF-8 Windows code page still gets there. Not hit on a UTF-8 system.
- Probe: same two values written three ways: default (UTF-8) correct; `LC_CTYPE=C` writes the literal text `<U+00FC>`, `<U+03BC>`; `German_Germany.1252` writes cp1252 bytes (the Greek mu even becomes the micro sign, 0xB5).
- Fix sketch: convert character columns with `enc2utf8()` and write through a UTF-8-safe route (`useBytes = TRUE` or a binary connection), in both branches.

### F-c2-data-30 — CONFIRMED [minor]
- Checked: R/evaluateRules.R `dta_numeric_operands` (Date/POSIXt returns the raw bound), `dta_condition_undecidable` (skips dates); R/lintDTA.R (only a warning for a numeric operator on a date column, advising a quoted ISO value).
- Why: Limited to in-memory tables that hold Date/POSIXct columns (file reads hold dates as text, SAS reads included). Worse than described in one case: a bound with slashes in day/month/year order is not rejected but read as a year-1 date.
- Probe: `greater_equal = "01.01.2025"` on a `SAS Date` column holding a Date aborts the whole `check()` with base R's translated "not in a standard unambiguous format". `"01/02/2025"` parses to 0001-02-20, so the rule passes everything. A UTC POSIXct 2024-12-31 23:30 with bound "2025-01-01" passes under TZ=Europe/Berlin and fails under TZ=UTC. Reading the fixture delivery.sas7bdat and a written SAS date column gives character columns.
- Fix sketch: accept only ISO text, parse it with the column's own time zone, and raise `dta_rule_not_applicable` otherwise.

### F-c2-data-33 — PARTLY [minor]
- Checked: R/DTADataSetMatrix-class.R `method(load_file, ...)` (`dta_assert_not_container` then `dta_matrix_read_head` and `dta_matrix_gate`, only then `dta_load_tabular`); R/DTAFile-class.R `dta_check_readable_file`.
- Why: The existence and name checks are indeed reached only after the header has been read and judged. The `.zip` part does not hold: `dta_assert_not_container` runs first and refuses a zip properly. A wrongly named file with a good header still ends in the name message.
- Probe: missing path gives base R "cannot open the connection" (simpleError, translated); `other.txt` with another delimiter gives `dta_matrix_delimiter`; `other.tsv` with a good header gives the name mismatch; `counts.zip` gives `dta_load_file_container`.
- Fix sketch: call `dta_check_readable_file(handler, file, TRUE, "load_file")` before reading the header.

### F-c2-data-34 — CONFIRMED [minor]
- Checked: R/DTADataSetMatrix-class.R `method(dta_table_structure, ...)` (two `tryCatch(..., error = function(e) NULL)` and one shared message).
- Why: Any read error becomes "the file changed since load_file()". The verdict stays a failure (never a false pass), but the stated cause and the advice are wrong and the real condition is lost.
- Probe: lazily held, unchanged file: after setting the handler's encoding to an unsupported name (direct read raises `dta_encoding_unsupported`), or pointing the recorded head at a handler that does not exist, check() reports "has a header that differs from the one recorded: the file changed since load_file()".
- Fix sketch: keep the caught condition and report its message; reserve "changed" for a successful read with other fields.

### F-c2-data-39 — PARTLY [nit]
- Checked: R/loadDelivery.R:253-270 (`parent = res` in abort mode), `dta_delivery_reason` (skip mode scrubs); R/DTAFileSAS7BDAT-class.R; inst/shiny/dta_app/R/utils_dta.R:5673-5674 (the app's only call, `on_error = "skip"`).
- Why: True that the chained condition prints the extracted file's full path. The stated consequence does not hold: the app never uses abort mode, so no server path reaches its browser or a report; in R the caller owns that path and the parent is where the reason is. Remaining blemish: the path printed points into a run directory the failed call has already removed.
- Probe: zipped CSV with a repeated column name: abort mode shows "Caused by ... <tempdir>/exd/delivery-.../1-d.zip/e00001/ae.csv"; skip mode shows "d.zip > ae.csv".
- Fix sketch: if wanted, put `dta_delivery_reason(res, b$cand)` into the abort message instead of chaining.

### F-c2-data-09 — CONFIRMED [major]
- Checked: R/DTAFileTabular-class.R `dta_head_records` (`max_scan` applies only when `later`; `more()` doubles `buf`); R/DTADataSetMatrix-class.R `method(load_file, ...)` (header read before `dta_load_tabular`, where `dta_check_inflated_size` sits, R/DTADataSetTabular-class.R:1015-1022); R/loadDelivery.R:220, :607-630; inst/shiny/dta_app/app.R:3493 and R/utils_dta.R `dta_load_file`; CHANGELOG.md "Compressed uploads are bounded by what they inflate to" (Security); REQ-CONT-008; deviations.yaml (no entry for this).
- Why: The no-cap-on-first-record behaviour is documented, but nothing bounds it on the direct route, including the app's single-slot upload: the container limits the app sets are consulted only after the header is in memory. `load_delivery()` pre-checks gzip files it will not stream, so that route is bounded (at the app's 2e9, still large); a streamed one is not. The roxygen's "no size cap" is about long headers; the changelog claims a loose gzip upload is refused past the inflated limit and that the app runs every load under its limits, and a matrix slot gets around that: a small upload can exhaust the worker every session shares. It needs a matrix dataset and a crafted or badly broken file; rated major because it defeats a stated security bound.
- Probe: 65 kB gzip of 64 MiB without a line end, `container_max_member_bytes = 1e6`: `dta_head_records()` returns a 67108864-byte first record; matrix `load_file(stream = "never")` is refused for size only after about 800 MB peak R vector heap; `stream = "always"` reads it too and fails later in Arrow.
- Fix sketch: give the first record its own cap (for example 64 MiB, a classed refusal) in `dta_head_records()`.

### F-c2-data-42 — CONFIRMED [minor]
- Checked: R/formattingHelpers.R `.format_scalar_value` (the `is.logical` branch precedes the length collapse; numbers go through `as.character`), `.format_any_value`; R/documentData.R `.transmission_pairs`; R/exportDocuments.R `.md_info_lines`; tests/testthat/test-formattingHelpers.R "renders large numerics in scientific notation".
- Why: Both renderings are real in an agreement document. One example in the finding is gone: transmission extension keys such as `expected_records` are now refused (`dta_metadata_unknown_key`, PR #254). Free values still get through: documented transmission keys and file `info`. A multi-value logical is an unusual entry, so minor. The test pins the scientific form as intended and is not marked as a known defect.
- Probe: `test_upload: [true, true]` gives "No"; `frequency: 100000.0` gives "1e+05"; file info `c(TRUE, TRUE)` / `2500000000` gives "Flags: No" / "2.5e+09" in the Word rows while the Markdown rows give "Yes, Yes".
- Fix sketch: collapse element-wise before the logical branch; format numbers with `format(scientific = FALSE, digits = 15)`; update the pinning test.

### F-c2-data-47 — CONFIRMED [minor]
- Checked: R/evaluateRules.R `dta_pattern_mask`; R/columnSpecChecks.R:249-262 (bare `grepl(perl = TRUE)`); R/00_helpers.R `dta_str_detect` (used for file names and containers only).
- Why: A value that exhausts PCRE's match limit is answered FALSE with only a base R warning. In a column check or THEN that is a violation; in an IF the row silently leaves scope, which can turn a failing table into a pass. Needs a nested-quantifier pattern in the specification, hence minor.
- Probe: `^([A-Z]+ ?)+$` on 20 distinct 40-letter values ending in other text: about 0.2 s each, one "match limit exceeded" simpleWarning each. IF `pattern = "^([A-Z]+ ?)+$|!$"` on such a value ending in "!" (it satisfies the second alternative) with a violated THEN: check() returns ok = TRUE, 0 rule errors.
- Fix sketch: catch the PCRE limit warning around the two `grepl` calls and report the column or rule as not checked.

### F-c3-stream-10 — CONFIRMED [minor]
- Checked: R/validationReporting.R `explain_messages` (the `tryCatch` around `inspect()` re-raises only `dta_is_read_refusal`: `dta_encoding_invalid`, `dta_archive_truncated`), :1643-1651 (group re-check swallowed); `dta_explain_rows_lines` and the "No offending rows were captured." fallback.
- Why: PR #251 narrowed it for the two read refusals; every other failure still turns into a statement about the data. Reachable without a code defect. REQ-STREAM-027 already requires a reason instead of that sentence for rules that cannot be answered. The swallowed group-condition re-check only loses the group breakdown, the failing rows stay; that half is a nit.
- Probe: streamed CSV, checked, source file then renamed: `inspect()` raises "IOError: Failed to open local file", `explain_messages()` prints "Actual: No offending rows were captured." for the failed rule.
- Fix sketch: let the error through, or print "rows could not be read: <message>" instead.

### F-c3-stream-20 — CONFIRMED [minor]
- Checked: R/reportRendering.R:899-913 (`!nzchar(as.character(data_val))` returns "(missing / not present)").
- Why: A present empty string in an in-memory table is checked as a value (enum and pattern fail on it, by the documented rule) and then described as absent. File reads turn empty fields into missing, so only in-memory tables are affected. The existing tests of that text cover absent columns.
- Probe: data.frame `RACE = ""` with `values` or `pattern`: message "must be equal to one of the allowed values" / "must match pattern", and `explain_messages()` shows "Actual: (missing / not present)".
- Fix sketch: return "(an empty string)" when the value is `""` and not NA.

### F-c3-stream-21 — CONFIRMED [minor]
- Checked: R/reportRendering.R `.report_inputs_df` (`inherits(tbl, "Dataset")` else "in memory"); R/DTADataSetTabular-class.R:238-245 (admits `arrow_dplyr_query` and `RecordBatchReader`).
- Why: Both lazy holdings are mislabelled, with no source file and no hash. They only arise from direct R use (`tables =`), never from `load_file()` or the app.
- Probe: report inputs for `open_dataset() |> filter()` and for a RecordBatchReader: Kind "in memory", Source file NA, Content hash NA.
- Fix sketch: a third kind "lazy query" / "one-shot stream", with the query's source files where obtainable.

### F-c3-stream-22 — PARTLY [nit]
- Checked: R/reportRendering.R:99-107; R/DTAMetaData-helpers.R:553-570 (`metadata_import_errors`); R/DTA-class.R:1329 (check() calls the same accessor unguarded).
- Why: The two `tryCatch(..., NULL)` are there. The consequence has no trigger: the accessor only reads `@import_issues` and binds rows, and a defect in it would already stop `check()` on the DTA. Needless defensiveness rather than a reachable wrong headline.
- Probe: none (reading only)
- Fix sketch: drop both `tryCatch` wrappers.

### F-c3-stream-24 — CONFIRMED [nit]
- Checked: R/reportRendering.R:375-381 (counts pasted raw), :680 (`messages_df$row[i]` into `%s`); R/00_helpers.R `dta_format_count` (the renderer meant for this, unused here), `dta_narrow_rows`.
- Why: Only for round doubles, which occur when a count or any row of the column exceeds the integer range (then the whole column stays double).
- Probe: `.report_summary_html()` with counts 3e9 and 100000 (double) emits "3e+09", "1e+05"; `.report_messages_table_html()` with row 3e9 emits "3e+09".
- Fix sketch: pass counts and rows through `dta_format_count()`.

### F-t-core-3-19 — CONFIRMED [minor]
- Checked: tests/testthat/test-DTAFile.R:1051-1074 (leftover check lists `^file.*\.csv$`); R/DTAFileTabular-class.R `dta_transcode_to_utf8` (copy is `tempfile("dta_transcode_", ...)`, removed by `on.exit(if (!finished) unlink(destination))`).
- Why: The assertion cannot fail; no other test found that covers removal after a failure. One inference in the finding is wrong: the skip does not fire on this Windows machine, the block runs (and passes vacuously in that last assertion). "Nothing cached" is not asserted either.
- Probe: in memory only (no repository change), replaced the `on.exit` line of the function and ran the failing conversion: the test's before/after comparison stays identical while three `dta_transcode_*.csv` files are left in tempdir().
- Fix sketch: list `^dta_transcode_` in `dta_temp_dir()` before and after.

### F-t-core-3-07 — PARTLY [nit]
- Checked: R/templateGuide-collect.R `.tgc_build_dataset_template` (read, build and dataset construction go through `fail()`; term-list narrowing and study tokens call `ctx$problem()`), `.tgc_dry_builds` (the `resolve_vocabulary_slot_overrides` call still has `error = function(e) list()`).
- Why: The main claim was true at the snapshot and is fixed: every failing step of the dataset-template comparison now lands in the guide's problem list. One silent handler the finding also pointed at remains, but it repeats a resolution the dry build has just done successfully with the same selections, so it has no evident trigger, and its effect would be extra "Changed" marks rather than missing ones.
- Probe: none (reading only)
- Fixed by: PR #247 (bb4a1c40)
- Fix sketch: report that handler through `ctx$problem()` too.

### F-t-core-3-26 — REFUTED [-]
- Checked: R/exportTemplateDocx.R `export_with_template` roxygen (`quiet`, `fallback`) and the `tryCatch`; inst/qualification/requirements/REQ-EXPORT.yaml REQ-EXPORT-017 (present at the snapshot); R/exportDocuments.R:175-186 (`write_dta()` passes `fallback = FALSE`); tests/testthat/test-exportTemplateDocx.R "the template fallback is detectable programmatically".
- Why: The behaviour is the specified one: the requirement says fallback warns "unless quiet = TRUE", and the `fallback` documentation said the same at the snapshot. The generic wording of `quiet` that the finding quotes has since been spelled out to name the fallback warning (PR #247). A caller who needs a failure signal has `fallback = FALSE`. Whether `quiet` should silence a warning at all is a design choice, not a defect against any stated contract.
- Probe: none (reading only)

### F-t-core-3-43 — REFUTED [-]
- Checked: inst/qualification/deviations.yaml LIM-025; inst/qualification/requirements/REQ-TYPE.yaml REQ-TYPE-012 and REQ-TYPE-023 notes ("accepted on purpose (LIM-025)"); vignettes/DTAtools.Rmd "What a cell can be" ("hex is accepted package-wide, as in tabular data"), all present at the snapshot; R/evaluateRules.R `dta_as_numeric_strict` comment.
- Why: The decision is recorded outside the pins: a named limitation with its consequence and a workaround (SAS Char with a pattern, or a range), a requirement note, and user documentation. The code comment cites only the test matrices, which is a thin pointer, and LIM-025 is worded for matrix cells, but "nobody decided" does not hold. `Inf` and `NaN` are covered by REQ-TYPE-012 and, for matrices, by the `infinite` rule. The comment could usefully cite LIM-025.
- Probe: none (reading only)
