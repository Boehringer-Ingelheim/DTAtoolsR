# Results Q9-4 (second read of unverified minor/nit findings; dev @ 0377271d)

Status: complete. confirmed 15, partly 6, refuted 1, already fixed 2.

Assigned (24): c4-tmpl-export-04 c4-tmpl-export-10 c4-tmpl-export-12 c4-tmpl-export-17 c4-tmpl-export-21 c4-tmpl-export-24 c4-tmpl-export-25 c4-tmpl-export-30 c4-tmpl-export-34 c4-tmpl-export-36 c4-tmpl-export-37 c4-tmpl-export-38 c4-tmpl-export-40 c4-tmpl-export-41 c4-tmpl-export-48 c4-tmpl-export-50 c4-tmpl-export-54 c4-tmpl-export-55 d2-meta-ci-03 d2-meta-ci-10 d2-meta-ci-14 d2-meta-ci-26 d2-meta-ci-27 d2-meta-ci-33

### F-c4-tmpl-export-04 — CONFIRMED [minor]
- Checked: R/qualification-report.R:517-549, 562-608; R/qualification.R:1793-1796 (roxygen), 1892 (formats only gains "md")
- Why: `rendered$docx` is set only when "docx" was requested; `qual_render_pdf()` gets NA, `usable_docx` is FALSE and the `dta_pdf_backend()` route is skipped entirely, leaving only xelatex/lualatex. The roxygen promises PDF "when a PDF backend is". No caller adds "docx" implicitly. The default `formats` includes both, so only a narrowed request is hit, and the absence is recorded.
- Probe: none (reading only)
- Fix sketch: when "pdf" is wanted without "docx", render the Word file as an intermediate (or document that PDF needs "docx").

### F-c4-tmpl-export-10 — CONFIRMED [minor]
- Checked: R/qualification.R:521-582, 1736-1744; R/exportDocuments.R:1350-1352 (`.cli_escape`, used at R/qualification.R:1701 only)
- Why: `problems` (file name, area, requirement id, yaml parser message) is passed as named bullets to `cli::cli_abort()`, which treats them as inline-markup/glue strings. `qualification_requirements(dir=)` is exported and takes any suite directory. The input is normally the package's own YAML, so severity stays low.
- Probe: a requirement with id `{Sys.getenv('PROBEVAR')}` produced an error showing the variable's value (expression evaluated); a YAML duplicate-key error whose message carries an unbalanced `{` replaced the schema error with a plain "Unterminated quote" error.
- Fix sketch: `stats::setNames(.cli_escape(problems), ...)`.

### F-c4-tmpl-export-12 — CONFIRMED [minor]
- Checked: R/qualification.R:293-299, 306-308 (selection outside the tryCatch), 1868-1870 (type check only), 1885-1896 (bundle and run.log created first)
- Why: Nothing compiles the pattern before the bundle exists. The "matched no test" cleanup at 1938-1949 is not reached because the error is thrown from the stage loop.
- Probe: `run_qualification(out, stages = "IQ", filter = "OQ-(VAL", formats = "md", scale = "quick")` gave a `simpleError` with a German "invalid regular expression" text plus a TRE warning; `out/QUAL-.../` with `run.log` and three empty folders was left behind.
- Fix sketch: next to the type check, `tryCatch(grepl(filter, ""), ...)` and `cli_abort` before creating the bundle.

### F-c4-tmpl-export-17 — CONFIRMED [minor]
- Checked: R/exportDocuments.R:1074-1099 (`.soffice_docx_to_pdf`); Word route 1162-1188
- Why: The value of `system2(..., stdout = TRUE, stderr = TRUE, timeout = 180)` is not assigned, so output and status are lost and the abort names only the file. The Word route attaches the captured output. No other logging of it exists. The verdict of the export itself is correct (it fails), only the diagnosis is missing.
- Probe: none (reading only)
- Fix sketch: `out <- suppressWarnings(system2(...))` and add `x = paste(.cli_escape(out), collapse = "\n")` plus the exit status to the abort.

### F-c4-tmpl-export-21 — REFUTED [-]
- Checked: R/documentBuilders.R:112-156; callers R/exportDocuments.R:195-199, 1596-1598, R/exportTemplateDocx.R:182-184; search of `R/` for property getters/setters
- Why: The described failure needs a property that cannot be read or whose setter refuses the cleaned value. The package defines no property with a custom getter or setter, and the write uses `check = FALSE`, so neither `tryCatch` has a reachable trigger with package classes; both are defensive. The depth cap of 50 only matters for text nested more than 50 containers deep, which no document schema produces. The objects handed in are the package's own classes and plain lists.
- Probe: none (reading and search only)

### F-c4-tmpl-export-24 — CONFIRMED [minor]
- Checked: R/exportMarkdown.R:117-129 (`.md_escape_plain` escaped set); R/qualification-report.R:17-22 (`qual_md_escape`), 517-540 (rendering with default `html_document`/`word_document`)
- Why: `^`, straight quotes, `--`, `---` and `...` pass through unescaped, and the default pandoc reader has `superscript` and `smart` on. The Markdown report and results.json keep the original text; the pandoc renderings (HTML, Word, PDF via either route) do not, which matters for quoted evidence such as options and regular expressions. No verdict is affected.
- Probe: `qual_md_escape()` of `--no-manual ... "x^2^" ... a---b` rendered with `rmarkdown::html_fragment()` gave an en dash, curly quotes, a superscript 2, an ellipsis character and an em dash.
- Fix sketch: render the report with `-smart-superscript` in the input format (`md_extensions = "-smart-superscript"`), or escape those characters in `qual_md_escape`.

### F-c4-tmpl-export-25 — CONFIRMED [minor]
- Checked: R/exportFunctions.R:83-102 (`get_spec_description`); R/DTAColumnSpecCollection-class.R:593-598 (roxygen promises the same columns after the round trip), 749-755 (read side); inst/qualification/requirements/REQ-EXPORT.yaml:270-285
- Why: Values are joined with "; " with no quoting; the reader splits on `value_sep` and strips surrounding quotes. `value_sep` exists only on the read side, so the writer cannot be told to use another separator. No warning on export or import. A changed permitted-value list changes later validation, but needs a value containing ";" or a line break.
- Probe: `values = c("Yes; confirmed", "No", " 'q' ")` through `export_specs_table()` and `columns_specs_from_word()` came back as `c("Yes", "confirmed", "No", "q")`.
- Fix sketch: quote values containing the separator, quote or newline and parse quoted items, or warn/abort on export for values that cannot be written.

### F-c4-tmpl-export-30 — PARTLY [minor]
- Checked: R/exportTemplateDocx.R:79-96 (roxygen of `quiet` and `fallback`), 190-214; inst/qualification/requirements/REQ-EXPORT.yaml:255-263 (REQ-EXPORT-017) and the `dta_pdf_backend_fallback` requirement (about 880-900); R/exportTemplateBlocks.R:653-655; R/exportDocuments.R:175-182; inst/shiny/dta_app/app.R:10192-10201
- Why: Holds: with the default `fallback = TRUE` and `quiet = TRUE` the built-in layout replaces the template and nothing is signalled. This contradicts the rule the package applies elsewhere, that a substitution or defect in the delivered document is not tied to `quiet` (PDF backend fallback, unrendered block placeholders). Does not hold as a deviation from intent: the roxygen and REQ-EXPORT-017 specify the suppression, and only direct callers are exposed, since `write_dta()` and the app pass `fallback = FALSE`. Owner decision: whether to amend the requirement.
- Probe: none (reading only)
- Fix sketch: signal the fallback warning whatever `quiet` says, and amend REQ-EXPORT-017 and the roxygen.

### F-c4-tmpl-export-34 — CONFIRMED [minor]
- Checked: R/exportTemplateRegions.R:178-182 (comment), 195-210 (`.tv_renumber_drawings` touches `docPr` only), 308-317 (copy loop); no other bookmark handling anywhere in `R/`
- Why: Each repetition is a verbatim XML copy, so a bookmark inside a region (including the hidden `_Toc`/`_Ref` bookmarks Word adds) appears N times with the same id and name. The limitation is only noted in an internal comment; no user-facing doc mentions it. Cross-references and TOC links to such a heading resolve to one copy. I did not check how Word reacts on open, so "reports duplicate content" is unverified; a TOC update in Word would regenerate its own bookmarks.
- Probe: none (reading only)
- Fix sketch: drop `bookmarkStart`/`bookmarkEnd` from every copy after the first (or renumber and suffix names in pairs).

### F-c4-tmpl-export-36 — CONFIRMED [nit]
- Checked: R/exportTemplateBlocks.R:143-146, 187-199, 219-223, 656; R/exportTemplateRegions.R:250-260; R/exportTemplateDocx.R:875-885, 1043
- Why: All the quoted fallbacks return "nothing found". For passes 0/1 a later unguarded read of the same part fails loudly, as the finding says. The leftover scan of the finished file really cannot tell "no leftovers" from "could not look" (failed unzip or unparsable header/footer is skipped silently). The file scanned has just been written by the package, so a trigger in practice is very unlikely.
- Probe: none (reading only)
- Fix sketch: let the scan abort (or warn "leftover check could not run") when unzip or `read_xml` fails.

### F-c4-tmpl-export-37 — PARTLY [minor]
- Checked: R/exportValidationReport.R:118-148, 160-175; R/DTAFileTabular-class.R:514-516; snapshot `68408c44:R/exportValidationReport.R`
- Why: Read refusals (`dta_encoding_invalid`, `dta_archive_truncated`) are now re-raised from both handlers, so a delivery that cannot be read back no longer yields a quietly thinned report. Every other error from `inspect()` is still dropped twice with neither `e` nor `e2` reported, and affected panels fall back to the bare message row. The per-group isolation is deliberate; the silence is the remaining defect. The message table and verdict are unaffected.
- Probe: none (reading only)
- Fixed by: #251 (ad5fe271), read refusals only
- Fix sketch: `cli::cli_warn()` in `e2` naming the dataset and `conditionMessage(e2)`.

### F-c4-tmpl-export-38 — CONFIRMED [nit]
- Checked: R/exportValidationReport.R:177-202 (both fallbacks to ""), `inspect-panels` div with `hidden`; R/documentBuilders.R:419-437 (missing bundled template aborts)
- Why: A missing or unreadable `report.css`/`report.js` is silently replaced by an empty string; without the script the hidden panels are never shown and sorting/filtering is absent. The trigger is a damaged installation only (which the installation qualification's file manifest would also flag), hence nit.
- Probe: none (reading only)
- Fix sketch: abort as `.new_numbered_docx()` does when either asset is missing.

### F-c4-tmpl-export-40 — CONFIRMED [minor]
- Checked: R/validateTemplate.R:653-665; inst/shiny/dta_app/R/party_profiles.R:50-65; inst/qualification/requirements/REQ-TMPL.yaml:1070-1100
- Why: The validator wraps the party reader in `suppressWarnings()` and returns no row when the read succeeds, so the "dropping N malformed contact(s)" message is lost; the comment states this but supplies no substitute finding. No requirement asks for silence about it. The app itself warns at read time only on the console.
- Probe: `validate_template()` on a profile with `contacts: [ "Jane Doe" ]` returned zero rows and `lint_template_repo()` reported "No findings".
- Fix sketch: capture the warning with `withCallingHandlers` and add a `party_contact_dropped` row at severity "warning".

### F-c4-tmpl-export-41 — PARTLY [minor]
- Checked: R/validateTemplate.R:521-560; inst/qualification/requirements/REQ-TMPL.yaml:56-65 (REQ-TMPL-004), 1070-1078; tests/testthat/test-validateTemplate.R:157-200; inst/shiny/dta_app/R/template_index.R:165-170, 343-365; inst/shiny/dta_app/R/template_core.R:104
- Why: The facts hold: a mistyped `kind:` or a header without id/version is only a warning, an unknown kind skips further checks, `lint_template_repo()` with the default `fail_on` passes, and the app's index leaves the file out. But the severity and the early return are specified behaviour (REQ-TMPL-004, REQ-TMPL "kind_unknown only", pinned tests), so this is a questionable requirement rather than code deviating from intent. The specification is not consistent with itself: the requirement at REQ-TMPL.yaml:1070 grades as "error" cases the app answers by silently skipping the file, and the index skips a suffixed file of unknown kind in the same way. The app does list a "Skipped ..." index warning, so it is not wholly silent there. Owner decision: raise these to "error" when the file name carries a template suffix.
- Probe: `validate_template()` on `kind: dta_creaton_template` gave one `kind_unknown` warning; `lint_template_repo()` reported "0 errors, 1 warning".
- Fix sketch: severity "error" for kind_unknown/id_missing/version_missing on files with a known template suffix, with REQ-TMPL-004 and its tests changed accordingly.

### F-c4-tmpl-export-48 — ALREADY FIXED [-]
- Checked: R/templateGuide-collect.R:1418-1487 (`.tgc_template_dataset`, `.tgc_build_dataset_template`), 669-670; snapshot `68408c44:R/templateGuide-collect.R`
- Why: At the snapshot a failed narrowing, token resolution, read, build or construction was swallowed without a problem row. Today each of these calls `ctx$problem()` with the file name and the error text (read/build/construction through `fail()`, narrowing and tokens in their own handlers), and the creation-template path routes the rows to the template being documented. The fallback to the un-narrowed or unresolved comparison remains but is now stated.
- Probe: none (reading only)
- Fixed by: #247 (bb4a1c40)

### F-c4-tmpl-export-50 — PARTLY [minor]
- Checked: R/templateGuide.R:878-892 (`.tg_entry_problems`, `startsWith(f, paste0(involved, "."))`); R/lintTemplateRepo.R:121-140 (qualified names accepted); R/templateGuide-collect.R:669-670, 1440-1487; REQ-TMPL-070
- Why: The filter does drop rows filed under `<id>_<qualifier>.<suffix>` (also `-` and `@` qualifiers), contrary to REQ-TMPL-070's "problem row of its own file". The consequence is narrower than stated: problems met while the creation template's guide builds or compares a dataset are re-attributed to the creation template's own file (`ctx$problem <- function(file, msg) report(row$path, msg)`), so they are listed; lost are only the rows raised under the referenced file itself (its own entry, index or read problems).
- Probe: `.tg_entry_problems()` with rows for `gf_smrnaseq_v2.dta-dataset-template.yaml` and `gf_smrnaseq.dta-dataset-template.yaml` and referenced id `gf_smrnaseq` returned only the unqualified one.
- Fix sketch: match on the referenced files' basenames (carry the path in `refs`) instead of an id prefix.

### F-c4-tmpl-export-54 — PARTLY [minor]
- Checked: R/qualification.R:1066-1068 (`qual_safe`); R/qualification-report.R:517-540 (HTML/Word), 562-608 (`qual_render_pdf`)
- Why: The case where the Word route made a PDF through a fallback backend is fixed: `dta_pdf_backend_fallback` is now logged and muffled, so that file is kept. Any other warning still unwinds: for HTML/Word, `rmarkdown::render()` warning means `formats_rendered` is NA although the file may exist; in `qual_render_pdf()` another warning raised after `.convert_docx_to_pdf()` wrote the PDF (or inside it) leads to xelatex/lualatex writing a Markdown rendering to the same path. The log then says the Word conversion failed but not why. I did not establish that a real backend warns this way, only that nothing prevents it.
- Probe: none (reading only)
- Fixed by: #247 (bb4a1c40), backend-fallback warning only
- Fix sketch: replace `qual_safe()` at these three sites with an error-only `tryCatch` plus a `withCallingHandlers` that logs and muffles warnings.

### F-c4-tmpl-export-55 — ALREADY FIXED [-]
- Checked: R/qualification.R:1378-1408 `qual_verdict()` (`unrun` makes the verdict FAIL), 1815-1822 (roxygen); inst/qualification/docs/validation-plan.md:223-224; snapshot `qual_verdict()`
- Why: At the snapshot only `not_reproduced` counted. Today an `open` deviation with `not_executed` fails any run of every stage without a filter; partial runs are exempt by design and marked "(PARTIAL)".
- Probe: none (reading only)
- Fixed by: #255 (9aa6dbb7)

### F-d2-meta-ci-03 — CONFIRMED [nit]
- Checked: .github/workflows/test-coverage.yaml:60 and 149 (values "85", "73"), 110-113 and 212-215
- Why: Both gates parse with `suppressWarnings(as.numeric(...))` and test `!is.na(floor)`, so an empty, removed or non-numeric `COVERAGE_FLOOR` passes silently. Nothing else asserts the variable. Today both values are valid, so it takes a bad edit to the workflow, which is reviewed.
- Probe: none (reading only)
- Fix sketch: `if (is.na(floor)) stop("COVERAGE_FLOOR is not a number")` in both steps.

### F-d2-meta-ci-10 — CONFIRMED [nit]
- Checked: .github/workflows/release.yml (whole file, no `permissions`; `gh release upload` with `GITHUB_TOKEN`); `permissions: read-all` at R-CMD-check.yaml:48, r-style.yaml:30, test-coverage.yaml:37; qualification.yml:46-49
- Why: As described. Hardening only: whether the release job over- or under-privileged depends on the repository's default token setting, which I did not query (no network).
- Probe: none (reading only)
- Fix sketch: `permissions: contents: write` in release.yml; `contents: read` (plus `pull-requests: read` where ci-tier runs) in the other three.

### F-d2-meta-ci-14 — CONFIRMED [nit]
- Checked: benchmarks/bench_block_size.R:60, 412-419; benchmarks/block_size.csv; R/00_helpers.R:290-293
- Why: `duplicated(by_block$max_rows)` flags the second block size showing the capped value. In the committed data `max_rows` is 131072 (= `batch_rows`) first at 32 MiB and again at 64 MiB, so the script reports 64 MiB, while the roxygen says the cap has begun to bind at 32 MiB. Benchmark console text only.
- Probe: none (reading only; the CSV rows decide it)
- Fix sketch: `capped <- by_block[by_block$max_rows >= batch_rows, ]`.

### F-d2-meta-ci-26 — CONFIRMED [nit]
- Checked: benchmarks/bench_validation.R:141-179; R/DTADataSetTabular-class.R:76-133 (production types the table at construction); R/validationFunctions.R:195-197
- Why: `coerce$value` is never used; "materialise" converts the untyped `tbl`, so "columnspec" and "rules" run on a text AGE column, while production hands the checker the coerced table. The header comments present the stages as the production chain. The effect on the timings was not measured.
- Probe: `dta_read_delim_normalized()` with specs returned AGE as `string`; `dta_coerce_table_to_specs()` returned it numeric, the object the script discards.
- Fix sketch: `tbl <- coerce$value$table` before the "materialise" stage and refresh baseline.csv.

### F-d2-meta-ci-27 — CONFIRMED [nit]
- Checked: benchmarks/bench_rules.R:67-72
- Why: The pool holds `floor(0.99 * n)` numbers plus five bad strings and `n` values are drawn with replacement, so the expected number of bad values is about `5n / (0.99n + 5)`, roughly 5 at any size, not about 1%.
- Probe: none (arithmetic)
- Fix sketch: set a `round(0.01 * n_rows)` sample of positions to values drawn from the five bad strings.

### F-d2-meta-ci-33 — PARTLY [nit]
- Checked: .github/scripts/sync_qualification_manifest.R:21-40, 82-86; .github/scripts/bump_version.R:212-216, 406; .gitattributes (`* text=auto eol=lf`); .github/workflows/r-style.yaml:107; inst/qualification/tests (IQ-ENV-016, about 245-265); DESCRIPTION:44
- Why: Holds: there is no `NA` guard after hashing (an unreadable file would be written, and re-checked, as `NA`), `all.files = FALSE` would skip a hidden file (none under inst/ today), and on R < 4.5 a write produces an md5 baseline (DESCRIPTION now says R >= 4.2.0). Does not hold: the switch is not silent end to end, since the script prints the algorithm and writes it in the header, and the CI `--check` on a current R would reject an md5 baseline; the CRLF concern is closed by `eol=lf` in .gitattributes.
- Probe: `tools::sha256sum()` on a missing file returns `NA` on R 4.5.1.
- Fix sketch: `if (anyNA(hashes)) stop(...)`, refuse to write without sha256sum, `all.files = TRUE`.
