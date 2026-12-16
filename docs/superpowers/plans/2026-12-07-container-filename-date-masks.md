# Container Filename Date Masks and Template Variables Implementation Plan

> **For agentic workers:** Implement task by task and verify each task before moving on. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Let authored container globs validate date/time masks and resolve template variables end-to-end without changing stored names or current error contracts.

**Architecture:** Extend `dta_container_regex()` to compile ordinary glob segments and date-mask segments separately, reusing `dta_date_mask_regex()`. Keep the shared container value validator as the authority for explicit containers, file references, and raw-DTA lint; verify downstream delivery, conflict, template, and export behavior through their existing consumers.

**Tech Stack:** R, S7, testthat, the existing date-mask regex engine, template validation/dry-run, and the qualification suite.

**Spec:** [2026-12-07-container-filename-date-masks-design.md](../specs/2026-12-07-container-filename-date-masks-design.md)

## Global Constraints

- Preserve the authored `<<...>>` text in `DTAContainer@filename`, `DTAFile@container`, and exports.
- Preserve `*` and `?` as container-glob wildcards, including when those characters come from a resolved study token.
- Preserve constructor error class `dta_container_invalid` and lint codes `file_container_invalid` / `container_invalid`.
- Reuse `dta_date_mask_regex()` and `dta_date_pattern_problem()`; add no date parser, dependency, or glob escaping syntax.
- Add behavior tests in existing testthat and qualification files; qualification expectations come from the requirements, not observed software output.
- Update `CHANGELOG.md`; regenerate roxygen output and the `inst/` qualification manifest, never hand-edit generated files or bump the package version.
- Use `Rscript --no-init-file` for worktree validation; run `Rscript --no-init-file .github/scripts/style.R` rather than `styler::style_pkg()`.

## Review Focus

- **Mask boundaries and grammar:** `<<YYYYMMDD>>`, `<<>>`, and unclosed masks are rejected; tokens such as `<<yyyy.MM.dd>>` use the existing grammar and literal punctuation rules. Pin in Task 1.
- **Glob versus regex metacharacters:** `*`/`?` outside masks remain wildcards, while ordinary regex metacharacters and punctuation inside a mask remain literal as specified. Pin in Tasks 1 and 2.
- **Wildcard-count boundary:** only `*` outside masks count toward the three-star limit; four outside stars are refused. Pin in Task 1.
- **Date validity, case, and anchoring:** masks constrain token ranges with case-sensitive matching against the full archive basename; month 13/day 99, `01-jan-2025` against `MMM`, and extra suffix text do not match. Pin in Tasks 1 and 2.
- **Resolved study token semantics:** study-token values remain glob text, so an interpolated `*` or `?` is still an operator; authored masks remain visible after resolution and export. Pin in Tasks 2 and 3.
- **Separate app matching:** the Shiny editor and delivery view use `dv_glob_rx()` as well as the package matcher, so they must agree on valid and invalid masked archive names. Pin in Task 3.

---

### Task 1: Compile and validate masked container globs

**Files:**
- Modify: `R/DTAFile-class.R` — `dta_container_regex()` and `dta_container_value_problem()`
- Modify: `R/DTAContainer-class.R` — filename documentation
- Test: `tests/testthat/test-DTAFile-container.R`
- Test: `tests/testthat/test-DTAContainer.R`
- Test: `tests/testthat/test-lintDTA.R`

**Interfaces:**
- Consumes: `dta_date_mask_regex(mask)` and `dta_date_pattern_problem(x)` from `R/datePatternTokens.R`.
- Produces: the existing `dta_container_regex(glob)` signature, returning an anchored PCRE regex; the existing shared value validator returns a message or `NULL`.

- [x] **Step 1: Add failing compiler and validator tests**

Add focused tests for `<<yyyyMMddHHmm>>`, `<<yyyyMMdd>>`, `<<dd-MMM-yyyy>>`, and `<<yyyy.MM.dd>>`; confirm valid samples match, invalid month/day ranges do not, and `.`, `+`, brackets, and braces outside masks stay literal. Assert matching is case-sensitive and whole-name anchored, including that `01-jan-2025` does not match `<<dd-MMM-yyyy>>`. Confirm a mask containing literal `*` does not count toward the three-outside-star limit, while four outside `*` are rejected.

Add explicit `DTAContainer()` and implied `DTAFileCSV(..., container = ...)` cases for `<<YYYYMMDD>>`, `<<yyyyMMdd`, and `<<>>`. Assert constructor errors remain `dta_container_invalid`; raw-YAML lint uses `container_invalid` for explicit containers and `file_container_invalid` for implied container references. Round-trip a standalone DTA YAML with an explicit masked container and an implied masked `files.container`; assert `read_dta_from_yaml()` keeps both authored values.

Also assign malformed masked names after construction to `DTAContainer@filename` and `DTAFile@container`; assert each S7 property validator rejects the assignment with `dta_container_invalid`.

Assert `dta_container_kind()` still identifies `s_<<yyyyMMdd>>.zip` as `"zip"` and `s_<<yyyyMMdd>>.xpt` as `"xpt"`. Confirm no separate date-mask literal-warning helper exists; malformed masks remain errors, with no new warning path.

- [x] **Step 2: Run the focused tests and confirm they fail**

Run: `Rscript --no-init-file -e "devtools::test(filter = 'DTAFile-container|DTAContainer|lintDTA')"`

Expected: the mask matching, masked wildcard-count, and malformed-container assertions fail before implementation.

- [x] **Step 3: Implement segmented glob compilation and shared validation**

In `dta_container_regex()`, compile outside-mask segments by escaping PCRE metacharacters and then translating `*` to `.*` and `?` to `.`. Compile each mask interior with `dta_date_mask_regex()`, and anchor the concatenated regex. In `dta_container_value_problem()`, call `dta_date_pattern_problem()` when the value contains `<<`; return its message before suffix and wildcard-count checks. Count only `*` outside complete masks. Leave the stored values untouched.

Update the roxygen filename descriptions for explicit and implied container values to mention masks.

- [x] **Step 4: Run the focused tests and confirm they pass**

Run: `Rscript --no-init-file -e "devtools::test(filter = 'DTAFile-container|DTAContainer|lintDTA')"`

Expected: all selected tests pass, including the existing constructor classes and lint codes.

### Task 2: Verify conflict, delivery, reporting, and export integration

**Files:**
- Test: `tests/testthat/test-fileNameConflicts.R`
- Test: `tests/testthat/test-loadDelivery.R`
- Test: `tests/testthat/test-container-findings.R`
- Test: `tests/testthat/test-container-reporting.R`
- Test: `tests/testthat/test-DTAContainer.R`
- Test: `tests/testthat/test-export-containers.R`
- Test: `tests/testthat/test-exportValidationReport.R`
- Modify only if a focused test proves a gap: `R/fileNameConflicts.R`, `R/loadDelivery.R`, `R/exportDocuments.R`, `R/exportMarkdown.R`, `R/exportTemplateBlocks.R`, `R/exportValidationReport.R`, `R/reportRendering.R`

**Interfaces:**
- Consumes: `dta_container_regex(glob)` from Task 1.
- Produces: no new public interface; consumers continue to operate on authored container names.

- [x] **Step 1: Add integration tests**

Assert these conflict results:

```r
dta_globs_overlap(
  "s1234_5678_<<yyyyMMddHHmm>>_*_pgx.zip",
  "s1234_5678_*_pgx.zip"
) # TRUE

dta_globs_overlap(
  "s1234_5678_<<yyyyMMddHHmm>>_alm_pgx.zip",
  "s1234_5678_<<yyyyMMddHHmm>>_cgh_pgx.zip"
) # FALSE

dta_globs_overlap(
  "s1234_5678_<<yyyyMMdd>>_bi_pn.zip",
  "s1234_5678_<<yyyyMMddHHmm>>_bi_pn.zip"
) # FALSE
```

For each non-overlap case, assert each regex has non-empty examples, every example matches its own regex, and no generated example from one glob matches the other. Exercise `load_delivery()` with both an explicit `DTAContainer` and an implied `files.container`: a valid archive yields `conformant = TRUE`; the wrong-dated archive yields `conformant = FALSE`, a reason naming the authored glob, and a `container_findings()` row with `status = "outside"` and `container` equal to that glob. Assert `container_assignments()` retains the authored mask.

Assert Word and Markdown `write_dta()` output and a Word `{CONTAINERS_TABLE}` block use the authored mask, never generated regex fragments such as `(?:` or `[0-9]`. In Markdown, assert the table contains `&lt;&lt;yyyyMMddHHmm&gt;&gt;` with its ordinary `_`/`*` characters escaped as `\_`/`\*`. For HTML, exercise `write_validation_report()` on a container finding and assert the authored container is HTML-escaped as `&lt;&lt;...&gt;&gt;` in the relevant cell/message.

- [x] **Step 2: Run integration tests and confirm the current gap**

Run: `Rscript --no-init-file -e "devtools::test(filter = 'fileNameConflicts|loadDelivery|container-findings|container-reporting|DTAContainer|export-containers|exportValidationReport')"`

Expected: tests expose any downstream path that does not consume the new compiler or preserve the authored glob.

- [x] **Step 3: Fix only integration gaps proven by the tests**

Keep the compiler in `R/DTAFile-class.R` as the sole mask-to-regex conversion. Do not duplicate mask parsing in conflict, delivery, reporting, or export code. If integration already passes after Task 1, make no production edits in those consumers.

- [x] **Step 4: Rerun integration tests**

Run the same command as Step 2.

Expected: all selected integration tests pass; the invalid timestamp remains a mismatch and the authored mask remains the visible/exported value.

### Task 3: Verify template token resolution, validation, guide, and editor help

**Files:**
- Test: `tests/testthat/test-shinyapp-template-dataset-effects.R`
- Test: `tests/testthat/test-shinyapp-template-study-tokens.R`
- Test: `tests/testthat/test-validateTemplate.R`
- Test: `tests/testthat/test-templateGuide-collect.R`
- Test: `tests/testthat/test-templateGuide.R`
- Test: `tests/testthat/test-shinyapp-containers.R`
- Test: `tests/testthat/test-shinyapp-containers-helpers.R`
- Modify: `inst/shiny/dta_app/R/containers.R`
- Modify: `inst/shiny/dta_app/app.R`
- Modify: `R/validateTemplate.R`
- Modify only if a focused test proves a gap: `inst/shiny/dta_app/R/template_core.R`, `R/templateGuide-collect.R`

**Interfaces:**
- Consumes: existing `resolve_dataset_tokens()`, `dta_template_dataset_env()`, creation-template effects/patches, and the shared container validator.
- Produces: no new token or template API.

- [ ] **Step 1: Add failing token-resolution and template-validation tests**

Verify `${study.id}`, `${study.id_underscore}`, `${study.protocol_id}`, `${study.protocol_id_underscore}`, and `${today}` in a dataset template's `dataset.files.container`. Verify the same five tokens in creation-template option effects at `datasets.<id>.files.container` and in a `template:` dataset entry's `patch: {set: {files.container: ...}}`, using fixed test inputs for study values and a mocked `dta_template_today_env()` that returns `list("${today}" = "2030-01-02")`. Assert the resulting DTA retains the resolved glob plus the literal `<<yyyyMMddHHmm>>` mask.

Add template-validation cases where a creation template's container uses an unanswered study token and an unknown `${...}` token; assert `study_token_unanswered` and `token_unknown` are warnings. Assert a malformed mask in a creation-template dry run is `instantiate_failed` with error severity. For a standalone dataset template, assert a malformed `files.container` is rejected as `file_container_invalid`; add the direct shared-reference validation in `R/validateTemplate.R`, because the existing reduced lint input omits file entries. Add a guide case proving the built `Delivered In` value for `${study.id_underscore}_<<yyyyMMddHHmm>>.zip` is `STUDY_ID_<<yyyyMMddHHmm>>.zip`, while raw option/effect descriptions render the explanatory study-token text and retain the authored mask without regex artifacts. Pin wildcard semantics by resolving a study ID containing `*?`, asserting the stored container keeps both operators unescaped, and confirming an archive with a one-character wildcard match matches.

Add Shiny helper and `testServer()` cases proving `dv_glob_rx()`/`dv_glob_hits()` and the editor's last-delivery match line use the same masked matching as the package. Update both editor help strings in `app.R` and assert each mentions `*`, `?`, and `<<yyyyMMddHHmm>>`.

- [ ] **Step 2: Run template tests and confirm any missing behavior**

Run: `Rscript --no-init-file -e "devtools::test(filter = 'shinyapp-template-dataset-effects|shinyapp-template-study-tokens|validateTemplate|templateGuide-collect|templateGuide|shinyapp-containers')"`

Expected: failures identify only actual gaps in existing token traversal, validation, guide rendering, or editor help.

- [ ] **Step 3: Fix only demonstrated template or UI gaps**

Reuse the existing token environment and substitution walker. Keep `*` and `?` unescaped in container-glob substitutions. Replace `dv_glob_rx()`'s duplicate compiler with the package's internal `dta_container_regex()` obtained through `getFromNamespace()`; add no export and no second mask parser. Update both container-editor help strings in `app.R` to state that `*` matches any text, `?` one character, and `<<yyyyMMddHHmm>>` checks a timestamp. In `.dta_template_check_dataset_tpl()`, validate raw `files.container` with `dta_container_ref_problem()` so standalone dataset-template validation reports malformed masks. Do not add creation-template top-level containers.

- [ ] **Step 4: Rerun template tests**

Run the same command as Step 2.

Expected: all five tokens resolve in the listed routes, validation reports the existing diagnostics, and the guide/help tests pass.

### Task 4: Update documentation, qualification evidence, and run final checks

**Files:**
- Modify: `inst/extdata/template-repo-skeleton/README.md`
- Modify: `inst/extdata/agent-skills/dta-template-authoring/SKILL.md`
- Modify: `inst/qualification/requirements/REQ-CONT.yaml`
- Modify: `inst/qualification/requirements/REQ-TMPL.yaml`
- Modify: `inst/qualification/requirements/_index.yaml`
- Test: `inst/qualification/tests/test-OQ-CONT-model.R`
- Test: `inst/qualification/tests/test-OQ-CONT-routing.R`
- Test: `inst/qualification/tests/test-OQ-CONT-documents.R`
- Test: `inst/qualification/tests/test-OQ-CONT-app.R`
- Test: `inst/qualification/tests/test-OQ-TMPL-effects.R`
- Test: `inst/qualification/tests/test-OQ-TMPL-validate.R`
- Test: `inst/qualification/tests/test-OQ-TMPL-guide.R`
- Modify: `CHANGELOG.md`
- Regenerate: `man/` and `NAMESPACE` with the project-pinned roxygen2 version; qualification installed-file manifest with the repository script.

**Interfaces:**
- Consumes: behaviors verified by Tasks 1–3.
- Produces: qualification requirements and OQ evidence for container-mask matching/validation and template token/validation behavior; no new exports.

- [ ] **Step 1: Add or revise qualification requirements**

Rewrite `REQ-CONT-006` to include date masks in the whole-name glob contract, `REQ-CONT-019` to include valid and malformed masks at construction/property assignment, and `REQ-CONT-026` to state malformed-mask lint behavior under the existing container codes. Rewrite `REQ-TMPL-058` to cover tokens in `files.container` as glob text (not regex-escaped); add `REQ-TMPL-081` for standalone dataset-template validation of malformed `files.container` masks. Cite the existing date-mask engine and relevant source files. Increase the CONT and TMPL `min_tests` floors by four and three, respectively, for the new OQ cases.

- [ ] **Step 2: Add OQ evidence cases**

Add `OQ-CONT-066` through `OQ-CONT-069` and `OQ-TMPL-180` through `OQ-TMPL-182`. Cover valid/invalid date ranges and mask forms; explicit and implied constructor/property/lint errors; overlap and non-overlap with examples; delivery findings; app matching/help; all five template tokens in dataset, option-effect, and dataset-patch routes; standalone and creation-template validation; and guide rendering. Extend existing `OQ-CONT-055` to cover the authored mask in `{CONTAINERS_TABLE}`. Record expected values from the updated requirements with `qa_step()` and `qa_check()`, and write all generated files under `qa_tempdir()` or `qa_artifact_dir()`.

- [ ] **Step 3: Update author documentation and changelog**

Document container mask syntax and examples in the skeleton README and authoring skill, including a container example with `${study.id_underscore}_<<yyyyMMddHHmm>>` and the distinction between `*`, `?`, and date-mask tokens. Add a `### Added` entry under `## [Unreleased]` in `CHANGELOG.md`.

- [ ] **Step 4: Regenerate generated documentation and the qualification manifest**

Run: `Rscript --no-init-file -e "if (as.character(packageVersion('roxygen2')) != '8.1.0') stop('Use the project-pinned roxygen2 8.1.0'); roxygen2::roxygenise()"`

Run: `Rscript --no-init-file .github/scripts/sync_qualification_manifest.R`

Expected: generated `man/`, `NAMESPACE`, and manifest changes reflect only the documented API/source changes and modified installed files.

- [ ] **Step 5: Run focused qualification and repository checks**

Run focused qualification:

```powershell
Rscript --no-init-file -e "pkgload::load_all(quiet = TRUE); r <- DTAtools::run_qualification(tempfile('q'), stages = 'OQ', scale = 'quick', formats = 'md', filter = 'CONT|TMPL', quiet = TRUE); print(summary(r))"
```

Run: `Rscript --no-init-file .github/scripts/style.R`

Run: `Rscript --no-init-file .github/scripts/sync_qualification_manifest.R --check`

Run: `pre-commit run --all-files`

Then run the full package test suite through the repository's `r-verify` workflow and address any failures before a final review. Expected: focused qualification passes, style and manifest checks are clean, pre-commit passes, and the full test suite passes.
