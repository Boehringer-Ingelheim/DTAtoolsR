# Results Q9-5 (second read of unverified minor/nit findings; dev @ 0377271d)

Status: complete. confirmed 13, partly 7, refuted 1, already fixed 1.

Assigned (22): s2-shiny-r-01 s2-shiny-r-06 s2-shiny-r-07 s2-shiny-r-08 s2-shiny-r-09 s2-shiny-r-10 s2-shiny-r-15 s2-shiny-r-22 s2-shiny-r-29 s2-shiny-r-30 s2-shiny-r-33 s2-shiny-r-53 s2-shiny-r-37 s2-shiny-r-42 s2-shiny-r-46 s2-shiny-r-48 t-shiny-1-18 t-shiny-1-26 t-shiny-1-34 t-shiny-2-28 t-shiny-2-41 t-shiny-2-44
### F-s2-shiny-r-01 — CONFIRMED [minor]
- Checked: inst/shiny/dta_app/R/app_config.R:25-28, 267-272, 283-301, 616-634
- Why: The parser reports YAML read errors and bad values as problem rows, but the logo read (`file.size()`/`readBin()`) is unguarded, and the caller's `tryCatch(..., error = function(e) NULL)` has no `else`: nothing is warned and every setting, including `features.editing: false`, falls back to the default. "Never fail to start" justifies catching, not the silence. Needs an I/O fault, hence minor. The `dta_template_source_roots()` catch at line 617 is likewise mute; the template index calls the same function on its own path, so that half matters less.
- Probe: sourced the app helpers, config with `editing: false` + logo; readable gives editing=FALSE, with `readBin` shadowed to raise "Permission denied" gives editing=TRUE, source=NA, zero warnings or messages.
- Fix sketch: in the handler, `cli::cli_warn()` the path and `conditionMessage(e)`; guard the logo read so only the logo key is rejected.

### F-s2-shiny-r-06 — PARTLY [nit]
- Checked: inst/shiny/dta_app/R/utils_dta.R:2742-2749, 2793-2799, 4528-4544; R/00_helpers.R:150-151; tests/testthat/test-shinyapp-utils.R:128-146, 960-1040
- Why: The three silent fallbacks exist as quoted. The consequence is overstated: a rename of the backend symbol makes the fallback "SAS", which `test-shinyapp-utils.R:142` rejects, and a rename of `.rule_summary` blanks the descriptions that lines 128-135 and 960-1040 assert, so neither would ship silently. The types fallback equals the real set today, so it could only drift later. What holds: a phraser that errors for one rule shows an empty description (the function comment says "" is intended when a rule cannot be described), and the style differs from the fail-loud sibling lookups.
- Probe: none (reading only)
- Fix sketch: call `get()` without the fallbacks, as the neighbouring helpers do.

### F-s2-shiny-r-07 — PARTLY [nit]
- Checked: inst/shiny/dta_app/R/utils_dta.R:4606-4648, 4916-4923; inst/shiny/dta_app/app.R:6815-6848 (edit_rules), 7092-7107 (rule_add), 7115-7152 (rule_edit_click), 7365-7376 (save)
- Why: The helper does append on an index past the end, and `dta_set_handler()` errors there, so the sibling editors disagree. The failure scenario is not reachable from the UI: the rule editor is a modal with `easyClose = FALSE`, so Raw YAML cannot be applied while the form is open, and every entry into the form resets `rv$rule_edit_index`. Only a hand-driven input could produce a stale index.
- Probe: `dta_set_rule(index = 99)` on the clinical example returns ok and the rule count goes from 8 to 9.
- Fix sketch: stop with "Rule not found." when a non-NULL index is out of range.

### F-s2-shiny-r-08 — CONFIRMED [minor]
- Checked: inst/shiny/dta_app/R/utils_dta.R:4856-4882; inst/shiny/dta_app/app.R:5358-5382, 5593-5602
- Why: `as_count()` runs `as.integer()` before any whole-number test, so a fraction is truncated and never refused, against its own error text. `numericInput(step = 1)` does not stop a typed fraction from reaching the server. A saved count of 0 or a lowered maximum changes what a delivery check accepts.
- Probe: exact count 2.5 saved as 2, "1.9" as 1, 0.5 as 0; range 1.9..2.9 saved as 1..2, all ok with no message.
- Fix sketch: convert with `as.numeric()` and refuse `v != round(v)` before `as.integer()`.

### F-s2-shiny-r-09 — CONFIRMED [minor]
- Checked: inst/shiny/dta_app/R/utils_dta.R:203-274
- Why: `count()` walks only `columns`, `rules` and `files`. A matrix dataset keeps its specs under `row_labels`, so they are bounded only by the 1e6 leaf limit, which the function's own comment says does not bound per-object build and lint cost. No other cap on this path was found.
- Probe: `matrix_dta.yaml` with 12000 extra `row_labels` passes `dta_check_yaml_size()`; the same list under `columns` is refused.
- Fix sketch: add "row_labels" to the counted keys (and name it in the message).

### F-s2-shiny-r-10 — CONFIRMED [major]
- Checked: inst/shiny/dta_app/R/utils_dta.R:5311-5358, 5391-5412, 5468-5486; inst/shiny/dta_app/app.R:1722-1732 (table dir), 11062-11182 (restore handler)
- Why: An unreadable table is filtered out with no message. It is worse than described: `rv$status` is restored verbatim from the snapshot, so a dataset whose table is gone still reads "pass" and the validation summary certifies it. The trigger needs no manual cleanup: the sweep ages `..._tables` by the directory mtime, which only changes when a table is written, while every autosave refreshes the `.rds`; once a table is older than the retention window (24 h) and its session has ended, the next session's start-up sweep can remove the tables and keep the snapshot.
- Probe: testServer, load clinical spec + data, check (pass), autosave, delete the Arrow file, restore: 0 tables, status "pass", only "Previous session restored.", summary banner "VALIDATION PASSED / 1 passed, 0 failed, 0 without data". Second probe: tables directory dated 25 h back next to a fresh `.rds`, `dta_sweep_session_files()` removes only the directory.
- Fix sketch: collect the dropped names in `dta_restore_session()`, set those datasets to "pending", warn; touch the tables directory on each autosave.

### F-s2-shiny-r-15 — ALREADY FIXED [-]
- Checked: inst/shiny/dta_app/R/template_create.R:146-161, 219-232; inst/shiny/dta_app/R/template_core.R:1213; inst/shiny/dta_app/R/dataset_template.R:384-392
- Why: True at the snapshot (`ref$template`, `ref$source`). The classifier now reads both with `[[`, and its callers (template creation, the index probe, `dta_template_check_entry()`) all go through it; the entry's `template` value is read with `[[` too.
- Probe: an inline entry carrying only `template_version: "2.1"` classifies as "inline" and passes the entry check.
- Fixed by: PR #254 (commit 7cb4bb67)

### F-s2-shiny-r-22 — CONFIRMED [minor]
- Checked: inst/shiny/dta_app/R/vocabulary.R:109-128, 487-501, 870-885; tests/testthat/test-shinyapp-vocabulary.R (the numeric-coercion test covers only "SCR")
- Why: `as.integer()` on "1.5" returns 1, so the NA test that raises the "non-integer code" error never fires. The same path coerces an open slot's own terms. The permitted values of a column change silently; it needs an authoring or typing error first.
- Probe: integer vocabulary with codes 1, 1.5, 2 gives values 1 1 2 without a warning; "2.9" coerces to 2.
- Fix sketch: for integer, coerce with `as.numeric()` and mark non-whole values as bad.

### F-s2-shiny-r-29 — PARTLY [minor]
- Checked: inst/shiny/dta_app/R/versioning.R:275-277, 440-475; inst/shiny/dta_app/app.R:1495-1545, 9840-9875; inst/shiny/dta_app/app.R:11062-11085 (snapshot version check)
- Why: Every failure path returns the document unchanged and neither caller says anything, so an export can carry "(changes are summarised when the document is exported)". Not blocking the export is deliberate and stated in both places; that part is not a defect. Nothing justifies the silence. The named trigger does not hold: a restored snapshot is read only by the version that wrote it, and within a session the baseline comes from the same parser. I found no ordinary way to make the summary fail, so this is latent.
- Probe: none (reading only)
- Fix sketch: have `dta_version_finalise()` report the failure and let both callers show a warning notification while still exporting.

### F-s2-shiny-r-30 — CONFIRMED [minor]
- Checked: inst/shiny/dta_app/R/versioning.R:80-116; R/exportMarkdown.R:277-303; tests/testthat/test-shinyapp-versioning.R:163-186, 313-321
- Why: Every `|` in a key, old value or new value becomes a space, so the recorded history shows values that never existed. The behaviour is deliberate and two tests require "no pipe in the result", but their reason (a raw pipe would break the Markdown table) does not hold: `.md_table()` escapes it. The exported Version History is a permanent record, so this is more than cosmetic for patterns.
- Probe: `dta_version_change_line()` for `^(Y|N)$` -> `^(Y|N|U)$` gives `('^(Y N)$' -> '^(Y N U)$')`; `.md_table()` renders a pipe as `\|`.
- Fix sketch: drop `|` from the character class and switch the two test assertions to "pipe preserved, table intact".

### F-s2-shiny-r-33 — CONFIRMED [minor]
- Checked: inst/shiny/dta_app/R/template_index.R:22-24, 315-412, 842-856; inst/shiny/dta_app/R/ui_components.R:727-735; inst/shiny/dta_app/app.R:2694-2698
- Why: Header failures, kind/suffix contradictions and duplicate id@version go only into `attr(index, "warnings")`; only layout problems are signalled and shown. No other reader of that attribute exists in the app or in `R/`. `validate_template()` can show an author the problem beforehand, but a deployment neither displays nor logs it. The test that keeps unrelated "warnings" out of the picker pins which attribute the layout panel reads, not that skips should be silent.
- Probe: a library with a template lacking `version:` gives 0 rows, 0 signalled warnings or messages, one "Skipped ..." string in the attribute.
- Fix sketch: `cli::cli_warn()` the non-layout entries too (server log) and list them in the source diagnostics panel with source-relative paths.

### F-s2-shiny-r-53 — PARTLY [minor]
- Checked: inst/shiny/dta_app/R/template_sources.R:334-380, 410-440; vignettes/private-templates.Rmd:165-185; tests/testthat/test-shinyapp-template-sources.R:240-305
- Why: Holds: a token is attached to a plain `http://` origin, including a non-loopback one, with no warning. It is not accidental (the vignette says "https:// or http://" and tests use http loopback origins), but neither says it travels in cleartext. The TLS half does not hold as a defect: certificate checking is git's default, and turning it off takes the operator's own global config or environment variable, which the app leaves in force on purpose (only system config is suppressed; corporate proxies depend on user config). Pinning `-c http.sslVerify=true` would not override `GIT_SSL_NO_VERIFY` anyway.
- Probe: `git:http://bitbucket.internal.test/...` with a fake token sets the `extraHeader` key for the http origin, zero warnings (environment object inspected, no network).
- Fix sketch: send the token over http only to loopback hosts, or warn once; mention it in the vignette.

### F-s2-shiny-r-37 — CONFIRMED [major]
- Checked: inst/shiny/dta_app/R/dataset_template.R:594-617, 640-670; inst/shiny/dta_app/R/template_core.R:522-536, 590-605, 760-785; inst/shiny/dta_app/R/template_create.R:240-247; vignettes/private-templates.Rmd:839-845
- Why: An unanswered dataset-template option without `default:` yields NULL, a `target:` option still emits its `__selection__` write, and `list_set_path(..., NULL)` removes the key. The vignette only says an unselected option "falls back to that option's default"; nothing documents deletion, creation templates inherit from the target in this case, and an unanswered vocabulary slot without default is documented to leave the column alone. The result can be a column that has lost its permitted values, so values that should fail pass. The only production caller passes just the creation template's static `options:` map. Bundled templates always give a default.
- Probe: dataset template with `GFNAM values: [ExternalSupplierName]` and an option targeting it without default, built with no selections: the column keeps only `id` and `type`, the S7 dataset builds with `values = NULL`, and `validate_template()` on the library reports 0 findings.
- Fix sketch: in `build_dataset_from_template()` skip the option's writes when the chosen value is NULL (leave the dataset body as authored).

### F-s2-shiny-r-42 — CONFIRMED [nit]
- Checked: inst/shiny/dta_app/R/utils_export.R:350-368; inst/shiny/dta_app/R/utils_dta.R:3623-3631; inst/shiny/dta_app/app.R:10035-10040, 10163-10168, 10207-10221
- Why: When `dta_to_yaml_text()` fails, the Markdown export is delivered without the requested block and nothing is shown. The two Word branches next to it do the same. I found no ordinary document state that makes the serialisation fail, so it is latent.
- Probe: none (reading only)
- Fix sketch: one helper that returns the YAML or shows a warning notification, used by all three export branches.

### F-s2-shiny-r-46 — CONFIRMED [minor]
- Checked: inst/shiny/dta_app/R/template_ui.R:310-345; inst/shiny/dta_app/app.R:372-396, 2498-2569, 2586; tests/testthat/test-shinyapp-template-ui.R:449, 529 (feed the input by hand); tests/testthat/test-shinyapp-modal-browser.R:1-10 (records that the native listener never fires)
- Why: The close is reported only by a native `document` listener, which Shiny modals never reach, and nothing else sets `tmpl_picker_open(FALSE)`. So the picker outputs are never blanked and the stale-frame defence is dead; only the open tick is left. In my run the fresh render overrode the stale report, so the end state was right; that rests on ordering rather than on the intended guard.
- Probe: headless Chrome. Stand-in app with the real script: jQuery 'hidden' fires twice, native 0, server receives no report and stays "open". Real app: check the second row, Cancel (no `template_picker_closed` sent), reopen: `template_select_name` first reports the old first row, then the checked one again; the second row ends up selected.
- Fix sketch: bind with `$(document).on('hidden.bs.modal', ...)` and pin it in the browser test.

### F-s2-shiny-r-48 — CONFIRMED [minor]
- Checked: inst/shiny/dta_app/R/template_create.R:55-62, 83-99; inst/shiny/dta_app/R/template_ui.R:492-505; inst/shiny/dta_app/R/template_index.R:258-264
- Why: The resolver's abort names the parent by `row$path` (absolute), `load_template_definition()` returns the message unchanged and the picker detail prints it. The index file states the opposite rule for text shown to people who cannot see the server. Exposure is a directory layout (possibly the service account's cache path), not a secret.
- Probe: child template extending a parent that fails `read_dta_creation_template()`: the error and the rendered detail HTML contain the full library directory.
- Fix sketch: name the parent by `basename()` or source-relative path in the message and keep the full path for the server log.

### F-t-shiny-1-18 — CONFIRMED [minor]
- Checked: inst/shiny/dta_app/R/vocabulary.R:143-197; tests/testthat/test-shinyapp-vocabulary.R (the `[[` pins for `vocabulary` / `values_from`)
- Why: `t$code`, `t$label`, `t$description` partial-match raw YAML mappings, and terms have no unknown-key check, unlike `columns:` entries a few lines below. A term with `label_de:` or `code_system:` and no `label` / `code` would silently take that value as label or permitted code.
- Probe: terms `codes: SCR`, `code_value: BASE`, `labels: x` read as code SCR, code BASE, label x; 0 warnings, and `validate_template()` reports 0 findings.
- Fix sketch: read with `[[` and report unknown term keys (code/label/description only).

### F-t-shiny-1-26 — REFUTED [-]
- Checked: inst/shiny/dta_app/R/template_diff.R:349-372, 700-760; inst/shiny/dta_app/R/template_core.R:184-212, 1180; snapshot ec76a8f5 (same build-time resolution)
- Why: The `tryCatch` swallows the error only inside the answer read-back. The same variant selection is then passed to `create_dta_from_template()`, which resolves it again without a catch: if the target no longer offers the recorded value (or renames the variant id), the whole plan fails with "Could not build target template ...: Choose a supported value ...". If only the ancestor cannot resolve it, `materialise_template()` fails and the plan drops to the flagged no-ancestor comparison. No path yields a plan built from silently defaulted variant answers.
- Probe: document built from variant "a" of 1.0, rebase to 2.0 offering only "a2"/"b": plan ok = FALSE with that message.

### F-t-shiny-1-34 — PARTLY [nit]
- Checked: inst/shiny/dta_app/R/utils_dta.R:655-671; tests/testthat/test-shinyapp-upload-guard.R:109-159, 280-450; renv.lock (shiny 1.14.0)
- Why: Holds: production code names `MockShinySession` in its fail-loud branch, and a `testServer()` run never receives a client message, so those tests simulate the mark by hand. Does not hold: the premise that this branch switches the binding off under test. `MockShinySession` has an `onInputReceived` that is itself a no-op, so the code takes the first branch exactly as in a live session and the mock discards the callback. The exemption is dead code with this shiny version. A live session without the callback still stops, the callback wiring has its own unit test, and a canary pins how `ShinySession` invokes it. No security weakening.
- Probe: in shiny 1.14.0, `is.function(session$onInputReceived)` is TRUE inside `testServer()`; calling it on a fresh `MockShinySession` only reports "onInputReceived is a noop".
- Fix sketch: delete the `MockShinySession` condition (and the matching expectation at test lines 131-132).

### F-t-shiny-2-28 — CONFIRMED [nit]
- Checked: tests/testthat/test-shinyapp-agreement-metadata.R ("invalid modal saves notify and preserve both document and entered values"); inst/shiny/dta_app/app.R:9035-9082
- Why: Under `testServer()` an input holds what the test set; nothing the failure branch can do changes it, so `expect_identical(input$agreement_text, "Draft")` is vacuous. The document-unchanged and notification assertions are real, and clearing `rv$editing_section` would be caught by the later notice counts.
- Probe: app copy in the scratch folder whose failure branch calls `removeModal()` and `updateTextAreaInput(value = "")`; the branch ran three times and the test block still passed all 10 expectations.
- Fix sketch: assert on the modal/input messages (mock `removeModal` / `updateTextAreaInput` and expect no call) or move the "values kept" claim to a browser test.

### F-t-shiny-2-41 — PARTLY [nit]
- Checked: tests/testthat/test-shinyapp-template-create.R:609-621, 874-915; tests/testthat/test-shinyapp-template.R:173-181; inst/shiny/dta_app/R/template_core.R:347-349; inst/shiny/dta_app/R/template_create.R:404-420
- Why: Holds: neither named test gives the source any import issues, so their `import_issues` assertions cannot fail. Does not hold: that removing "import_issues" from the machine fields goes unnoticed. `test-shinyapp-template.R` pins the exact set of machine fields (as it did at the snapshot) and fails. What is missing is only a behavioural check with a non-empty ancestor value.
- Probe: with `dta_metadata_machine_fields()` replaced by `c("template", "dtatools_version")`: both named tests pass, the exact-set test fails on the absent "import_issues".
- Fix sketch: give the ancestor metadata one import issue in the carry-over test.

### F-t-shiny-2-44 — PARTLY [nit]
- Checked: tests/testthat/test-shinyapp-utils.R ("handler_* helpers fall back ..."); inst/shiny/dta_app/R/utils_dta.R:3248-3280; R/00_helpers.R:494, 1060-1103; R/run_dta_app.R:31-57
- Why: Holds: the test pins "csv" for an unknown object with no known-defect marker, a refusing fix would turn it red, and the "KNOWN GAP" comment is stale (the factory also builds `xpt`; its test comment likewise names only TSV/CSV). Does not hold as a live risk: the app only gets documents from YAML, the factory cannot produce a `DTAFileDelim`, and `run_dta_app()` takes no object, which is what the comment's "not reachable from the app" says. A future handler class would fall into the same default.
- Probe: none (reading only)
- Fix sketch: make `dta_handler_type()` abort for unknown classes (or mark the assertion as a pinned known gap) and update the factory list in the comment.
