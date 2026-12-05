# Results Q9-6 (second read of unverified minor/nit findings; dev @ 0377271d)

Status: complete. confirmed 18, partly 4, refuted 0, already fixed 1.

Assigned (23): s1-app-08 s1-app-09 s1-app-10 s1-app-11 s1-app-12 s1-app-14 s1-app-15 s1-app-16 s1-app-17 s1-app-18 s1-app-29 q1-qual-infra-05 q1-qual-infra-09 q1-qual-infra-12 q1-qual-infra-22 q2-qual-tests-a-03 q2-qual-tests-a-22 q2-qual-tests-a-28 q2-qual-tests-a-33 q3-qual-tests-b-08 q3-qual-tests-b-50 q3-qual-tests-b-54 q3-qual-tests-b-61

### F-q1-qual-infra-05 — ALREADY FIXED [-]
- Checked: R/qualification.R:1374-1401 (`qual_verdict`), 1663-1670 (print), .github/scripts/qualification_verdict.R; snapshot copies of both in tree 68408c44
- Why: true at the snapshot (the gate refused only `FAIL...`). Today a run with no passing case returns `NOT EXECUTED` (also with `partial`), `print` shows anything not starting with `PASS` as a danger alert, and the gate accepts only `PASS` or `PASS WITH NOT-EXECUTED TESTS` (plus the allow-list), so `(PARTIAL)` runs are refused too.
- Probe: none (reading only)
- Fixed by: #247 (bb4a1c40, `NOT EXECUTED`); #255 (d5a70aa2, CI gate)

### F-q1-qual-infra-09 — CONFIRMED [minor]
- Checked: inst/qualification/tests/test-PQ-PERF-scale.R:30-39, 72-75; helper-generators.R:141-165; requirements/REQ-PERF.yaml:68-80
- Why: `ps_measure()` returns `table = status$table[[1]]` and the caller feeds it to `qa_oracle_counts(run$table)`, which writes it into every expected `target` cell; the observed `target` comes from the same checked object. The counts, keywords and axes are still derived from the injection plan, so only the table label is self-referential. The test knows the right value itself (it names the dataset and the file), so nothing forces reading it back.
- Probe: none (reading only)
- Fix sketch: pass the table name the test derives from the file/dataset id it created, not `status$table[[1]]`.

### F-q1-qual-infra-12 — CONFIRMED [minor]
- Checked: inst/qualification/tests/helper-parity.R:98-121, 124-150; test-OQ-STREAM-parity.R:182-212 (OQ-STREAM-027); REQ-SPEC-027, REQ-STREAM-021; inst/shiny/dta_app/app.R:11061-11087
- Why: cases that draw `xkey_unique`, and OQ-STREAM-027, attach the rule with `S7::prop(check = FALSE)` to a collection whose columns are declared, a state the constructor and setters refuse. The stated justification (a legacy object restored from a saved session) no longer holds: restore now rejects any snapshot written by another DTAtools version (the gate is not in the snapshot tree). Partial refutations: the other generated cases are built validated (the XKEY column is in every case, the rule only in some), and a collection declaring no columns may still name any column, so REQ-STREAM-021's situation is reachable that way, just not as the campaign builds it.
- Probe: none (reading only)
- Fix sketch: build the XKEY cases on a supported object (no declared columns) or drop the undeclared-key axis and its requirement sentence.

### F-q1-qual-infra-22 — PARTLY [minor]
- Checked: inst/qualification/tests/test-IQ-ENV.R:1-8, 245-280; .github/scripts/sync_qualification_manifest.R:30-40; requirements/REQ-ENV.yaml:165-190; helper-app.R:47-50
- Why: Holds: IQ-ENV-016 iterates only over manifest rows, nothing lists the installed tree, and I found no case or document that covers added files; an added `.R` under the app's `R/` would be sourced. Does not hold: the case satisfies REQ-ENV-016 as worded ("every file listed"; `tools::checkMD5sums` is list-driven too), so the gap is in what is promised rather than a false pass; the dot-file part is theoretical, since `inst/` holds no dot-file.
- Probe: `find inst -name ".*"` returned nothing
- Fix sketch: add a requirement and step that the installed `shiny/` and `extdata/` trees contain no file absent from the manifest.

### F-q2-qual-tests-a-03 — CONFIRMED [minor]
- Checked: inst/qualification/tests/test-IQ-ENV.R:442-450; R/qualification.R:1066-1068 (`qual_safe`); REQ-ENV-024; R/exportDocuments.R:1017-1049
- Why: any error or warning from `dta_pdf_backend()` becomes `NULL`, and `NULL` satisfies the check and is recorded as "no PDF backend available". No second step distinguishes the two. "usable" is only tested as a non-empty `name`, not membership in the four documented names. Other PDF cases would only exercise the function indirectly; this case itself cannot fail for a crashing implementation.
- Probe: none (reading only)
- Fix sketch: call `dta_pdf_backend()` unwrapped and require `name` in the four documented values.

### F-q2-qual-tests-a-22 — CONFIRMED [minor]
- Checked: inst/qualification/tests/test-OQ-APP-server.R:467-495 (OQ-APP-026)
- Why: `dta` is never reassigned, so `cols_after` is read from the same R value as `cols_before` and the "both columns remain, unchanged" step cannot fail (and compares only `@label`). The refusal itself is checked (`isFALSE(res$ok)`), but `res$value` is never inspected, the message step matches only "already exists" and not the id, and the control asserts only `ok$ok`.
- Probe: none (reading only)
- Fix sketch: assert `is.null(res$value)`, match the id in the message, and check the columns of `ok$value` in the control.

### F-q2-qual-tests-a-28 — CONFIRMED [nit]
- Checked: inst/qualification/tests/test-OQ-APP-matrix.R:~705-730 (OQ-APP-056)
- Why: "the order of the row labels is unchanged" reads the caller's `dta`, which `dta_move_column()` cannot modify; `down$value` / `up$value` are never looked at, although the first refusal in the same case checks `is.null(r$value)`. The two `FALSE` ok steps remain real.
- Probe: none (reading only)
- Fix sketch: replace the step with `is.null(down$value)` and `is.null(up$value)`.

### F-q2-qual-tests-a-33 — CONFIRMED [nit]
- Checked: inst/qualification/tests/test-OQ-CONT-routing.R:219-243; test-OQ-CONT-xpt.R:334-356; test-OQ-CONT-model.R:~448; contrast test-OQ-CONT-routing.R OQ-CONT-015 skip branch
- Why: "no table is bound" reads `dta0`, the argument of an aborted call, and cannot fail (the neighbouring "no extracted file" step is real). The two directory-disclosure steps search only for `dirname()`'s forward-slash form, so a backslash or normalised spelling on Windows would pass; the same suite checks three spellings elsewhere.
- Probe: none (reading only)
- Fix sketch: assert `is.null(a$result)`, and reuse the three-spelling check for both messages.

### F-q3-qual-tests-b-08 — CONFIRMED [nit]
- Checked: inst/qualification/tests/test-OQ-META-metadata.R:239-268; requirements/REQ-META.yaml:126-136; R/DTAMetaData-helpers.R:470-525
- Why: the three exact message strings appear only in the function body and the test (grep over R, Rd, md, Rmd, yaml); roxygen says only "messages (character vector)" and the requirement "a message naming the problem", yet the step calls one "the documented fixed message". `is_valid` itself is derived from the requirement.
- Probe: grep for the three literals
- Fix sketch: assert `is_valid` and that the failing message names both date fields, or write the strings into REQ-META-010.

### F-q3-qual-tests-b-50 — CONFIRMED [nit]
- Checked: inst/qualification/tests/test-OQ-TMPL-matrix.R:24-30, 97-99
- Why: the step reads `tmx_body()$row_labels[[1]]$nullable`, a freshly built fixture whose value is the constant FALSE; `by_path$row_labels[[1]]` is never read, and the written value equals the neighbour's own. OQ-TMPL-124 covers path targeting separately, so only this step is empty.
- Probe: none (reading only)
- Fix sketch: set `TRUE` on GENE_NAME and assert `by_path$row_labels[[1]]$nullable` stays FALSE.

### F-q3-qual-tests-b-54 — CONFIRMED [minor]
- Checked: inst/qualification/tests/test-OQ-TYPE-numeric.R:1-75; requirements/REQ-TYPE.yaml:177-219; R/evaluateRules.R roxygen of `dta_as_numeric_strict` and the comment at ~73-75; DTA_YAML_GUIDE.md:920-934; vignettes/DTAtools.Rmd:2218-2229
- Why: REQ-TYPE-012 states no value for any input, the test says it copied the table from the developer corpus, and the code comment cites the tests as its authority; the file calls only `dta_as_numeric_strict()` although REQ-TYPE-012..015 cover `apply_rules`/`check`, and OQ-TYPE-030 is not tagged white-box. Weakening: the user documentation (matrix cell tables, "exactly like a tabular column") does state most of these decisions (spaces, 1e3, hex in the vignette, `1,5`, NaN, whitespace only), and REQ-TYPE-015/LIM-002 state NaN, but the requirement cites none of it.
- Probe: none (reading only)
- Fix sketch: write the table into REQ-TYPE-012 (or cite the guide table) and tag the cases white-box or drive one through `check()`.

### F-q3-qual-tests-b-61 — CONFIRMED [minor]
- Checked: inst/qualification/tests/test-PQ-PERF-repeatability.R:180-240 (PQ-PERF-037); setup-qualification.R:17-19; helper-generators.R `qa_frame`
- Why: on Windows the kill step filters on a window title a detached `Rscript` does not have, so the server survives; elsewhere `pkill -f launch.R` matches any command line with that string. The port comes from `sample()` on the seeded RNG, so an identical run draws the same port, and the poll accepts any HTML page on it without identifying the server. A leftover server from an earlier run can therefore satisfy the case.
- Probe: started a detached Rscript with a uniquely named script exactly as the test does, ran the same `taskkill /FI "WINDOWTITLE eq <script>"`: taskkill reported no matching task and the process was still listed
- Fix sketch: start the server with `processx`/record its PID and kill that, and pick a port with `httpuv::randomPort()`.

### F-s1-app-08 — CONFIRMED [minor]
- Checked: inst/shiny/dta_app/app.R:705-712, 993-1011; R/containerFindings.R:66-83 (only bound items of datasets with a container)
- Why: `dv_anything_bound()` is true for any dataset with data, `container_findings()` has no row for a container nothing arrived for, so the chip falls through to "Packaging conforms". The container's own line below says it is not delivered, and dataset status is unaffected, so only the headline misleads. Existing tests and qualification steps do not cover this mix.
- Probe: dataset `ae` requiring `sdtm_*.zip` (nothing loaded) plus `notes` without a container with a loaded CSV: 0 findings, view contains "Packaging conforms", container line "sdtm_*.zip: not delivered yet"
- Fix sketch: make `dv_anything_bound()` look only at datasets that have an entry needing a container, or show "Nothing delivered yet"/pending while any container has no member.

### F-s1-app-09 — CONFIRMED [minor]
- Checked: inst/shiny/dta_app/app.R:10643-10666 (flags, `delivery_panel`), 10953-10967 (panel inside the block), 3382-3394 (slot drop of an archive calls `handle_delivery`), 3830-3875, 3862/4076-4077 (only ways into the Delivery view); `dv_panel_ui` 820-845
- Why: `delivery_block_on` needs containers or edit mode and ignores `rv$last_delivery`; the only "Details" link is inside the block, and a slot-origin delivery does not switch views. The existing tests assert the block hidden for documents without containers but not after a delivery. Overstated: the toast is not the only trace, since it stays when a file is refused and refusals also go to the load-error log; the routing table is what is unreachable.
- Probe: none (reading only)
- Fix sketch: `delivery_block_on` also TRUE when `!is.null(rv$last_delivery)`.

### F-s1-app-10 — PARTLY [minor]
- Checked: inst/shiny/dta_app/app.R:1735-1790 (session end), 3480-3545 (stage, three refusal branches, record), 3670-3695; R/utils_dta.R `dta_stage_upload` 584-600, `dta_session_delivery_bytes` 5699-5707, `dta_delivery_cleanup` 5718-5738, sweep 5470-5495; every `unlink(` on owned paths
- Why: Holds: a staged loose upload is not unlinked when the load is refused or cannot be verified, nor when it is replaced or removed (cleanup and byte count filter on the `dta_upload_delivery_` prefix); only Start over and the age sweep, which spares live sessions, free it. Does not hold: that staged uploads do not count against the delivery budget is documented as intended; and "nothing can use it" after the session is wrong for a copy a file dataset currently points to, which Restore re-reads.
- Probe: none (reading only)
- Fix sketch: `unlink(dirname(staged))` in the refusal branches, and let `dta_delivery_cleanup()` also free `dta_upload_*` directories no record or file dataset names.

### F-s1-app-11 — CONFIRMED [minor]
- Checked: inst/shiny/dta_app/app.R:897-912 (`dv_last_table`), all assignments of `rv$last_delivery` (1940, 3860, 10376, 11103; grep)
- Why: the stored plan's `dataset` id and `handler` index are joined against the current `container_assignments()`; no entry move/removal, dataset rename/removal or YAML apply touches `rv$last_delivery`. Only the read-only routing table of the past delivery is wrong; no data or verdict depends on it.
- Probe: none (reading only)
- Fix sketch: store the expected entry name in the plan at delivery time instead of joining by index at render time.

### F-s1-app-12 — CONFIRMED [nit]
- Checked: inst/shiny/dta_app/app.R:3416-3431 (overwrite dialog), 3986-4001, 5043-5053 (`reopen_file_editor`), 5495-5535, 3766-3790 and 3615
- Why: both dialogs are `easyClose = TRUE` and nothing observes their dismissal, so Esc/backdrop skips the Cancel handlers. For the entry removal the effect is only that the Files editor does not come back (the stale `pending_handler_removal` is overwritten by the next dialog and its confirm button is gone). For the overwrite dialog the file input is not reset and, for a delivery, the extraction and staged copies stay until session end. No data is changed.
- Probe: none (reading only)
- Fix sketch: `easyClose = FALSE` on these two dialogs.

### F-s1-app-14 — PARTLY [nit]
- Checked: inst/shiny/dta_app/app.R `sync_yaml_text` (no else), 1543-1544, 1667-1668, 2457-2458, 2953-2954, 10163-10169, 10209-10213; R/utils_dta.R:3623-3631
- Why: Holds: every listed call ignores `ok = FALSE`, nothing else reports it, and an export would still say "Document exported successfully" with the YAML missing. Does not hold: the failure scenario is not shown to be reachable; the finding names no edit that makes `dta_to_yaml_text()` fail and I know of none.
- Probe: none (reading only)
- Fix sketch: one `showNotification(res$error, type = "error")` in the failing branch of `sync_yaml_text()` and of the two export embeds.

### F-s1-app-15 — PARTLY [minor]
- Checked: inst/shiny/dta_app/app.R:9610-9617 (hint), 9639-9760 (`apply_yaml`: `next` on a failed transfer, `uv$ok` without else, version carry-over), 9779-9790; R/utils_dta.R `dta_transfer_bound_data`
- Why: Holds: an edited `version`/`version_history` is always replaced by the live values and neither the hint, the status line nor the toast says so (the editor is just refilled); the code that drops `tr$error` and a failed unload exists. Does not hold: keeping the version is a deliberate, commented choice, so only the silence is a defect; I found no edit that makes the transfer or the unload fail (a file dataset whose entry name changed still transfers), so the "dataset arrives empty" scenario is not shown to be reachable.
- Probe: `dta_transfer_bound_data()` onto a file dataset with a non-matching new entry returned `ok = TRUE` with the path kept
- Fix sketch: add "version and version history are kept" to the toast/hint when the pasted values differ, and report `tr$error` / `uv$error`.

### F-s1-app-16 — CONFIRMED [nit]
- Checked: inst/shiny/dta_app/app.R:8653-8654, 8841-8848, 8916-8933
- Why: a blank title or version is skipped with no message or field marker, under a hint saying changes are saved as typed. Blocking the save is intended (comment: required fields); the silence is the defect. The old value stays in the document.
- Probe: none (reading only)
- Fix sketch: show a warning notification or `shiny::validate`-style note in the blank branch.

### F-s1-app-29 — CONFIRMED [major]
- Checked: inst/shiny/dta_app/app.R:8866-9000 and the debounced `tr_*` / per-field observers, `sync_yaml_text`, `set_yaml_editor`, tabs at 10985-11000; R/app_config.R:104-105; only `md_authorized` compares with the stored value
- Why: `ignoreInit` is consumed by the first (NULL) evaluation, so the value a freshly rendered field reports reaches the handler, and `save_md` / `save_tr` / `save_study` always re-serialise, autosave and overwrite the Raw YAML editor. The Raw YAML tab and its editing are on by default, so in edit mode text typed there and not yet applied is silently lost the first time the Metadata form is rendered afterwards (not on every later tab switch, since unchanged values are not re-sent).
- Probe: `testServer`: loaded the example document, unlocked editing, put a sentinel into `rv$yaml_text`, set `md_title` to the document's own title: the sentinel was overwritten, title unchanged. That the browser reports initial values of newly bound inputs is Shiny behaviour, not run here in a browser.
- Fix sketch: in `save_md()` and siblings, return early when the setter's result serialises identically (or the value equals the stored one).

### F-s1-app-17 — CONFIRMED [minor]
- Checked: inst/shiny/dta_app/app.R:5031-5040, 5655-5680 (`edit_cols`), 5890-5920 (`col_tbl`, `col_tbl_search`), 5124-5140 (`reorder_table_callback` calls `sync()`), 6836-6845, 7070-7085, 7501, `col_del_click`; every `outputOptions(` and `modal_unsuspend_js` use
- Why: `file_modal_body`, `col_modal_body`, `rule_modal_body` and `meta_modal_body` have neither the never-suspend option nor a "NULL while closed" render, unlike the picker, container manager and matrix dialog. The server resets `col_search`/`rule_search` on open but accepts whatever a re-bound table reports, and `col_del_click` deletes without confirmation against the current `editor_dataset`. The flash of the cached body and the re-reported search term are client behaviour that I inferred from the file's own account and Shiny's output caching, not reproduced in a browser; hitting a bin inside the sub-second flash is much less likely than the flash or the carried-over filter.
- Probe: none (reading only)
- Fix sketch: give the four bodies the matrix dialog's treatment (render NULL on close, `suspendWhenHidden = FALSE`).

### F-s1-app-18 — CONFIRMED [minor]
- Checked: inst/shiny/dta_app/R/template_ui.R:333-343; inst/shiny/dta_app/app.R:378-400 (`modal_scroll_lock_js` and its comment), 2525-2590; installed shiny `shiny.js` `modal.ts` handler (wrapper removed inside the jQuery `hidden.bs.modal` handler); installed bslib Bootstrap bundle `trigger()` (jQuery event first, then `dispatchEvent` on the element); test-shinyapp-template-ui.R:449, 529
- Why: by the time Bootstrap dispatches the native event, Shiny has detached the dialog, so a `document.addEventListener` listener is never reached; this is the only sender of `template_picker_closed`, and the server tests set the input by hand. `tmpl_picker_open` therefore stays TRUE after the first close. The tick still forces a fresh render on each open, so what is left is the cached-content re-insert the "render nothing while closed" rule was meant to prevent.
- Probe: none (read the shipped shiny and Bootstrap JavaScript; not run in a browser)
- Fix sketch: use `$(document).on('hidden.bs.modal', '#shiny-modal', ...)` and test `ev.target` there.
