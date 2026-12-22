# Every output of the app is read here in a state where it has something to
# show. testServer() runs a render body only when a test reads the output, so an
# output no test reads can crash in every browser session while the suite stays
# green.
#
# The list of outputs comes from the app's own code (app_output_ids()), and the
# last test compares it with what the tests above it read. A new output fails
# that test until it is read here or named in `not_read` with its reason. The
# tests share `seen`, so the file is run as a whole.

skip_if_not_installed("shiny")
skip_if_not_installed("bslib")
skip_if_not_installed("DT")
skip_if_not_installed("shinyjs")
skip_if_not_installed("writexl")

# Outputs deliberately not read, each with the reason: none today.
not_read <- character(0)

# The registrations whose id is computed, and the ids read for each.
computed_ids <- list(
  "paste0(iid, \"_count\")" = "tmpl_vocab_gf_detail_count",
  "id" = c("delivery_zone", "delivery_block")
)

# Every `output$<id> <-` and `output[[<id>]] <-` in the app's code, read off the
# parse tree so that neither a comment nor a line break counts. `computed` holds
# the source of an id that is not a literal.
app_output_ids <- function() {
  literal <- character(0)
  computed <- character(0)
  visit <- function(e) {
    if (is.call(e) && identical(e[[1L]], as.name("<-")) && is.call(e[[2L]])) {
      lhs <- e[[2L]]
      if (identical(lhs[[2L]], as.name("output"))) {
        if (identical(lhs[[1L]], as.name("$")) || is.character(lhs[[3L]])) {
          literal <<- c(literal, as.character(lhs[[3L]]))
        } else {
          computed <<- c(computed, deparse1(lhs[[3L]]))
        }
      }
    }
    if (is.call(e) || is.expression(e) || is.pairlist(e)) {
      for (i in seq_along(e)) {
        if (!identical(e[[i]], quote(expr = ))) visit(e[[i]])
      }
    }
  }
  files <- c(file.path(.shiny_app_dir(), "app.R"), .shiny_app_helper_files())
  for (f in files) visit(parse(f, encoding = "UTF-8", keep.source = FALSE))
  list(literal = unique(literal), computed = unique(computed))
}

seen <- new.env(parent = emptyenv())

# Read each output and require that it rendered something. A req() refusal is a
# failure too: the body stopped before its end.
read_outputs <- function(session, ...) {
  for (id in c(...)) {
    value <- tryCatch(session$getOutput(id), error = function(e) e)
    if (inherits(value, "condition")) {
      fail(paste0("output$", id, " ", class(value)[1L], ": ", conditionMessage(value)))
      next
    }
    if (is.list(value)) value <- value$html
    shown <- if (grepl("^dl_|_download$", id)) {
      isTRUE(file.size(value) > 0)
    } else if (is.logical(value)) {
      isTRUE(value)
    } else {
      length(value) == 1L && nzchar(value)
    }
    expect_true(shown, label = paste0("output$", id, " rendered something"))
    seen[[id]] <- TRUE
  }
}

# Only the packaged library, so that a developer's own libraries change nothing.
local_packaged_library <- function(.local_envir = parent.frame()) {
  local_clean_template_env(.local_envir = .local_envir)
  clean_session_file()
  app_fn("dta_template_index_invalidate")()
  withr::defer(app_fn("dta_template_index_invalidate")(), envir = .local_envir)
}

test_that("the landing page, the new-document dialog and the template dialogs render", {
  local_packaged_library()

  shiny::testServer(app_server_dir(), {
    read_outputs(session, "main")

    session$setInputs(create_new = 1)
    read_outputs(session, "create_new_body")
    session$setInputs(create_new_title = "", create_new_version_value = "1.0", create_new_confirm = 1)
    read_outputs(session, "create_new_msg")

    session$setInputs(create_from_template = 1)
    read_outputs(session, "template_picker_ui", "template_picker_list", "template_picker_detail")
    session$setInputs(template_select_name = "biomarker_gf", template_select_version = "1.0")
    session$setInputs(template_select_next = 1)
    read_outputs(session, "tmpl_vocab_gf_detail_count")
  })
})

test_that("a checked document renders its workspace, messages and downloads", {
  local_packaged_library()

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_file_input("clinical_dta.yaml"))
    session$setInputs(up_1_1 = app_file_input("clinical_data.csv"))
    session$setInputs(check_all = 1)

    read_outputs(
      session,
      "main", "edit_gate", "dataset_nav_ui", "workspace_header", "summary_metrics",
      "dataset_status_line", "dataset_detail", "dataset_hint", "loaded_files",
      "floating_msgs", "msgs_dock_dl", "msgs_dock_meta", "msgs",
      "dl_msgs_csv", "dl_msgs_tsv", "dl_msgs_xlsx", "dl_msgs_html",
      "dl_yaml", "dl_ds_yaml", "dl_docx",
      "validation_report_ui", "dl_validation_summary",
      "metadata_editor", "agreement_sections", "receiver_contacts",
      "supplier_contacts", "receiver_affiliation", "supplier_affiliation",
      "yaml_edit_hint", "export_filename_preview"
    )

    session$setInputs(export_modal_open = 1, export_format = "word", export_word_mode = "builtin")
    session$setInputs(export_do = 1)
    read_outputs(session, "export_trigger_download")
  })
})

test_that("the editors and their refusal messages render", {
  local_packaged_library()

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_file_input("clinical_dta.yaml"))
    unlock_editing(session)
    read_outputs(session, "add_dataset_ui", "yaml_edit_actions")

    session$setInputs(add_dataset_open = 1)
    read_outputs(session, "add_ds_body")
    session$setInputs(add_ds_id = "", add_ds_type = "tabular", add_ds_save = 1)
    read_outputs(session, "add_ds_msg")

    session$setInputs(create_new_version = 2)
    session$setInputs(new_version_value = "", new_version_confirm = 2)
    read_outputs(session, "new_version_msg")
    session$setInputs(create_new_document = 1)
    session$setInputs(new_document_version = "", create_new_document_confirm = 1)
    read_outputs(session, "new_document_msg")

    session$setInputs(edit_meta = 1)
    read_outputs(session, "meta_modal_body")
    session$setInputs(meta_id = "", meta_save = 1)
    read_outputs(session, "meta_editor_msg")

    session$setInputs(edit_files = 1)
    read_outputs(session, "file_modal_body", "file_tbl")
    session$setInputs(file_add = 1)
    session$setInputs(file_filename = "", file_save = 1)
    read_outputs(session, "file_editor_msg")

    session$setInputs(edit_cols = 1)
    read_outputs(session, "col_modal_body", "col_tbl")
    session$setInputs(col_add = 1)
    session$setInputs(col_id = "GFTEST", col_values = "")
    session$elapse(600)
    read_outputs(session, "col_vocab_hint")
    session$setInputs(col_vocab_open = 1)
    session$setInputs(col_vocab_ref = "gf_test@1.0")
    read_outputs(session, "col_vocab_terms")
    session$setInputs(col_vocab_cancel = 1)
    session$setInputs(col_id = "", col_save = 1)
    read_outputs(session, "col_editor_msg")

    session$setInputs(edit_rules = 1)
    read_outputs(session, "rule_modal_body", "rule_tbl")
    session$setInputs(rule_add = 1)
    session$setInputs(rule_id = "", rule_save = 1)
    read_outputs(session, "rule_editor_msg")

    session$setInputs(raw_yaml_editor = "a: [", apply_yaml = 1)
    read_outputs(session, "yaml_validation_msg")
  })
})

test_that("containers, deliveries and file name conflicts render", {
  local_packaged_library()
  # Two containers, and two patterns that both take `ae.csv`: a conflict in the
  # specification and a question when such a file is delivered.
  spec <- withr::local_tempfile(fileext = ".yaml")
  dataset <- function(id, pattern) {
    c(
      paste0("  - id: ", id), "    type: tabular",
      paste0("    files: {filename: \"", pattern, "\", type: csv, pattern: true}"),
      "    columns:", "      - {id: USUBJID, type: SAS Char}"
    )
  }
  writeLines(c(
    "metadata:", "  title: Output coverage", "  version: \"1\"",
    "containers:",
    "  - {id: dlv, filename: delivery.zip, default: true}",
    "  - {id: two, filename: two.zip}",
    "datasets:",
    dataset("ae", "^a.*[.]csv$"), dataset("dm", "^.*e[.]csv$")
  ), spec)
  delivered <- file.path(withr::local_tempdir(), "ae.csv")
  writeLines(c("USUBJID", "S-001"), delivered)

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_upload_value(spec, "spec.yaml"))
    read_outputs(
      session,
      "delivery_zone", "delivery_block", "delivery_panel", "metadata_containers",
      "spec_check", "dataset_conflict_warning"
    )

    session$setInputs(delivery_files = app_upload_value(delivered, "ae.csv"))
    session$setInputs(amb_load = 1)
    read_outputs(session, "amb_error")
    session$setInputs(amb_cancel = 1)
    # The container form compares a file name with the last delivery's archives.
    archive <- cont_zip(list("a1.csv" = "USUBJID\nS-001\n"), name = "delivery.zip")
    session$setInputs(delivery_files = app_upload_value(archive, "delivery.zip"))

    unlock_editing(session)
    session$setInputs(edit_files = 1)
    read_outputs(session, "file_conflict_warning")

    session$setInputs(open_containers = 1)
    read_outputs(session, "ctr_modal_body", "ctr_modal_footer")
    session$setInputs(ctr_add = 1)
    session$setInputs(ctr_filename = "", ctr_description = "", ctr_default = FALSE, ctr_save = 1)
    read_outputs(session, "ctr_msg")
    session$setInputs(ctr_filename = "three.zip", ctr_default = TRUE)
    read_outputs(session, "ctr_default_warning", "ctr_match")
  })
})

test_that("the matrix layout editor and its refusal message render", {
  local_packaged_library()

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_file_input("matrix_dta.yaml"))
    unlock_editing(session)
    session$setInputs(edit_matrix = 1)
    read_outputs(session, "mx_modal_body")
    session$setInputs(mx_row_key = "GENE_ID", mx_n_rows_min = 10, mx_n_rows_max = 3, mx_save = 1)
    read_outputs(session, "mx_msg_ui")
  })
})

test_that("every output of the app is read by a test above or listed as not read", {
  ids <- app_output_ids()
  expect_setequal(ids$computed, names(computed_ids))
  expect_setequal(
    c(ls(seen), names(not_read)),
    c(ids$literal, unlist(computed_ids, use.names = FALSE))
  )
  expect_length(intersect(ls(seen), names(not_read)), 0L)
})
