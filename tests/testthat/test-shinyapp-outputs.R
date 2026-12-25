# Every output of the app is read here in a state where it has something to
# show. testServer() runs a render body only when a test reads the output, so an
# output no test reads can crash in every browser session while the suite stays
# green.
#
# The list of outputs comes from two places: what the running server registered,
# taken from the testServer() session at every read, so that a computed id is
# listed under its real name, and every literal id in an `output$<id> <-` or a
# `delivery_flag("<id>", ...)` call in the app's code, which also finds a
# registration that no test here reaches. The last test
# compares the two with what was read: a new output fails it until it is read
# here or named in `not_read` with its reason. A new place that computes an id
# fails it too, until it is added to `computed_sites`. The tests share `seen`
# and `registered`, so the file is run as a whole.

skip_if_not_installed("shiny")
skip_if_not_installed("bslib")
skip_if_not_installed("DT")
skip_if_not_installed("shinyjs")
skip_if_not_installed("writexl")

# Outputs deliberately not read, each with the reason: none today.
not_read <- character(0)

# The places in the app that compute an output id, as they are written there.
computed_sites <- c("id", "paste0(iid, \"_count\")")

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
    # delivery_flag(id, flag) registers output[[id]].
    if (is.call(e) && identical(e[[1L]], as.name("delivery_flag"))) {
      if (is.character(e[[2L]])) {
        literal <<- c(literal, e[[2L]])
      } else {
        computed <<- c(computed, deparse1(e[[2L]]))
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
  list(literal = unique(literal), computed = computed)
}

seen <- new.env(parent = emptyenv())
registered <- new.env(parent = emptyenv())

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
  # Shiny keeps no public list of a session's outputs.
  for (id in names(session$.__enclos_env__$private$outs)) registered[[id]] <- TRUE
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

# The first sheet of an xlsx file as a character table, a blank cell as "".
sheet_table <- function(path) {
  dir <- withr::local_tempdir()
  utils::unzip(path, exdir = dir)
  nodes <- function(member, name) {
    xml2::xml_find_all(
      xml2::read_xml(file.path(dir, "xl", member)), paste0("//*[local-name()='", name, "']")
    )
  }
  strings <- xml2::xml_text(nodes("sharedStrings.xml", "si"))
  rows <- lapply(nodes("worksheets/sheet1.xml", "row"), function(row) {
    cells <- xml2::xml_children(row)
    value <- xml2::xml_text(cells)
    shared <- xml2::xml_attr(cells, "t") %in% "s"
    value[shared] <- strings[as.integer(value[shared]) + 1L]
    stats::setNames(value, sub("[0-9]+$", "", xml2::xml_attr(cells, "r")))
  })
  columns <- lapply(names(rows[[1L]]), function(at) {
    vapply(rows[-1L], function(row) if (at %in% names(row)) row[[at]] else "", "")
  })
  as.data.frame(stats::setNames(columns, rows[[1L]]))
}

# The text of every element `xpath` finds in one member of a zipped document.
zipped_text <- function(path, member, xpath) {
  dir <- withr::local_tempdir()
  utils::unzip(path, files = member, exdir = dir)
  xml2::xml_text(xml2::xml_find_all(xml2::read_xml(file.path(dir, member)), xpath))
}

test_that("the downloads keep every dataset's entries and say where a column finding is", {
  local_packaged_library()
  spec <- withr::local_tempfile(fileext = ".yaml")
  writeLines(c(
    "metadata: {title: Two datasets, version: \"1\"}",
    "datasets:",
    "  - id: people",
    "    type: tabular",
    "    files: {filename: \"people.*[.]csv\", type: csv, pattern: true}",
    "    columns:",
    "      - {id: ID, type: SAS Char, nullable: false}",
    "      - {id: AGE, type: SAS Num, label: Age in years}",
    "      - {id: SEX, type: SAS Char, values: [F, M], description: Sex as reported}",
    "    rules:",
    "      - {id: adults, type: col_range, columns: AGE, min: 18, max: 65}",
    "  - id: visits",
    "    type: tabular",
    "    files: {filename: \"visits.csv\", type: csv}",
    "    columns:",
    "      - {id: VISIT, type: SAS Char, label: Visit code}",
    "      - {id: DAY, type: SAS Num}",
    "    rules:",
    "      - {id: first_month, type: col_range, columns: DAY, min: 1, max: 30}"
  ), spec)
  # Data row 2 lacks the required ID, data row 3 holds a SEX that is not allowed.
  data <- file.path(withr::local_tempdir(), "people_batch.csv")
  writeLines(c("ID,AGE,SEX", "S1,30,F", ",40,M", "S3,50,X"), data)

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_upload_value(spec, "spec.yaml"))
    session$setInputs(up_1_1 = app_upload_value(data, "people_batch.csv"))
    session$setInputs(check_all = 1)
    written <- function(id) {
      read_outputs(session, id)
      session$getOutput(id)
    }

    table <- utils::read.csv(written("dl_msgs_csv"), colClasses = "character")
    expect_identical(
      as.list(table[order(table$Row), c("Dataset", "Table", "Row", "Column")]),
      list(
        Dataset = c("people", "people"), Table = c("people_batch", "people_batch"),
        Row = c("2", "3"), Column = c("ID", "SEX")
      )
    )
    # The schema's words: a missing text is no string, X is no permitted value.
    expect_match(table$Message[order(table$Row)][1], "must be string", fixed = TRUE)
    expect_match(table$Message[order(table$Row)][2], "allowed values", fixed = TRUE)

    input <- yaml::yaml.load_file(spec)$datasets
    whole <- yaml::yaml.load_file(written("dl_yaml"))$datasets
    expect_length(whole, 2L)
    for (i in 1:2) {
      for (part in c("columns", "rules")) {
        expect_length(whole[[i]][[part]], length(input[[i]][[part]]))
        # Every key the input states, with its value.
        for (j in seq_along(input[[i]][[part]])) {
          stated <- input[[i]][[part]][[j]]
          expect_equal(whole[[i]][[part]][[j]][names(stated)], stated)
        }
      }
    }
  })
})

test_that("every download holds what the document and its data hold", {
  local_packaged_library()
  input_spec <- yaml::yaml.load_file(app_fixture_path("clinical_dta.yaml"))
  title <- input_spec$metadata$title
  column_ids <- vapply(input_spec$datasets[[1]]$columns, `[[`, "", "id")
  # Every dataset's column or rule ids, as the YAML lists them.
  ids <- function(spec, what) {
    lapply(spec$datasets, function(d) vapply(d[[what]], `[[`, "", "id"))
  }
  # The planted data breaks every rule of the dataset but this one, which only
  # asks that a subject with a visit has a status.
  broken <- setdiff(ids(input_spec, "rules")[[1L]], "group_condition_pass_example")

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_file_input("clinical_dta.yaml"))
    # test-clinical-error-fixtures.R pins this pair: seven rule failures.
    session$setInputs(up_1_1 = app_file_input("clinical_data_error_rules.csv"))
    session$setInputs(check_all = 1)
    written <- function(id) {
      read_outputs(session, id)
      session$getOutput(id)
    }

    for (table in list(
      utils::read.csv(written("dl_msgs_csv"), colClasses = "character"),
      utils::read.delim(written("dl_msgs_tsv"), colClasses = "character"),
      sheet_table(written("dl_msgs_xlsx"))
    )) {
      expect_identical(table$Dataset, rep("clinical_data", 7L))
      expect_identical(table$Source, rep("rule", 7L))
      expect_setequal(table$Rule, broken)
      # Each message is the one of the rule beside it, and says it was broken.
      for (i in seq_len(nrow(table))) {
        expect_match(table$Message[i], paste0("'", table$Rule[i], "'"), fixed = TRUE)
        expect_match(table$Message[i], "violat")
      }
      # The range rule names the column and the bounds the YAML gives it.
      range_message <- table$Message[table$Rule == "rule_range_example"]
      expect_match(range_message, "AGE", fixed = TRUE)
      expect_match(range_message, "[18, 65]", fixed = TRUE)
    }

    report <- xml2::read_html(written("dl_msgs_html"))
    expect_length(xml2::xml_find_all(report, "//tr[contains(@class, 'msg-row')]"), 7L)
    expect_identical(
      xml2::xml_text(xml2::xml_find_first(report, "//div[@class='report-subtitle']")), title
    )

    whole <- yaml::yaml.load_file(written("dl_yaml"))
    expect_identical(whole$metadata$title, title)
    expect_identical(vapply(whole$datasets, `[[`, "", "id"), "clinical_data")
    expect_identical(ids(whole, "columns"), ids(input_spec, "columns"))
    expect_identical(ids(whole, "rules"), ids(input_spec, "rules"))
    one <- yaml::yaml.load_file(written("dl_ds_yaml"))
    expect_identical(one$id, "clinical_data")
    expect_identical(vapply(one$columns, `[[`, "", "id"), column_ids)

    summary_text <- xml2::xml_text(xml2::read_html(written("dl_validation_summary")))
    expect_match(summary_text, title, fixed = TRUE)
    expect_match(summary_text, "clinical_data", fixed = TRUE)
    expect_match(summary_text, "Failed", fixed = TRUE)

    in_word <- function(path) {
      paste(zipped_text(path, "word/document.xml", "//w:p"), collapse = "\n")
    }
    session$setInputs(export_modal_open = 1, export_format = "word", export_word_mode = "builtin")
    session$setInputs(export_do = 1)
    for (id in c("dl_docx", "export_trigger_download")) {
      text <- in_word(written(id))
      expect_match(text, title, fixed = TRUE)
      for (column in column_ids) expect_match(text, column, fixed = TRUE)
    }
  })
})

test_that("every output of the app is read by a test above or listed as not read", {
  parsed <- app_output_ids()
  # Not de-duplicated: a second place written like a first one counts too.
  expect_identical(
    sort(parsed$computed, method = "radix"), sort(computed_sites, method = "radix")
  )
  expect_setequal(c(ls(seen), names(not_read)), union(ls(registered), parsed$literal))
  expect_length(intersect(ls(seen), names(not_read)), 0L)
})

test_that("the message downloads keep a line break inside a value as it was delivered", {
  local_packaged_library()
  spec <- withr::local_tempfile(fileext = ".yaml")
  writeLines(c(
    "metadata: {title: Line breaks, version: \"1\"}",
    "datasets:",
    "  - id: people",
    "    type: tabular",
    "    files: {filename: \"people.csv\", type: csv}",
    "    columns:",
    "      - {id: ID, type: SAS Char}",
    "      - {id: AGE, type: SAS Num}"
  ), spec)
  data <- file.path(withr::local_tempdir(), "people.csv")
  writeBin(charToRaw("ID,AGE\nS1,\"4\nyears\"\n"), data)

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_upload_value(spec, "spec.yaml"))
    session$setInputs(up_1_1 = app_upload_value(data, "people.csv"))
    session$setInputs(check_all = 1)
    for (id in c("dl_msgs_csv", "dl_msgs_tsv")) {
      read_outputs(session, id)
      path <- session$getOutput(id)
      text <- rawToChar(readBin(path, "raw", file.size(path)))
      expect_true(grepl("4\nyears", text, fixed = TRUE), info = id)
      expect_false(grepl("4\r", text, fixed = TRUE), info = id)
    }
  })
})
