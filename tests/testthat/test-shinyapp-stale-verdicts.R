# A verdict on screen belongs to the data and the specification on screen.
#
# A table's values are converted as its file is read, so a specification edit
# that changes how a file is read has to read it again; a session restore, a
# failed check and a file that is gone must not leave an earlier verdict behind.

skip_if_not_installed("shiny")
skip_if_not_installed("bslib")
skip_if_not_installed("DT")
skip_if_not_installed("shinyjs")

stale_clean_session <- function() {
  unlink(
    list.files(tempdir(), pattern = "^dtatools_app_session", full.names = TRUE),
    recursive = TRUE, force = TRUE
  )
}

stale_loaded <- quote({
  session$setInputs(dta_client_id = strrep("7", 32))
  session$setInputs(dta_file = app_file_input("clinical_dta.yaml"))
  session$setInputs(up_1_1 = app_file_input("clinical_data.csv"))
  session$setInputs(check_all = 1)
  testthat::expect_equal(unname(rv$status[["clinical_data"]]), "pass")
})

# Save HEIGHT (SAS Num, no rule names it) as SAS Char through the column form.
# The delivered heights are numbers written as text, none of them empty, so a
# file read under the new specification has nothing to report.
stale_height_to_char <- quote({
  unlock_editing(session)
  session$setInputs(edit_cols = 1)
  ids <- app_fn("dta_column_ids")(rv$dta, "clinical_data")
  session$setInputs(col_edit_click = match("HEIGHT", ids))
  session$setInputs(
    col_id = "HEIGHT", col_label = "Height (cm)", col_backend = "SAS",
    col_type = "Char", col_format = "", col_length = "",
    col_nullable = FALSE, col_values = "", col_pattern = "",
    col_desc = "Height in centimeters"
  )
  session$setInputs(col_save = 1)
})

stale_type <- function(dta, column) {
  dta@datasets[["clinical_data"]]@tables[["clinical_data"]]$schema$
    GetFieldByName(column)$type$ToString()
}

test_that("a column type edit reads the loaded file again under the new type", {
  stale_clean_session()

  shiny::testServer(app_server_dir(), {
    eval(stale_loaded)
    expect_equal(stale_type(rv$dta, "HEIGHT"), "double")

    eval(stale_height_to_char)

    expect_null(rv$col_msg)
    expect_equal(stale_type(rv$dta, "HEIGHT"), "string")
    expect_equal(unname(rv$status[["clinical_data"]]), "pass")
  })
})

test_that("applying raw YAML with another column type reads the file again", {
  stale_clean_session()

  shiny::testServer(app_server_dir(), {
    eval(stale_loaded)
    unlock_editing(session)

    edited <- app_fn("dta_set_column")(
      rv$dta, "clinical_data",
      id = "HEIGHT", label = "Height (cm)", backend = "SAS", type = "Char",
      nullable = FALSE, description = "Height in centimeters"
    )
    expect_true(edited$ok)
    session$setInputs(raw_yaml_editor = app_fn("dta_to_yaml_text")(edited$value)$value)
    session$setInputs(apply_yaml = 1)

    expect_true(rv$yaml_msg$ok)
    expect_equal(stale_type(rv$dta, "HEIGHT"), "string")
    expect_equal(unname(rv$status[["clinical_data"]]), "pass")
  })
})

test_that("a table that cannot be read again under a changed type is unloaded", {
  stale_clean_session()

  shiny::testServer(app_server_dir(), {
    eval(stale_loaded)
    unlink(rv$uploads[["clinical_data||1"]][[1]]$path)

    eval(stale_height_to_char)

    expect_length(rv$dta@datasets[["clinical_data"]]@tables, 0)
    expect_equal(unname(rv$status[["clinical_data"]]), "nodata")
    expect_length(rv$uploads[["clinical_data||1"]], 0)
    expect_equal(rv$load_errors$table, "clinical_data")
    expect_match(rv$load_errors$message, "no longer kept", fixed = TRUE)
  })
})

test_that("an edit that does not change how a file is read keeps the table", {
  stale_clean_session()

  shiny::testServer(app_server_dir(), {
    eval(stale_loaded)
    before <- rv$dta@datasets[["clinical_data"]]@tables[["clinical_data"]]
    unlink(rv$uploads[["clinical_data||1"]][[1]]$path)

    unlock_editing(session)
    session$setInputs(edit_cols = 1)
    ids <- app_fn("dta_column_ids")(rv$dta, "clinical_data")
    session$setInputs(col_edit_click = match("HEIGHT", ids))
    session$setInputs(
      col_id = "HEIGHT", col_label = "Standing height", col_backend = "SAS",
      col_type = "Num", col_format = "", col_length = "",
      col_nullable = FALSE, col_values = "", col_pattern = "",
      col_desc = "Height in centimeters"
    )
    session$setInputs(col_save = 1)

    expect_null(rv$col_msg)
    expect_identical(rv$dta@datasets[["clinical_data"]]@tables[["clinical_data"]], before)
    expect_equal(unname(rv$status[["clinical_data"]]), "pass")
  })
})

test_that("reading a file again keeps the record of how it arrived", {
  path <- app_fixture_path("clinical_data.csv")
  loaded <- app_fn("dta_load_file")(
    app_fixture_dta(), "clinical_data", path, 1L,
    name = "clinical_data"
  )
  expect_true(loaded$ok)
  dta <- loaded$value
  arrived <- list(
    file = "clinical_data.csv", container = "drop.zip", via = "delivery",
    handler = 1L
  )
  ds <- dta@datasets[["clinical_data"]]
  ds@provenance[["clinical_data"]] <- arrived
  dta@datasets[["clinical_data"]] <- ds

  again <- app_fn("dta_reread")(
    dta, "clinical_data",
    list(path = path, table = "clinical_data", file = "clinical_data.csv"), 1L
  )

  expect_true(again$ok)
  expect_identical(again$value@datasets[["clinical_data"]]@provenance[["clinical_data"]], arrived)
})

test_that("a check that fails leaves no verdict from an earlier check", {
  stale_clean_session()
  on.exit(stale_clean_session(), add = TRUE)

  shiny::testServer(app_server_dir(), {
    eval(stale_loaded)
    # The check fails as a whole.
    server_env <- environment(yaml_or_notify)
    assign("dta_check", function(dta, dataset = NULL) list(ok = FALSE, error = "boom"), envir = server_env)

    session$setInputs(check_all = 2)
    rm("dta_check", envir = server_env)

    expect_equal(unname(rv$status[["clinical_data"]]), "pending")
    expect_length(rv$dta@datasets[["clinical_data"]]@validation_index, 0)
  })
})

clinical_counts <- function(dta) {
  s <- DTAtools::validation_status(dta@datasets[["clinical_data"]])
  c(columnspec = s$n_columnspec_errors, import = s$n_import_errors)
}

test_that("a restored streamed table keeps its types and is checked again", {
  stale_clean_session()
  on.exit(stale_clean_session(), add = TRUE)
  # Every file is streamed from disk at this threshold.
  withr::local_options(DTAtools.stream_threshold = 0)
  # One AGE that is no number: one import error, and one column error for the
  # required value that is then missing.
  lines <- readLines(app_fixture_path("clinical_data.csv"))
  lines[2] <- sub(",55,", ",abc,", lines[2], fixed = TRUE)
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(lines, path)

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_client_id = strrep("7", 32))
    session$setInputs(dta_file = app_file_input("clinical_dta.yaml"))
    session$setInputs(up_1_1 = app_upload_value(path, "clinical_data.csv"))
    session$setInputs(check_all = 1)
    expect_equal(clinical_counts(rv$dta), c(columnspec = 1L, import = 1L))

    session$setInputs(restore_session = 1)

    expect_true(inherits(
      rv$dta@datasets[["clinical_data"]]@tables[["clinical_data"]], "Dataset"
    ))
    expect_equal(unname(rv$status[["clinical_data"]]), "fail")
    expect_equal(clinical_counts(rv$dta), c(columnspec = 1L, import = 1L))
  })
})

test_that("a restored streamed table has the verdict of the rows it shows", {
  stale_clean_session()
  on.exit(stale_clean_session(), add = TRUE)
  withr::local_options(DTAtools.stream_threshold = 0)

  shiny::testServer(app_server_dir(), {
    eval(stale_loaded)
    # The file is rewritten after the autosave copied its rows, and checked:
    # the verdict is now that of rows the copy does not hold.
    path <- rv$uploads[["clinical_data||1"]][[1]]$path
    lines <- readLines(path)
    lines[2] <- sub(",55,", ",abc,", lines[2], fixed = TRUE)
    writeLines(lines, path)
    session$setInputs(check_all = 2)
    expect_equal(unname(rv$status[["clinical_data"]]), "fail")

    session$setInputs(restore_session = 1)

    # Which rows the autosave holds depends on whether check() took the new
    # file up; either way the verdict must be theirs.
    age <- as.data.frame(rv$dta@datasets[["clinical_data"]]@tables[["clinical_data"]])$AGE[[1]]
    expect_true(age %in% c("55", "abc"))
    expect_equal(unname(rv$status[["clinical_data"]]), if (age == "55") "pass" else "fail")
  })
})

test_that("restore does not bring back a streamed matrix table", {
  stale_clean_session()
  on.exit(stale_clean_session(), add = TRUE)
  withr::local_options(DTAtools.stream_threshold = 0)

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_client_id = strrep("7", 32))
    session$setInputs(dta_file = app_file_input("matrix_dta.yaml"))
    session$setInputs(up_1_1 = app_file_input("matrix_gene_counts.tsv"))
    session$setInputs(check_all = 1)
    expect_equal(unname(rv$status[["gene_counts"]]), "pass")

    session$setInputs(restore_session = 1)

    expect_length(rv$dta@datasets[["gene_counts"]]@tables, 0)
    expect_equal(unname(rv$status[["gene_counts"]]), "pending")
    expect_length(rv$uploads[["gene_counts||1"]], 0)
    # No result is left for a report or an export to show.
    expect_length(rv$dta@datasets[["gene_counts"]]@validation_index, 0)
    expect_length(rv$dta@datasets[["gene_counts"]]@validation_store, 0)
  })
})

test_that("a restored streamed table outlives the autosave it came from", {
  stale_clean_session()
  on.exit(stale_clean_session(), add = TRUE)
  withr::local_options(DTAtools.stream_threshold = 0)
  ages <- function(dta) {
    as.data.frame(dta@datasets[["clinical_data"]]@tables[["clinical_data"]])$AGE[1:2]
  }

  shiny::testServer(app_server_dir(), {
    eval(stale_loaded)
    saved <- ages(rv$dta)
    session$setInputs(restore_session = 1)

    # What "Start over" in a second tab does to the shared autosave.
    session_tables()$clear()
    session$setInputs(check_all = 2)
    expect_equal(unname(rv$status[["clinical_data"]]), "pass")
    expect_identical(ages(rv$dta), saved)

    # The check saved the session again, from the restored table.
    session$setInputs(restore_session = 2)
    expect_equal(unname(rv$status[["clinical_data"]]), "pass")
    expect_identical(ages(rv$dta), saved)
  })
})

stale_file_loaded <- quote({
  session$setInputs(dta_client_id = strrep("7", 32))
  session$setInputs(dta_file = app_file_input("clinical_dta_with_file_dataset.yaml"))
  session$setInputs(up_2_1 = app_file_input("clinical_data2.csv.gz"))
  session$setInputs(check_all = 1)
  testthat::expect_equal(unname(rv$status[["raw_export"]]), "pass")
})

test_that("restore unloads a file dataset's file that is gone", {
  stale_clean_session()
  on.exit(stale_clean_session(), add = TRUE)

  shiny::testServer(app_server_dir(), {
    eval(stale_file_loaded)
    unlink(rv$uploads[["raw_export||1"]][[1]]$path)

    session$setInputs(restore_session = 1)

    expect_length(rv$dta@datasets[["raw_export"]]@file_paths, 0)
    expect_equal(unname(rv$status[["raw_export"]]), "pending")
    expect_length(rv$uploads[["raw_export||1"]], 0)
  })
})

test_that("restore checks a file dataset's file again if it changed", {
  stale_clean_session()
  on.exit(stale_clean_session(), add = TRUE)

  shiny::testServer(app_server_dir(), {
    eval(stale_file_loaded)
    # Emptied since it was checked: an empty file fails a file dataset.
    file.create(rv$uploads[["raw_export||1"]][[1]]$path)

    session$setInputs(restore_session = 1)

    expect_equal(unname(rv$status[["raw_export"]]), "fail")
  })
})

test_that("a restored result is checked again, not shown as it was saved", {
  stale_clean_session()
  on.exit(stale_clean_session(), add = TRUE)

  shiny::testServer(app_server_dir(), {
    eval(stale_loaded)
    session$setInputs(restore_session = 1)
    expect_equal(unname(rv$status[["clinical_data"]]), "pass")

    # The autosave's table file changes on disk: the saved "pass" was reached
    # on other rows. AGE is required, so a missing one fails.
    file <- list.files(attr(session_tables(), "dir"), full.names = TRUE)
    rows <- as.data.frame(arrow::read_ipc_file(file, mmap = FALSE))
    rows$AGE[[1]] <- NA
    arrow::write_ipc_file(arrow::as_arrow_table(rows), file)
    session$setInputs(restore_session = 2)

    shown <- as.data.frame(rv$dta@datasets[["clinical_data"]]@tables[["clinical_data"]])
    expect_true(is.na(shown$AGE[[1]]))
    expect_equal(unname(rv$status[["clinical_data"]]), "fail")
  })
})

test_that("a pass the autosave claims without a result is not shown", {
  stale_clean_session()
  on.exit(stale_clean_session(), add = TRUE)

  shiny::testServer(app_server_dir(), {
    eval(stale_file_loaded)
    # clinical_data has nothing loaded, so it has no result to check again.
    saved <- session_file()
    snapshot <- readRDS(saved)
    snapshot$status[["clinical_data"]] <- "pass"
    saveRDS(snapshot, saved)

    session$setInputs(restore_session = 1)

    expect_equal(unname(rv$status[["clinical_data"]]), "pending")
    expect_equal(unname(rv$status[["raw_export"]]), "pass")
  })
})

test_that("a restored table keeps the import errors it was loaded with", {
  stale_clean_session()
  on.exit(stale_clean_session(), add = TRUE)
  dir <- withr::local_tempdir()
  spec <- file.path(dir, "spec.yaml")
  writeLines(c(
    "metadata:", "  title: Import", '  version: "1.0"', "datasets:",
    "  - id: dm", "    type: tabular",
    '    files: {filename: "dm.csv", type: csv}',
    "    columns:", "      - {id: ID, type: SAS Char}",
    "      - {id: V, type: SAS Num, nullable: true}"
  ), spec)
  # One V is no number. The column may be empty, so only the import says so.
  data <- file.path(dir, "dm.csv")
  writeLines(c("ID,V", "A,x", "B,2"), data)

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_client_id = strrep("7", 32))
    session$setInputs(dta_file = app_upload_value(spec, "spec.yaml"))
    session$setInputs(up_1_1 = app_upload_value(data, "dm.csv"))
    session$setInputs(check_all = 1)
    errors <- function() DTAtools::validation_status(rv$dta@datasets[["dm"]])$n_import_errors
    expect_equal(errors(), 1L)

    session$setInputs(restore_session = 1)

    expect_equal(unname(rv$status[["dm"]]), "fail")
    expect_equal(errors(), 1L)
  })
})

test_that("a pass carried over to re-applied raw YAML is one validation_status() gives", {
  stale_clean_session()
  on.exit(stale_clean_session(), add = TRUE)

  for (case in list(
    list(spec = "clinical_dta.yaml", data = c(up_1_1 = "clinical_data.csv"), ds = "clinical_data"),
    list(spec = "matrix_dta.yaml", data = c(up_1_1 = "matrix_gene_counts.tsv"), ds = "gene_counts"),
    list(
      spec = "clinical_dta_with_file_dataset.yaml",
      data = c(up_2_1 = "clinical_data2.csv.gz"), ds = "raw_export"
    )
  )) {
    shiny::testServer(app_server_dir(), {
      session$setInputs(dta_file = app_file_input(case$spec))
      do.call(session$setInputs, stats::setNames(list(app_file_input(case$data[[1]])), names(case$data)))
      session$setInputs(check_all = 1)
      unlock_editing(session)

      # The result is carried onto the datasets parsed anew, not reached again.
      text <- app_fn("dta_to_yaml_text")(rv$dta)$value
      session$setInputs(raw_yaml_editor = sub("title:", "title: Again", text, fixed = TRUE))
      session$setInputs(apply_yaml = 1)

      expect_equal(unname(rv$status[[case$ds]]), "pass")
      expect_equal(DTAtools::validation_status(rv$dta@datasets[[case$ds]])$status, "validated")
    })
  }
})

test_that("an unchanged matrix table keeps its result over a restore", {
  stale_clean_session()
  on.exit(stale_clean_session(), add = TRUE)

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_client_id = strrep("7", 32))
    session$setInputs(dta_file = app_file_input("matrix_dta.yaml"))
    session$setInputs(up_1_1 = app_file_input("matrix_gene_counts.tsv"))
    session$setInputs(check_all = 1)

    session$setInputs(restore_session = 1)

    expect_length(rv$dta@datasets[["gene_counts"]]@tables, 1)
    expect_equal(unname(rv$status[["gene_counts"]]), "pass")
  })
})

test_that("the summary does not report a pass for a file that changed since the check", {
  stale_clean_session()
  on.exit(stale_clean_session(), add = TRUE)

  shiny::testServer(app_server_dir(), {
    eval(stale_file_loaded)
    expect_match(validation_report_html(), "1 passed, 0 failed", fixed = TRUE)

    file.create(rv$uploads[["raw_export||1"]][[1]]$path)

    expect_match(validation_report_html(), "0 passed, 0 failed", fixed = TRUE)
    expect_match(validation_report_html(), "1 not validated", fixed = TRUE)
  })
})

test_that("a bound changed in its eighth digit through raw YAML drops the verdict", {
  stale_clean_session()
  dir <- withr::local_tempdir()
  spec <- function(max) {
    c(
      "metadata:", "  title: Bound", '  version: "1.0"', "datasets:",
      "  - id: dm", "    type: tabular",
      '    files: {filename: "dm.csv", type: csv}',
      "    columns:", "      - {id: V, type: SAS Num}",
      "    rules:",
      sprintf("      - {id: v_range, type: col_range, columns: V, min: 0, max: %s}", max)
    )
  }
  yaml_path <- file.path(dir, "spec.yaml")
  writeLines(spec("0.12345672"), yaml_path)
  data <- file.path(dir, "dm.csv")
  # The value is the old upper bound, so it is above the new one.
  writeLines(c("V", "0.12345672"), data)

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_upload_value(yaml_path, "spec.yaml"))
    session$setInputs(up_1_1 = app_upload_value(data, "dm.csv"))
    session$setInputs(check_all = 1)
    testthat::expect_equal(unname(rv$status[["dm"]]), "pass")
    unlock_editing(session)

    session$setInputs(raw_yaml_editor = paste(spec("0.12345671"), collapse = "\n"))
    session$setInputs(apply_yaml = 1)

    expect_true(rv$yaml_msg$ok)
    expect_equal(unname(rv$status[["dm"]]), "fail")
  })
})

# Two file datasets: "raw" requires a.txt and b.txt (b.txt inside `container`,
# where one is given), "raw2" requires c.txt.
stale_two_files <- function(container = NULL, envir = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".yaml", .local_envir = envir)
  entry <- function(name) {
    c(paste0("      - filename: ", name), "        type: any", "        extensions: txt")
  }
  dataset <- function(id) c(paste0("  - id: ", id), "    type: file", "    files:")
  writeLines(c(
    "metadata:", "  title: Two", '  version: "1.0"', "datasets:",
    dataset("raw"), entry("a.txt"), entry("b.txt"),
    if (!is.null(container)) paste0("        container: ", container),
    dataset("raw2"), entry("c.txt")
  ), path)
  path
}
stale_txt <- function(name, envir = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".txt", .local_envir = envir)
  writeLines("content", path)
  app_upload_value(path, name)
}
stale_two_loaded <- quote({
  session$setInputs(dta_client_id = strrep("7", 32))
  session$setInputs(dta_file = app_upload_value(spec, "two.yaml"))
  session$setInputs(up_1_1 = stale_txt("a.txt"))
  session$setInputs(up_1_2 = stale_txt("b.txt"))
  session$setInputs(up_2_1 = stale_txt("c.txt"))
  session$setInputs(check_all = 1)
})

test_that("removing a file drops the verdict, and checking another dataset does not bring it back", {
  stale_clean_session()
  on.exit(stale_clean_session(), add = TRUE)
  spec <- stale_two_files()

  shiny::testServer(app_server_dir(), {
    eval(stale_two_loaded)
    expect_equal(unname(rv$status[c("raw", "raw2")]), c("pass", "pass"))

    do_remove_file("raw", 2L, rv$uploads[["raw||2"]][[1]]$table)
    expect_length(rv$dta@datasets[["raw"]]@validation_index, 0)
    rv$active <- "raw2"
    session$setInputs(check_one = 1)

    expect_equal(unname(rv$status[c("raw", "raw2")]), c("pending", "pass"))
  })
})

test_that("Replace does not undo what was loaded while its dialog was open", {
  stale_clean_session()
  on.exit(stale_clean_session(), add = TRUE)
  spec <- stale_two_files()

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_client_id = strrep("7", 32))
    session$setInputs(dta_file = app_upload_value(spec, "two.yaml"))
    session$setInputs(up_1_1 = stale_txt("a.txt"))
    session$setInputs(delivery_files = stale_txt("a.txt"))
    expect_false(is.null(rv$pending_upload$delivery))

    session$setInputs(up_2_1 = stale_txt("c.txt"))
    session$setInputs(confirm_overwrite = 1)

    # The file that landed is still bound, not only listed.
    expect_length(rv$dta@datasets[["raw2"]]@file_paths, 1)
    expect_length(rv$uploads[["raw2||1"]], 1)
  })
})

test_that("renaming a container checks a file dataset again", {
  stale_clean_session()
  on.exit(stale_clean_session(), add = TRUE)
  spec <- stale_two_files(container = "old.zip")

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_client_id = strrep("7", 32))
    session$setInputs(dta_file = app_upload_value(spec, "two.yaml"))
    session$setInputs(up_1_1 = stale_txt("a.txt"))
    session$setInputs(check_all = 1)
    said <- function() paste(app_fn("dta_dataset_messages")(rv$dta, "raw")$message, collapse = " ")
    expect_match(said(), "old.zip", fixed = TRUE)

    key <- app_fn("dta_container_rows")(rv$dta)[[1]]$key
    ctr_commit(app_fn("dta_container_save")(rv$dta, key, "new.zip", "", FALSE), "Renamed.")

    expect_no_match(said(), "old.zip", fixed = TRUE)
    expect_equal(unname(rv$status[["raw"]]), "fail")
  })
})

test_that("restore keeps the result of a file dataset that lost one of its files", {
  stale_clean_session()
  on.exit(stale_clean_session(), add = TRUE)
  spec <- stale_two_files()

  shiny::testServer(app_server_dir(), {
    eval(stale_two_loaded)
    unlink(rv$uploads[["raw||1"]][[1]]$path)

    session$setInputs(restore_session = 1)

    # a.txt is required and no longer there.
    expect_equal(unname(rv$status[["raw"]]), "fail")
  })
})

test_that("moving a column of a file read by header keeps the loaded table", {
  stale_clean_session()
  on.exit(stale_clean_session(), add = TRUE)
  dir <- withr::local_tempdir()
  spec <- function(ids) {
    c(
      "metadata:", "  title: Order", '  version: "1.0"', "datasets:",
      "  - id: dm", "    type: tabular",
      '    files: {filename: "dm.csv", type: csv}',
      "    columns:", sprintf("      - {id: %s, type: SAS Num}", ids)
    )
  }
  yaml_path <- file.path(dir, "spec.yaml")
  writeLines(spec(c("A", "B")), yaml_path)
  data <- file.path(dir, "dm.csv")
  writeLines(c("A,B", "1,2"), data)

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_upload_value(yaml_path, "spec.yaml"))
    session$setInputs(up_1_1 = app_upload_value(data, "dm.csv"))
    session$setInputs(check_all = 1)
    unlock_editing(session)
    # As after a session ended: the staged upload is gone.
    unlink(rv$uploads[["dm||1"]][[1]]$path)

    session$setInputs(raw_yaml_editor = paste(spec(c("B", "A")), collapse = "\n"))
    session$setInputs(apply_yaml = 1)

    expect_length(rv$dta@datasets[["dm"]]@tables, 1)
    expect_equal(unname(rv$status[["dm"]]), "pass")
  })
})

test_that("a signature that cannot be written counts as a changed specification", {
  stale_clean_session()
  dir <- withr::local_tempdir()
  spec <- function(max) {
    c(
      "metadata:", "  title: Bound", '  version: "1.0"', "datasets:",
      "  - id: dm", "    type: tabular",
      '    files: {filename: "dm.csv", type: csv}',
      "    columns:", "      - {id: V, type: SAS Num}",
      "    rules:",
      sprintf("      - {id: v_range, type: col_range, columns: V, min: 0, max: %s}", max)
    )
  }
  yaml_path <- file.path(dir, "spec.yaml")
  writeLines(spec("0.5"), yaml_path)
  data <- file.path(dir, "dm.csv")
  writeLines(c("V", "0.3"), data)
  # No specification read from YAML makes the writer fail, so it is made to,
  # for the columns and rules of a dataset only.
  write_yaml <- yaml::as.yaml
  testthat::local_mocked_bindings(
    as.yaml = function(x, ...) {
      if (identical(names(x), c("columns", "rules"))) stop("cannot be written")
      write_yaml(x, ...)
    },
    .package = "yaml"
  )

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_upload_value(yaml_path, "spec.yaml"))
    session$setInputs(up_1_1 = app_upload_value(data, "dm.csv"))
    session$setInputs(check_all = 1)
    testthat::expect_equal(unname(rv$status[["dm"]]), "pass")
    unlock_editing(session)

    session$setInputs(raw_yaml_editor = paste(spec("0.2"), collapse = "\n"))
    session$setInputs(apply_yaml = 1)

    expect_true(rv$yaml_msg$ok)
    expect_equal(unname(rv$status[["dm"]]), "fail")
  })
})

stale_matrix_loaded <- quote({
  session$setInputs(dta_client_id = strrep("7", 32))
  session$setInputs(dta_file = app_file_input("matrix_dta.yaml"))
  session$setInputs(up_1_1 = app_file_input("matrix_gene_counts.tsv"))
  session$setInputs(check_all = 1)
  testthat::expect_equal(unname(rv$status[["gene_counts"]]), "pass")
})

stale_cell_types <- function(dta) {
  table <- dta@datasets[["gene_counts"]]@tables[[1]]
  table$schema$field(2)$type$ToString() # the first data column
}

# The specification with its counts held as text: no range, no infinities.
stale_matrix_as_text <- function() {
  spec <- readLines(app_fixture_path("matrix_dta.yaml"))
  spec <- sub("type: SAS Num", "type: SAS Char", spec, fixed = TRUE)
  paste(spec[!grepl("^ *(range|infinite):", spec)], collapse = "\n")
}

test_that("a matrix edit that converts nothing keeps a restored table", {
  stale_clean_session()
  on.exit(stale_clean_session(), add = TRUE)
  spec <- readLines(app_fixture_path("matrix_dta.yaml"))
  spec <- sub("range: { min: 0 }", "range: { min: -1 }", spec, fixed = TRUE)
  spec <- sub("label: Sample ID", "label: Sample", spec, fixed = TRUE)

  shiny::testServer(app_server_dir(), {
    eval(stale_matrix_loaded)
    session$setInputs(restore_session = 1)
    unlock_editing(session)
    # As after a session ended: the staged upload is gone.
    unlink(rv$uploads[["gene_counts||1"]][[1]]$path)

    session$setInputs(raw_yaml_editor = paste(spec, collapse = "\n"))
    session$setInputs(apply_yaml = 1)
    expect_length(rv$dta@datasets[["gene_counts"]]@tables, 1)
    expect_equal(unname(rv$status[["gene_counts"]]), "pass")

    # The type of the cells does convert: without its file the table goes.
    session$setInputs(raw_yaml_editor = stale_matrix_as_text())
    session$setInputs(apply_yaml = 2)
    expect_length(rv$dta@datasets[["gene_counts"]]@tables, 0)
    expect_equal(unname(rv$status[["gene_counts"]]), "nodata")
  })
})

test_that("a delivered table is read again when, and only when, its reading changes", {
  stale_clean_session()
  on.exit(stale_clean_session(), add = TRUE)

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_file_input("matrix_dta.yaml"))
    session$setInputs(delivery_files = app_file_input("matrix_gene_counts.tsv"))
    expect_equal(stale_cell_types(rv$dta), "double")
    unlock_editing(session)

    session$setInputs(raw_yaml_editor = stale_matrix_as_text())
    session$setInputs(apply_yaml = 1)
    expect_equal(stale_cell_types(rv$dta), "string")
  })

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_file_input("clinical_dta.yaml"))
    session$setInputs(delivery_files = app_file_input("clinical_data.csv"))
    session$setInputs(check_all = 1)
    unlock_editing(session)
    unlink(rv$uploads[["clinical_data||1"]][[1]]$path)

    session$setInputs(edit_cols = 1)
    ids <- app_fn("dta_column_ids")(rv$dta, "clinical_data")
    session$setInputs(col_edit_click = match("HEIGHT", ids))
    session$setInputs(
      col_id = "HEIGHT", col_label = "Height", col_backend = "SAS",
      col_type = "Num", col_format = "", col_length = "",
      col_nullable = FALSE, col_values = "", col_pattern = "",
      col_desc = "Height in centimeters"
    )
    session$setInputs(col_save = 1)
    expect_length(rv$dta@datasets[["clinical_data"]]@tables, 1)
  })
})

# One entry for dm.csv, with `entry` appended to it.
stale_entry_spec <- function(entry = "", file = "dm.csv") {
  c(
    "metadata:", "  title: Entry", '  version: "1.0"', "datasets:",
    "  - id: dm", "    type: tabular",
    sprintf('    files: {filename: "%s", type: csv%s}', file, entry),
    "    columns:", "      - {id: V, type: SAS Char}"
  )
}

stale_entry_files <- function(envir = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = envir)
  out <- list(spec = file.path(dir, "spec.yaml"), data = file.path(dir, "dm.csv"))
  writeLines(stale_entry_spec(), out$spec)
  writeBin(charToRaw("V\n\xc3\xa4\n"), out$data) # an a-umlaut in UTF-8
  out
}

stale_notes <- function(env = parent.frame()) {
  env$shown <- character(0)
  testthat::local_mocked_bindings(
    showNotification = function(ui, ...) {
      env$shown <- c(env$shown, paste(as.character(ui), collapse = ""))
      invisible(NULL)
    },
    .package = "shiny", .env = env
  )
}

test_that("raw YAML that changes how an entry reads its file reads it again", {
  stale_clean_session()
  files <- stale_entry_files()
  value <- function(dta) as.data.frame(dta@datasets[["dm"]]@tables[[1]])$V

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_upload_value(files$spec, "spec.yaml"))
    session$setInputs(up_1_1 = app_upload_value(files$data, "dm.csv"))
    session$setInputs(check_all = 1)
    unlock_editing(session)
    expect_equal(value(rv$dta), "\u00e4")

    session$setInputs(raw_yaml_editor = paste(stale_entry_spec(", encoding: latin1"), collapse = "\n"))
    session$setInputs(apply_yaml = 1)
    expect_equal(value(rv$dta), "\u00c3\u00a4")
    expect_length(rv$uploads[["dm||1"]], 1)
    expect_equal(unname(rv$status[["dm"]]), "pending")

    # An entry that only asks for another number of files takes the same ones.
    unlink(rv$uploads[["dm||1"]][[1]]$path)
    spec <- stale_entry_spec(", encoding: latin1, min_number_of_files: 1")
    session$setInputs(raw_yaml_editor = paste(spec, collapse = "\n"))
    session$setInputs(apply_yaml = 2)
    expect_length(rv$dta@datasets[["dm"]]@tables, 1)
  })
})

test_that("raw YAML that drops an entry's file names the file it unloaded", {
  stale_clean_session()
  files <- stale_entry_files()
  stale_notes()

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_upload_value(files$spec, "spec.yaml"))
    session$setInputs(up_1_1 = app_upload_value(files$data, "dm.csv"))
    unlock_editing(session)

    session$setInputs(raw_yaml_editor = paste(stale_entry_spec(file = "other.csv"), collapse = "\n"))
    session$setInputs(apply_yaml = 1)

    expect_length(rv$dta@datasets[["dm"]]@tables, 0)
    notice <- "Unloaded, as their file entry or dataset has changed: 'dm.csv' (dm). Load them again."
    expect_match(shown, notice, fixed = TRUE, all = FALSE)
  })
})

test_that("a changed entry that would still take the file does not claim that none does", {
  stale_clean_session()
  files <- stale_entry_files()
  stale_notes()
  writeLines(stale_entry_spec(", pattern: true", "dm.*[.]csv"), files$spec)

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_upload_value(files$spec, "spec.yaml"))
    session$setInputs(up_1_1 = app_upload_value(files$data, "dm.csv"))
    unlock_editing(session)

    spec <- stale_entry_spec(", pattern: true", "d.*[.]csv")
    session$setInputs(raw_yaml_editor = paste(spec, collapse = "\n"))
    session$setInputs(apply_yaml = 1)

    expect_length(rv$dta@datasets[["dm"]]@tables, 0)
    notice <- "Unloaded, as their file entry or dataset has changed: 'dm.csv' (dm). Load them again."
    expect_match(shown, notice, fixed = TRUE, all = FALSE)
    expect_no_match(shown, "no file entry takes", fixed = TRUE)

    # And the file can be loaded again, as the notice says.
    session$setInputs(up_1_1 = app_upload_value(files$data, "dm.csv"))
    expect_length(rv$dta@datasets[["dm"]]@tables, 1)
  })
})

# Two literal entries for dm.csv, or two equal patterns, that read differently.
stale_twice_spec <- function(entries) {
  c(
    "metadata:", "  title: Entry", '  version: "1.0"', "datasets:",
    "  - id: dm", "    type: tabular", "    files:", paste0("      - ", entries),
    "    columns:", "      - {id: V, type: SAS Char}"
  )
}

test_that("a file stays when its entry goes and an empty entry names it", {
  stale_clean_session()
  files <- stale_entry_files()
  stale_notes()
  plain <- '{filename: "dm.csv", type: csv}'
  latin <- '{filename: "dm.csv", type: csv, encoding: latin1}'
  writeLines(stale_twice_spec(c(latin, plain)), files$spec)
  value <- function(dta) as.data.frame(dta@datasets[["dm"]]@tables[[1]])$V

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_upload_value(files$spec, "spec.yaml"))
    session$setInputs(up_1_1 = app_upload_value(files$data, "dm.csv"))
    session$setInputs(check_all = 1)
    unlock_editing(session)
    expect_equal(value(rv$dta), "\u00c3\u00a4")

    session$setInputs(raw_yaml_editor = paste(stale_twice_spec(plain), collapse = "\n"))
    session$setInputs(apply_yaml = 1)

    # Read again as the entry that is left reads it, without the old result.
    expect_equal(value(rv$dta), "\u00e4")
    expect_length(rv$uploads[["dm||1"]], 1)
    expect_equal(unname(rv$status[["dm"]]), "pending")
    expect_no_match(shown, "Unloaded", fixed = TRUE)
  })
})

test_that("files of two equal entries both stay when one of the entries goes", {
  stale_clean_session()
  files <- stale_entry_files()
  stale_notes()
  first <- '{filename: "d.*[.]csv", type: csv, pattern: true}'
  second <- '{filename: "d.*[.]csv", type: csv, pattern: true, encoding: latin1}'
  writeLines(stale_twice_spec(c(first, second)), files$spec)

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_upload_value(files$spec, "spec.yaml"))
    session$setInputs(up_1_1 = app_upload_value(files$data, "d1.csv"))
    session$setInputs(up_1_2 = app_upload_value(files$data, "d2.csv"))
    unlock_editing(session)

    session$setInputs(raw_yaml_editor = paste(stale_twice_spec(first), collapse = "\n"))
    session$setInputs(apply_yaml = 1)

    expect_setequal(names(rv$dta@datasets[["dm"]]@tables), c("d1", "d2"))
    expect_setequal(vapply(rv$uploads[["dm||1"]], `[[`, "", "file"), c("d1.csv", "d2.csv"))
    expect_no_match(shown, "Unloaded", fixed = TRUE)
  })
})

test_that("the column form saved unchanged keeps the result over empty texts", {
  stale_clean_session()
  files <- stale_entry_files()
  spec <- stale_entry_spec()
  spec[length(spec)] <- '      - {id: V, type: SAS Char, label: "", pattern: ""}'
  writeLines(spec, files$spec)

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_upload_value(files$spec, "spec.yaml"))
    session$setInputs(up_1_1 = app_upload_value(files$data, "dm.csv"))
    session$setInputs(check_all = 1)
    unlock_editing(session)
    before <- rv$dta

    session$setInputs(edit_cols = 1)
    session$setInputs(col_edit_click = 1)
    session$setInputs(
      col_id = "V", col_label = "", col_backend = "SAS", col_type = "Char",
      col_format = "", col_length = "", col_nullable = FALSE, col_values = "",
      col_pattern = "", col_desc = ""
    )
    session$setInputs(col_save = 1)

    expect_null(rv$col_msg)
    expect_identical(rv$dta, before)
    expect_equal(unname(rv$status[["dm"]]), "pass")
  })
})

test_that("an empty pattern or label text does not block a real edit", {
  stale_clean_session()
  files <- stale_entry_files()
  spec <- stale_entry_spec()
  spec[length(spec)] <- '      - {id: V, type: SAS Char, label: "", pattern: ""}'
  writeLines(spec, files$spec)

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_upload_value(files$spec, "spec.yaml"))
    unlock_editing(session)
    session$setInputs(edit_cols = 1)
    session$setInputs(col_edit_click = 1)
    session$setInputs(
      col_id = "V", col_label = "", col_backend = "SAS", col_type = "Char",
      col_format = "", col_length = "", col_nullable = FALSE, col_values = "a\nb",
      col_pattern = "", col_desc = ""
    )
    session$setInputs(col_save = 1)

    expect_null(rv$col_msg)
    expect_equal(rv$dta@datasets[["dm"]]@specs@columns[["V"]]@values, c("a", "b"))
  })
})

test_that("a file does not move to an equal entry edited beside its own", {
  files <- stale_entry_files()
  plain <- '{filename: "dm.csv", type: csv}'
  latin <- '{filename: "dm.csv", type: csv, encoding: latin1}'
  writeLines(stale_twice_spec(c(plain, plain)), files$spec)
  value <- function(dta) as.data.frame(dta@datasets[["dm"]]@tables[[1]])$V

  # The first entry is edited; the file sits in the second one, then in the first.
  for (slot in 2:1) {
    stale_clean_session()
    shiny::testServer(app_server_dir(), {
      session$setInputs(dta_file = app_upload_value(files$spec, "spec.yaml"))
      upload <- stats::setNames(list(app_upload_value(files$data, "dm.csv")), paste0("up_1_", slot))
      do.call(session$setInputs, upload)
      unlock_editing(session)

      session$setInputs(raw_yaml_editor = paste(stale_twice_spec(c(latin, plain)), collapse = "\n"))
      session$setInputs(apply_yaml = 1)

      expect_length(rv$uploads[[paste0("dm||", slot)]], 1)
      expect_equal(value(rv$dta), if (slot == 1) "\u00c3\u00a4" else "\u00e4")
    })
  }
})

test_that("the message exports say so when a file changed since the check", {
  stale_clean_session()
  on.exit(stale_clean_session(), add = TRUE)

  shiny::testServer(app_server_dir(), {
    eval(stale_file_loaded)
    rv$active <- "raw_export"
    expect_equal(msgs_dl_df()$Message, "No validation messages for this dataset.")

    file.create(rv$uploads[["raw_export||1"]][[1]]$path)
    expect_match(readLines(output$dl_msgs_csv), "result is outdated", all = FALSE)
  })
})

# Two datasets; dm needs two files.
stale_count_spec <- function(title = "T") {
  c(
    "metadata:", paste0("  title: ", title), '  version: "1.0"', "datasets:",
    "  - id: dm", "    type: tabular",
    '    files: {filename: "dm.*[.]csv", type: csv, pattern: true, number_of_files: 2}',
    "    columns:", "      - {id: V, type: SAS Num}",
    "  - id: ae", "    type: tabular",
    '    files: {filename: "ae.csv", type: csv}',
    "    columns:", "      - {id: V, type: SAS Num}"
  )
}

# A downloaded report as its words.
stale_text <- function(path) {
  x <- paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = " ")
  x <- gsub("<style.*?</style>|<script.*?</script>", " ", x, perl = TRUE)
  gsub("\\s+", " ", gsub("<[^>]+>", " ", x))
}

stale_csv <- function(envir = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = envir)
  writeLines(c("V", "1"), path)
  path
}

test_that("the reports count the files as they are bound now", {
  stale_clean_session()
  dir <- withr::local_tempdir()
  yaml_path <- file.path(dir, "spec.yaml")
  writeLines(stale_count_spec(), yaml_path)
  data <- stale_csv()

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_upload_value(yaml_path, "spec.yaml"))
    session$setInputs(up_1_1 = app_upload_value(data, "dm1.csv"))
    session$setInputs(up_2_1 = app_upload_value(data, "ae.csv"))
    session$setInputs(check_all = 1)
    expect_equal(unname(rv$status[c("dm", "ae")]), c("fail", "pass"))
    unlock_editing(session)

    # An edit that keeps both verdicts keeps them in the reports.
    session$setInputs(raw_yaml_editor = paste(stale_count_spec("Other"), collapse = "\n"))
    session$setInputs(apply_yaml = 1)
    expect_equal(unname(rv$status[c("dm", "ae")]), c("fail", "pass"))
    report <- stale_text(output$dl_msgs_html)
    expect_match(report, "2 Passed 1 Failed", fixed = TRUE)
    expect_match(report, "dm file count Fail", fixed = TRUE)
    expect_match(stale_text(output$dl_validation_summary), "got 1", fixed = TRUE)

    # So does a check of the other dataset alone.
    rv$active <- "ae"
    session$setInputs(check_one = 1)
    expect_match(stale_text(output$dl_msgs_html), "dm file count Fail", fixed = TRUE)

    # With the missing file there is no count failure left to report.
    session$setInputs(up_1_1 = app_upload_value(data, "dm2.csv"))
    expect_equal(unname(rv$status[["dm"]]), "pending")
    expect_no_match(stale_text(output$dl_msgs_html), "file count", fixed = TRUE)
  })
})

test_that("the report names a file the document now wants inside a container", {
  stale_clean_session()

  shiny::testServer(app_server_dir(), {
    eval(stale_loaded)
    expect_match(stale_text(output$dl_msgs_html), "1 Passed 0 Failed 0 Pending", fixed = TRUE)
    unlock_editing(session)

    ctr_commit(app_fn("dta_container_save")(rv$dta, NULL, "drop.zip", NULL, TRUE), "Added.")

    report <- stale_text(output$dl_msgs_html)
    expect_match(report, "container: clinical_data.csv", fixed = TRUE)
    expect_match(report, "1 Passed 0 Failed 1 Pending", fixed = TRUE)
  })
})

# "both" holds a*.csv (one or two files) and b*.csv (exactly one).
stale_order_spec <- function(entries = c("a", "b")) {
  entry <- c(
    a = '      - {filename: "a.*[.]csv", type: csv, pattern: true, min_number_of_files: 1, max_number_of_files: 2}',
    b = '      - {filename: "b.*[.]csv", type: csv, pattern: true, number_of_files: 1}'
  )
  c(
    "metadata:", "  title: Order", '  version: "1.0"', "datasets:",
    "  - id: both", "    type: tabular", "    files:", unname(entry[entries]),
    "    columns:", "      - {id: V, type: SAS Num}"
  )
}

test_that("a loaded table follows its file entry when the entries change places", {
  stale_clean_session()
  dir <- withr::local_tempdir()
  yaml_path <- file.path(dir, "spec.yaml")
  writeLines(stale_order_spec(), yaml_path)
  data <- stale_csv()
  entries <- function(dta) {
    vapply(dta@datasets[["both"]]@provenance, function(r) r$handler, integer(1))
  }

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_upload_value(yaml_path, "spec.yaml"))
    session$setInputs(up_1_1 = app_upload_value(data, "a1.csv"))
    session$setInputs(up_1_1 = app_upload_value(data, "a2.csv"))
    session$setInputs(check_all = 1)
    # b's file is missing, though two files make the right total.
    expect_equal(unname(rv$status[["both"]]), "fail")
    unlock_editing(session)

    session$setInputs(raw_yaml_editor = paste(stale_order_spec(c("b", "a")), collapse = "\n"))
    session$setInputs(apply_yaml = 1)
    expect_equal(unname(entries(rv$dta)), c(2L, 2L))
    session$setInputs(check_all = 2)
    expect_equal(unname(rv$status[["both"]]), "fail")

    # The Edit-files dialog moves entries too.
    moved <- app_fn("dta_move_handler")(rv$dta, "both", 2, "up")$value
    expect_equal(unname(entries(moved)), c(1L, 1L))
  })
})

test_that("a container renamed through raw YAML checks a file dataset again", {
  stale_clean_session()
  on.exit(stale_clean_session(), add = TRUE)
  # The entry names the container by id, so renaming its file changes neither
  # the dataset's entries nor its columns: the verdict is kept and only a new
  # check renews the finding.
  boxed <- function(zip) {
    c(
      "metadata:", "  title: Boxed", '  version: "1.0"',
      "containers:", paste0("  - {id: box, filename: ", zip, "}"),
      "datasets:", "  - id: raw", "    type: file", "    files:",
      "      - {filename: a.txt, type: any, extensions: txt}",
      "      - {filename: b.txt, type: any, extensions: txt, container: box}"
    )
  }
  spec <- withr::local_tempfile(fileext = ".yaml")
  writeLines(boxed("old.zip"), spec)

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_client_id = strrep("7", 32))
    session$setInputs(dta_file = app_upload_value(spec, "boxed.yaml"))
    # b.txt is missing: its finding names the container it has to arrive in.
    session$setInputs(up_1_1 = stale_txt("a.txt"))
    session$setInputs(check_all = 1)
    said <- function() paste(app_fn("dta_dataset_messages")(rv$dta, "raw")$message, collapse = " ")
    expect_match(said(), "old.zip", fixed = TRUE)
    unlock_editing(session)

    session$setInputs(raw_yaml_editor = paste(boxed("new.zip"), collapse = "\n"))
    session$setInputs(apply_yaml = 1)

    expect_match(said(), "new.zip", fixed = TRUE)
    expect_no_match(said(), "old.zip", fixed = TRUE)
  })
})

test_that("moving a column of a file without a header line keeps the table", {
  stale_clean_session()
  dir <- withr::local_tempdir()
  spec <- function(ids) {
    c(
      "metadata:", "  title: Order", '  version: "1.0"', "datasets:",
      "  - id: dm", "    type: tabular",
      '    files: {filename: "dm.csv", type: csv, has_header: false}',
      "    columns:", sprintf("      - {id: %s, type: SAS Num}", ids)
    )
  }
  yaml_path <- file.path(dir, "spec.yaml")
  writeLines(spec(c("A", "B")), yaml_path)
  data <- file.path(dir, "dm.csv")
  writeLines("1,2", data)

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_upload_value(yaml_path, "spec.yaml"))
    session$setInputs(up_1_1 = app_upload_value(data, "dm.csv"))
    unlock_editing(session)
    # With the upload gone, a re-read would unload the table.
    unlink(rv$uploads[["dm||1"]][[1]]$path)

    session$setInputs(raw_yaml_editor = paste(spec(c("B", "A")), collapse = "\n"))
    session$setInputs(apply_yaml = 1)

    expect_length(rv$dta@datasets[["dm"]]@tables, 1)
  })
})

test_that("what a signature cannot express counts as a change", {
  ds <- DTAtools::datasets(app_fixture_dta(), "clinical_data")
  specs <- app_fn("dta_specs_signature")
  handlers <- app_fn("dta_handlers_signature")
  read <- app_fn("dta_read_signature")
  expect_gt(length(ds@specs@rules), 0)
  expect_identical(specs(ds), specs(ds))

  # A rule the serialiser has no form for.
  env <- environment(specs)
  to_list <- get("dta_rule_to_list", envir = env)
  assign("dta_rule_to_list", function(rule) NULL, envir = env)
  withr::defer(assign("dta_rule_to_list", to_list, envir = env))
  expect_false(identical(specs(ds), specs(ds)))
  assign("dta_rule_to_list", to_list, envir = env)

  testthat::local_mocked_bindings(
    as.yaml = function(x, ...) stop("cannot be written"), .package = "yaml"
  )
  expect_false(identical(specs(ds), specs(ds)))
  expect_false(identical(handlers(ds), handlers(ds)))
  expect_false(identical(read(ds, 1L), read(ds, 1L)))
})

test_that("a file that arrives drops a file dataset's result from the reports", {
  stale_clean_session()
  on.exit(stale_clean_session(), add = TRUE)
  spec <- stale_two_files()

  # By its slot, and as a delivery.
  for (via in c("up_1_2", "delivery_files")) {
    shiny::testServer(app_server_dir(), {
      session$setInputs(dta_client_id = strrep("7", 32))
      session$setInputs(dta_file = app_upload_value(spec, "two.yaml"))
      session$setInputs(up_1_1 = stale_txt("a.txt"))
      session$setInputs(up_2_1 = stale_txt("c.txt"))
      session$setInputs(check_all = 1)
      expect_equal(unname(rv$status[c("raw", "raw2")]), c("fail", "pass"))
      expect_match(stale_text(output$dl_msgs_html), "was not delivered", fixed = TRUE)
      expect_match(stale_text(output$dl_validation_summary), "raw b.txt failed", fixed = TRUE)

      do.call(session$setInputs, stats::setNames(list(stale_txt("b.txt")), via))

      expect_length(rv$dta@datasets[["raw"]]@file_paths, 2)
      expect_equal(unname(rv$status[["raw"]]), "pending")
      expect_length(rv$dta@datasets[["raw"]]@validation_index, 0)
      report <- stale_text(output$dl_msgs_html)
      expect_no_match(report, "was not delivered", fixed = TRUE)
      expect_match(report, "1 Passed 0 Failed", fixed = TRUE)
      expect_no_match(stale_text(output$dl_validation_summary), "raw b.txt failed", fixed = TRUE)
    })
    stale_clean_session()
  }
})

test_that("of two entries naming a file, the one that holds it keeps it", {
  stale_clean_session()
  dir <- withr::local_tempdir()
  spec <- function(entries) {
    c(
      "metadata:", "  title: Twice", '  version: "1.0"', "datasets:",
      "  - id: dm", "    type: tabular", "    files:", entries,
      "    columns:", "      - {id: V, type: SAS Num}"
    )
  }
  entry <- "      - {filename: a.csv, type: csv}"
  yaml_path <- file.path(dir, "spec.yaml")
  writeLines(spec(c(entry, entry)), yaml_path)
  data <- stale_csv()

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_upload_value(yaml_path, "spec.yaml"))
    session$setInputs(up_1_2 = app_upload_value(data, "a.csv"))
    expect_length(rv$dta@datasets[["dm"]]@tables, 1)
    unlock_editing(session)

    one <- "      - {filename: a.csv, type: csv, encoding: latin1}"
    session$setInputs(raw_yaml_editor = paste(spec(one), collapse = "\n"))
    session$setInputs(apply_yaml = 1)

    expect_length(rv$dta@datasets[["dm"]]@tables, 1)
    expect_length(rv$uploads[["dm||1"]], 1)
  })
})

test_that("the column form saved unchanged keeps the data and the result", {
  stale_clean_session()
  dir <- withr::local_tempdir()
  spec <- file.path(dir, "spec.yaml")
  writeLines(c(
    "metadata:", "  title: Form", '  version: "1.0"', "datasets:",
    "  - id: dm", "    type: tabular", "    files: {filename: a.csv, type: csv}",
    "    columns:",
    "      - {id: V, label: Val, type: SAS Num, values: [1, 2], description: one}"
  ), spec)
  data <- stale_csv()

  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_upload_value(spec, "spec.yaml"))
    session$setInputs(up_1_1 = app_upload_value(data, "a.csv"))
    session$setInputs(check_all = 1)
    expect_equal(unname(rv$status[["dm"]]), "pass")
    unlock_editing(session)
    # Unlocking starts a new version, so the snapshot is taken after it.
    before <- rv$dta
    # A file that is gone cannot be read again.
    unlink(rv$uploads[["dm||1"]][[1]]$path)

    session$setInputs(edit_cols = 1)
    session$setInputs(col_edit_click = 1)
    session$setInputs(
      col_id = "V", col_label = "Val", col_backend = "SAS", col_type = "Num",
      col_format = "", col_length = "", col_nullable = FALSE, col_values = "1\n2",
      col_pattern = "", col_desc = "one", col_examples = ""
    )
    session$setInputs(col_save = 1)

    expect_null(rv$col_msg)
    expect_identical(rv$col_view, "list")
    expect_length(rv$dta@datasets[["dm"]]@tables, 1)
    # The result is the one of the check, with its time, not a new one.
    expect_true(identical(rv$dta, before))
    expect_equal(unname(rv$status[["dm"]]), "pass")
  })
})
