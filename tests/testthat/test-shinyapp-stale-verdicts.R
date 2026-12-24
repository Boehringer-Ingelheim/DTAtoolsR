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
  # Every file is streamed from disk at this threshold, so the table is the
  # file as it is when it is checked.
  withr::local_options(DTAtools.stream_threshold = 0)

  shiny::testServer(app_server_dir(), {
    eval(stale_loaded)
    # The file changes under the loaded table into one that cannot be parsed,
    # so the next check has to read it again and fails as a whole.
    path <- rv$uploads[["clinical_data||1"]][[1]]$path
    writeLines(c(readLines(path), "a,b,c"), path)

    session$setInputs(check_all = 2)

    expect_equal(unname(rv$status[["clinical_data"]]), "pending")
    expect_length(rv$dta@datasets[["clinical_data"]]@validation_index, 0)
  })
})

test_that("restore does not bring back a streamed table or its verdict", {
  stale_clean_session()
  on.exit(stale_clean_session(), add = TRUE)
  # Every file is streamed from disk at this threshold.
  withr::local_options(DTAtools.stream_threshold = 0)

  shiny::testServer(app_server_dir(), {
    eval(stale_loaded)
    expect_true(inherits(
      rv$dta@datasets[["clinical_data"]]@tables[["clinical_data"]], "Dataset"
    ))

    session$setInputs(restore_session = 1)

    expect_length(rv$dta@datasets[["clinical_data"]]@tables, 0)
    expect_equal(unname(rv$status[["clinical_data"]]), "pending")
    expect_length(rv$uploads[["clinical_data||1"]], 0)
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
