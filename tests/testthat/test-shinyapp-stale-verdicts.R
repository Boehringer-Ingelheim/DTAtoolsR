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
