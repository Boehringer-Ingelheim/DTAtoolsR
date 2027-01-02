# The application's server logic. REQ-APP-001 .. REQ-APP-013, REQ-APP-026 and REQ-APP-027 .. REQ-APP-032.
#
# A user of the application never sees check()'s return value. They see a
# coloured status against a dataset name and act on it, so a difference between
# what the validation engine found and what the reactive state holds is
# invisible to anyone reading only the screen. Every case here reads that
# reactive state rather than the engine's own result.
#
# Driven through shiny::testServer(), which runs the real server function
# without a browser. Anything genuinely client-side is pinned structurally and
# says so.

as_status <- function(status, name) {
  value <- status[[name]]
  if (is.null(value)) NA_character_ else as.character(value)
}

# A specification with one minimal tabular dataset per id, in this order.
qs_spec <- function(dir, ids) {
  path <- file.path(dir, paste0(paste(ids, collapse = "-"), ".yaml"))
  writeLines(c(
    "metadata:", "  title: Status", '  version: "1.0"', "datasets:",
    unlist(lapply(ids, function(id) {
      c(
        paste0("  - id: ", id), "    type: tabular",
        paste0('    files: {filename: "', id, '.csv", type: csv}'),
        "    columns:", "      - {id: A, type: SAS Char}"
      )
    }))
  ), path)
  path
}

test_that("OQ-APP-001 | the launcher takes the arguments its documentation names | REQ-APP-001", {
  formals_seen <- names(formals(run_dta_app))

  qa_step(
    "the launcher accepts a browser flag, a port and further arguments",
    c("launch.browser", "port", "..."),
    intersect(c("launch.browser", "port", "..."), formals_seen)
  )
  qa_step(
    "and opens a browser by default, which is what a desktop user expects",
    TRUE, eval(formals(run_dta_app)$launch.browser)
  )
})

test_that("OQ-APP-002 | the launcher resolves the application bundled with the package and hands it to shiny::runApp() | REQ-APP-002 REQ-APP-001", {
  dir <- qapp_skip_unless_app_installed()

  # shiny::runApp() is replaced by a recorder: nothing is served, and what the
  # launcher would have started is read off its arguments.
  calls <- list()
  testthat::local_mocked_bindings(
    runApp = function(...) {
      calls[[length(calls) + 1L]] <<- list(...)
      invisible(NULL)
    },
    .package = "shiny"
  )
  by_name <- function(x) x[sort(names(x), method = "radix")]

  run_dta_app(launch.browser = FALSE, port = 4321L, quiet = TRUE)
  run_dta_app()

  qa_step("each launch calls shiny::runApp() once", 2L, length(calls))
  qa_step(
    "with the bundled directory, the caller's browser flag and port, and the further argument",
    list(appDir = dir, launch.browser = FALSE, port = 4321L, quiet = TRUE),
    by_name(calls[[1]])
  )
  qa_step(
    "by default the browser opens and no port is passed",
    list(appDir = dir, launch.browser = TRUE),
    by_name(calls[[2]])
  )
  qa_check("and the directory holds the application's entry point", file.exists(file.path(dir, "app.R")))
})

test_that("OQ-APP-003 | a missing dependency is reported once, naming every one | REQ-APP-003", {
  qapp_skip_unless_app_installed()

  launched <- 0L
  testthat::local_mocked_bindings(
    runApp = function(...) launched <<- launched + 1L,
    .package = "shiny"
  )

  # Reporting missing packages one at a time would make a user install, retry,
  # and be told about the next one.
  condition <- qapp_with_packages_unavailable(
    c("bslib", "DT", "shinyjs"),
    tryCatch(run_dta_app(launch.browser = FALSE), error = function(e) e)
  )
  qa_check("a missing dependency raises a condition", inherits(condition, "condition"))

  # Whole words: the product's own name holds "DT", and "shinyjs" holds "shiny".
  text <- cli::ansi_strip(paste(conditionMessage(condition), collapse = " "))
  named <- function(pkg) grepl(paste0("\\b", pkg, "\\b"), text)
  qa_step(
    "the condition names every package that is missing, and not the one that is there",
    c(shiny = FALSE, bslib = TRUE, DT = TRUE, shinyjs = TRUE),
    vapply(c(shiny = "shiny", bslib = "bslib", DT = "DT", shinyjs = "shinyjs"), named, logical(1))
  )
  # With all four missing, so that shiny itself has to be named as well.
  condition <- qapp_with_packages_unavailable(
    c("shiny", "bslib", "DT", "shinyjs"),
    tryCatch(run_dta_app(launch.browser = FALSE), error = function(e) e)
  )
  text <- cli::ansi_strip(paste(conditionMessage(condition), collapse = " "))
  qa_step(
    "with every required package missing, every one is named",
    c(shiny = TRUE, bslib = TRUE, DT = TRUE, shinyjs = TRUE),
    vapply(c(shiny = "shiny", bslib = "bslib", DT = "DT", shinyjs = "shinyjs"), named, logical(1))
  )
  qa_step("and nothing is handed to shiny::runApp()", 0L, launched)
})

test_that("OQ-APP-004 | the workspace starts empty | REQ-APP-004", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  shiny::testServer(app, {
    qa_step(
      "no document, no active dataset, no upload and no status is held",
      c(document = TRUE, active = TRUE, uploads = 0L, status = 0L),
      c(
        document = is.null(rv$dta),
        active = is.null(rv$active),
        uploads = length(rv$uploads),
        status = length(rv$status)
      )
    )
  })
})

test_that("OQ-APP-005 | loading a specification populates the workspace | REQ-APP-005", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()
  dir <- qa_tempdir()

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("a", 32))
    session$setInputs(dta_file = qapp_upload_value(qs_spec(dir, c("second_name", "first_name")), "two.yaml"))

    qa_check("a document is held", !is.null(rv$dta))
    qa_step(
      "the dataset it declares first is the active one",
      "second_name", as.character(rv$active)
    )
    # Pending, not passing: nothing has been checked, and a status that read as
    # a pass before any data was bound would be a verdict on nothing.
    qa_step(
      "and every declared dataset is reported as awaiting a check",
      c("pending", "pending"),
      c(as_status(rv$status, "second_name"), as_status(rv$status, "first_name"))
    )
  })
})

test_that("OQ-APP-006 | loading a second specification replaces the first entirely | REQ-APP-006", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()
  dir <- qa_tempdir()
  data <- file.path(dir, "clinical_data.csv")
  writeLines(c("A", "x"), data)

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("b", 32))
    first <- qs_spec(dir, c("clinical_data", "old_only"))
    session$setInputs(dta_file = qapp_upload_value(first, "first.yaml"))
    session$setInputs(up_1_1 = qapp_upload_value(data, "clinical_data.csv"))
    session$setInputs(check_all = 1)
    qa_step("a dataset of the first document passed its check", "pass", as_status(rv$status, "clinical_data"))

    # A revision of the same study keeps one dataset's id and drops the other.
    # A carried-over upload or status would let a verdict reached against one
    # specification be read against the other, and nothing on screen would say so.
    revised <- qs_spec(dir, c("new_first", "clinical_data"))
    session$setInputs(dta_file = qapp_upload_value(revised, "revised.yaml"))

    qa_step("no upload survives the replacement", 0L, length(rv$uploads))
    qa_step(
      "the status map holds the new document's datasets only, each awaiting a check",
      c(new_first = "pending", clinical_data = "pending"), unlist(rv$status)
    )
    qa_step("and the new document's first dataset is the active one", "new_first", as.character(rv$active))
  })
})

test_that("OQ-APP-007 | a dataset can only be added while editing | REQ-APP-007", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("c", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    before <- names(rv$status)
    declared <- names(DTAtools::datasets(rv$dta))

    # A document arrives read-only. Adding a dataset without unlocking it would
    # change a specification the user had not chosen to edit.
    session$setInputs(add_ds_id = "locked_ds", add_ds_type = "tabular")
    session$setInputs(add_ds_save = 1)
    qa_step(
      "an add attempted outside edit mode changes nothing",
      before, names(rv$status)
    )
    qa_step("in the document either", declared, names(DTAtools::datasets(rv$dta)))

    qapp_enter_edit_mode(session)
    session$setInputs(add_ds_id = "second_ds", add_ds_type = "tabular")
    session$setInputs(add_ds_save = 1)

    qa_step(
      "while in edit mode the dataset joins the document",
      c("clinical_data", "second_ds"), names(DTAtools::datasets(rv$dta))
    )
    qa_step("and the status map", TRUE, "second_ds" %in% names(rv$status))
    # Nodata, not pending: the dataset exists but no delivery has been offered,
    # which is a different thing from one awaiting a check.
    qa_step(
      "and is reported as having no data bound",
      "nodata", as_status(rv$status, "second_ds")
    )
  })
})

test_that("OQ-APP-008 | removing a dataset drops it from the document and the status map | REQ-APP-008", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("d", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    qapp_enter_edit_mode(session)
    session$setInputs(add_ds_id = "to_remove", add_ds_type = "tabular")
    session$setInputs(add_ds_save = 1)
    qa_check("the dataset to remove exists", "to_remove" %in% names(rv$status))

    session$setInputs(remove_dataset = 1)
    qa_step(
      "asking to remove it removes nothing yet",
      c("clinical_data", "to_remove"), names(DTAtools::datasets(rv$dta))
    )
    session$setInputs(remove_dataset_confirm = 1)
    qa_step(
      "after confirmation the dataset is gone from the document",
      "clinical_data", names(DTAtools::datasets(rv$dta))
    )

    # A status left behind would keep reporting a verdict for a dataset the
    # specification no longer contains.
    qa_step(
      "after confirmation the dataset is gone from the status map",
      FALSE, "to_remove" %in% names(rv$status)
    )
  })
})

test_that("OQ-APP-009 | binding a delivery registers it without validating it | REQ-APP-009", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("e", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    session$setInputs(up_1_1 = qapp_file_input("clinical_data.csv"))

    qa_step("the delivery is registered", 1L, length(rv$uploads))
    qa_step(
      "keyed by the dataset it belongs to and the handler it arrived through",
      c("clinical_data", "1"), strsplit(names(rv$uploads), "||", fixed = TRUE)[[1]]
    )
    # Binding is not checking. A status that turned green on upload would be
    # reporting a verdict nobody had asked for.
    qa_step(
      "and the dataset still awaits a check",
      "pending", as_status(rv$status, "clinical_data")
    )
  })
})

test_that("OQ-APP-010 | replacing a bound delivery requires confirmation | REQ-APP-009", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()
  first <- system.file("extdata", "clinical_data.csv", package = "DTAtools")
  other <- system.file("extdata", "clinical_data_error_rules.csv", package = "DTAtools")
  # The ages as each file holds them, to tell the two tables apart.
  ages <- function(path) as.numeric(utils::read.csv(path)$AGE)
  qa_check("control: the two deliveries differ", !identical(ages(first), ages(other)))

  shiny::testServer(app, {
    held <- function() {
      table <- DTAtools::get_table(DTAtools::datasets(rv$dta, "clinical_data"), "clinical_data")
      as.numeric(as.data.frame(table)$AGE)
    }
    session$setInputs(dta_client_id = strrep("f", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    session$setInputs(up_1_1 = qapp_file_input("clinical_data.csv"))
    qa_step("the first delivery binds without a question", 1L, length(rv$uploads))

    # The gate compares the table a dropped file would occupy against the
    # tables already bound, and a table is named after its file. Delivering the
    # same name again is therefore the case that would silently replace bound
    # data, and it is the one the gate exists for.
    session$setInputs(up_1_1 = qapp_upload_value(other, "clinical_data.csv"))
    qa_check(
      "a delivery that would replace a bound table is held for confirmation",
      !is.null(rv$pending_upload)
    )
    qa_step("and the bound table is still the first delivery", ages(first), held())
    qa_step(
      "and it names the dataset and handler it was aimed at",
      c(dataset = 1L, handler = 1L),
      c(
        dataset = as.integer(rv$pending_upload$ds_idx),
        handler = as.integer(rv$pending_upload$hi)
      )
    )

    session$setInputs(cancel_overwrite = 1)
    qa_step(
      "cancelling drops the pending delivery and keeps the bound table",
      list(pending = FALSE, ages = ages(first)),
      list(pending = !is.null(rv$pending_upload), ages = held())
    )

    session$setInputs(up_1_1 = qapp_upload_value(other, "clinical_data.csv"))
    session$setInputs(confirm_overwrite = 1)
    qa_step("confirming clears the pending delivery", TRUE, is.null(rv$pending_upload))
    qa_step("the second delivery replaces the first", ages(other), held())
    qa_step(
      "and the dataset still holds exactly one bound delivery",
      1L, length(rv$uploads)
    )
  })
})

test_that("OQ-APP-011 | a check maps each dataset onto the app's own status vocabulary | REQ-APP-010", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("g", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    session$setInputs(up_1_1 = qapp_file_input("clinical_data.csv"))
    session$setInputs(check_all = 1)

    qa_step(
      "a clean delivery is reported as passing",
      "pass", as_status(rv$status, "clinical_data")
    )
    qa_step(
      "and every reported status is drawn from the app's four values",
      TRUE,
      all(unlist(rv$status) %in% c("pass", "fail", "pending", "nodata"))
    )
  })
})

test_that("OQ-APP-012 | a broken delivery is reported as failing | REQ-APP-010", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("h", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    session$setInputs(up_1_1 = qapp_file_input("clinical_data_error_all.csv"))
    session$setInputs(check_all = 1)

    qa_step(
      "a delivery breaking every axis is reported as failing",
      "fail", as_status(rv$status, "clinical_data")
    )
  })
})

test_that("OQ-APP-013 | a dataset with no delivery is never reported as passing | REQ-APP-010", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("i", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    qapp_enter_edit_mode(session)
    session$setInputs(add_ds_id = "empty_ds", add_ds_type = "tabular")
    session$setInputs(add_ds_save = 1)
    session$setInputs(check_all = 1)

    # This is the failure the whole area exists to prevent: a dataset nobody
    # delivered anything for has nothing to validate, and a green status
    # against it would read as a delivery that arrived and passed.
    qa_step(
      "a dataset with nothing bound reports that it has no data",
      "nodata", as_status(rv$status, "empty_ds")
    )
    qa_step(
      "and never reports a pass",
      FALSE, identical(as_status(rv$status, "empty_ds"), "pass")
    )
  })
})

test_that("OQ-APP-074 | a dataset with a bound table nobody validated is pending, never passing, and a failing table still fails | REQ-APP-061 | tags: white-box", {
  qapp_skip_unless_app_installed()
  status_map <- qapp_fn("dta_status_map")
  load_file_app <- qapp_fn("dta_load_file")
  check_app <- qapp_fn("dta_check")

  # One dataset behind a pattern handler that takes one or two files
  # (clinical_data.*.csv$). The second file is a copy of the clean clinical one
  # under another name, so it is valid exactly when the first is.
  spec_path <- system.file("extdata", "clinical_dta_multiple_files.yaml", package = "DTAtools")
  clean <- system.file("extdata", "clinical_data.csv", package = "DTAtools")
  broken <- system.file("extdata", "clinical_data_error_all.csv", package = "DTAtools")
  second <- file.path(qa_tempdir(), "clinical_data_b.csv")
  file.copy(clean, second)
  status_of <- function(dta) as_status(status_map(dta), "clinical_data")

  first_bound <- load_file_app(read_dta_from_yaml(spec_path), "clinical_data", clean, handler_index = 1)
  checked <- check_app(first_bound$value, dataset = "clinical_data")$value
  qa_step("one clean table, validated, reads pass", "pass", status_of(checked))

  # A second delivery arrives and nobody validates it.
  both <- load_file_app(checked, "clinical_data", second, handler_index = 1)$value
  qa_step(
    "a second table bound and not yet validated makes the dataset read pending",
    "pending", status_of(both)
  )

  # Replacing a validated table clears its validation (the application's
  # overwrite flow), and that dataset reads pending again, not pass.
  both_checked <- check_app(both, dataset = "clinical_data")$value
  qa_step("both tables validated read pass", "pass", status_of(both_checked))
  replaced <- load_file_app(both_checked, "clinical_data", second, handler_index = 1)$value
  replaced <- qapp_fn("dta_clear_validation")(replaced, "clinical_data", tables = "clinical_data_b")$value
  qa_step("a replaced table not yet validated makes the dataset read pending", "pending", status_of(replaced))

  # A failing table is never hidden by a sibling that has not been validated.
  failing <- check_app(
    load_file_app(read_dta_from_yaml(spec_path), "clinical_data", broken, handler_index = 1)$value,
    dataset = "clinical_data"
  )$value
  qa_step("a table breaking every axis reads fail", "fail", status_of(failing))
  with_sibling <- load_file_app(failing, "clinical_data", second, handler_index = 1)$value
  qa_step("and still reads fail beside a table not yet validated", "fail", status_of(with_sibling))
})

test_that("OQ-APP-014 | an unparseable value fails the dataset through the import axis | REQ-APP-011", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  # AGE may be empty, so a value that is no number breaks nothing but the
  # import: no column specification and no rule is violated.
  dir <- qa_tempdir()
  spec <- file.path(dir, "readings.yaml")
  writeLines(c(
    "metadata:", "  title: Import axis only", '  version: "1.0"',
    "datasets:", "  - id: readings", "    type: tabular",
    "    files:", '      filename: "readings.*[.]csv$"', "      pattern: Yes",
    "      number_of_files: 1", '      type: "csv"',
    "    columns:",
    "      - id: ID", "        type: SAS Char", "        nullable: false",
    "      - id: AGE", "        type: SAS Num", "        nullable: true"
  ), spec)
  clean <- file.path(dir, "clean.csv")
  writeLines(c("ID,AGE", "A,41", "B,42"), clean)
  broken <- file.path(dir, "broken.csv")
  writeLines(c("ID,AGE", "A,41", "B,forty"), broken)

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("j", 32))
    session$setInputs(dta_file = qapp_upload_value(spec, "readings.yaml"))
    session$setInputs(up_1_1 = qapp_upload_value(clean, "readings.csv"))
    session$setInputs(check_all = 1)
    qa_step("control: the same delivery with a number passes", "pass", as_status(rv$status, "readings"))
  })

  qapp_clean_session_files()
  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("j", 32))
    session$setInputs(dta_file = qapp_upload_value(spec, "readings.yaml"))
    session$setInputs(up_1_1 = qapp_upload_value(broken, "readings.csv"))
    session$setInputs(check_all = 1)

    qa_step(
      "a delivery whose only fault is an unparseable value is reported as failing",
      "fail", as_status(rv$status, "readings")
    )
    qa_step(
      "and the loaded file is marked failed, not only the dataset",
      c(readings = "fail"),
      qapp_fn("dta_table_status_map")(rv$dta, "readings")
    )
    msgs <- as.data.frame(messages(rv$dta))
    qa_step(
      "and the import axis alone reported it, on that column",
      list(source = "import", column = "AGE"),
      list(source = unique(as.character(msgs$source)), column = unique(as.character(msgs$column)))
    )
  })
})

test_that("OQ-APP-015 | edit mode unlocks and re-locks the specification | REQ-APP-012", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("k", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    history_before <- nrow(get_version_history_df(metadata(rv$dta)))

    qapp_enter_edit_mode(session)
    session$setInputs(add_ds_id = "while_editing", add_ds_type = "tabular")
    session$setInputs(add_ds_save = 1)
    qa_step(
      "a change made while editing reaches the document",
      TRUE, "while_editing" %in% names(rv$status)
    )
    # Entering edit mode is not the same act as cutting a version. Recording a
    # version entry for it would put a release in the document's history that
    # nobody made.
    qa_step(
      "and entering edit mode records no version entry",
      history_before, nrow(get_version_history_df(metadata(rv$dta)))
    )

    qapp_leave_edit_mode(session)
    after_lock <- names(rv$status)
    session$setInputs(add_ds_id = "after_locking", add_ds_type = "tabular")
    session$setInputs(add_ds_save = 1)
    qa_step(
      "while a change attempted after locking does not",
      after_lock, names(rv$status)
    )
  })
})

test_that("OQ-APP-016 | the double-click guard is a self-contained capture-phase script | REQ-APP-013", {
  qapp_skip_unless_app_installed()

  # Pinned structurally, not driven. The guard is client-side JavaScript with
  # no server-side observer, and nothing in the package's dependency set can
  # execute JavaScript; the package's own development suite pins it the same
  # way. It is covered rather than skipped because the application ships no
  # other protection against a click submitted twice.
  tag <- qapp_fn("click_guard_script")()
  qa_step("the guard renders as a script element", "script", tag$name)

  # The BODY, not the rendered element. The rendered form always ends with a
  # closing tag, so looking for one there would assert nothing at all.
  script <- paste(as.character(tag$children[[1]]), collapse = "\n")
  qa_check("the guard has a body", nzchar(script))

  # An unescaped closing tag inside the body would end the script element
  # early and spill the rest of the guard into the page as visible text --
  # silently, because the page would still render.
  qa_step(
    "its body cannot terminate its own script element",
    FALSE, grepl("</script", script, fixed = TRUE)
  )

  qa_step(
    "it listens for a click",
    TRUE, grepl("addEventListener('click', function(ev){", script, fixed = TRUE)
  )
  # The trailing `true` is the whole mechanism: it registers the listener on
  # the capture phase, ahead of the element's own handler, so a click that
  # handler swallows still reaches the guard.
  qa_step(
    "on the capture phase rather than the bubble phase",
    TRUE, grepl("}, true);", script, fixed = TRUE)
  )
})

# ---- editing a dataset's columns and rules ---------------------------------

test_that("OQ-APP-026 | renaming a column onto an id another column already holds is refused | REQ-APP-019", {
  qapp_skip_unless_app_installed()
  set_column <- qapp_fn("dta_set_column")

  dta <- DTAtools::read_dta_from_yaml(system.file("extdata", "clinical_dta.yaml", package = "DTAtools"))

  # Renaming VISIT onto STUDYID would otherwise fall straight through to
  # cols[[id]] <- spec and silently destroy the STUDYID column it collides with.
  res <- set_column(dta, "clinical_data", id = "STUDYID", old_id = "VISIT")

  qa_check("the rename is refused rather than silently applied", isFALSE(res$ok))
  qa_check(
    "naming the id that already exists",
    grepl("already exists", res$error, fixed = TRUE) && grepl("STUDYID", res$error, fixed = TRUE),
    detail = res$error
  )
  # The caller's document is an R value the helper cannot touch; what it could
  # damage is a document it hands back.
  qa_check("and no changed document is handed back", is.null(res$value))

  # Control case: renaming onto an id nothing else holds proceeds normally.
  ok <- set_column(dta, "clinical_data", id = "VISIT_CODE", old_id = "VISIT")
  qa_check("renaming onto a free id succeeds", isTRUE(ok$ok))
  qa_step(
    "the column then has its new id and every other column its old one",
    sort(c(
      "STUDYID", "VISIT_CODE", "AGE", "GENDER", "INCLUDE", "HEIGHT", "WEIGHT", "BMI", "STATUS",
      "CONSENT", "CONSENT_DATE", "AE_TERM", "SAE_TERM", "SUBJECT_ID"
    ), method = "radix"),
    sort(names(DTAtools::datasets(ok$value, "clinical_data")@specs@columns), method = "radix")
  )
})

test_that("OQ-APP-027 | saving a column writes the examples its field holds and carries the colclass the form has no field for | REQ-APP-020", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()
  dir <- qa_tempdir()
  spec <- file.path(dir, "extras.yaml")
  writeLines(c(
    "metadata:", "  title: Extras", '  version: "1.0"', "datasets:",
    "  - id: d", "    type: tabular",
    '    files: {filename: "d.csv", type: csv}',
    "    columns:",
    "      - {id: AGE, type: SAS Num, label: Age, nullable: false,",
    '         examples: ["34", "45"], colclass: measurement}'
  ), spec)

  shiny::testServer(app, {
    column <- function() DTAtools::datasets(rv$dta, "d")@specs@columns[["AGE"]]
    # The column form's inputs; only the label and the Examples field vary.
    save_age <- function(k, label, examples) {
      session$setInputs(
        col_id = "AGE", col_label = label, col_backend = "SAS", col_type = "Num",
        col_format = "", col_length = "", col_nullable = FALSE, col_values = "",
        col_pattern = "", col_desc = "", col_examples = examples
      )
      session$setInputs(col_save = k)
    }
    session$setInputs(dta_client_id = strrep("x", 32))
    session$setInputs(dta_file = qapp_upload_value(spec, "extras.yaml"))
    qapp_enter_edit_mode(session)
    session$setInputs(edit_cols = 1)
    session$setInputs(col_edit_click = 1)

    form <- xml2::read_html(qapp_ui_text(output$col_modal_body))
    qa_step(
      "the form shows the examples in its Examples field, one per line",
      "34\n45", trimws(xml2::xml_text(xml2::xml_find_first(form, "//textarea[@id='col_examples']")))
    )

    save_age(1L, "Age (years)", "34\n45")
    qa_step("the label is saved", "Age (years)", column()@label)
    qa_step("the examples the field still holds are kept", c("34", "45"), as.character(column()@examples))
    qa_step("and the colclass, which has no field, is carried", "measurement", column()@colclass)

    session$setInputs(col_edit_click = 1)
    save_age(2L, "Age (years)", "50")
    qa_step("an edited field replaces the examples", "50", as.character(column()@examples))

    session$setInputs(col_edit_click = 1)
    save_age(3L, "Age (years)", "")
    qa_step("a cleared field removes them", 0L, length(column()@examples))
    qa_step("and the colclass is still carried", "measurement", column()@colclass)
  })
})

test_that("OQ-APP-028 | a group-condition row removed with the rule editor's own control stays out of the saved rule | REQ-APP-021", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("g", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    qapp_enter_edit_mode(session)

    session$setInputs(edit_rules = 1)
    session$setInputs(rule_add = 1)
    session$setInputs(rule_type = "group_condition")
    session$setInputs(
      rule_id = "oq_app_028_removed_row",
      rule_desc = "row 2 of each is removed before Save",
      rule_group_by = c("SUBJECT_ID", "VISIT")
    )

    # Row 1 of each: the row expected to survive.
    session$setInputs(
      gcond_name_1 = "c1_failed", gcond_col_1 = "STATUS", gcond_op_1 = "equals", gcond_val_1 = "DROPPED"
    )
    session$setInputs(
      gconstr_id_1 = "keep_constraint", gconstr_type_1 = "mutually_exclusive",
      gconstr_left_1 = "c1_failed", gconstr_right_1 = "c1_failed",
      gconstr_lscope_1 = "any", gconstr_rscope_1 = "any", gconstr_msg_1 = "Row 1"
    )

    # Row 2 of each: added, filled in, then removed via the real remove
    # button inputs before Save is ever pressed.
    session$setInputs(gcond_add = 1)
    session$setInputs(
      gcond_name_2 = "c2_removed", gcond_col_2 = "CONSENT_DATE", gcond_op_2 = "empty", gcond_val_2 = "false"
    )
    session$setInputs(gconstr_add = 1)
    session$setInputs(
      gconstr_id_2 = "remove_constraint", gconstr_type_2 = "mutually_exclusive",
      gconstr_left_2 = "c2_removed", gconstr_right_2 = "c2_removed",
      gconstr_lscope_2 = "any", gconstr_rscope_2 = "any", gconstr_msg_2 = "Row 2"
    )
    # The constraint row first: removing the condition row it depends on
    # while the constraint is still visible would otherwise be blocked.
    session$setInputs(gconstr_remove_2 = 1)
    session$setInputs(gcond_remove_2 = 1)

    session$setInputs(rule_save = 1)

    qa_check("the save reports no error", is.null(rv$rule_msg))
    rules <- DTAtools::datasets(rv$dta, "clinical_data")@specs@rules
    new_rule <- rules[[length(rules)]]
    qa_step(
      "the saved rule carries only the condition row that was never removed",
      "c1_failed", names(new_rule@conditions)
    )
    qa_step(
      "and only the constraint row that was never removed",
      list(n = 1L, id = "keep_constraint"),
      list(n = length(new_rule@constraints), id = new_rule@constraints[[1]]$id)
    )
  })
})

# ---- REQ-APP-026: a spec edit re-validates loaded data ------------------------

# The inputs the column editor form carries for SUBJECT_ID (SAS Char, not
# nullable) with only `length` and `values` varying. The bundled delivery holds
# ids such as SUBJ0001: eight characters each.
qapp_subject_id_form <- function(length = "", values = "") {
  list(
    col_id = "SUBJECT_ID", col_label = "Subject Identifier",
    col_backend = "SAS", col_type = "Char", col_format = "",
    col_length = length, col_nullable = FALSE, col_values = values,
    col_pattern = "", col_desc = "Unique subject ID"
  )
}

test_that("OQ-APP-033 | saving a column re-validates the loaded data without pressing check | REQ-APP-026", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("i", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    session$setInputs(up_1_1 = qapp_file_input("clinical_data.csv"))
    session$setInputs(check_all = 1)
    qa_step("the delivery passes before any edit", "pass", as_status(rv$status, "clinical_data"))

    qapp_enter_edit_mode(session)
    session$setInputs(edit_cols = 1)

    # A length of 20 holds an eight-character id: the verdict is re-reached, and
    # it is still a pass rather than a pending that would say nothing ran.
    do.call(session$setInputs, qapp_subject_id_form(length = "20"))
    session$setInputs(col_save = 1)
    qa_step("a column save the data satisfies keeps the dataset passing", "pass", as_status(rv$status, "clinical_data"))

    # A length of 5 cannot hold eight characters.
    do.call(session$setInputs, qapp_subject_id_form(length = "5"))
    session$setInputs(col_save = 2)
    qa_step(
      "a column save the data breaks fails the dataset without pressing check",
      "fail", as_status(rv$status, "clinical_data")
    )
    found <- DTAtools::messages(DTAtools::datasets(rv$dta, "clinical_data"), as_tibble = FALSE)
    found <- found[found$source == "columnspec", , drop = FALSE]
    qa_step(
      "and the dataset's messages are the over-length ones, in the edited column only",
      list(keywords = "maxLength", columns = "SUBJECT_ID"),
      list(
        keywords = sort(unique(as.character(found$keyword))),
        columns = sort(unique(as.character(found$column)))
      )
    )
  })
})

# The column ids of the bundled clinical dataset as the document holds them.
qapp_clinical_columns <- function(rv) {
  names(DTAtools::datasets(rv$dta, "clinical_data")@specs@columns)
}

test_that("OQ-APP-098 | removing a column re-validates the loaded data, moving one does not | REQ-APP-026", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("y", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    session$setInputs(up_1_1 = qapp_file_input("clinical_data.csv"))
    session$setInputs(check_all = 1)
    qa_step("the delivery passes before any edit", "pass", as_status(rv$status, "clinical_data"))

    qapp_enter_edit_mode(session)
    session$setInputs(edit_cols = 1)
    session$setInputs(col_down_click = 1)
    qa_step(
      "the first column is moved below the second",
      c("VISIT", "STUDYID"), qapp_clinical_columns(rv)[1:2]
    )
    qa_step(
      "and the moved order is not checked until asked",
      "pending", as_status(rv$status, "clinical_data")
    )
    session$setInputs(check_all = 2)
    qa_step("checked again, the delivery still passes", "pass", as_status(rv$status, "clinical_data"))

    session$setInputs(col_up_click = 2)
    qa_step(
      "moved back up, the order is the specification's again",
      c("STUDYID", "VISIT"), qapp_clinical_columns(rv)[1:2]
    )
    qa_step(
      "and that move is not checked until asked either",
      "pending", as_status(rv$status, "clinical_data")
    )

    # No rule uses BMI, so it may be removed; the delivery still carries it, and
    # a column the specification does not declare is a finding (REQ-VAL-004).
    session$setInputs(col_del_click = match("BMI", qapp_clinical_columns(rv)))
    qa_step(
      "removing a column fails the delivery without pressing check",
      "fail", as_status(rv$status, "clinical_data")
    )
    found <- DTAtools::messages(DTAtools::datasets(rv$dta, "clinical_data"), as_tibble = FALSE)
    qa_step(
      "with the one finding for the column no longer declared",
      "additionalProperties", as.character(found$keyword)
    )
    qa_check("which names it", grepl("BMI", paste(found$column, found$message), fixed = TRUE))
  })
})

test_that("OQ-APP-034 | saving or removing a rule re-validates, and a dataset without data is left alone | REQ-APP-026", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("j", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    session$setInputs(up_1_1 = qapp_file_input("clinical_data.csv"))
    session$setInputs(check_all = 1)
    qapp_enter_edit_mode(session)
    session$setInputs(edit_rules = 1)
    n_before <- nrow(qapp_fn("dta_rules_overview")(rv$dta, "clinical_data"))

    # GENDER takes three values over 500 rows, so a uniqueness rule on it must
    # fail on the data already loaded.
    session$setInputs(rule_add = 1)
    session$setInputs(rule_type = "col_unique")
    session$setInputs(rule_id = "gender_unique", rule_desc = "", rule_cols = "GENDER")
    session$setInputs(rule_save = 1)
    qa_step("a rule save the data breaks fails the dataset", "fail", as_status(rv$status, "clinical_data"))

    overview <- qapp_fn("dta_rules_overview")(rv$dta, "clinical_data")
    qa_step("the rule was added", n_before + 1L, nrow(overview))
    session$setInputs(rule_del_click = nrow(overview))
    qa_step(
      "removing it restores the pass, again without pressing check",
      "pass", as_status(rv$status, "clinical_data")
    )
  })

  qapp_clean_session_files()
  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("k", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    qapp_enter_edit_mode(session)
    session$setInputs(edit_cols = 1)

    # No delivery has been offered, so there is nothing to validate against.
    do.call(session$setInputs, qapp_subject_id_form(length = "5"))
    session$setInputs(col_save = 1)
    qa_step("a dataset with no data stays nodata after a column save", "nodata", as_status(rv$status, "clinical_data"))
  })
})

test_that("OQ-APP-035 | a column edit whose values cannot fit is refused and changes nothing | REQ-APP-026", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("l", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    session$setInputs(up_1_1 = qapp_file_input("clinical_data.csv"))
    session$setInputs(check_all = 1)
    qapp_enter_edit_mode(session)
    session$setInputs(edit_cols = 1)
    before <- rv$dta

    # "ABCD" is four characters in a column of three.
    do.call(session$setInputs, qapp_subject_id_form(length = "3", values = "ABCD"))
    session$setInputs(col_save = 1)

    qa_step("the save reports an error", FALSE, isTRUE(rv$col_msg$ok))
    qa_step("naming it", TRUE, nzchar(rv$col_msg$error))
    qa_step("the document is untouched", TRUE, identical(rv$dta, before))
    qa_step("and so is the dataset's verdict", "pass", as_status(rv$status, "clinical_data"))
  })
})

test_that("OQ-APP-036 | an IF or THEN row removed with the rule editor's own control stays out of the saved rule | REQ-APP-027", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("h", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    qapp_enter_edit_mode(session)

    session$setInputs(edit_rules = 1)
    session$setInputs(rule_add = 1)
    session$setInputs(rule_type = "col_condition")
    session$setInputs(
      rule_id = "oq_app_033_removed_row",
      rule_desc = "IF row 1 and THEN row 2 are removed before Save"
    )

    # Row 1 of each list, then a second row added to each. Every row uses a
    # different column because the saved condition is keyed by column.
    session$setInputs(
      cond_col_1 = "GENDER", cond_op_1 = "equals", cond_val_1 = "Female",
      then_col_1 = "AGE", then_op_1 = "equals", then_val_1 = "12"
    )
    session$setInputs(cond_add = 1, then_add = 1)
    session$setInputs(
      cond_col_2 = "STATUS", cond_op_2 = "equals", cond_val_2 = "DROPPED",
      then_col_2 = "HEIGHT", then_op_2 = "equals", then_val_2 = "170"
    )

    # Filled in, then removed via the real remove-button inputs before Save.
    session$setInputs(cond_remove_1 = 1)
    session$setInputs(then_remove_2 = 1)

    session$setInputs(rule_save = 1)

    qa_check("the save reports no error", is.null(rv$rule_msg))
    rules <- DTAtools::datasets(rv$dta, "clinical_data")@specs@rules
    new_rule <- rules[[length(rules)]]
    qa_step(
      "the saved rule carries only the IF row never removed",
      "STATUS", names(new_rule@condition)
    )
    qa_step(
      "and only the THEN row never removed",
      "AGE", names(new_rule@then)
    )
  })
})

# ---- REQ-APP-028 .. REQ-APP-030: the editors keep rules and columns consistent --

# The bundled clinical specification declares AGE, used by a range rule and a
# conditional rule, and SUBJECT_ID, used by a uniqueness rule; BMI is used by
# no rule.
test_that("OQ-APP-037 | a column a rule uses cannot be removed, one no rule uses can | REQ-APP-028", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("n", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    qapp_enter_edit_mode(session)
    session$setInputs(edit_cols = 1)
    before_dta <- rv$dta
    before <- qapp_clinical_columns(rv)

    session$setInputs(col_del_click = match("AGE", before))
    qa_step("removing a column a rule uses leaves the columns as they were", before, qapp_clinical_columns(rv))
    qa_check("and the document itself is untouched", identical(rv$dta, before_dta))

    session$setInputs(col_del_click = match("BMI", before))
    qa_step(
      "removing a column no rule uses removes exactly that column",
      setdiff(before, "BMI"), qapp_clinical_columns(rv)
    )
  })
})

test_that("OQ-APP-038 | renaming a column in the editor renames it in the rules that use it | REQ-APP-029", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("o", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    qapp_enter_edit_mode(session)
    session$setInputs(edit_cols = 1)
    ids <- qapp_clinical_columns(rv)
    session$setInputs(col_edit_click = match("AGE", ids))

    # Only the id differs from the stored column.
    form <- qapp_fn("dta_column_fields")(rv$dta, "clinical_data", "AGE")
    do.call(session$setInputs, list(
      col_id = "PATIENT_AGE", col_label = form$label, col_backend = form$backend,
      col_type = form$type, col_format = form$format, col_length = form$length,
      col_nullable = form$nullable, col_values = form$values,
      col_pattern = form$pattern, col_examples = form$examples,
      col_desc = form$description
    ))
    session$setInputs(col_save = 1)

    after <- qapp_clinical_columns(rv)
    qa_step("the column carries its new id and not the old", c(new = TRUE, old = FALSE), c(new = "PATIENT_AGE" %in% after, old = "AGE" %in% after))
    rl <- DTAtools::datasets(rv$dta, "clinical_data")@specs@rules
    range_rule <- rl[[which(vapply(rl, function(r) r@id, character(1)) == "rule_range_example")]]
    qa_step("the range rule on it follows the rename", "PATIENT_AGE", range_rule@columns)
    qa_step("and the linter finds nothing left dangling", 0L, nrow(DTAtools::lint_dta(rv$dta)))
  })
})

test_that("OQ-APP-039 | raw YAML whose rules contradict its columns is refused and the same text repaired applies | REQ-APP-030", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("p", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    qapp_enter_edit_mode(session)
    good <- rv$yaml_text
    before_dta <- rv$dta

    # The uniqueness rule's column list "SUBJECT_ID, VISIT" gets a column the
    # specification does not declare.
    bad <- sub("- SUBJECT_ID(\\s+)- VISIT", "- NOPE\\1- VISIT", good)
    qa_check("the contradiction was introduced", !identical(bad, good))

    session$setInputs(raw_yaml_editor = bad)
    session$setInputs(apply_yaml = 1)
    qa_step("the apply is refused", FALSE, isTRUE(rv$yaml_msg$ok))
    qa_check(
      "with the undeclared column among the linter's findings",
      "rule_column_undeclared" %in% rv$yaml_msg$findings$code
    )
    qa_step("and every finding is an error", "error", unique(rv$yaml_msg$findings$severity[rv$yaml_msg$findings$code == "rule_column_undeclared"]))
    qa_check("the document the application holds is unchanged", identical(rv$dta, before_dta))

    session$setInputs(raw_yaml_editor = good)
    session$setInputs(apply_yaml = 2)
    qa_step("the unaltered text applies", TRUE, isTRUE(rv$yaml_msg$ok))
  })
})

test_that("OQ-APP-040 | a group-condition name whose row was removed is no longer offered to constraints | REQ-APP-031 | tags: white-box", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("i", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    qapp_enter_edit_mode(session)

    # No browser here, so record what the server would send to one: the
    # options updateSelectInput() pushes, and the markup insertUI() inserts.
    inserted <- character(0)
    sent <- list()
    session$sendInsertUI <- function(selector, multiple, where, content) {
      inserted <<- c(inserted, as.character(content$html))
      invisible()
    }
    session$sendInputMessage <- function(inputId, message) {
      sent[[inputId]] <<- message
      invisible()
    }
    opt_values <- function(html) {
      sub('^value="(.*)"$', "\\1", regmatches(html, gregexpr('value="[^"]*"', html))[[1]])
    }

    session$setInputs(edit_rules = 1)
    session$setInputs(rule_add = 1)
    session$setInputs(rule_type = "group_condition")
    session$setInputs(
      gcond_name_1 = "c1_kept", gcond_col_1 = "STATUS",
      gcond_op_1 = "equals", gcond_val_1 = "FAILED"
    )
    session$setInputs(gcond_add = 1)
    session$setInputs(
      gcond_name_2 = "c2_removed", gcond_col_2 = "CONSENT_DATE",
      gcond_op_2 = "empty", gcond_val_2 = "false"
    )

    # Shiny keeps a removed input's last value, so the removal alone has to
    # refresh the selectors of the constraint row that already exists.
    sent <- list()
    session$setInputs(gcond_remove_2 = 1)
    qa_check(
      "the removal alone refreshes the existing constraint's selectors",
      !is.null(sent$gconstr_left_1)
    )
    qa_step(
      "Left/IF offers only the condition still present",
      c("", "c1_kept"), sort(opt_values(sent$gconstr_left_1$options))
    )
    qa_step(
      "Right/THEN offers only the condition still present",
      c("", "c1_kept"), sort(opt_values(sent$gconstr_right_1$options))
    )

    session$setInputs(gconstr_add = 1)
    html <- paste(inserted[grepl('id="gconstr_left_2"', inserted, fixed = TRUE)], collapse = "")
    qa_check(
      "a constraint row added afterwards does not offer the removed name",
      !grepl('value="c2_removed"', html, fixed = TRUE) &&
        grepl('value="c1_kept"', html, fixed = TRUE)
    )
  })
})

test_that("OQ-APP-041 | the brand bar shows the header tag escaped beside the title, in a text colour readable on its fill | REQ-APP-032 | tags: white-box", {
  qapp_skip_unless_app_installed()

  # Pinned structurally, like the double-click guard: the brand bar is static
  # page chrome outside the server function, which testServer() never renders,
  # so the UI function is rendered here and its HTML read.
  render_bar <- function(label, color = NULL) {
    cfg <- qapp_fn("dta_app_config_defaults")()
    cfg$header_tag <- list(label = label, color = color)
    paste(as.character(qapp_fn("brandbar_ui")(cfg)), collapse = "")
  }

  # WCAG 2.x relative luminance and contrast ratio, written out here from the
  # definition (sRGB channel linearisation, weights 0.2126 / 0.7152 / 0.0722,
  # ratio (L1 + 0.05) / (L2 + 0.05)) so the expectation does not come from the
  # application's own helper. Six-digit hex only.
  luminance <- function(hex) {
    ch <- strtoi(substring(hex, c(2L, 4L, 6L), c(3L, 5L, 7L)), 16L) / 255
    lin <- ifelse(ch <= 0.04045, ch / 12.92, ((ch + 0.055) / 1.055)^2.4)
    sum(lin * c(0.2126, 0.7152, 0.0722))
  }
  contrast <- function(a, b) {
    la <- luminance(a)
    lb <- luminance(b)
    (max(la, lb) + 0.05) / (min(la, lb) + 0.05)
  }

  qa_step("no label, no tag", FALSE, grepl("brand-tag", render_bar(""), fixed = TRUE))
  qa_step(
    "a colour without a label, no tag",
    FALSE, grepl("brand-tag", render_bar("", "#C0392B"), fixed = TRUE)
  )

  html <- render_bar("<GxP>")
  qa_check(
    "the label is escaped text",
    grepl("&lt;GxP&gt;", html, fixed = TRUE) && !grepl("<GxP>", html, fixed = TRUE)
  )
  qa_check(
    "and sits in the title line, after the application title",
    grepl('<div class="brand-title">[^<]*<span class="brand-tag"[^>]*>&lt;GxP&gt;</span>', html)
  )

  for (fill in c("#C0392B", "#FFD700", "#808080", "#003D38", "#FFFFFF")) {
    html <- render_bar("GxP", fill)
    qa_check(
      paste("the fill", fill, "is applied"),
      grepl(paste0("--tag-bg: ", fill, ";"), html, fixed = TRUE)
    )
    fg <- regmatches(html, gregexpr("(?<=--tag-fg: )#[0-9A-Fa-f]{6}", html, perl = TRUE))[[1]]
    qa_step(paste("exactly one text colour is set on", fill), 1L, length(fg))
    qa_check(
      paste("the text colour reaches 4.5:1 on", fill),
      length(fg) == 1L && contrast(fill, fg) >= 4.5
    )
  }
})

test_that("OQ-APP-060 | a file-input value that is not an upload from Shiny's own upload folder is neither read nor loaded, and a staged upload is | REQ-APP-050", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  spec_path <- system.file("extdata", "clinical_dta.yaml", package = "DTAtools")
  qa_check("the specification fixture exists", nzchar(spec_path))

  misplaced <- list(
    "a file name that is not a number" = c(strrep("a1", 12), "name.yaml"),
    "an upload folder name that is not hexadecimal" = c(strrep("g", 24), "0.yaml"),
    "an upload folder name with upper-case letters" = c(strrep("CD", 12), "0.yaml"),
    "an upload folder name of 23 characters" = c(strrep("e", 23), "0.yaml"),
    "an upload folder name of 25 characters" = c(strrep("f", 25), "0.yaml"),
    "a file extension that is not letters and digits" = c(strrep("a3", 12), "0.y_ml"),
    "its upload folder one level further down" = c("qa-deeper", strrep("b2", 12), "0.yaml")
  )
  withr::defer(unlink(file.path(tempdir(), vapply(misplaced, `[[`, "", 1L)), recursive = TRUE))

  # (i) Not a data frame, although it names a real file in an upload folder.
  # (ii) A data frame naming a real file that is outside any upload folder.
  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("c", 32))
    staged <- qapp_upload_value(spec_path, "clinical_dta.yaml")
    session$setInputs(dta_file = list(name = "clinical_dta.yaml", datapath = staged$datapath))
    qa_check("a list-valued value naming a real staged file loads no document", is.null(rv$dta))
    qa_check("and shows no load failure", is.null(rv$load_failure))

    outside <- data.frame(
      name = "clinical_dta.yaml", size = file.size(spec_path), type = "",
      datapath = spec_path, stringsAsFactors = FALSE
    )
    session$setInputs(dta_file = outside)
    qa_check("a real file outside an upload folder loads no document", is.null(rv$dta))
    qa_check("and shows no load failure", is.null(rv$load_failure))

    # (ii b) A real copy of the specification inside the temporary directory,
    # with exactly one part of <tempdir>/<24 lowercase hex>/<digits>[.ext] wrong.
    for (fault in names(misplaced)) {
      path <- do.call(file.path, as.list(c(tempdir(), misplaced[[fault]])))
      dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
      stopifnot(file.copy(spec_path, path, overwrite = TRUE))
      # Each fault is judged on its own, also when an earlier one got through.
      rv$dta <- NULL
      rv$load_failure <- NULL
      session$setInputs(dta_file = data.frame(
        name = "clinical_dta.yaml", size = file.size(path), type = "",
        datapath = path, stringsAsFactors = FALSE
      ))
      qa_check(
        sprintf("a real file with %s loads no document and shows no load failure", fault),
        is.null(rv$dta) && is.null(rv$load_failure)
      )
    }

    # (iii) Positive control: the same specification, staged as Shiny would.
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    qa_check("a properly staged upload of the same file loads", !is.null(rv$dta))
  })

  # (iv) With a document loaded, a data slot whose value names a directory
  # (shaped like an upload, so the directory is the only fault).
  # The stand-in folder is made by staging a file with qapp_upload_value() and
  # replacing that file by a directory of the same name, so it sits where an
  # upload would.
  data_path <- system.file("extdata", "clinical_data.csv", package = "DTAtools")
  stand_in <- qapp_upload_value(data_path, "clinical_data.csv")
  folder <- stand_in$datapath
  withr::defer(unlink(dirname(folder), recursive = TRUE), envir = environment())
  unlink(folder)
  dir.create(folder)
  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("d", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    qa_check("control: a document is held", !is.null(rv$dta))
    held <- rv$dta
    uploads_before <- length(rv$uploads)
    errors_before <- nrow(rv$load_errors)

    qa_check("the stand-in directory exists", dir.exists(folder))
    # A positive size, so only the directory (not the "empty or truncated"
    # check) can stop it.
    dir_value <- data.frame(
      name = "clinical_data.csv", size = 1, type = "",
      datapath = folder, stringsAsFactors = FALSE
    )
    session$setInputs(up_1_1 = dir_value)
    qa_step(
      "no table is bound to the dataset",
      0L, length(DTAtools::datasets(rv$dta)[["clinical_data"]]@tables)
    )
    qa_step("no upload is recorded", uploads_before, length(rv$uploads))
    qa_step("no load error is recorded", errors_before, nrow(rv$load_errors))
    qa_check("and the document is unchanged", identical(held, rv$dta))

    # The installed fixture itself: a real file, but not in an upload folder.
    outside_slot <- data.frame(
      name = "clinical_data.csv", size = file.size(data_path), type = "",
      datapath = data_path, stringsAsFactors = FALSE
    )
    session$setInputs(up_1_1 = outside_slot)
    qa_step(
      "a real file outside an upload folder binds no table to the dataset",
      0L, length(DTAtools::datasets(rv$dta)[["clinical_data"]]@tables)
    )
    qa_step("and records no load error", errors_before, nrow(rv$load_errors))
    qa_check("and the document is unchanged by it", identical(held, rv$dta))

    # A value shaped like an upload whose file no longer exists.
    vanished <- qapp_upload_value(
      system.file("extdata", "clinical_data.csv", package = "DTAtools"), "clinical_data.csv"
    )
    qa_check("the staged file exists before it is removed", file.exists(vanished$datapath))
    unlink(vanished$datapath)
    qa_check("and is gone afterwards", !file.exists(vanished$datapath))
    session$setInputs(up_1_1 = vanished)
    qa_step(
      "a file that does not exist binds no table to the dataset",
      0L, length(DTAtools::datasets(rv$dta)[["clinical_data"]]@tables)
    )
    qa_step("and records no upload", uploads_before, length(rv$uploads))
    qa_step("and records no load error", errors_before, nrow(rv$load_errors))
    qa_check("and the document is unchanged by it", identical(held, rv$dta))

    # Positive control for the same slot.
    session$setInputs(up_1_1 = qapp_file_input("clinical_data.csv"))
    qa_step(
      "control: a staged upload binds one table to the dataset",
      1L, length(DTAtools::datasets(rv$dta)[["clinical_data"]]@tables)
    )
  })
})

# ---- REQ-APP-067 .. 070: rename, half-filled constraints, uploads, autosave ----

# Collect what the application would send to a browser's inputs and show to its
# user. testServer() has no browser.
qapp_open_group_rule <- function(session) {
  session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
  qapp_unlock_editing(session)
  session$setInputs(edit_rules = 1)
  session$setInputs(rule_add = 1)
  session$setInputs(rule_type = "group_condition")
  session$setInputs(rule_id = "oq_app_rename", rule_group_by = "SUBJECT_ID")
  session$setInputs(
    gcond_name_1 = "c1", gcond_col_1 = "STATUS", gcond_op_1 = "equals", gcond_val_1 = "DROPPED"
  )
  session$setInputs(gcond_add = 1)
  session$setInputs(
    gcond_name_2 = "c2", gcond_col_2 = "VISIT", gcond_op_2 = "equals", gcond_val_2 = "V01"
  )
}

test_that("OQ-APP-086 | a renamed condition keeps its place in every constraint, through another condition's name | REQ-APP-067", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  shiny::testServer(app, {
    sent <- list()
    session$sendInputMessage <- function(inputId, message) {
      sent[[inputId]] <<- message
      invisible()
    }
    qapp_open_group_rule(session)
    session$setInputs(gconstr_type_1 = "requires", gconstr_left_1 = "c1", gconstr_right_1 = "c2")
    session$setInputs(gconstr_add = 1)
    session$setInputs(gconstr_type_2 = "mutually_exclusive", gconstr_left_2 = "c2", gconstr_right_2 = "c1")

    # c2 is retyped as c10, passing through "c1", the name of the other one.
    session$setInputs(gcond_name_2 = "c")
    session$setInputs(gcond_name_2 = "c1")
    session$setInputs(gcond_name_2 = "c10")
    qa_step(
      "the selectors that meant c2 are sent the new name, the others keep c1",
      list(left_1 = "c1", right_1 = "c10", left_2 = "c10", right_2 = "c1"),
      list(
        left_1 = sent$gconstr_left_1$value, right_1 = sent$gconstr_right_1$value,
        left_2 = sent$gconstr_left_2$value, right_2 = sent$gconstr_right_2$value
      )
    )

    session$setInputs(rule_save = 1)
    qa_check("the save reports no error", is.null(rv$rule_msg))
    rules <- DTAtools::datasets(rv$dta, "clinical_data")@specs@rules
    saved <- rules[[length(rules)]]
    qa_step("the saved conditions carry the new name", c("c1", "c10"), names(saved@conditions))
    qa_step(
      "and both saved constraints refer to it",
      c("c1", "c10", "c10", "c1"),
      c(
        saved@constraints[[1]][["if"]], saved@constraints[[1]]$then,
        saved@constraints[[2]]$left, saved@constraints[[2]]$right
      )
    )
  })
})

test_that("OQ-APP-087 | a constraint missing one side is refused by name instead of being left out | REQ-APP-068", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  shiny::testServer(app, {
    qapp_open_group_rule(session)
    before <- length(DTAtools::datasets(rv$dta, "clinical_data")@specs@rules)
    session$setInputs(
      gconstr_id_1 = "first", gconstr_type_1 = "mutually_exclusive",
      gconstr_left_1 = "c1", gconstr_right_1 = "c2"
    )
    session$setInputs(gconstr_add = 1)
    session$setInputs(
      gconstr_id_2 = "second_half", gconstr_type_2 = "requires",
      gconstr_left_2 = "c2", gconstr_right_2 = ""
    )
    session$setInputs(rule_save = 1)
    qa_check(
      "the save is refused with a message that names the constraint",
      isFALSE(rv$rule_msg$ok) && grepl("second_half", rv$rule_msg$error, fixed = TRUE)
    )
    qa_step(
      "and the dataset keeps its rules",
      before, length(DTAtools::datasets(rv$dta, "clinical_data")@specs@rules)
    )

    # Control: the same row left entirely empty is no constraint.
    session$setInputs(gconstr_id_2 = "", gconstr_left_2 = "")
    session$setInputs(rule_save = 2)
    qa_check("with the row empty the rule saves", is.null(rv$rule_msg))
    rules <- DTAtools::datasets(rv$dta, "clinical_data")@specs@rules
    qa_step(
      "holding the one complete constraint",
      "first", vapply(rules[[length(rules)]]@constraints, function(x) x$id, "")
    )
  })
})

test_that("OQ-APP-088 | an oversized or wrongly named specification upload is refused without its text | REQ-APP-069", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()
  withr::local_options(list(dta_app.max_spec_bytes = 20000))

  notices <- character(0)
  dialogs <- 0L
  testthat::local_mocked_bindings(
    showNotification = function(ui, ...) {
      notices <<- c(notices, paste(as.character(ui), collapse = ""))
      invisible(NULL)
    },
    showModal = function(ui, ...) {
      dialogs <<- dialogs + 1L
      invisible(NULL)
    },
    .package = "shiny"
  )
  upload <- function(name, lines) {
    source_file <- tempfile()
    writeLines(lines, source_file)
    qapp_upload_value(source_file, name)
  }
  # Neither is a specification: read, each would fail and open the dialog that
  # holds the file's text.
  too_large <- rep("QAMARKER,value", 2000)
  wrong_name <- c("QAMARKER,value", "x,y")

  shiny::testServer(app, {
    session$setInputs(dta_file = upload("delivery.yaml", too_large))
    session$setInputs(dta_file = upload("delivery.csv", wrong_name))
    qa_check("no document is opened", is.null(rv$dta))
  })
  qa_step("each upload is refused with one message", 2L, length(notices))
  qa_step("no dialog opens", 0L, dialogs)
  qa_check("and no message holds the file's text", !any(grepl("QAMARKER", notices, fixed = TRUE)))

  # Control: within the limit and named .yaml, the same kind of file is read,
  # fails, and gets the dialog.
  qapp_clean_session_files()
  shiny::testServer(app, {
    session$setInputs(dta_file = upload("delivery.yaml", wrong_name))
  })
  qa_step("control: a small .yaml file is read and gets the dialog", 1L, dialogs)
})

test_that("OQ-APP-089 | a failing autosave keeps the last snapshot and is reported once per outage | REQ-APP-070", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  shown <- list()
  removed <- character(0)
  testthat::local_mocked_bindings(
    showNotification = function(ui, ..., duration = 5, id = NULL) {
      shown[[length(shown) + 1L]] <<- list(id = id, duration = duration)
      invisible(id)
    },
    removeNotification = function(id, ...) {
      removed <<- c(removed, id)
      invisible(id)
    },
    .package = "shiny"
  )
  disk <- new.env()
  disk$full <- FALSE
  write_ipc <- arrow::write_ipc_file
  testthat::local_mocked_bindings(
    write_ipc_file = function(...) {
      if (disk$full) stop("qualification: no room for the table")
      write_ipc(...)
    },
    .package = "arrow"
  )
  ours <- function() Filter(function(m) identical(m$id, "dta_autosave_failed"), shown)

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("e", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    session$setInputs(up_1_1 = qapp_file_input("clinical_data.csv"))
    snapshot <- list.files(tempdir(), "^dtatools_app_session.*[.]rds$", full.names = TRUE)
    qa_step("the loaded document is autosaved", 1L, length(snapshot))
    before <- unname(tools::md5sum(snapshot))

    # A write that dies half-way, injected where the application looks it up.
    helpers <- environment(get("dta_dump_session", envir = environment(autosave)))
    assign("saveRDS", function(object, file, ...) {
      force(object)
      writeBin(charToRaw("half"), file)
      stop("qualification: disk full")
    }, envir = helpers)
    # The table is replaced during the outage; the last snapshot still needs
    # the file it points at.
    table_file <- readRDS(snapshot)$dump$tables$clinical_data$clinical_data
    d <- rv$dta
    first <- d@datasets[["clinical_data"]]@tables[["clinical_data"]]$Slice(0, 2)
    d@datasets[["clinical_data"]]@tables[["clinical_data"]] <- first
    rv$dta <- d
    logged <- character(0)
    withCallingHandlers(
      {
        session$setInputs(stop_editing = 1)
        session$setInputs(stop_editing = 2)
      },
      message = function(m) {
        logged <<- c(logged, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    )
    qa_step("the last snapshot is unchanged", before, unname(tools::md5sum(snapshot)))
    qa_check("and the table file it points at is still there", file.exists(table_file))
    qa_step("two failed autosaves show one notification", 1L, length(ours()))
    qa_check("that stays until dismissed", is.null(ours()[[1]]$duration))
    qa_step(
      "and each failure is logged with its reason",
      2L, sum(grepl("qualification: disk full", logged, fixed = TRUE))
    )

    rm("saveRDS", envir = helpers)
    session$setInputs(stop_editing = 3)
    qa_check("the next autosave that works removes it", "dta_autosave_failed" %in% removed)

    # A table that cannot be written fails the autosave as a whole.
    before <- unname(tools::md5sum(snapshot))
    d <- rv$dta
    shorter <- d@datasets[["clinical_data"]]@tables[["clinical_data"]]$Slice(0, 1)
    d@datasets[["clinical_data"]]@tables[["clinical_data"]] <- shorter
    rv$dta <- d
    disk$full <- TRUE
    suppressMessages(session$setInputs(stop_editing = 4))
    qa_step("a table that cannot be written leaves the snapshot", before, unname(tools::md5sum(snapshot)))
    qa_step("and the new outage is reported", 2L, length(ours()))

    # So does a write that loses its tail without raising anything.
    disk$full <- FALSE
    assign("saveRDS", function(object, file, ...) writeBin(charToRaw("half"), file), envir = helpers)
    suppressMessages(session$setInputs(stop_editing = 5))
    qa_step("a snapshot that cannot be read back replaces nothing", before, unname(tools::md5sum(snapshot)))
    rm("saveRDS", envir = helpers)
  })
})

test_that("OQ-APP-091 | a restored dataset whose saved table is gone is pending | REQ-APP-072", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()
  testthat::local_mocked_bindings(
    showNotification = function(ui, ..., id = NULL) invisible(id),
    .package = "shiny"
  )
  client <- strrep("9", 31)
  client <- paste0(client, "a")
  tables <- NULL

  shiny::testServer(app, {
    session$setInputs(dta_client_id = client)
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    session$setInputs(up_1_1 = qapp_file_input("clinical_data.csv"))
    session$setInputs(check_all = 1)
    qa_check("the dataset has a verdict before the session ends", !identical(rv$status[["clinical_data"]], "pending"))
    snapshot <- list.files(tempdir(), "^dtatools_app_session.*[.]rds$", full.names = TRUE)
    tables <<- sub("[.]rds$", "_tables", snapshot)
    session$close()
  })
  unlink(list.files(tables, full.names = TRUE))

  shiny::testServer(app, {
    session$setInputs(dta_client_id = client)
    session$setInputs(restore_session = 1)
    qa_step("the restored dataset is pending", "pending", rv$status[["clinical_data"]])
  })
  qapp_clean_session_files()
})

test_that("OQ-APP-092 | a metadata field reporting the stored value leaves unapplied Raw YAML text alone | REQ-APP-073", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()
  shiny::testServer(app, {
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    qapp_unlock_editing(session)
    title <- as.character(DTAtools::metadata(rv$dta)@title)
    rv$yaml_text <- "typed but not applied"
    session$setInputs(md_title = title)
    session$elapse(1000)
    qa_step("the unapplied text is still there", "typed but not applied", rv$yaml_text)
    session$setInputs(md_title = "Changed on purpose")
    session$elapse(1000)
    qa_step("a real edit is saved", "Changed on purpose", as.character(DTAtools::metadata(rv$dta)@title))
  })
  qapp_clean_session_files()
})

test_that("OQ-APP-093 | an entry that was not saved or not applied is reported | REQ-APP-074 | tags: white-box", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()
  shown <- character(0)
  testthat::local_mocked_bindings(
    showNotification = function(ui, ...) {
      shown <<- c(shown, paste(as.character(ui), collapse = " "))
      invisible(NULL)
    },
    .package = "shiny"
  )
  said <- function(text) any(grepl(text, shown, fixed = TRUE))

  shiny::testServer(app, {
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    qapp_unlock_editing(session)
    title <- as.character(DTAtools::metadata(rv$dta)@title)
    session$setInputs(md_title = title, md_version = "9.9")
    session$elapse(800)

    session$setInputs(md_title = "  ")
    session$elapse(800)
    qa_check("an emptied Title is reported", said("Title is required"))
    qa_step("and keeps its value", title, as.character(DTAtools::metadata(rv$dta)@title))
    session$setInputs(md_version = "")
    session$elapse(800)
    qa_check("an emptied Version is reported", said("Version is required"))
    qa_step("and keeps its value", "9.9", as.character(DTAtools::metadata(rv$dta)@version))

    pasted <- sub("(?m)^(\\s*version:).*$", "\\1 '1.1'", rv$yaml_text, perl = TRUE)
    session$setInputs(raw_yaml_editor = pasted, apply_yaml = 1)
    qa_step("Apply changes keeps the version", "9.9", as.character(DTAtools::metadata(rv$dta)@version))
    qa_check("and says the pasted one was not applied", said("The pasted version '1.1' was not applied"))

    before <- rv$yaml_text
    # with_*, not local_*: a local_* inside testServer() is never undone.
    testthat::with_mocked_bindings(
      {
        session$setInputs(md_title = "A new title")
        session$elapse(800)
      },
      as.yaml = function(...) stop("cannot serialise"),
      .package = "yaml"
    )
    qa_step("the Raw YAML text is left as it was", before, rv$yaml_text)
    qa_check("and is said to be out of date", said("Raw YAML is out of date"))
  })
  qapp_clean_session_files()
})

test_that("OQ-APP-094 | a file count that is not whole and a rule number no rule has are refused, and row labels count towards the size limit | REQ-APP-075 | tags: white-box", {
  qapp_skip_unless_app_installed()
  dta <- DTAtools::read_dta_from_yaml(system.file("extdata", "clinical_dta.yaml", package = "DTAtools"))

  res <- qapp_fn("dta_set_handler")(dta, "clinical_data",
    index = 1, filename = "clinical_data.*.csv$", type = "csv", pattern = TRUE,
    number_of_files = 2.5
  )
  qa_step("2.5 files are refused", FALSE, res$ok)
  res <- qapp_fn("dta_set_rule")(dta, "clinical_data",
    index = 99, id = "stale_edit", type = "col_unique", columns = "STUDYID"
  )
  qa_step("a change to rule 99 of a document without one is refused", FALSE, res$ok)

  labels <- lapply(seq_len(5), function(i) list(id = paste0("g", i)))
  doc <- list(datasets = list(list(id = "m", type = "matrix", row_labels = labels)))
  cap <- qapp_fn("dta_check_spec_cardinality")
  qa_check("five row labels are within a limit of five", isTRUE(cap(doc, max_objects = 5)))
  qa_check("and over a limit of four", inherits(tryCatch(cap(doc, max_objects = 4), error = identity), "error"))
})

test_that("OQ-APP-095 | the staged copy of an upload is deleted when it is refused, replaced, discarded or left at session end | REQ-APP-076", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()
  # The app's own staging folders; the upload folders of this harness are not named so.
  staged <- function() {
    d <- list.dirs(tempdir(), recursive = FALSE)
    d[grepl("^dta_upload_", basename(d)) & !grepl("^dta_upload_delivery_", basename(d))]
  }
  before <- staged()

  spec <- file.path(qa_tempdir(), "spec.yaml")
  writeLines(c(
    "metadata:", "  title: Refused upload", "  version: \"1\"", "datasets:", "  - id: dm",
    "    type: tabular", "    files: {filename: dm.sas7bdat, type: sas7bdat}",
    "    columns:", "      - {id: USUBJID, type: SAS Char}"
  ), spec)
  junk <- file.path(qa_tempdir(), "dm.sas7bdat")
  writeLines("not a SAS dataset", junk)
  shiny::testServer(app, {
    session$setInputs(dta_file = qapp_upload_value(spec, "spec.yaml"))
    session$setInputs(up_1_1 = qapp_upload_value(junk, "dm.sas7bdat"))
    qa_step("an upload that cannot be read binds nothing", 0L, length(rv$uploads))
    qa_step("and leaves no staged copy", 0L, length(setdiff(staged(), before)))
  })
  qapp_clean_session_files()

  shiny::testServer(app, {
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    session$setInputs(up_1_1 = qapp_file_input("clinical_data.csv"))
    first <- setdiff(staged(), before)
    qa_step("a loaded file has one staged copy", 1L, length(first))
    session$setInputs(up_1_1 = qapp_file_input("clinical_data.csv"))
    session$setInputs(confirm_overwrite = 1)
    second <- setdiff(staged(), before)
    qa_check("after an overwrite only the new copy is left", length(second) == 1L && !identical(second, first))
    session$setInputs(discard_all = 1)
    session$setInputs(confirm_discard_all = 1)
    qa_step("after Discard all none is left", 0L, length(setdiff(staged(), before)))
    session$setInputs(up_1_1 = qapp_file_input("clinical_data.csv"))
    session$close()
  })
  qa_step("nor after the session ends", 0L, length(setdiff(staged(), before)))
  qapp_clean_session_files()
})

test_that("OQ-APP-096 | a closed editor renders nothing and the two questions cannot be dismissed | REQ-APP-077", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()
  modals <- character(0)
  testthat::local_mocked_bindings(
    showModal = function(ui, ...) {
      modals <<- c(modals, paste(as.character(ui), collapse = ""))
      invisible(NULL)
    },
    .package = "shiny"
  )

  shiny::testServer(app, {
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    qapp_unlock_editing(session)
    session$setInputs(edit_cols = 1)
    qa_check("an open column editor shows its Add button", grepl("col_add", qapp_ui_text(output$col_modal_body), fixed = TRUE))
    session$setInputs(dta_modal_state = list(event = "hidden", kind = "spec_editor", id = rv$editor_open, at = 1))
    qa_check(
      "once the dialog has gone it renders nothing",
      inherits(tryCatch(output$col_modal_body, error = identity), "shiny.silent.error")
    )

    session$setInputs(up_1_1 = qapp_file_input("clinical_data.csv"))
    session$setInputs(up_1_1 = qapp_file_input("clinical_data.csv"))
    overwrite <- modals[length(modals)]
    qa_check("the overwrite question ignores Escape", grepl("data-bs-keyboard=\"false\"", overwrite, fixed = TRUE))
    session$setInputs(cancel_overwrite = 1)
    session$setInputs(edit_files = 1)
    session$setInputs(file_del_click = 1)
    remove <- modals[length(modals)]
    qa_check(
      "and so does the question whether to remove a file entry",
      grepl("cancel_remove_handler", remove, fixed = TRUE) && grepl("data-bs-keyboard=\"false\"", remove, fixed = TRUE)
    )
  })
  qapp_clean_session_files()
})

test_that("OQ-APP-097 | a date bound of a rule must be an ISO date, with an optional time | REQ-APP-078 | tags: white-box", {
  qapp_skip_unless_app_installed()
  parse <- qapp_fn("parse_form_value")
  read <- function(text) tryCatch(parse("greater_equal", text, "temporal"), error = identity)

  qa_step("an ISO date is kept", "2025-01-31", read("2025-01-31"))
  qa_step("with a time", "2025-01-31 08:30", read("2025-01-31 08:30"))
  qa_step("with a time and its offset from UTC", "2025-01-31 08:30+01:00", read("2025-01-31 08:30+01:00"))
  qa_step("a leap day is a date", "2024-02-29", read("2024-02-29"))
  for (bad in c("2025-02-30", "yesterday", "01/02/2025", "2025-01-31 24:00", "2025-01-31 08:30+0100")) {
    qa_check(paste("refused:", bad), inherits(read(bad), "dta_form_value_error"))
  }
  qa_check("and the message names the bound", grepl("yesterday", conditionMessage(read("yesterday")), fixed = TRUE))
  qa_step("a time column takes a time as its bound", "08:30:00", parse("greater_equal", "08:30:00", "time"))
})

# A specification of one CSV dataset with a text key and a numeric column.
qs_read_spec <- function(dir) {
  path <- file.path(dir, "read.yaml")
  writeLines(c(
    "metadata:", "  title: Read again", '  version: "1.0"', "datasets:",
    "  - id: dm", "    type: tabular",
    '    files: {filename: "dm.csv", type: csv}',
    "    columns:", "      - {id: ID, type: SAS Char}", "      - {id: V, type: SAS Num}"
  ), path)
  path
}

# Two file datasets: "raw" requires a.txt and b.txt (b.txt inside `container`,
# where one is given), "raw2" requires c.txt.
qs_two_files <- function(dir, container = NULL) {
  path <- file.path(dir, "two.yaml")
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
qs_txt <- function(dir, name) {
  path <- file.path(dir, paste0("src-", name))
  writeLines("content", path)
  qapp_upload_value(path, name)
}
qs_load_two <- function(session, spec) {
  dir <- dirname(spec)
  session$setInputs(dta_client_id = strrep("6", 32))
  session$setInputs(dta_file = qapp_upload_value(spec, "two.yaml"))
  session$setInputs(up_1_1 = qs_txt(dir, "a.txt"))
  session$setInputs(up_1_2 = qs_txt(dir, "b.txt"))
  session$setInputs(up_2_1 = qs_txt(dir, "c.txt"))
  session$setInputs(check_all = 1)
}

test_that("OQ-APP-100 | a loaded file is read again when its column types change, and unloaded when it cannot be | REQ-APP-079", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()
  dir <- qa_tempdir()
  data <- file.path(dir, "dm.csv")
  # Two values that are not the same as text and as numbers.
  writeLines(c("ID,V", "A,007", "B,010"), data)
  values <- function(dta) {
    as.data.frame(dta@datasets[["dm"]]@tables[["dm"]])$V
  }
  save_type <- function(session, type) {
    session$setInputs(edit_cols = 1)
    session$setInputs(col_edit_click = 2)
    session$setInputs(
      col_id = "V", col_label = "", col_backend = "SAS", col_type = type,
      col_format = "", col_length = "", col_nullable = TRUE, col_values = "",
      col_pattern = "", col_desc = ""
    )
    session$setInputs(col_save = if (type == "Char") 1 else 2)
  }

  shiny::testServer(app, {
    session$setInputs(dta_file = qapp_upload_value(qs_read_spec(dir), "read.yaml"))
    session$setInputs(up_1_1 = qapp_upload_value(data, "dm.csv"))
    session$setInputs(check_all = 1)
    qa_step("as numbers the values are 7 and 10", c(7, 10), values(rv$dta))

    qapp_unlock_editing(session)
    before <- rv$dta
    session$setInputs(edit_cols = 1)
    session$setInputs(col_edit_click = 2)
    session$setInputs(
      col_id = "V", col_label = "", col_backend = "SAS", col_type = "Num",
      col_format = "", col_length = "", col_nullable = FALSE, col_values = "",
      col_pattern = "", col_desc = ""
    )
    session$setInputs(col_save = 3)
    qa_check("a form saved as it was shown keeps data and result", identical(rv$dta, before))
    save_type(session, "Char")
    qa_step("as text they are what the file holds", c("007", "010"), values(rv$dta))
    qa_step("and the dataset was checked again", "pass", as_status(rv$status, "dm"))

    unlink(rv$uploads[["dm||1"]][[1]]$path)
    save_type(session, "Num")
    qa_step("a file that is gone leaves nothing loaded", 0L, length(rv$dta@datasets[["dm"]]@tables))
    qa_step("no verdict", "nodata", as_status(rv$status, "dm"))
    qa_step("and is named under the load errors", "dm", rv$load_errors$table)

    # Loaded again, then its file gone: the order of its columns, edited
    # without the file, changes nothing.
    session$setInputs(up_1_1 = qapp_upload_value(data, "dm.csv"))
    session$setInputs(check_all = 2)
    unlink(rv$uploads[["dm||1"]][[1]]$path)
    swapped <- readLines(file.path(dir, "read.yaml"))
    swapped[length(swapped) - 1:0] <- swapped[length(swapped) - 0:1]
    session$setInputs(raw_yaml_editor = paste(swapped, collapse = "\n"))
    session$setInputs(apply_yaml = 1)
    qa_step("moving a column keeps the table", 1L, length(rv$dta@datasets[["dm"]]@tables))
    qa_step("which passes", "pass", as_status(rv$status, "dm"))
  })

  # An empty label or pattern text reads in the form like none.
  empty <- readLines(file.path(dir, "read.yaml"))
  empty[length(empty)] <- '      - {id: V, type: SAS Num, label: "", pattern: ""}'
  writeLines(empty, file.path(dir, "empty.yaml"))
  shiny::testServer(app, {
    session$setInputs(dta_file = qapp_upload_value(file.path(dir, "empty.yaml"), "empty.yaml"))
    qapp_unlock_editing(session)
    before <- rv$dta
    session$setInputs(edit_cols = 1)
    session$setInputs(col_edit_click = 2)
    session$setInputs(
      col_id = "V", col_label = "", col_backend = "SAS", col_type = "Num",
      col_format = "", col_length = "", col_nullable = FALSE, col_values = "",
      col_pattern = "", col_desc = ""
    )
    session$setInputs(col_save = 1)
    qa_check("a form with empty texts saved as shown changes nothing", identical(rv$dta, before))
  })

  # A matrix: what only judges its cells is not part of reading them.
  counts <- file.path(dir, "counts.tsv")
  writeLines(c("gene\tS1", "g1\t5"), counts)
  matrix_spec <- function(type, extra) {
    c(
      "metadata:", "  title: Matrix", '  version: "1.0"', "datasets:",
      "  - id: m", "    type: matrix",
      '    files: {filename: "counts.tsv", type: tsv}',
      "    row_labels:", "      - {id: gene, type: SAS Char}",
      "    matrix:", sprintf("      cells: {type: %s%s}", type, extra)
    )
  }
  spec <- file.path(dir, "matrix.yaml")
  writeLines(matrix_spec("SAS Num", ", range: {min: 0}"), spec)

  shiny::testServer(app, {
    session$setInputs(dta_file = qapp_upload_value(spec, "matrix.yaml"))
    session$setInputs(up_1_1 = qapp_upload_value(counts, "counts.tsv"))
    session$setInputs(check_all = 1)
    qa_step("the matrix passes", "pass", as_status(rv$status, "m"))
    qapp_unlock_editing(session)
    unlink(rv$uploads[["m||1"]][[1]]$path)

    wider <- matrix_spec("SAS Num", ", range: {min: -1}")
    session$setInputs(raw_yaml_editor = paste(wider, collapse = "\n"))
    session$setInputs(apply_yaml = 1)
    qa_step("a range keeps the table", 1L, length(rv$dta@datasets[["m"]]@tables))
    qa_step("which passes under it", "pass", as_status(rv$status, "m"))

    session$setInputs(raw_yaml_editor = paste(matrix_spec("SAS Char", ""), collapse = "\n"))
    session$setInputs(apply_yaml = 2)
    qa_step("another cell type needs the file again", 0L, length(rv$dta@datasets[["m"]]@tables))
    qa_step("no verdict is left", "nodata", as_status(rv$status, "m"))
  })
  qapp_clean_session_files()
})

test_that("OQ-APP-101 | a check that fails as a whole leaves no verdict | REQ-APP-080", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()
  testthat::local_mocked_bindings(
    showNotification = function(ui, ..., id = NULL) invisible(id),
    .package = "shiny"
  )
  dir <- qa_tempdir()
  data <- file.path(dir, "dm.csv")
  writeLines(c("ID,V", "A,1", "B,2"), data)

  shiny::testServer(app, {
    session$setInputs(dta_file = qapp_upload_value(qs_read_spec(dir), "read.yaml"))
    session$setInputs(up_1_1 = qapp_upload_value(data, "dm.csv"))
    session$setInputs(check_all = 1)
    qa_step("the delivery passes", "pass", as_status(rv$status, "dm"))

    # The check fails as a whole.
    server_env <- environment(yaml_or_notify)
    assign("dta_check", function(dta, dataset = NULL) list(ok = FALSE, error = "boom"), envir = server_env)
    session$setInputs(check_all = 2)
    rm("dta_check", envir = server_env)
    qa_step("the dataset is pending", "pending", as_status(rv$status, "dm"))
    qa_step("and keeps no result", 0L, length(rv$dta@datasets[["dm"]]@validation_index))
  })
  qapp_clean_session_files()
})

test_that("OQ-APP-102 | a restored streamed table is judged by the rows it shows, and a streamed matrix is not restored | REQ-APP-081", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()
  testthat::local_mocked_bindings(
    showNotification = function(ui, ..., id = NULL) invisible(id),
    .package = "shiny"
  )
  dir <- qa_tempdir()
  data <- file.path(dir, "dm.csv")
  writeLines(c("ID,V", "A,1", "B,2"), data)
  withr::local_options(DTAtools.stream_threshold = 0)

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("8", 32))
    session$setInputs(dta_file = qapp_upload_value(qs_read_spec(dir), "read.yaml"))
    session$setInputs(up_1_1 = qapp_upload_value(data, "dm.csv"))
    session$setInputs(check_all = 1)
    qa_step("the delivery passes", "pass", as_status(rv$status, "dm"))

    # Rewritten after the autosave copied its rows: V no longer a number.
    writeLines(c("ID,V", "A,x", "B,2"), rv$uploads[["dm||1"]][[1]]$path)
    session$setInputs(check_all = 2)
    qa_step("the rewritten file fails", "fail", as_status(rv$status, "dm"))

    session$setInputs(restore_session = 1)
    restored <- rv$dta@datasets[["dm"]]@tables[["dm"]]
    qa_check("the table is streamed again", inherits(restored, "Dataset"))
    # Which rows the autosave holds depends on whether check() took the new
    # file up; either way the verdict must be theirs.
    shown <- as.data.frame(restored)$V
    qa_check("its rows are those of the old file or of the new", shown[[1]] %in% c("1", "x"))
    verdict <- if (shown[[1]] == "1") "pass" else "fail"
    qa_step("and the verdict is theirs", verdict, as_status(rv$status, "dm"))

    # What "Start over" in a second tab does to the shared autosave.
    session_tables()$clear()
    session$setInputs(check_all = 3)
    qa_step("discarding the autosave leaves the rows", shown, as.data.frame(rv$dta@datasets[["dm"]]@tables[["dm"]])$V)
    qa_step("and their verdict", verdict, as_status(rv$status, "dm"))
  })
  qapp_clean_session_files()

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("8", 32))
    session$setInputs(dta_file = qapp_file_input("matrix_dta.yaml"))
    session$setInputs(up_1_1 = qapp_file_input("matrix_gene_counts.tsv"))
    session$setInputs(check_all = 1)
    session$setInputs(restore_session = 1)
    qa_step("a streamed matrix table is not restored", 0L, length(rv$dta@datasets[["gene_counts"]]@tables))
    qa_step("its dataset is pending", "pending", as_status(rv$status, "gene_counts"))
    qa_step("and no file is listed as loaded", 0L, length(rv$uploads[["gene_counts||1"]]))
  })
  qapp_clean_session_files()
})

test_that("OQ-APP-103 | a restored file dataset is judged by its files as they are | REQ-APP-082", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()
  testthat::local_mocked_bindings(
    showNotification = function(ui, ..., id = NULL) invisible(id),
    .package = "shiny"
  )
  loaded <- function(session) {
    session$setInputs(dta_client_id = strrep("7", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta_with_file_dataset.yaml"))
    session$setInputs(up_2_1 = qapp_file_input("clinical_data2.csv.gz"))
    session$setInputs(check_all = 1)
  }

  shiny::testServer(app, {
    loaded(session)
    qa_step("the file passes", "pass", as_status(rv$status, "raw_export"))
    # An empty file fails a file dataset.
    file.create(rv$uploads[["raw_export||1"]][[1]]$path)
    session$setInputs(restore_session = 1)
    qa_step("emptied, it fails after the restore", "fail", as_status(rv$status, "raw_export"))
  })
  qapp_clean_session_files()

  shiny::testServer(app, {
    loaded(session)
    unlink(rv$uploads[["raw_export||1"]][[1]]$path)
    session$setInputs(restore_session = 1)
    qa_step("a file that is gone is not loaded", 0L, length(rv$dta@datasets[["raw_export"]]@file_paths))
    qa_step("and the dataset is pending", "pending", as_status(rv$status, "raw_export"))
  })
  qapp_clean_session_files()

  spec <- qs_two_files(qa_tempdir())
  shiny::testServer(app, {
    qs_load_two(session, spec)
    unlink(rv$uploads[["raw||1"]][[1]]$path)
    session$setInputs(restore_session = 1)
    qa_step("with one of two required files gone, it fails", "fail", as_status(rv$status, "raw"))
  })
  qapp_clean_session_files()
})

test_that("OQ-APP-113 | no result is shown after a restore or in the summary that the data no longer give | REQ-APP-091", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()
  testthat::local_mocked_bindings(
    showNotification = function(ui, ..., id = NULL) invisible(id),
    .package = "shiny"
  )
  dir <- qa_tempdir()
  data <- file.path(dir, "dm.csv")
  writeLines(c("ID,V", "A,1", "B,2"), data)

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("8", 32))
    session$setInputs(dta_file = qapp_upload_value(qs_read_spec(dir), "read.yaml"))
    session$setInputs(up_1_1 = qapp_upload_value(data, "dm.csv"))
    session$setInputs(check_all = 1)
    session$setInputs(restore_session = 1)
    qa_step("unchanged data pass after the restore", "pass", as_status(rv$status, "dm"))

    # The autosave's table file changes on disk: V is a number column.
    # A table file the next save no longer uses may still lie beside it.
    for (file in list.files(attr(session_tables(), "dir"), full.names = TRUE)) {
      rows <- as.data.frame(arrow::read_ipc_file(file, mmap = FALSE))
      rows$V <- c("x", "2")
      arrow::write_ipc_file(arrow::as_arrow_table(rows), file)
    }
    session$setInputs(restore_session = 2)
    qa_step("changed data fail, whatever verdict was saved", "fail", as_status(rv$status, "dm"))
  })
  qapp_clean_session_files()

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("7", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta_with_file_dataset.yaml"))
    session$setInputs(up_2_1 = qapp_file_input("clinical_data2.csv.gz"))
    session$setInputs(check_all = 1)
    qa_check("the summary counts the pass", grepl("1 passed, 0 failed", validation_report_html(), fixed = TRUE))

    file.create(rv$uploads[["raw_export||1"]][[1]]$path)
    qa_check("and not once the file has changed", grepl("0 passed, 0 failed", validation_report_html(), fixed = TRUE))
    rv$active <- "raw_export"
    qa_check(
      "the exported messages say the result is outdated",
      any(grepl("result is outdated", readLines(output$dl_msgs_csv), fixed = TRUE))
    )
  })
  qapp_clean_session_files()
})

test_that("OQ-APP-104 | a rule bound changed in its eighth digit through Raw YAML drops the verdict | REQ-APP-083", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()
  dir <- qa_tempdir()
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
  path <- file.path(dir, "bound.yaml")
  writeLines(spec("0.12345672"), path)
  data <- file.path(dir, "dm.csv")
  # The delivered value is the old upper bound: inside it, above the new one.
  writeLines(c("V", "0.12345672"), data)

  shiny::testServer(app, {
    session$setInputs(dta_file = qapp_upload_value(path, "bound.yaml"))
    session$setInputs(up_1_1 = qapp_upload_value(data, "dm.csv"))
    session$setInputs(check_all = 1)
    qa_step("the delivery passes", "pass", as_status(rv$status, "dm"))
    qapp_unlock_editing(session)

    session$setInputs(raw_yaml_editor = paste(spec("0.12345671"), collapse = "\n"))
    session$setInputs(apply_yaml = 1)
    qa_step("under the lower bound it fails, without pressing check", "fail", as_status(rv$status, "dm"))
  })
  qapp_clean_session_files()

  # The comparison made to fail, for the columns and rules of a dataset only:
  # no specification read from YAML does that by itself.
  writeLines(spec("0.5"), path)
  write_yaml <- yaml::as.yaml
  testthat::local_mocked_bindings(
    as.yaml = function(x, ...) {
      if (identical(names(x), c("columns", "rules"))) stop("cannot be written")
      write_yaml(x, ...)
    },
    .package = "yaml"
  )
  shiny::testServer(app, {
    session$setInputs(dta_file = qapp_upload_value(path, "bound.yaml"))
    session$setInputs(up_1_1 = qapp_upload_value(data, "dm.csv"))
    session$setInputs(check_all = 1)
    qa_step("the delivery passes again", "pass", as_status(rv$status, "dm"))
    qapp_unlock_editing(session)

    session$setInputs(raw_yaml_editor = paste(spec("0.1"), collapse = "\n"))
    session$setInputs(apply_yaml = 1)
    qa_step("with a bound below the value it fails", "fail", as_status(rv$status, "dm"))
  })
  qapp_clean_session_files()
})

test_that("OQ-APP-108 | a removed file leaves no verdict, and checking another dataset does not bring one back | REQ-APP-087", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()
  testthat::local_mocked_bindings(
    showNotification = function(ui, ..., id = NULL) invisible(id),
    .package = "shiny"
  )
  spec <- qs_two_files(qa_tempdir())

  shiny::testServer(app, {
    qs_load_two(session, spec)
    qa_step("both pass", c("pass", "pass"), c(as_status(rv$status, "raw"), as_status(rv$status, "raw2")))
    do_remove_file("raw", 2L, rv$uploads[["raw||2"]][[1]]$table)
    qa_step("no result is left", 0L, length(rv$dta@datasets[["raw"]]@validation_index))
    rv$active <- "raw2"
    session$setInputs(check_one = 1)
    qa_step("the other is checked, this one stays pending", c("pending", "pass"), c(as_status(rv$status, "raw"), as_status(rv$status, "raw2")))

    session$setInputs(check_all = 2)
    qa_step("without b.txt it fails", "fail", as_status(rv$status, "raw"))
    session$setInputs(up_1_2 = qs_txt(dirname(spec), "b.txt"))
    qa_step("a file that arrives leaves no result", 0L, length(rv$dta@datasets[["raw"]]@validation_index))
    qa_step("and the dataset pending", "pending", as_status(rv$status, "raw"))
    report <- paste(readLines(output$dl_msgs_html, warn = FALSE), collapse = " ")
    qa_check("the report no longer names it missing", !grepl("was not delivered", report, fixed = TRUE))
  })
  qapp_clean_session_files()
})

test_that("OQ-APP-109 | Replace does not undo what was loaded while its dialog was open | REQ-APP-088", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()
  testthat::local_mocked_bindings(
    showNotification = function(ui, ..., id = NULL) invisible(id),
    .package = "shiny"
  )
  dir <- qa_tempdir()
  spec <- qs_two_files(dir)

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("6", 32))
    session$setInputs(dta_file = qapp_upload_value(spec, "two.yaml"))
    session$setInputs(up_1_1 = qs_txt(dir, "a.txt"))
    session$setInputs(delivery_files = qs_txt(dir, "a.txt"))
    qa_check("the delivery waits for Replace", !is.null(rv$pending_upload$delivery))
    session$setInputs(up_2_1 = qs_txt(dir, "c.txt"))
    session$setInputs(confirm_overwrite = 1)
    qa_step("the file loaded meanwhile is still bound", 1L, length(rv$dta@datasets[["raw2"]]@file_paths))
    qa_step("and listed", 1L, length(rv$uploads[["raw2||1"]]))
  })
  qapp_clean_session_files()
})

test_that("OQ-APP-110 | a renamed container checks a file dataset again | REQ-APP-086", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()
  testthat::local_mocked_bindings(
    showNotification = function(ui, ..., id = NULL) invisible(id),
    .package = "shiny"
  )
  dir <- qa_tempdir()
  spec <- qs_two_files(dir, container = "old.zip")

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("6", 32))
    session$setInputs(dta_file = qapp_upload_value(spec, "two.yaml"))
    session$setInputs(up_1_1 = qs_txt(dir, "a.txt"))
    session$setInputs(check_all = 1)
    said <- function() paste(qapp_fn("dta_dataset_messages")(rv$dta, "raw")$message, collapse = " ")
    qa_check("the finding names the container", grepl("old.zip", said(), fixed = TRUE))
    key <- qapp_fn("dta_container_rows")(rv$dta)[[1]]$key
    ctr_commit(qapp_fn("dta_container_save")(rv$dta, key, "new.zip", "", FALSE), "Renamed.")
    qa_check("renamed, the old name is gone", !grepl("old.zip", said(), fixed = TRUE))
    qa_step("and it still fails", "fail", as_status(rv$status, "raw"))
  })
  qapp_clean_session_files()
})

# "both" holds a*.csv (one or two files) and b*.csv (exactly one).
qs_count_spec <- function(entries = c("a", "b"), title = "Count", encoding = "") {
  entry <- c(
    a = sprintf('      - {filename: "a.*[.]csv", type: csv, pattern: true, min_number_of_files: 1, max_number_of_files: 2%s}', encoding),
    b = '      - {filename: "b.*[.]csv", type: csv, pattern: true, number_of_files: 1}'
  )
  c(
    "metadata:", paste0("  title: ", title), '  version: "1.0"', "datasets:",
    "  - id: both", "    type: tabular", "    files:", unname(entry[entries]),
    "    columns:", "      - {id: V, type: SAS Char}"
  )
}

test_that("OQ-APP-111 | loaded files stay with their entry through Raw YAML, and a file no entry takes is named | REQ-APP-089", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()
  shown <- new.env()
  shown$said <- character(0)
  testthat::local_mocked_bindings(
    showNotification = function(ui, ..., id = NULL) {
      shown$said <- c(shown$said, paste(as.character(ui), collapse = ""))
      invisible(id)
    },
    .package = "shiny"
  )
  dir <- qa_tempdir()
  spec <- file.path(dir, "count.yaml")
  writeLines(qs_count_spec(), spec)
  data <- file.path(dir, "data.csv")
  writeBin(charToRaw("V\n\xc3\xa4\n"), data) # an a-umlaut in UTF-8
  value <- function(dta) as.data.frame(dta@datasets[["both"]]@tables[["a1"]])$V
  latin <- ", encoding: latin1"
  apply_spec <- function(session, lines, n) {
    session$setInputs(raw_yaml_editor = paste(lines, collapse = "\n"))
    session$setInputs(apply_yaml = n)
  }

  shiny::testServer(app, {
    session$setInputs(dta_file = qapp_upload_value(spec, "count.yaml"))
    session$setInputs(up_1_1 = qapp_upload_value(data, "a1.csv"))
    session$setInputs(up_1_1 = qapp_upload_value(data, "a2.csv"))
    session$setInputs(check_all = 1)
    qa_step("b's file is missing", "fail", as_status(rv$status, "both"))
    qapp_unlock_editing(session)

    apply_spec(session, qs_count_spec(encoding = latin), 1)
    qa_step("both files stay", 2L, length(rv$dta@datasets[["both"]]@tables))
    qa_step("read as latin1", "\u00c3\u00a4", value(rv$dta))

    apply_spec(session, qs_count_spec(c("b", "a"), encoding = latin), 2)
    session$setInputs(check_all = 2)
    qa_step("still missing after the entries changed places", "fail", as_status(rv$status, "both"))

    # The new pattern would still take both files.
    apply_spec(session, sub("a.*[.]csv", "a[0-9].*[.]csv", qs_count_spec(), fixed = TRUE), 3)
    qa_step("a changed pattern unloads them", 0L, length(rv$dta@datasets[["both"]]@tables))
    qa_check(
      "and they are named, with what has to be done",
      any(grepl(
        "their file entry or dataset has changed: 'a1.csv' (both), 'a2.csv' (both). Load them again.",
        shown$said,
        fixed = TRUE
      ))
    )
  })
  qapp_clean_session_files()

  # Two entries name a.csv, one reading it as latin1 and holding it.
  twice <- function(entries) {
    c(
      "metadata:", "  title: Twice", '  version: "1.0"', "datasets:",
      "  - id: dm", "    type: tabular", "    files:", paste0("      - ", entries),
      "    columns:", "      - {id: V, type: SAS Char}"
    )
  }
  plain <- '{filename: "a.csv", type: csv}'
  writeLines(twice(c('{filename: "a.csv", type: csv, encoding: latin1}', plain)), spec)
  shiny::testServer(app, {
    session$setInputs(dta_file = qapp_upload_value(spec, "twice.yaml"))
    session$setInputs(up_1_1 = qapp_upload_value(data, "a.csv"))
    session$setInputs(check_all = 1)
    qapp_unlock_editing(session)

    apply_spec(session, twice(plain), 1)
    qa_step(
      "the entry that is left reads the file", "\u00e4",
      as.data.frame(rv$dta@datasets[["dm"]]@tables[["a"]])$V
    )
    qa_step("without the old result", "pending", as_status(rv$status, "dm"))
  })
  qapp_clean_session_files()

  # The file sits with the second of two equal entries; the first is edited.
  writeLines(twice(c(plain, plain)), spec)
  shiny::testServer(app, {
    session$setInputs(dta_file = qapp_upload_value(spec, "twice.yaml"))
    session$setInputs(up_1_2 = qapp_upload_value(data, "a.csv"))
    qapp_unlock_editing(session)

    apply_spec(session, twice(c('{filename: "a.csv", type: csv, encoding: latin1}', plain)), 1)
    qa_step(
      "the file stays with its own entry", "\u00e4",
      as.data.frame(rv$dta@datasets[["dm"]]@tables[["a"]])$V
    )
  })
  qapp_clean_session_files()
})

test_that("OQ-APP-112 | the reports count files and packaging as they are when written | REQ-APP-090", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()
  testthat::local_mocked_bindings(
    showNotification = function(ui, ..., id = NULL) invisible(id),
    .package = "shiny"
  )
  dir <- qa_tempdir()
  spec <- file.path(dir, "count.yaml")
  writeLines(qs_count_spec(), spec)
  data <- file.path(dir, "data.csv")
  writeLines(c("V", "x"), data)
  words <- function(path) {
    x <- paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = " ")
    x <- gsub("<style.*?</style>|<script.*?</script>", " ", x, perl = TRUE)
    gsub("\\s+", " ", gsub("<[^>]+>", " ", x))
  }
  has <- function(text, what) grepl(what, text, fixed = TRUE)

  shiny::testServer(app, {
    session$setInputs(dta_file = qapp_upload_value(spec, "count.yaml"))
    session$setInputs(up_1_1 = qapp_upload_value(data, "a1.csv"))
    session$setInputs(up_1_1 = qapp_upload_value(data, "a2.csv"))
    session$setInputs(check_all = 1)
    qapp_unlock_editing(session)
    session$setInputs(raw_yaml_editor = paste(qs_count_spec(title = "Other"), collapse = "\n"))
    session$setInputs(apply_yaml = 1)

    qa_step("the verdict is kept", "fail", as_status(rv$status, "both"))
    qa_check("the report keeps the count failure", has(words(output$dl_msgs_html), "both file count Fail"))
    qa_check("the summary names it", has(words(output$dl_validation_summary), "got 0"))

    # There is no report while nothing is checked, so the check comes first.
    session$setInputs(up_1_2 = qapp_upload_value(data, "b1.csv"))
    session$setInputs(check_all = 2)
    qa_step("with the file there it passes", "pass", as_status(rv$status, "both"))
    qa_check("and no count failure is reported", !has(words(output$dl_msgs_html), "file count"))
    ctr_commit(qapp_fn("dta_container_save")(rv$dta, NULL, "drop.zip", NULL, TRUE), "Added.")
    qa_check("a container wanted now is reported", has(words(output$dl_msgs_html), "container: a1.csv"))
  })
  qapp_clean_session_files()
})
