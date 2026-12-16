# Adding and removing whole datasets in the Shiny app (the sidebar's
# "+ Add dataset" button and the Edit menu's "Remove dataset" item, both of
# which appear only while Edit mode is on). This is a different mutation from
# dta_set_dataset_meta() (test-shinyapp-dataset-meta.R), which edits an
# EXISTING dataset's fields in place -- these two helpers add or remove an
# entire entry from `dta@datasets`.
#
# `dta_add_dataset()` always APPENDS: every nav button, upload slot and
# example picker in the app is keyed by the dataset's POSITION in
# `dta@datasets`, resolved to a name only at click time, so appending is the
# only growth of the list that cannot silently repoint an existing control at
# the wrong dataset. `dta_remove_dataset()` is allowed to take the DTA down to
# zero datasets -- the workspace UI does not require at least one to render.
#
# Both return dta_try(); neither throws, so every failure here is asserted via
# `r$ok`/`r$error`, never via expect_error().

# ---- Adding a dataset -------------------------------------------------------

test_that("dta_add_dataset creates a tabular dataset with zero columns", {
  add <- app_fn("dta_add_dataset")

  r <- add(app_fixture_dta(), "new_ds", type = "tabular")

  expect_true(r$ok)
  ds <- DTAtools::datasets(r$value, "new_ds")
  expect_true(inherits(ds, "DTAtools::DTADataSetTabular"))
  expect_equal(ds@type, "tabular")
  expect_equal(length(ds@specs@columns), 0)
})

test_that("dta_add_dataset creates a file dataset", {
  add <- app_fn("dta_add_dataset")

  r <- add(app_fixture_dta(), "new_ds", type = "file")

  expect_true(r$ok)
  ds <- DTAtools::datasets(r$value, "new_ds")
  expect_true(inherits(ds, "DTAtools::DTADataSetFile"))
  expect_equal(ds@type, "file")
})

test_that("the default type is tabular when type is not supplied", {
  add <- app_fn("dta_add_dataset")

  r <- add(app_fixture_dta(), "new_ds")

  expect_true(r$ok)
  expect_true(inherits(
    DTAtools::datasets(r$value, "new_ds"),
    "DTAtools::DTADataSetTabular"
  ))
})

test_that("an unrecognised type is rejected, changing nothing", {
  add <- app_fn("dta_add_dataset")
  names_fn <- app_fn("dta_dataset_names")

  dta <- app_fixture_dta()
  r <- add(dta, "new_ds", type = "spreadsheet")

  expect_false(r$ok)
  expect_match(r$error, "must be one of")
  expect_equal(names_fn(dta), "clinical_data")
})

test_that("a duplicate id is rejected, changing nothing", {
  add <- app_fn("dta_add_dataset")
  names_fn <- app_fn("dta_dataset_names")

  dta <- app_fixture_dta()
  r <- add(dta, "clinical_data")

  expect_false(r$ok)
  expect_match(r$error, "A dataset with ID 'clinical_data' already exists.", fixed = TRUE)
  # The DTA handed in is untouched: the collision was caught before any write.
  expect_equal(names_fn(dta), "clinical_data")
})

test_that("an empty id is rejected with a message rather than an S7 abort", {
  add <- app_fn("dta_add_dataset")

  for (bad in list("", "   ", NULL)) {
    r <- add(app_fixture_dta(), bad)
    expect_false(r$ok)
    expect_match(r$error, "A dataset ID is required.", fixed = TRUE)
  }
})

test_that("an id is trimmed before it is stored", {
  add <- app_fn("dta_add_dataset")
  names_fn <- app_fn("dta_dataset_names")

  r <- add(app_fixture_dta(), "  new_ds  ")

  expect_true(r$ok)
  expect_true("new_ds" %in% names_fn(r$value))
  expect_false("  new_ds  " %in% names_fn(r$value))
  expect_equal(DTAtools::datasets(r$value, "new_ds")@id, "new_ds")
})

test_that("a name and a description are stored, and blank ones are unset rather than empty", {
  add <- app_fn("dta_add_dataset")

  with_both <- add(app_fixture_dta(), "new_ds",
    name = "A new dataset", description = "What it holds, in words"
  )
  expect_true(with_both$ok)
  ds <- DTAtools::datasets(with_both$value, "new_ds")
  expect_equal(ds@id, "new_ds")
  expect_equal(ds@name, "A new dataset")
  expect_equal(ds@description, "What it holds, in words")

  # Each is stored independently of the other.
  only_name <- add(app_fixture_dta(), "new_ds", name = "Only a label")
  expect_true(only_name$ok)
  ds <- DTAtools::datasets(only_name$value, "new_ds")
  expect_equal(ds@name, "Only a label")
  expect_null(ds@description)

  only_desc <- add(app_fixture_dta(), "new_ds", description = "Only a description")
  expect_true(only_desc$ok)
  ds <- DTAtools::datasets(only_desc$value, "new_ds")
  expect_null(ds@name)
  expect_equal(ds@description, "Only a description")

  for (blank in list("", "   ", NULL)) {
    r <- add(app_fixture_dta(), "new_ds", name = blank, description = blank)
    expect_true(r$ok)
    ds <- DTAtools::datasets(r$value, "new_ds")
    expect_null(ds@name)
    expect_null(ds@description)
  }
})

test_that("a name and a description reach a file dataset too", {
  add <- app_fn("dta_add_dataset")

  r <- add(app_fixture_dta(), "raw",
    type = "file",
    name = "Raw export", description = "The files as delivered"
  )

  expect_true(r$ok)
  ds <- DTAtools::datasets(r$value, "raw")
  expect_true(inherits(ds, "DTAtools::DTADataSetFile"))
  expect_equal(ds@id, "raw")
  expect_equal(ds@name, "Raw export")
  expect_equal(ds@description, "The files as delivered")
})

test_that("two datasets may be added with the same name, but not the same id", {
  add <- app_fn("dta_add_dataset")
  names_fn <- app_fn("dta_dataset_names")

  dta <- add(app_fixture_dta(), "first", name = "Shared label")$value
  r <- add(dta, "second", name = "Shared label")

  expect_true(r$ok)
  expect_equal(names_fn(r$value), c("clinical_data", "first", "second"))
  expect_equal(DTAtools::datasets(r$value, "second")@name, "Shared label")
})

test_that("a new dataset is appended last, leaving existing positions unchanged", {
  add <- app_fn("dta_add_dataset")
  names_fn <- app_fn("dta_dataset_names")

  dta <- DTAtools::create_example_DTA()
  expect_equal(names_fn(dta), c("demographics", "vitals"))

  r <- add(dta, "new_ds", type = "file")

  expect_true(r$ok)
  expect_equal(names_fn(r$value), c("demographics", "vitals", "new_ds"))
})

# ---- Round-trip regression guard --------------------------------------------

test_that("an added dataset of each type survives a YAML round trip", {
  # THE regression this guards: dta_add_dataset() builds an EMPTY
  # DTAColumnSpecCollection (columns = list()) for a tabular dataset, and
  # .dta_compact() then drops the resulting empty `columns:` key from the
  # serialized YAML entirely (see dta_to_yaml_text() above). Reading that
  # document back has to reconstruct a dataset with zero columns rather than
  # erroring or dropping the dataset -- this is a real bug another agent is
  # fixing in R/DTAColumnSpecCollection-class.R, not something to work around
  # here.
  add <- app_fn("dta_add_dataset")
  to_yaml <- app_fn("dta_to_yaml_text")
  read_yaml_text <- app_fn("dta_read_yaml_text")

  dta <- app_fixture_dta()
  dta <- add(dta, "new_tabular",
    type = "tabular", name = "New tabular", description = "Rows and columns"
  )$value
  dta <- add(dta, "new_file", type = "file")$value

  ser <- to_yaml(dta)
  expect_true(ser$ok)

  loaded <- read_yaml_text(ser$value)
  expect_true(loaded$ok)

  tab <- DTAtools::datasets(loaded$value, "new_tabular")
  fil <- DTAtools::datasets(loaded$value, "new_file")
  expect_true(inherits(tab, "DTAtools::DTADataSetTabular"))
  expect_equal(tab@type, "tabular")
  # id, name and description each come back as themselves -- none is read as
  # another (`name:` is a label and must not be taken for the identifier of an
  # entry that already carries an `id:`).
  expect_equal(tab@id, "new_tabular")
  expect_equal(tab@name, "New tabular")
  expect_equal(tab@description, "Rows and columns")
  expect_true(inherits(fil, "DTAtools::DTADataSetFile"))
  expect_equal(fil@type, "file")
  expect_equal(fil@id, "new_file")
  expect_null(fil@name)
  expect_null(fil@description)
})

# ---- Removing a dataset ------------------------------------------------------

test_that("dta_remove_dataset drops one dataset, keeping the others' order", {
  add <- app_fn("dta_add_dataset")
  remove <- app_fn("dta_remove_dataset")
  names_fn <- app_fn("dta_dataset_names")

  dta <- DTAtools::create_example_DTA()
  dta <- add(dta, "extra", type = "file")$value
  expect_equal(names_fn(dta), c("demographics", "vitals", "extra"))

  r <- remove(dta, "vitals")

  expect_true(r$ok)
  expect_equal(names_fn(r$value), c("demographics", "extra"))
})

test_that("removing a non-existent dataset fails with a message, changing nothing", {
  remove <- app_fn("dta_remove_dataset")
  names_fn <- app_fn("dta_dataset_names")

  dta <- app_fixture_dta()
  r <- remove(dta, "no_such_dataset")

  expect_false(r$ok)
  expect_match(r$error, "Dataset 'no_such_dataset' not found", fixed = TRUE)
  expect_equal(names_fn(dta), "clinical_data")
})

test_that("removing the only dataset leaves a valid DTA with zero datasets", {
  remove <- app_fn("dta_remove_dataset")
  names_fn <- app_fn("dta_dataset_names")

  r <- remove(app_fixture_dta(), "clinical_data")

  expect_true(r$ok)
  expect_true(inherits(r$value, "DTAtools::DTA"))
  expect_equal(names_fn(r$value), character(0))
})

# ---- the sidebar survives a dataset removal (server journey) ----------------
#
# THE REPORTED BUG: with two datasets, removing one made the sidebar's overview
# and Datasets list disappear. The removal itself was sound -- what vanished was
# the RENDER: at the time every rv$structure assignment re-rendered output$main
# (it now re-renders only on rv$doc_token: load/reset/restore), replacing
# the whole workspace DOM, and when the client re-binds the sidebar's uiOutputs
# it can misreport them as hidden (a visibility snapshot racing the DOM swap).
# Under the default suspendWhenHidden the server then never sends their HTML,
# and nothing in the sidebar ever re-triggers the visibility scan the way a
# nav_panel's shown.bs.tab does -- so the panels stayed blank.
#
# The race itself lives in the browser and is out of testServer's reach. What
# is pinned here instead is (a) the server-side contract that immunises the
# sidebar against it -- suspendWhenHidden = FALSE, so the server pushes these
# outputs no matter what visibility the client claims -- and (b) that the
# render path the user actually looks at survives the removal journey, by
# reading the outputs themselves rather than only rv$* (an output an app test
# never reads is an output the suite never renders).

sidebar_upload <- function(path, name = basename(path)) app_upload_value(path, name)

# What outputOptions() was told, in order, while one server session started.
#
# It cannot be read back: under shiny::testServer() the session's
# outputOptions() is a no-op that returns NULL for every output, so
# `outputOptions(output, id)$suspendWhenHidden` is NULL whatever the app set,
# and any expectation built on it passes whether or not the app opted out. The
# calls are recorded as they are made instead. The recorder replaces shiny's
# function for the test (the app calls it unqualified through the attached
# package), and a call that changes nothing the server could observe is still
# a call: what the contract needs is what the app ASKS for.
#
# Returns the final value asked for per output id -- shiny keeps the last --
# as a named list, and the number of calls seen, so that a recorder the app
# never reached is told apart from an app that asked for nothing.
record_output_options <- function() {
  calls <- list()
  recorder <- function(x, name, ...) {
    calls[[length(calls) + 1L]] <<- list(id = name, options = list(...))
    invisible(NULL)
  }
  testthat::local_mocked_bindings(
    outputOptions = recorder, .package = "shiny", .env = parent.frame()
  )
  function() {
    asked <- list()
    for (call in calls) {
      if ("suspendWhenHidden" %in% names(call$options)) {
        asked[[call$id]] <- call$options$suspendWhenHidden
      }
    }
    list(asked = asked, n_calls = length(calls))
  }
}

test_that("the outputs that must keep rendering while hidden opt out of suspendWhenHidden", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("DT")
  skip_if_not_installed("shinyjs")

  recorded <- record_output_options()
  shiny::testServer(.shiny_app_dir(), NULL)
  seen <- recorded()

  # The expected ids are written out by hand, one group per reason, and not
  # read back from the app. The reason for the sidebar and Delivery groups is
  # the one this file's header gives; the one for the modal group is documented
  # nowhere but in the app's own comments beside each opt-out, and is taken
  # from there.
  #
  # The sidebar. Its outputs are replaced as placeholders whenever the
  # workspace is re-rendered, and a visibility snapshot taken during that swap
  # can wrongly report them hidden; a suspended output then never sends its
  # HTML and nothing re-checks it (see the header above). edit_gate sits in
  # the brandbar, outside the swap, but re-renders at the very moment a
  # document loads, which is when a fresh page's first snapshot is unreliable;
  # the app opts it out with the sidebar outputs for that reason, and so does
  # this list.
  sidebar <- c(
    "workspace_header", "summary_metrics", "dataset_nav_ui", "add_dataset_ui",
    "validation_report_ui", "edit_gate", "delivery_panel"
  )
  # The two flags the Delivery conditionalPanels read. The panel is hidden
  # while its flag is FALSE, and a suspended output never tells the client the
  # flag became TRUE, so the drop zone would never appear.
  delivery <- c("delivery_zone", "delivery_block")
  # Outputs inside modal dialogs. A modal's output keeps the client's last
  # HTML, so the render that empties it once the dialog is closed has to run
  # even though the dialog is no longer on screen; otherwise a stale copy, and
  # its stale inputs, greets the next dialog.
  modal <- c(
    "template_picker_ui", "template_picker_list", "template_picker_detail",
    "amb_error", "ctr_modal_body", "ctr_modal_footer", "ctr_msg", "ctr_match",
    "ctr_default_warning", "mx_modal_body",
    # The column, rule, file and details editors: closed, they must render
    # nothing, or the next one opens on the last dataset's table.
    "file_modal_body", "file_tbl", "col_modal_body", "col_tbl",
    "rule_modal_body", "rule_tbl", "meta_modal_body"
  )

  # A recorder the app never reached would make every expectation below fail
  # for the wrong reason, so say so first.
  expect_gt(seen$n_calls, 0L)

  # Each one individually, so a failure names the output and the value asked
  # for, and so that a value of TRUE (or no value) is told apart from FALSE.
  for (id in c(sidebar, delivery, modal)) {
    expect_identical(
      seen$asked[[id]], FALSE,
      info = paste0("output$", id, " must be told suspendWhenHidden = FALSE")
    )
  }
  # And no other output: the list above is the whole contract, so an output
  # opted out without being listed has to be added here on purpose.
  expect_setequal(names(seen$asked), c(sidebar, delivery, modal))

  # The recorder takes any name, where shiny's own outputOptions() stops on one
  # that is not an output. An opt-out left behind by a renamed output would
  # break the real app and still match the list above, so each listed id is
  # also required to be defined as an output in the app's source: `output$id
  # <-`, or through the helper that defines the two Delivery flags.
  source_text <- app_source("app.R")
  for (id in c(sidebar, delivery, modal)) {
    defined <- grepl(sprintf("output\\$%s\\s*<-", id), source_text) ||
      grepl(sprintf("delivery_flag\\(\"%s\"", id), source_text)
    expect_true(defined, info = paste0("output$", id, " is not defined in app.R"))
  }
})

test_that("removing one of two datasets keeps the sidebar rendered", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("DT")
  skip_if_not_installed("shinyjs")

  shiny::testServer(.shiny_app_dir(), {
    session$setInputs(dta_file = sidebar_upload(app_fixture_path("clinical_dta.yaml")))
    unlock_editing(session)
    session$setInputs(add_ds_id = "second_ds", add_ds_type = "tabular")
    session$setInputs(add_ds_save = 1)
    expect_equal(names(rv$structure), c("clinical_data", "second_ds"))

    # The just-added dataset is active; remove it through the confirm modal.
    session$setInputs(remove_dataset = 1)
    session$setInputs(remove_dataset_confirm = 1)

    expect_equal(names(rv$structure), "clinical_data")
    expect_equal(rv$active, "clinical_data")
    expect_equal(names(rv$status), "clinical_data")

    # The panels the user looks at, not just the state behind them.
    nav <- paste(as.character(output$dataset_nav_ui$html), collapse = "")
    expect_match(nav, "clinical_data", fixed = TRUE)
    expect_false(grepl("second_ds", nav, fixed = TRUE))

    metrics <- paste(as.character(output$summary_metrics$html), collapse = "")
    expect_match(metrics, "dataset", fixed = TRUE)
    expect_match(metrics, ">1<") # one dataset left in the overview count

    header <- paste(as.character(output$workspace_header$html), collapse = "")
    expect_match(header, "workspace-header", fixed = TRUE)
  })
})

test_that("removing the first dataset keeps the sidebar pointing at the second", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("DT")
  skip_if_not_installed("shinyjs")

  shiny::testServer(.shiny_app_dir(), {
    session$setInputs(dta_file = sidebar_upload(app_fixture_path("clinical_dta.yaml")))
    unlock_editing(session)
    session$setInputs(add_ds_id = "second_ds", add_ds_type = "tabular")
    session$setInputs(add_ds_save = 1)

    # Select the FIRST dataset via its nav row, then remove it.
    session$setInputs(selds_1 = 1)
    expect_equal(rv$active, "clinical_data")
    session$setInputs(remove_dataset = 1)
    session$setInputs(remove_dataset_confirm = 1)

    expect_equal(names(rv$structure), "second_ds")
    expect_equal(rv$active, "second_ds")

    nav <- paste(as.character(output$dataset_nav_ui$html), collapse = "")
    expect_match(nav, "second_ds", fixed = TRUE)
    expect_false(grepl("clinical_data", nav, fixed = TRUE))
    expect_false(grepl("Clinical data table", nav, fixed = TRUE))
  })
})

# ---- the add-dataset dialog: id, name and description -----------------------
#
# A dataset is identified by its ID (required, the key in the specification and
# in every validation message); the name is its human-readable label and the
# description a long free text, both optional. The dialog asks for the three
# separately, and the app must put each where it belongs.

test_that("the add-dataset modal asks for an id, a name, a description and a type", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("DT")
  skip_if_not_installed("shinyjs")

  shiny::testServer(.shiny_app_dir(), {
    session$setInputs(dta_file = sidebar_upload(app_fixture_path("clinical_dta.yaml")))
    unlock_editing(session)
    session$setInputs(add_dataset_open = 1)

    html <- paste(as.character(output$add_ds_body$html), collapse = "")

    # The identifier and the label are two separate text inputs ...
    expect_match(html, '<input id="add_ds_id" type="text"', fixed = TRUE)
    expect_match(html, '<input id="add_ds_name" type="text"', fixed = TRUE)
    # ... the long description is a textarea, not a single line ...
    expect_match(html, '<textarea id="add_ds_description"', fixed = TRUE)
    # ... and the type chooser is still there.
    expect_match(html, 'name="add_ds_type"', fixed = TRUE)
    # Only the ID is marked required; the others say they are optional.
    expect_match(html, "Name (optional)", fixed = TRUE)
    expect_match(html, "Description (optional)", fixed = TRUE)
  })
})

test_that("saving the add-dataset dialog stores the id, name and description separately", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("DT")
  skip_if_not_installed("shinyjs")

  shiny::testServer(.shiny_app_dir(), {
    session$setInputs(dta_file = sidebar_upload(app_fixture_path("clinical_dta.yaml")))
    unlock_editing(session)
    session$setInputs(
      add_ds_id = "dm", add_ds_name = "Demographics",
      add_ds_description = "One row per subject.", add_ds_type = "tabular"
    )
    session$setInputs(add_ds_save = 1)

    expect_null(rv$add_ds_msg)
    expect_equal(names(rv$structure), c("clinical_data", "dm"))
    ds <- DTAtools::datasets(rv$dta, "dm")
    expect_equal(ds@id, "dm")
    expect_equal(ds@name, "Demographics")
    expect_equal(ds@description, "One row per subject.")
    # The structure carries the LABEL for the nav, not the id.
    expect_equal(rv$structure[["dm"]]$label, "Demographics")
  })
})

test_that("saving the add-dataset dialog with a blank name leaves the name unset", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("DT")
  skip_if_not_installed("shinyjs")

  shiny::testServer(.shiny_app_dir(), {
    session$setInputs(dta_file = sidebar_upload(app_fixture_path("clinical_dta.yaml")))
    unlock_editing(session)
    session$setInputs(
      add_ds_id = "dm", add_ds_name = "   ",
      add_ds_description = "", add_ds_type = "tabular"
    )
    session$setInputs(add_ds_save = 1)

    expect_null(rv$add_ds_msg)
    ds <- DTAtools::datasets(rv$dta, "dm")
    expect_null(ds@name)
    expect_null(ds@description)
    # With no name the nav label falls back to the id.
    expect_equal(rv$structure[["dm"]]$label, "dm")
  })
})

test_that("saving the add-dataset dialog without an id is rejected, naming the ID", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("DT")
  skip_if_not_installed("shinyjs")

  shiny::testServer(.shiny_app_dir(), {
    session$setInputs(dta_file = sidebar_upload(app_fixture_path("clinical_dta.yaml")))
    unlock_editing(session)
    # A name alone is not an identifier: the dataset cannot be keyed by it.
    session$setInputs(
      add_ds_id = "", add_ds_name = "Demographics", add_ds_type = "tabular"
    )
    session$setInputs(add_ds_save = 1)

    expect_false(rv$add_ds_msg$ok)
    expect_match(rv$add_ds_msg$error, "A dataset ID is required.", fixed = TRUE)
    expect_equal(names(rv$structure), "clinical_data")
  })
})

# ---- the workspace DOM is rebuilt only when the document changes -----------
#
# output$main (and output$floating_msgs, which shares the contract) depends on
# rv$doc_token alone; rv$structure is read under isolate(). doc_token is bumped
# exactly where the DOCUMENT changes identity -- apply_loaded() (a new load),
# confirm_reset, restore_session -- so document MUTATIONS (add / remove /
# rename a dataset, handler edits, a raw-YAML apply) no longer replace the
# whole workspace DOM. Each such swap reset the active nav tab and every file
# input, and re-opened the client-side visibility-snapshot race pinned above
# for every output in the swapped DOM, not just the immunised sidebar.
#
# The render dependency itself is out of testServer's reach (the HTML of a
# skipped re-render is indistinguishable from a re-render's), so what is
# pinned is its server-side contract: WHEN the token moves. Plus, by reading
# the outputs, that the token dependency actually re-renders the layout in
# both directions (workspace on load, landing on reset) -- the failure mode of
# an over-eager isolate() is a layout frozen on the landing page.

test_that("doc_token moves only on load, restore and reset -- not on mutations", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("DT")
  skip_if_not_installed("shinyjs")

  # A stale autosave from another test file (tempdir() is shared for the
  # whole run) must not leak into this test via a false restore.
  clean_session_file()
  shiny::testServer(.shiny_app_dir(), {
    # A client id first, so every autosave lands in a restorable session
    # file. This file's id must stay exclusive: every a-f letter is already
    # claimed by another shinyapp test file, hence a digit.
    session$setInputs(dta_client_id = strrep("1", 32))

    session$setInputs(dta_file = sidebar_upload(app_fixture_path("clinical_dta.yaml")))
    unlock_editing(session)
    expect_equal(rv$doc_token, 1)

    # Mutations of the loaded document: the token must not move.
    session$setInputs(add_ds_id = "second_ds", add_ds_type = "tabular")
    session$setInputs(add_ds_save = 1)
    expect_equal(names(rv$structure), c("clinical_data", "second_ds"))
    expect_equal(rv$doc_token, 1)

    session$setInputs(remove_dataset = 1)
    session$setInputs(remove_dataset_confirm = 1)
    expect_equal(names(rv$structure), "clinical_data")
    expect_equal(rv$doc_token, 1)

    # A raw-YAML apply rebuilds rv$structure too, but the workspace (and the
    # editor the user is typing in) must survive it.
    session$setInputs(raw_yaml_editor = rv$yaml_text)
    session$setInputs(apply_yaml = 1)
    expect_true(isTRUE(rv$yaml_msg$ok))
    expect_equal(rv$doc_token, 1)

    # Restoring the autosaved session replaces the document wholesale.
    session$setInputs(restore_session = 1)
    expect_equal(rv$doc_token, 2)

    # So does starting over.
    session$setInputs(confirm_reset = 1)
    expect_null(rv$structure)
    expect_equal(rv$doc_token, 3)
  })
})

test_that("the main layout follows doc_token: workspace on load, landing on reset", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("DT")
  skip_if_not_installed("shinyjs")

  shiny::testServer(.shiny_app_dir(), {
    session$setInputs(dta_file = sidebar_upload(app_fixture_path("clinical_dta.yaml")))

    main <- paste(as.character(output$main$html), collapse = "")
    expect_match(main, "check_all", fixed = TRUE) # workspace sidebar rendered
    dock <- paste(as.character(output$floating_msgs$html), collapse = "")
    expect_match(dock, "dta-msgs-dock", fixed = TRUE)

    session$setInputs(reset_app = 1)
    session$setInputs(confirm_reset = 1)

    main <- paste(as.character(output$main$html), collapse = "")
    expect_match(main, "Load a DTA / DTS specification file", fixed = TRUE)
    expect_false(grepl("check_all", main, fixed = TRUE))
    dock <- paste(as.character(output$floating_msgs$html), collapse = "")
    expect_false(grepl("dta-msgs-dock", dock, fixed = TRUE))
  })
})
