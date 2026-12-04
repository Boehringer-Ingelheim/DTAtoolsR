# Renaming a named grouped condition, and saving a half-filled constraint.

skip_if_not_installed("shiny")
skip_if_not_installed("bslib")
skip_if_not_installed("DT")
skip_if_not_installed("shinyjs")

# ---- renaming a named grouped condition --------------------------------------
# testServer has no browser, so the selectors' values are what the app SENDS to
# one (sendInputMessage); test-shinyapp-rule-rename-browser.R runs the same in
# a real browser.

rr_open <- function(session, names) {
  session$setInputs(dta_file = app_file_input("clinical_dta.yaml"))
  unlock_editing(session)
  session$setInputs(edit_rules = 1)
  session$setInputs(rule_add = 1)
  session$setInputs(rule_type = "group_condition")
  session$setInputs(rule_id = "rr_rule", rule_group_by = "SUBJECT_ID")
  for (i in seq_along(names)) {
    if (i > 1) session$setInputs(gcond_add = i - 1)
    row <- list(names[[i]], c("STATUS", "CONSENT_DATE", "VISIT")[[i]], "equals", "DROPPED")
    do.call(session$setInputs, stats::setNames(
      row, paste0(c("gcond_name_", "gcond_col_", "gcond_op_", "gcond_val_"), i)
    ))
  }
}

test_that("renaming a condition moves every constraint reference to the new name", {
  clean_session_file()
  shiny::testServer(app_server_dir(), {
    sent <- list()
    session$sendInputMessage <- function(inputId, message) {
      sent[[inputId]] <<- message
      invisible()
    }
    sel <- function(id) sent[[id]]$value
    rr_open(session, c("c1", "c2"))
    session$setInputs(gconstr_type_1 = "requires", gconstr_left_1 = "c1", gconstr_right_1 = "c2")
    session$setInputs(gconstr_add = 1)
    session$setInputs(gconstr_type_2 = "mutually_exclusive", gconstr_left_2 = "c2", gconstr_right_2 = "c1")

    session$setInputs(gcond_name_1 = "c1_failed")
    expect_identical(sel("gconstr_left_1"), "c1_failed")
    expect_identical(sel("gconstr_right_2"), "c1_failed")
    expect_identical(sel("gconstr_right_1"), "c2")
    expect_identical(sel("gconstr_left_2"), "c2")

    # A second rename before the browser has answered the first.
    session$setInputs(gcond_name_1 = "c1_failed_x")
    expect_identical(sel("gconstr_left_1"), "c1_failed_x")
    expect_identical(sel("gconstr_right_2"), "c1_failed_x")
    # The late answer to the first update does not undo the second.
    session$setInputs(gconstr_left_1 = "c1_failed", gconstr_right_2 = "c1_failed")
    expect_identical(sel("gconstr_left_1"), "c1_failed_x")
    session$setInputs(gconstr_left_1 = "c1_failed_x", gconstr_right_2 = "c1_failed_x")

    session$setInputs(rule_save = 1)
    expect_null(rv$rule_msg)
    rules <- DTAtools::datasets(rv$dta, "clinical_data")@specs@rules
    cst <- rules[[length(rules)]]@constraints
    expect_identical(c(cst[[1]][["if"]], cst[[1]]$then), c("c1_failed_x", "c2"))
    expect_identical(c(cst[[2]]$left, cst[[2]]$right), c("c2", "c1_failed_x"))
  })
})

test_that("a name typed through another condition's name keeps each reference apart", {
  clean_session_file()
  shiny::testServer(app_server_dir(), {
    sent <- list()
    session$sendInputMessage <- function(inputId, message) {
      sent[[inputId]] <<- message
      invisible()
    }
    sel <- function(id) sent[[id]]$value
    rr_open(session, c("c1", "c2"))
    session$setInputs(gconstr_type_1 = "mutually_exclusive", gconstr_left_1 = "c1", gconstr_right_1 = "c2")

    # c2 -> c -> c1 (the other condition's name) -> c10
    session$setInputs(gcond_name_2 = "c")
    session$setInputs(gcond_name_2 = "c1")
    session$setInputs(gcond_name_2 = "c10")
    expect_identical(sel("gconstr_left_1"), "c1")
    expect_identical(sel("gconstr_right_1"), "c10")

    # Cleared, then typed anew.
    session$setInputs(gcond_name_2 = "")
    expect_identical(sel("gconstr_right_1"), "c10")
    session$setInputs(gcond_name_2 = "done")
    expect_identical(sel("gconstr_right_1"), "done")
  })
})

test_that("a compound condition keeps its name until its last row is renamed", {
  clean_session_file()
  shiny::testServer(app_server_dir(), {
    sent <- list()
    session$sendInputMessage <- function(inputId, message) {
      sent[[inputId]] <<- message
      invisible()
    }
    sel <- function(id) sent[[id]]$value
    rr_open(session, c("both", "both", "other"))
    session$setInputs(gconstr_type_1 = "mutually_exclusive", gconstr_left_1 = "both", gconstr_right_1 = "other")

    session$setInputs(gcond_name_1 = "pair")
    expect_identical(sel("gconstr_left_1"), "both")
    session$setInputs(gcond_name_2 = "pair")
    expect_identical(sel("gconstr_left_1"), "pair")
    expect_identical(sel("gconstr_right_1"), "other")
  })
})

test_that("a constraint with an empty side is a save error naming it, not dropped", {
  clean_session_file()
  shiny::testServer(app_server_dir(), {
    rr_open(session, c("c1", "c2"))
    n_rules <- length(DTAtools::datasets(rv$dta, "clinical_data")@specs@rules)
    session$setInputs(
      gconstr_id_1 = "K1", gconstr_type_1 = "mutually_exclusive",
      gconstr_left_1 = "c1", gconstr_right_1 = "c2"
    )
    session$setInputs(gconstr_add = 1)
    session$setInputs(
      gconstr_id_2 = "K2_half", gconstr_type_2 = "requires",
      gconstr_left_2 = "c2", gconstr_right_2 = ""
    )
    session$setInputs(rule_save = 1)
    expect_false(rv$rule_msg$ok)
    expect_match(rv$rule_msg$error, "K2_half", fixed = TRUE)
    expect_length(DTAtools::datasets(rv$dta, "clinical_data")@specs@rules, n_rules)

    # Without an id it is named by the id it would have been saved under.
    session$setInputs(gconstr_id_2 = "", gconstr_left_2 = "", gconstr_right_2 = "c1")
    session$setInputs(rule_save = 2)
    expect_match(rv$rule_msg$error, "constraint_2", fixed = TRUE)

    # A message alone is already a constraint the user started.
    session$setInputs(gconstr_right_2 = "", gconstr_msg_2 = "text")
    session$setInputs(rule_save = 3)
    expect_match(rv$rule_msg$error, "constraint_2", fixed = TRUE)

    # An untouched extra row is not.
    session$setInputs(gconstr_msg_2 = "")
    session$setInputs(rule_save = 4)
    expect_null(rv$rule_msg)
    rules <- DTAtools::datasets(rv$dta, "clinical_data")@specs@rules
    expect_length(rules, n_rules + 1L)
    expect_identical(vapply(rules[[n_rules + 1L]]@constraints, function(x) x$id, ""), "K1")
  })
})
