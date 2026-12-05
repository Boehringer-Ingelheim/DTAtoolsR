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
    expect_match(rv$rule_msg$error, "needs[[:space:]]+both")
    expect_length(DTAtools::datasets(rv$dta, "clinical_data")@specs@rules, n_rules)

    # Without an id it is named by the id it would have been saved under.
    session$setInputs(gconstr_id_2 = "", gconstr_left_2 = "", gconstr_right_2 = "c1")
    session$setInputs(rule_save = 2)
    expect_match(rv$rule_msg$error, "constraint_2", fixed = TRUE)
    expect_match(rv$rule_msg$error, "needs[[:space:]]+both")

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

test_that("a row given the name later keeps the references when the first row moves on", {
  follow <- app_fn("dta_follow_condition")
  step <- function(b, ...) follow(b, "c1", c(...))
  picked <- list(value = "c1", rows = "1", input = "c1", sent = character(0))

  b <- step(picked, "1" = "c1", "2" = "c2", "3" = "")
  b <- step(b, "1" = "c1", "2" = "c2", "3" = "c1")
  b <- step(b, "1" = "c9", "2" = "c2", "3" = "c1")
  expect_identical(b$value, "c1")
  b <- step(b, "1" = "c9", "2" = "c2", "3" = "c5")
  expect_identical(b$value, "c5")

  # A row only passing through the name leaves the references where they were.
  b <- step(picked, "1" = "c1", "2" = "c2")
  b <- step(b, "1" = "c1", "2" = "c1")
  b <- step(b, "1" = "c1", "2" = "c10")
  b <- step(b, "1" = "x", "2" = "c10")
  expect_identical(b$value, "x")
})

test_that("a condition renamed a moment ago still cannot be removed while a constraint uses it", {
  clean_session_file()
  shiny::testServer(app_server_dir(), {
    session$sendInputMessage <- function(inputId, message) invisible()
    rr_open(session, c("c1", "c2"))
    session$setInputs(gconstr_type_1 = "requires", gconstr_left_1 = "c1", gconstr_right_1 = "c2")
    # The selectors have not reported the new name back.
    session$setInputs(gcond_name_1 = "renamed")
    session$setInputs(gcond_remove_1 = 1)
    expect_false(isTRUE(rv$rule_msg$ok))
    expect_match(rv$rule_msg$error, "renamed", fixed = TRUE)
    expect_false(1 %in% rv$gcond_removed)
  })
})

test_that("a condition picked afterwards is the one the selector follows", {
  follow <- app_fn("dta_follow_condition")
  bound <- list(value = "c1", rows = "1", input = "c1", sent = character(0))
  b <- follow(bound, "c2", c("1" = "c1", "2" = "c2"))
  b <- follow(b, "c2", c("1" = "c1", "2" = "d"))
  expect_identical(b$value, "d")
})

test_that("a selector arriving at a name another row has stays with the row it came with", {
  follow <- app_fn("dta_follow_condition")
  b <- list(value = "c", rows = "2", input = "c", sent = character(0))
  b <- follow(b, "c", c("1" = "c1", "2" = "c1"))
  b <- follow(b, "c", c("1" = "c1", "2" = "c1"))
  b <- follow(b, "c", c("1" = "c1", "2" = "c10"))
  expect_identical(b$value, "c10")
})

test_that("a condition without a name for a moment stays offered, and a removed constraint stays empty", {
  clean_session_file()
  shiny::testServer(app_server_dir(), {
    sent <- list()
    session$sendInputMessage <- function(inputId, message) {
      sent[[inputId]] <<- message
      invisible()
    }
    rr_open(session, c("c1", "c2"))
    session$setInputs(gconstr_type_1 = "requires", gconstr_left_1 = "c1", gconstr_right_1 = "c2")
    session$setInputs(gcond_name_1 = "")
    expect_identical(sent[["gconstr_left_1"]]$value, "c1")
    expect_match(sent[["gconstr_left_1"]]$options, "\"c1\"", fixed = TRUE)
    session$setInputs(gcond_name_1 = "c1")

    # Removing the only constraint row empties it; a later rename leaves it so.
    session$setInputs(gconstr_remove_1 = 1)
    sent <- list()
    session$setInputs(gcond_name_1 = "back")
    expect_identical(sent[["gconstr_left_1"]]$value, "")
  })
})

test_that("a rename that arrives together with Save is saved under the new name", {
  clean_session_file()
  shiny::testServer(app_server_dir(), {
    session$sendInputMessage <- function(inputId, message) invisible()
    rr_open(session, c("c1", "c2"))
    session$setInputs(gconstr_type_1 = "requires", gconstr_left_1 = "c1", gconstr_right_1 = "c2")
    session$setInputs(rule_save = 1, gcond_name_1 = "at_once")
    expect_null(rv$rule_msg)
    rules <- DTAtools::datasets(rv$dta, "clinical_data")@specs@rules
    cst <- rules[[length(rules)]]@constraints[[1]]
    expect_identical(c(cst[["if"]], cst$then), c("at_once", "c2"))
  })
})
