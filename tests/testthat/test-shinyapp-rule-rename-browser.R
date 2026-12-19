# Renaming a condition in the grouped-condition rule editor, in the real app in
# a real browser. test-shinyapp-rule-rename.R reads what the app sends to the
# selectors; only a browser shows what they then hold, and what the saved YAML
# says after it.

skip_on_cran()
skip_if_not_installed("shiny")
skip_if_not_installed("bslib")
skip_if_not_installed("DT")
skip_if_not_installed("shinyjs")
skip_if_not_installed("shinytest2")
skip_if_not_installed("chromote")
skip_if(
  is.null(tryCatch(chromote::find_chrome(), error = function(e) NULL)),
  "no Chrome to run the app in"
)

# The app in a background R process. From a source tree that process loads the
# tree (an installed DTAtools may be another version); under R CMD check and
# covr there is no tree and the installed package is the one under test. A
# DESCRIPTION does not tell the two apart: covr runs the tests from inside the
# installation, which has one.
rename_app <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  root <- if (length(source_r_files()) > 0 && requireNamespace("pkgload", quietly = TRUE)) {
    normalizePath(testthat::test_path("..", ".."), winslash = "/")
  } else {
    NA_character_
  }
  saveRDS(list(root = root, app = .shiny_app_dir()), file.path(dir, "where.rds"))
  writeLines(c(
    "where <- readRDS('where.rds')",
    "if (!is.na(where$root)) suppressMessages(pkgload::load_all(where$root, quiet = TRUE, helpers = FALSE))",
    "shiny::shinyAppDir(where$app)"
  ), file.path(dir, "app.R"))
  app <- suppressMessages(shinytest2::AppDriver$new(
    dir,
    width = 1400, height = 1000, load_timeout = 90000, timeout = 30000
  ))
  withr::defer(app$stop(), envir = env)
  app
}

click_when_there <- function(app, id) {
  app$wait_for_js(sprintf("!!document.getElementById('%s')", id), timeout = 30000)
  app$run_js(sprintf("document.getElementById('%s').click();", id))
}

fire <- function(app, id) {
  app$run_js(sprintf("Shiny.setInputValue('%s', Math.random(), {priority: 'event'});", id))
}

# A grouped-condition rule form with conditions c1 and c2 and two constraints
# that use both.
rule_form <- function(app) {
  # The landing page is a renderUI, drawn once and drawn again when the browser
  # reports its client id. `#dta_file` can be in the DOM before Shiny has bound
  # it, and a file set on an unbound input is a change event nobody hears, so
  # the document never loads. The second draw replaces the input and unbinds
  # the first one, so wait until the browser has reported the id (the second
  # draw is then on its way), until the server has answered it, and only then
  # for the binding of the input that is there now.
  app$wait_for_js(
    "Shiny.shinyapp.$inputValues['dta_client_id'] !== undefined",
    timeout = 30000
  )
  app$wait_for_idle()
  app$wait_for_js("!!document.querySelector('#dta_file.shiny-bound-input')", timeout = 30000)
  app$upload_file(dta_file = app_fixture_path("clinical_dta.yaml"), wait_ = FALSE)
  click_when_there(app, "create_new_version")
  app$wait_for_js("!!document.getElementById('new_version_value')", timeout = 30000)
  app$set_inputs(new_version_value = "9.9", wait_ = FALSE)
  click_when_there(app, "new_version_confirm")
  app$wait_for_idle()
  fire(app, "edit_rules")
  click_when_there(app, "rule_add")
  app$wait_for_js("!!document.getElementById('rule_type')", timeout = 30000)
  app$wait_for_idle()
  app$set_inputs(rule_type = "group_condition", wait_ = FALSE)
  app$wait_for_js("!!document.getElementById('gcond_name_1')", timeout = 30000)
  app$wait_for_idle()
  app$set_inputs(
    rule_id = "renamed_in_browser", rule_group_by = "SUBJECT_ID",
    gcond_name_1 = "c1", gcond_col_1 = "STATUS", gcond_val_1 = "DROPPED",
    wait_ = FALSE
  )
  click_when_there(app, "gcond_add")
  app$wait_for_js("!!document.getElementById('gcond_name_2')", timeout = 30000)
  app$wait_for_idle()
  app$set_inputs(gcond_name_2 = "c2", gcond_col_2 = "VISIT", gcond_val_2 = "V01", wait_ = FALSE)
  app$wait_for_idle()
  app$set_inputs(
    gconstr_type_1 = "requires", gconstr_left_1 = "c1", gconstr_right_1 = "c2",
    wait_ = FALSE
  )
  click_when_there(app, "gconstr_add")
  app$wait_for_js("!!document.getElementById('gconstr_left_2')", timeout = 30000)
  app$wait_for_idle()
  app$set_inputs(gconstr_left_2 = "c2", gconstr_right_2 = "c1", wait_ = FALSE)
  app$wait_for_idle()
}

# What the four selectors hold in the page.
selectors <- function(app) {
  unlist(app$get_js(
    "['gconstr_left_1', 'gconstr_right_1', 'gconstr_left_2', 'gconstr_right_2']
       .map(function (id) { return document.getElementById(id).value; })"
  ))
}

# Type each of `values` into a condition's name box, one change right after the
# other, without waiting for the server in between.
retype <- function(app, row, values) {
  app$run_js(paste(sprintf(
    "$('#gcond_name_%d').val('%s').trigger('change');", row, values
  ), collapse = " "))
  app$wait_for_idle()
}

save_and_export <- function(app) {
  click_when_there(app, "rule_save")
  app$wait_for_js("!document.getElementById('rule_save')", timeout = 30000)
  app$wait_for_idle()
  app$wait_for_js("!!(document.getElementById('dl_yaml') || {}).href", timeout = 30000)
  y <- yaml::read_yaml(app$get_download("dl_yaml"))
  rules <- y$datasets[[1]]$rules
  rules[[length(rules)]]
}

constraint_sides <- function(rule) {
  c1 <- rule$constraints[[1]]
  c2 <- rule$constraints[[2]]
  c(c1[["if"]], c1$then, c2$left, c2$right)
}

test_that("control: without a rename the selectors and the saved rule keep c1 and c2", {
  app <- rename_app()
  rule_form(app)
  expect_identical(selectors(app), c("c1", "c2", "c2", "c1"))
  rule <- save_and_export(app)
  expect_identical(rule$id, "renamed_in_browser")
  expect_identical(constraint_sides(rule), c("c1", "c2", "c2", "c1"))
})

test_that("a renamed condition is what the selectors hold and what the saved YAML says", {
  app <- rename_app()
  rule_form(app)
  retype(app, 1, "c1_failed")
  expect_identical(selectors(app), c("c1_failed", "c2", "c2", "c1_failed"))
  expect_identical(app$get_value(input = "gconstr_left_1"), "c1_failed")
  expect_identical(app$get_value(input = "gconstr_right_2"), "c1_failed")

  # Several changes before the server has answered the first, through the other
  # condition's name.
  retype(app, 2, c("c", "c1_failed", "c1_failed_2"))
  expect_identical(selectors(app), c("c1_failed", "c1_failed_2", "c1_failed_2", "c1_failed"))

  rule <- save_and_export(app)
  expect_identical(names(rule$conditions), c("c1_failed", "c1_failed_2"))
  expect_identical(constraint_sides(rule), c("c1_failed", "c1_failed_2", "c1_failed_2", "c1_failed"))
})

test_that("a rename followed at once by Save is saved under the new name", {
  app <- rename_app()
  rule_form(app)
  app$run_js(
    "$('#gcond_name_1').val('at_once').trigger('change');
     document.getElementById('rule_save').click();"
  )
  app$wait_for_js("!document.getElementById('rule_save')", timeout = 30000)
  app$wait_for_idle()
  app$wait_for_js("!!(document.getElementById('dl_yaml') || {}).href", timeout = 30000)
  y <- yaml::read_yaml(app$get_download("dl_yaml"))
  rules <- y$datasets[[1]]$rules
  expect_identical(
    constraint_sides(rules[[length(rules)]]),
    c("at_once", "c2", "c2", "at_once")
  )
})
