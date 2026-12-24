# Shared access to the Shiny app's helper code.
#
# The app lives in inst/shiny/dta_app/. Its helper files (R/utils_dta.R,
# R/utils_export.R, R/template_core.R, R/theme.R) are auto-sourced by Shiny at
# launch, which means they are NOT part of the package namespace and are
# invisible to the test suite. These helpers source them into a private
# environment so their functions can be unit tested directly, without starting
# a Shiny server.
#
# This is the ONLY harness for the app's test files (test-shinyapp-*.R). It
# used to coexist with a second, independently grown harness
# (helper-shiny-app.R, dta_app_*() names) that solved the same problem; the two
# were merged here, keeping app_env()'s wider file coverage (all four helper
# files, not just utils_dta.R and theme.R) and dta_app_dir()'s more defensive
# handling of the app-directory lookup trap described below.
#
# testthat sources helper-*.R before any test file, so these are available
# everywhere in the suite.

# Directory of the bundled Shiny app.
#
# LOCATING THE APP IS THE TRAP: system.file() returns "" (not an error) when
# it misses, and a "" path silently degrades to the working directory rather
# than blowing up. system.file() alone is normally enough here -- pkgload
# shims it onto inst/ under devtools::test(), and base::system.file() finds it
# directly once the package is installed for R CMD check -- but a fallback
# candidate list plus a hard existence check closes the gap for any
# invocation where the shim isn't in play. Every candidate is tried, the
# first one that actually contains app.R wins, and a total miss is a hard
# error, never a silently empty or wrong directory. The app is a guaranteed
# package asset — a missing app directory is a failure, not a skip.
.shiny_app_dir <- function() {
  candidates <- c(
    system.file("shiny", "dta_app", package = "DTAtools"),
    testthat::test_path("..", "..", "inst", "shiny", "dta_app"),
    tryCatch(
      file.path(find.package("DTAtools"), "inst", "shiny", "dta_app"),
      error = function(e) ""
    ),
    tryCatch(
      file.path(find.package("DTAtools"), "shiny", "dta_app"),
      error = function(e) ""
    )
  )
  candidates <- candidates[nzchar(candidates)]
  hit <- candidates[file.exists(file.path(candidates, "app.R"))]
  if (length(hit) == 0) {
    cli::cli_abort(
      "Could not locate the Shiny app directory (no {.file app.R} in any candidate)."
    )
  }
  normalizePath(hit[[1]], winslash = "/", mustWork = TRUE)
}

# The app's helper .R files, in the order Shiny would source them.
.shiny_app_helper_files <- function() {
  dir <- file.path(.shiny_app_dir(), "R")
  expect_true(dir.exists(dir), info = "inst/shiny/dta_app/R missing from the package")
  files <- sort(list.files(dir, pattern = "[.][Rr]$", full.names = TRUE))
  expect_gt(length(files), 0)
  files
}

# Cache, so the ~2,900 lines of helper code are parsed once per test run rather
# than once per test_that() block.
.shiny_env_cache <- new.env(parent = emptyenv())

# Source the app's helper files into a fresh environment and return it.
#
# The environment's parent is shiny's namespace, which reproduces the scope the
# app itself runs under: app.R starts with library(shiny), and the helper files
# call a handful of shiny/htmltools UI functions unqualified (div(), column(),
# fluidRow(), tagList(), ...). Everything else they use is already namespaced
# (DTAtools::, bslib::, yaml::, ...) and resolves through shiny's own parent
# chain down to the search path.
#
# Returns the same environment on repeated calls, so whatever a test changes in
# it reaches every later test. local_mocked_bindings() works on packages and
# cannot reach it: a test that has to replace a helper assigns the replacement
# here and registers the undo with withr::defer() first, outside
# shiny::testServer(), whose block never runs its deferred calls.
app_env <- function() {
  skip_if_not_installed("shiny")
  if (!is.null(.shiny_env_cache$env)) {
    return(.shiny_env_cache$env)
  }
  env <- new.env(parent = asNamespace("shiny"))

  # Several app helpers locate bundled assets with an unqualified
  # system.file(package = "DTAtools"). Under devtools::test() the package is
  # loaded, not installed, so only pkgload's shimmed system.file() knows how to
  # resolve inst/ — and that shim lives on the search path, which the parent
  # chain above deliberately bypasses. Bind whichever system.file() is correct
  # here (the shim in dev mode, base::system.file() under R CMD check against
  # the installed package) so those helpers resolve their assets in both.
  env$system.file <- system.file

  for (f in .shiny_app_helper_files()) {
    sys.source(f, envir = env, keep.source = FALSE)
  }
  .shiny_env_cache$env <- env
  env
}

# Fetch one function from the app helper environment by name.
#
# Fails loudly when the function does not exist, so that renaming a helper in
# the app turns into a clear test failure instead of a confusing
# "attempt to apply non-function" further down.
app_fn <- function(name) {
  fn <- get0(name, envir = app_env(), inherits = FALSE)
  if (!is.function(fn)) {
    stop(
      sprintf("app helper `%s()` is not defined in inst/shiny/dta_app/R", name),
      call. = FALSE
    )
  }
  fn
}

# ---- DTA fixtures for app-helper tests -------------------------------------

# A DTA read from the bundled clinical spec, with no data bound to it.
app_fixture_dta <- function() {
  spec_path <- system.file("extdata", "clinical_dta.yaml", package = "DTAtools")
  expect_true(nzchar(spec_path), info = "clinical_dta.yaml missing from extdata")
  read_dta_from_yaml(spec_path)
}

# Path to a bundled extdata fixture, asserted to exist.
app_fixture_path <- function(filename) {
  path <- system.file("extdata", filename, package = "DTAtools")
  expect_true(nzchar(path), info = paste(filename, "missing from extdata"))
  path
}

# A DTA with `filename` bound to its first dataset, optionally validated.
#
# `checked = FALSE` yields the "data bound but never validated" state the app
# reports as "pending"; `checked = TRUE` yields pass/fail depending on the
# fixture used.
app_fixture_dta_with_data <- function(filename = "clinical_data.csv", checked = FALSE) {
  dta <- load_file(app_fixture_dta(), 1, file = app_fixture_path(filename))
  if (checked) {
    dta <- check(dta, persist = FALSE, quiet = TRUE)
  }
  dta
}

# A two-column spec collection: one character column and one numeric column, so
# a non-numeric value in VAL is an import error and nothing else.
app_fixture_char_num_specs <- function() {
  cols <- list(
    DTAtools::DTAColumnSpec(id = "SUBJID", type = "SAS Char", nullable = FALSE),
    DTAtools::DTAColumnSpec(id = "VAL", type = "SAS Num", nullable = TRUE)
  )
  DTAtools::DTAColumnSpecCollection(
    columns = stats::setNames(cols, vapply(cols, function(x) x@id, character(1))),
    rules = list()
  )
}

# ---- Unlocking a loaded document for editing --------------------------------

# Drive the app's "Create new version" flow, which is what unlocks editing for
# a document LOADED from an existing one (an upload, a bundled example, or a
# restored session). Such a document arrives read-only by design -- see the
# WHY comment on editing() in app.R -- and this confirm handler is one of the
# paths that flips rv$editing on, so every test that loads a fixture and then
# edits it needs this in between.
unlock_editing <- function(session, version = "9.9") {
  session$setInputs(create_new_version = 1)
  session$setInputs(new_version_value = version)
  session$setInputs(new_version_confirm = 1)
}

# Enter editing via the app's "Enable edit mode" control, without creating a
# new version. Works whether or not a version entry is already open -- it
# resumes an open one rather than starting anything.
#
# Wrapping the input id rather than inlining setInputs() at every call site
# means the id belongs to the app, not to the test: if the app ever renames
# enable_edit_mode, only this line changes.
enter_edit_mode <- function(session) session$setInputs(enable_edit_mode = 1)

# Leave editing via the app's "Stop editing" control.
#
# Same reasoning as enter_edit_mode() above -- one seam for the input id
# rather than setInputs(stop_editing = ...) scattered across every test.
leave_edit_mode <- function(session) session$setInputs(stop_editing = 1)

# ---- Static-source assertions for app-wiring tests --------------------------

# The full text of one app source file, for the few assertions that are about
# the app's static wiring (a CSS class, a UI branch) rather than a function.
app_source <- function(file) {
  paste(
    readLines(file.path(.shiny_app_dir(), file), warn = FALSE, encoding = "UTF-8"),
    collapse = "\n"
  )
}

# The value of one top-level `name <- <expr>` in app.R, evaluated: the JavaScript
# snippets the page embeds are plain strings there. app.R is not part of
# app_env() (which sources only inst/shiny/dta_app/R), so the string is lifted
# out of the parsed source rather than fetched by name. Returns NA when the
# binding is gone, so a renamed or deleted snippet fails loudly in the tests
# that assert on it instead of passing vacuously.
app_r_binding <- function(name) {
  exprs <- parse(text = app_source("app.R"), keep.source = FALSE)
  for (e in exprs) {
    if (is.call(e) && identical(as.character(e[[1]]), "<-") &&
      identical(as.character(e[[2]]), name)) {
      return(eval(e[[3]]))
    }
  }
  NA_character_
}

# ---- Helpers shared by the test-shinyapp-*.R files ---------------------------

# Path of `filename` inside library root `root`, routed by its kind suffix:
# parties/ for *.dta-party.*, vocabulary/ for *.dta-vocabulary.*, templates/
# for everything else (creation and dataset templates, and the plain data
# files that sit beside them, which resolve relative to the template).
# Creates the folder, so a fixture can write straight to the returned path.
lib_path <- function(root, filename) {
  sub <- if (grepl("[.]dta-party[.]ya?ml$", filename)) {
    "parties"
  } else if (grepl("[.]dta-vocabulary[.]ya?ml$", filename)) {
    "vocabulary"
  } else {
    "templates"
  }
  dir.create(file.path(root, sub), showWarnings = FALSE, recursive = TRUE)
  file.path(root, sub, filename)
}

# The app directory testServer() runs.
app_server_dir <- function() .shiny_app_dir()

# A shiny fileInput value for a bundled fixture.
#
# fileInput() hands the server a one-row data.frame; the upload observers read
# `datapath` and `name` off it, so the fixture has to be presented the same way.
app_file_input <- function(filename) {
  app_upload_value(app_fixture_path(filename), filename)
}

# Stage existing files as a Shiny upload and return the value fileInput() would
# deliver for them. The app only accepts a file-input value shaped like a real
# upload (<tempdir()>/<24 hex characters>/<index><.ext>, the layout Shiny's own
# upload context creates), so a test that hands an observer a fixture path
# directly is testing a value the app refuses. The extension comes from `name`,
# as Shiny takes it from the client's file name. Vectorised over `path`/`name`.
#
# The folder name comes from a counter, not sample(): sample() advances the
# global RNG stream and repeats after set.seed(). The counter advances until
# dir.create() succeeds, so an existing folder is never reused.
.app_upload_counter <- new.env(parent = emptyenv())

app_upload_folder <- function() {
  repeat {
    n <- (if (is.null(.app_upload_counter$n)) 0L else .app_upload_counter$n) + 1L
    .app_upload_counter$n <- n
    dir <- file.path(tempdir(), sprintf("%024x", n))
    if (dir.create(dir, showWarnings = FALSE)) {
      return(dir)
    }
  }
}

app_upload_value <- function(path, name = basename(path)) {
  dir <- app_upload_folder()
  ext <- tools::file_ext(name)
  ext <- ifelse(ext == "", "", paste0(".", ext))
  staged <- file.path(dir, paste0(seq_along(path) - 1L, ext))
  stopifnot(all(file.copy(path, staged)))
  data.frame(
    name = name,
    size = file.size(staged),
    type = "",
    datapath = staged,
    stringsAsFactors = FALSE
  )
}

# Load the fixture DTA into a running server, ready to edit.
load_fixture <- function(session) {
  session$setInputs(dta_file = app_file_input("clinical_dta.yaml"))
}

# The app autosaves to a path in tempdir() keyed to the browser id reported by
# the client (input$dta_client_id), and offers to restore it on start-up. A file
# left by an earlier test would put the next server into "previous session
# available" state, so every test clears them before starting. (Clearing up
# front, rather than after, is what actually guarantees isolation -- and it stays
# correct no matter what order testthat runs these in. The files themselves die
# with tempdir() at the end of the session.)
#
# testServer() reports no browser id unless a test sets one, so a server under
# test writes nothing at all by default; this sweep covers the tests that do set
# one, and any file left by an older build under the pre-2.x fixed name.
clean_session_file <- function() {
  f <- list.files(tempdir(),
    pattern = "^dtatools_app_session.*\\.rds$",
    full.names = TRUE
  )
  unlink(f, force = TRUE)
  invisible(f)
}

# The rendered HTML of a renderUI output, as one string.
#
# renderUI yields list(html=, deps=); NULL from the render function leaves no
# html at all, so collapse both shapes to a plain string. A renderUI output is
# never evaluated unless a test reads it, so anything asserted about a UI gate
# has to go through here.
ui_text <- function(out) {
  if (is.null(out) || is.null(out$html)) "" else paste(as.character(out$html), collapse = "")
}

# What a browser reports for the controls in rendered HTML, before the user
# touches any of them, as a named list ready for session$setInputs().
#
# testServer() has no browser, so an input a test sets is whatever the test says
# it is, and a test that sets an operator itself can never see the operator the
# browser would have reported. This reads the HTML the way the browser does: a
# <select> reports the option marked `selected`, or its FIRST option when none
# is marked (what a <select> does whose `selected` value is not among its
# options), and a text <input> reports its `value` attribute, "" when absent.
# A multiple <select> reports its selected options (none when none is). Only
# controls whose id starts with one of `prefixes` are read.
app_browser_inputs <- function(html, prefixes = "") {
  skip_if_not_installed("xml2")
  doc <- xml2::read_html(paste0("<body>", html, "</body>"))
  wanted <- function(id) any(startsWith(id, prefixes))
  out <- list()
  for (sel in xml2::xml_find_all(doc, "//select")) {
    id <- xml2::xml_attr(sel, "id")
    if (is.na(id) || !wanted(id)) next
    opts <- xml2::xml_find_all(sel, "./option")
    chosen <- opts[!is.na(xml2::xml_attr(opts, "selected"))]
    if (!is.na(xml2::xml_attr(sel, "multiple"))) {
      # a multiple <select> reports every selected option, none when none is
      out[[id]] <- as.character(xml2::xml_attr(chosen, "value"))
      next
    }
    pick <- if (length(chosen) > 0) chosen[[1]] else opts[[1]]
    out[[id]] <- xml2::xml_attr(pick, "value")
  }
  for (inp in xml2::xml_find_all(doc, "//input[@type='text']")) {
    id <- xml2::xml_attr(inp, "id")
    if (is.na(id) || !wanted(id)) next
    value <- xml2::xml_attr(inp, "value")
    out[[id]] <- if (is.na(value)) "" else value
  }
  out
}

# Flatten a static tag / renderUI() result to text, so it can be asserted on.
render_html <- function(tag) {
  paste(as.character(tag), collapse = "\n")
}

# cli wraps a long condition message across lines at the console width, which
# breaks a naive substring/regexp match the moment the wrap lands inside the
# very text being asserted on. Collapsing whitespace before matching keeps the
# assertion about the MESSAGE CONTENT rather than about where cli happened to
# wrap it.
flat_message <- function(x) gsub("\\s+", " ", x)

# Run the rest of the calling test with a library holding `yaml_lines` as its
# dta-app.yaml: the app config of every server started afterwards. Nothing here
# evaluates `code`; the argument is kept so existing call sites read the same.
with_app_library <- function(yaml_lines, code, .local_envir = parent.frame()) {
  lib <- normalizePath(withr::local_tempdir(.local_envir = .local_envir), winslash = "/")
  writeLines(yaml_lines, file.path(lib, "dta-app.yaml"))
  withr::local_envvar(
    c(
      DTATOOLS_TEMPLATE_SOURCES = paste0("dir:", lib),
      DTATOOLS_TEMPLATE_INCLUDE_BUILTIN = NA,
      DTATOOLS_TEMPLATE_REFRESH_SECONDS = NA,
      DTATOOLS_TEMPLATE_CACHE_DIR = NA
    ),
    .local_envir = .local_envir
  )
  withr::local_options(list(DTAtools.template_dir = NULL), .local_envir = .local_envir)
  clean_session_file()
  invisible(lib)
}

# Clear every DTATOOLS_TEMPLATE_* variable for the duration of each test.
# WHY: a developer machine with DTATOOLS_TEMPLATE_SOURCES exported would flip
# the app into private-only mode and fail unrelated tests confusingly.
local_clean_template_env <- function(..., .local_envir = parent.frame()) {
  withr::local_envvar(
    c(
      DTATOOLS_TEMPLATE_SOURCES = NA,
      DTATOOLS_TEMPLATE_INCLUDE_BUILTIN = NA,
      DTATOOLS_TEMPLATE_REFRESH_SECONDS = NA,
      DTATOOLS_TEMPLATE_CACHE_DIR = NA,
      DTATOOLS_TEMPLATE_GIT_TOKEN = NA,
      DTATOOLS_TEMPLATE_GIT_USER = NA,
      DTATOOLS_TEMPLATE_GIT_AUTH = NA,
      ...
    ),
    .local_envir = .local_envir
  )
  withr::local_options(
    list(DTAtools.template_dir = NULL),
    .local_envir = .local_envir
  )
}

# The template index over library root `root` alone. The root stays the caller's
# template source until the calling test ends, and the memoised index is dropped
# first, so a file written since the last call is seen.
local_template_index <- function(root, .local_envir = parent.frame()) {
  local_clean_template_env(.local_envir = .local_envir)
  withr::local_envvar(
    DTATOOLS_TEMPLATE_SOURCES = paste0("t=dir:", root),
    .local_envir = .local_envir
  )
  app_fn("dta_template_index_invalidate")()
  app_fn("build_template_index")()
}
