# The longer journeys through the application. REQ-APP-014 .. REQ-APP-018.
#
# A user does not exercise one behaviour at a time. They load a specification,
# bind a delivery, check it and export a report; or they build a specification
# from a template, pick a party profile, choose permitted values from a
# vocabulary, and cut a version. Each case here follows one of those journeys
# end to end through the real server function.

test_that("OQ-APP-020 | the report is refused until something has been checked | REQ-APP-014", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()
  dir <- qa_tempdir()
  # Of the eight rules of clinical_dta.yaml this delivery breaks seven; the one
  # it keeps only asks that a subject with a visit has a status.
  broken <- c(
    "check_col_condition_example", "group_condition_fail_example", "rule_dependency_example",
    "rule_equal_example", "rule_range_example", "rule_unequal_example", "rule_unique_example"
  )

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("m", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    session$setInputs(up_1_1 = qapp_file_input("clinical_data_error_rules.csv"))

    # Nothing has been checked yet. A report produced now would carry an
    # overview with no verdict in it, which reads as a delivery nobody found
    # anything wrong with.
    unchecked <- tryCatch(
      {
        output$dl_msgs_html
        "produced"
      },
      shiny.silent.error = function(e) "refused"
    )
    qa_step("a report before any check is refused", "refused", unchecked)

    session$setInputs(check_all = 1)

    produced <- output$dl_msgs_html
    written <- file.path(dir, "report.html")
    file.copy(produced, written, overwrite = TRUE)
    qa_check("after a check the report is produced", file.exists(written))

    parsed <- qa_html_report(written)
    cells <- lapply(seq_len(parsed$n_messages), function(i) unlist(parsed$messages[i, ]))
    qa_step("it lists the seven findings", 7L, parsed$n_messages)
    qa_step(
      "each naming the dataset that was checked",
      rep(TRUE, 7L), vapply(cells, function(row) "clinical_data" %in% row, logical(1))
    )
    qa_step(
      "one for each broken rule",
      broken, sort(unlist(lapply(cells, intersect, x = broken)), method = "radix")
    )
    qa_step(
      "and it is standalone, fetching nothing over the network",
      character(0), parsed$external_refs
    )
  })
})

# A template library holding what the two template cases need, written into the
# folder qapp_with_library() made the only source.
qw_write_templates <- function(lib) {
  put <- function(path, ...) {
    dir.create(dirname(file.path(lib, path)), recursive = TRUE, showWarnings = FALSE)
    writeLines(c(...), file.path(lib, path))
  }
  plain <- c("id: from_file", "type: tabular", "columns:", "  - id: KEY", "    type: SAS Char")
  put("templates/ds_inside.yaml", plain)
  put("outside.yaml", plain)
  put(
    "templates/oq_ds.dta-dataset-template.yaml",
    "kind: dta_dataset_template", "id: oq_ds", 'version: "1.0"', "label: OQ dataset",
    "dataset:", "  id: oq_ds", "  type: tabular", "  columns:",
    "    - id: SAMPLE", "      type: SAS Char", "      description: From the dataset template.",
    "    - id: COUNT", "      type: SAS Num", "      description: From the dataset template."
  )
  put(
    "templates/oq_parent.dta-template.yaml",
    "kind: dta_creation_template", "id: oq_parent", "label: OQ parent", 'version: "1.0"',
    "base:", "  metadata:", "    title: Parent title", '    version: "1.0"',
    "    receiver:", "      affiliation:", "        name: Parent Receiver Org",
    "      contacts:", "        - name: Rae Receiver", "          role: Data Manager",
    "    supplier:", "      affiliation:", "        name: Parent Supplier Org",
    "      contacts:", "        - name: Sam Parent", "          role: Data Manager",
    "    transmission:", "      type: Parent transfer type",
    "options:",
    "  - id: header", "    label: Header", "    type: text",
    "    target: metadata.header", "    default: Parent header option",
    "  - id: frequency", "    label: Frequency", "    type: text",
    "    target: metadata.transmission.frequency", "    default: Parent frequency option",
    "datasets:", "  - template: oq_ds@1.0", "    as: samples",
    "party_slots:", "  - id: supplier", "    label: Supplier", "    target: metadata.supplier"
  )
  put(
    "templates/oq_child.dta-template.yaml",
    "kind: dta_creation_template", "id: oq_child", "label: OQ child", 'version: "1.0"',
    "extends: oq_parent@1.0",
    "base:", "  metadata:", "    title: Child title",
    "options:", "  - id: header", "    default: Child header option",
    "datasets:", "  - template: oq_ds@1.0", "    as: samples",
    "    patch:",
    "      modify_columns:", "        - id: SAMPLE", "          description: Described by the child.",
    "      add_columns:", "        - id: CHILDID", "          type: SAS Char"
  )
  for (ref in list(c("oq_inside", "ds_inside.yaml"), c("oq_climb", "../outside.yaml"))) {
    put(
      sprintf("templates/%s.dta-template.yaml", ref[[1]]),
      "kind: dta_creation_template", paste("id:", ref[[1]]), paste("label:", ref[[1]]), 'version: "1.0"',
      "base:", "  metadata:", "    title: Referencing a file", '    version: "1.0"',
      "datasets:", paste("  - source:", ref[[2]])
    )
  }
  put(
    "parties/oq_supplier.dta-party.yaml",
    "kind: dta_party_profile", "id: oq_supplier", 'version: "1.0"', "role: supplier",
    "label: OQ supplier profile",
    "affiliation:", "  name: Chosen Supplier Org",
    "contacts:", "  - name: Cara Chosen", "    role: Data Manager"
  )
}

# Pick a creation template by id and confirm it, choosing `party` for the
# supplier slot when one is given.
qw_create <- function(session, output, id, party = NULL) {
  session$setInputs(create_from_template = 1)
  invisible(output$template_picker_ui)
  session$setInputs(template_select_name = id, template_select_version = "1.0")
  session$setInputs(template_select_next = 1)
  if (!is.null(party)) session$setInputs(tmpl_party_supplier = party)
  session$setInputs(tmpl_carry_source = "none")
  session$setInputs(template_create_confirm = 1)
}

# What a reader of the metadata sees of both parties.
qw_parties <- function(meta) {
  party <- function(p) {
    list(organisation = p$affiliation$name, contacts = unname(vapply(p$contacts, function(x) x$name, "")))
  }
  list(supplier = party(meta@supplier), receiver = party(meta@receiver))
}

test_that("OQ-APP-021 | a document built from a template takes its base metadata and the chosen party profile, and a dataset reference with a path cannot leave the template's folder | REQ-APP-015", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  # A bundled creation template first, with the template sources as installed:
  # nothing this machine has configured.
  withr::local_envvar(c(
    DTATOOLS_TEMPLATE_SOURCES = NA, DTATOOLS_TEMPLATE_INCLUDE_BUILTIN = NA,
    DTATOOLS_TEMPLATE_REFRESH_SECONDS = NA, DTATOOLS_TEMPLATE_CACHE_DIR = NA
  ))
  withr::local_options(list(DTAtools.template_dir = NULL))
  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("n", 32))
    session$setInputs(create_from_template = 1)
    invisible(output$template_picker_ui)
    session$setInputs(template_select_name = "biomarker_gf", template_select_version = "1.0")
    session$setInputs(template_select_next = 1)
    qapp_fill_template_vocab(session, rv)
    session$setInputs(tmpl_party_supplier = "supplier_acme", tmpl_carry_source = "none")
    session$setInputs(template_create_confirm = 1)

    qa_check("a document is created from the bundled template", !is.null(rv$dta))
    meta <- metadata(rv$dta)
    qa_step(
      "with the title its base metadata states",
      "BIOMARKER GF DATA TRANSFER SPECIFICATIONS (DTS)", meta@title
    )
    qa_step(
      "the chosen bundled profile fills the supplier slot and leaves the receiver",
      list(
        supplier = list(organisation = "ACME Labs", contacts = c("Jane Doe", "John Roe")),
        receiver = list(organisation = "Our company", contacts = character(0))
      ),
      qw_parties(meta)
    )
  })

  lib <- qapp_with_library()
  qw_write_templates(lib)

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("n", 32))
    qw_create(session, output, "oq_parent", party = "oq_supplier")

    qa_check("a document is created", !is.null(rv$dta))
    meta <- metadata(rv$dta)
    qa_step("with the template's base metadata", "Parent title", meta@title)
    qa_step(
      "the chosen profile replaces the supplier slot's affiliation and contacts and leaves the receiver",
      list(
        supplier = list(organisation = "Chosen Supplier Org", contacts = "Cara Chosen"),
        receiver = list(organisation = "Parent Receiver Org", contacts = "Rae Receiver")
      ),
      qw_parties(meta)
    )
  })

  # Where a datasets[] reference leads. outside.yaml exists and is valid, so
  # only its place can refuse it. No gf_dataset.yaml lies at any path below
  # that names one; a file of that name is bundled with the package.
  dir.create(file.path(lib, "templates-other"))
  stopifnot(file.copy(file.path(lib, "outside.yaml"), file.path(lib, "templates-other")))
  resolve <- qapp_fn("resolve_template_dataset_path")
  template <- file.path(lib, "templates", "oq_parent.dta-template.yaml")
  real <- function(path) normalizePath(path, winslash = "/", mustWork = TRUE)
  qa_step(
    "a relative reference inside the folder and a bundled file named without a path resolve",
    c(real(file.path(lib, "templates", "ds_inside.yaml")), real(system.file("extdata", "gf_dataset.yaml", package = "DTAtools"))),
    c(resolve("ds_inside.yaml", template), resolve("gf_dataset.yaml", template))
  )
  refused <- c(
    "climbing out to a file that exists" = "../outside.yaml",
    "an absolute path to a file that exists" = real(file.path(lib, "outside.yaml")),
    "a folder beside the template's, named like it" = "../templates-other/outside.yaml",
    "climbing out to a name a bundled file has" = "../gf_dataset.yaml",
    "a sub-folder path ending in a name a bundled file has" = "sub/gf_dataset.yaml",
    "an absolute path ending in a name a bundled file has" = paste0(real(lib), "/gf_dataset.yaml")
  )
  qa_step(
    "a reference that is absolute, climbs out or names no file in a sub-folder resolves to nothing",
    stats::setNames(rep("", length(refused)), names(refused)),
    vapply(refused, resolve, "", template_path = template)
  )

  # The application applies it: two templates alike but for their id, label and
  # reference, which names two files with the same content.
  qapp_clean_session_files()
  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("n", 32))
    qw_create(session, output, "oq_inside")
    qa_step("control: the file inside the folder becomes the dataset", "from_file", names(datasets(rv$dta)))
  })
  qapp_clean_session_files()
  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("n", 32))
    qw_create(session, output, "oq_climb")
    qa_check("the one outside the folder creates no document", is.null(rv$dta))
  })
})

test_that("OQ-APP-099 | a dataset reference through a link out of the template's folder is neither followed nor replaced by a bundled file | REQ-APP-015", {
  qapp_skip_unless_app_installed()
  root <- qa_tempdir()
  folder <- file.path(root, "templates")
  outside <- file.path(root, "elsewhere")
  dir.create(folder)
  dir.create(outside)
  writeLines("id: inside", file.path(folder, "inside.yaml"))
  writeLines("id: outside", file.path(outside, "ds.yaml"))
  # Links to a folder; on Windows a junction, which needs no privilege. One has
  # an ordinary name, one the name of a file bundled with the package.
  link <- if (.Platform$OS.type == "windows") Sys.junction else file.symlink
  qa_skip_unless_linked(
    link(outside, file.path(folder, "away")) && link(outside, file.path(folder, "gf_dataset.yaml"))
  )
  qa_check("control: the file is there through the link", file.exists(file.path(folder, "away", "ds.yaml")))

  resolve <- qapp_fn("resolve_template_dataset_path")
  template <- file.path(folder, "t.yaml")
  qa_step("control: a file in the folder resolves", "inside.yaml", basename(resolve("inside.yaml", template)))
  qa_step(
    "neither the file behind the link nor the bundled file of a linked name is resolved",
    c(through = "", named = ""),
    c(through = resolve("away/ds.yaml", template), named = resolve("gf_dataset.yaml", template))
  )
})

test_that("OQ-APP-022 | a vocabulary replaces a column's pending values and clears its pattern, and an unresolvable one is reported | REQ-APP-017", {
  app <- qapp_skip_unless_app_installed()
  lib <- qapp_with_library()
  dir.create(file.path(lib, "vocabulary"))
  writeLines(c(
    "kind: dta_vocabulary", "id: colour", 'version: "1.0"', "label: Colours", "type: text",
    "terms:", "  - code: RED", "  - code: GREEN", "  - code: BLUE"
  ), file.path(lib, "vocabulary", "colour.dta-vocabulary.yaml"))
  # Indexed, but its parent does not exist: reading it raises.
  writeLines(c(
    "kind: dta_vocabulary", "id: orphan", 'version: "1.0"', "label: Orphan", "type: text",
    "extends: no_such_parent@1.0", "terms:", "  - code: RED"
  ), file.path(lib, "vocabulary", "orphan.dta-vocabulary.yaml"))
  spec <- file.path(lib, "colours.yaml")
  writeLines(c(
    "metadata:", "  title: Vocabulary picker", '  version: "1.0"',
    "datasets:", "  - id: colours", "    type: tabular", "    columns:",
    "      - id: COLOUR", "        type: SAS Char", '        pattern: "^[A-Z]+$"'
  ), spec)

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("o", 32))
    session$setInputs(dta_file = qapp_upload_value(spec, "colours.yaml"))
    qapp_enter_edit_mode(session)
    session$setInputs(edit_cols = 1)
    session$setInputs(col_edit_click = 1)
    qa_step("the column opens with its pattern", "^[A-Z]+$", rv$col_prefill$pattern)

    # What the open form reports, with a value typed but not saved.
    form <- function(values, pattern) {
      session$setInputs(
        col_id = "COLOUR", col_label = "", col_backend = "SAS", col_type = "Char",
        col_format = "", col_length = "", col_nullable = TRUE, col_values = values,
        col_pattern = pattern, col_examples = "", col_desc = ""
      )
    }
    form("TYPED", "^[A-Z]+$")
    held <- rv$dta
    session$setInputs(col_vocab_open = 1)
    session$setInputs(col_vocab_ref = "colour@1.0", col_vocab_terms_sel = c("GREEN", "BLUE"))
    session$setInputs(col_vocab_apply = 1)

    qa_step(
      "the pending values are the selected terms and the pending pattern is gone",
      list(values = "GREEN\nBLUE", pattern = ""),
      list(values = rv$col_prefill$values, pattern = rv$col_prefill$pattern)
    )
    qa_check("without a message", is.null(rv$col_msg))
    qa_check("and the specification is unchanged until the column is saved", identical(held, rv$dta))

    # Saved, the picked values are the column's, in place of its pattern.
    form("GREEN\nBLUE", "")
    session$setInputs(col_save = 1)
    column <- DTAtools::datasets(rv$dta, "colours")@specs@columns$COLOUR
    qa_step(
      "saving the column writes the picked values into the specification",
      list(values = c("GREEN", "BLUE"), pattern = NULL),
      list(values = column@values, pattern = column@pattern)
    )
    held <- rv$dta
    session$setInputs(col_edit_click = 0)
    session$setInputs(col_edit_click = 1)
    attempt <- 1L
    for (ref in c("orphan@1.0", "no_such_vocabulary@1.0")) {
      attempt <- attempt + 1L
      rv$col_msg <- NULL
      session$setInputs(col_vocab_open = attempt)
      session$setInputs(col_vocab_ref = ref, col_vocab_terms_sel = "RED")
      session$setInputs(col_vocab_apply = attempt)
      qa_check(
        sprintf("the unresolvable reference %s is reported as a failure with a text", ref),
        isFALSE(rv$col_msg$ok) && nzchar(rv$col_msg$error)
      )
      qa_step(
        sprintf("and %s changes neither the pending values nor the specification", ref),
        list(values = "GREEN\nBLUE", unchanged = TRUE),
        list(values = rv$col_prefill$values, unchanged = identical(held, rv$dta))
      )
      session$setInputs(col_vocab_cancel = attempt)
    }
  })
})

test_that("OQ-APP-023 | creating a version appends exactly one history entry | REQ-APP-018", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("p", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))

    before <- nrow(get_version_history_df(metadata(rv$dta)))
    qapp_unlock_editing(session, version = "9.9")

    after <- get_version_history_df(metadata(rv$dta))
    qa_step(
      "exactly one entry is appended",
      before + 1L, nrow(after)
    )
    qa_step(
      "and the document records the new version",
      "9.9", as.character(metadata(rv$dta)@version)
    )
    qa_step(
      "which is the version the new entry names",
      "9.9", as.character(after$version[[nrow(after)]])
    )
  })
})

test_that("OQ-APP-024 | a blank version is refused and changes nothing | REQ-APP-018", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("q", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))

    version_before <- as.character(metadata(rv$dta)@version)
    history_before <- nrow(get_version_history_df(metadata(rv$dta)))
    # The lock is two things: whether editing is on, and whether the loaded
    # document still awaits its new version.
    lock <- function() c(editing = isTRUE(editing()), unversioned = isTRUE(rv$version_locked))
    qa_step("a loaded document starts locked", c(editing = FALSE, unversioned = TRUE), lock())

    session$setInputs(create_new_version = 1)
    session$setInputs(new_version_value = "   ")
    session$setInputs(new_version_confirm = 1)

    # A blank version accepted would put an unnamed release into the document's
    # history, and the history is what a reader uses to tell one agreed
    # specification from another.
    qa_step(
      "the version is unchanged",
      version_before, as.character(metadata(rv$dta)@version)
    )
    qa_step(
      "no history entry is appended",
      history_before, nrow(get_version_history_df(metadata(rv$dta)))
    )
    qa_check(
      "and the refusal is reported to the user",
      isFALSE(rv$new_version_msg$ok)
    )
    qa_step("and the document stays locked", c(editing = FALSE, unversioned = TRUE), lock())
    session$setInputs(new_version_value = "9.9")
    session$setInputs(new_version_confirm = 2)
    qa_step("control: a named version unlocks it", c(editing = TRUE, unversioned = FALSE), lock())
  })
})

test_that("OQ-APP-025 | a template that extends another carries the parent forward and applies its own patch | REQ-APP-016", {
  app <- qapp_skip_unless_app_installed()
  lib <- qapp_with_library()
  qw_write_templates(lib)

  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("r", 32))
    qw_create(session, output, "oq_child")

    qa_check("a document is created from the extending template", !is.null(rv$dta))
    meta <- metadata(rv$dta)
    qa_step(
      "what the child overrides is the child's, everything else the parent's",
      list(
        title = "Child title", header = "Child header option",
        transfer = "Parent transfer type", frequency = "Parent frequency option",
        supplier = "Parent Supplier Org", receiver = "Parent Receiver Org"
      ),
      list(
        title = meta@title, header = meta@header,
        transfer = meta@transmission$type, frequency = meta@transmission$frequency,
        supplier = meta@supplier$affiliation$name, receiver = meta@receiver$affiliation$name
      )
    )
    columns <- datasets(rv$dta, "samples")@specs@columns
    qa_step("the child's patch adds its column to the dataset template's", c("SAMPLE", "COUNT", "CHILDID"), names(columns))
    qa_step(
      "and changes only the column it names",
      c(SAMPLE = "Described by the child.", COUNT = "From the dataset template."),
      c(SAMPLE = columns$SAMPLE@description, COUNT = columns$COUNT@description)
    )
  })
})

test_that("OQ-APP-031 | template suggestions preserve editable input | REQ-APP-024", {
  qapp_skip_unless_app_installed()
  html <- paste(as.character(qapp_fn("render_template_option_input")(list(
    id = "scope", label = "Delivery scope", type = "textarea",
    allow_custom = TRUE,
    choices = c("Complete data", "Incremental data"),
    default = "Complete data"
  ))), collapse = "")

  # A one-line text option that permits custom values has the same shape, with
  # a text input in place of the textarea.
  text_html <- paste(as.character(qapp_fn("render_template_option_input")(list(
    id = "freq", label = "Transfer frequency", type = "text",
    choices = c("weekly", "monthly"),
    default = "weekly"
  ))), collapse = "")

  qa_step(
    "suggested one-line controls retain the original editable text input and map blank to empty",
    c(
      text_input = TRUE, suggestions = TRUE, blank = TRUE,
      bubbling_input = TRUE, sentinel_not_stored = TRUE
    ),
    c(
      text_input = grepl('<input id="tmpl_opt_freq" type="text"', text_html, fixed = TRUE) &&
        grepl('value="weekly"', text_html, fixed = TRUE),
      suggestions = grepl('id="tmpl_opt_freq_suggestion"', text_html, fixed = TRUE) &&
        grepl("weekly", text_html, fixed = TRUE) &&
        grepl("monthly", text_html, fixed = TRUE),
      blank = grepl("(leave blank)", text_html, fixed = TRUE),
      bubbling_input = grepl("dispatchEvent(new Event('input', { bubbles: true }))", text_html, fixed = TRUE),
      sentinel_not_stored = grepl("__blank__", text_html, fixed = TRUE) &&
        grepl("value ===", text_html, fixed = TRUE) &&
        grepl("? '' :", text_html, fixed = TRUE)
    )
  )

  qa_step(
    "suggested narrative controls retain the original editable multiline input and map blank to empty",
    c(
      textarea = TRUE, suggestions = TRUE, blank = TRUE,
      bubbling_input = TRUE, custom_text = TRUE, sentinel_not_stored = TRUE
    ),
    c(
      textarea = grepl('id="tmpl_opt_scope"', html, fixed = TRUE) &&
        grepl('rows="3"', html, fixed = TRUE),
      suggestions = grepl('id="tmpl_opt_scope_suggestion"', html, fixed = TRUE) &&
        grepl("Complete data", html, fixed = TRUE) &&
        grepl("Incremental data", html, fixed = TRUE),
      blank = grepl("(leave blank)", html, fixed = TRUE),
      bubbling_input = grepl("dispatchEvent(new Event('input', { bubbles: true }))", html, fixed = TRUE),
      custom_text = grepl("<textarea", html, fixed = TRUE),
      sentinel_not_stored = grepl("__blank__", html, fixed = TRUE) &&
        grepl("value ===", html, fixed = TRUE) &&
        grepl("? '' :", html, fixed = TRUE)
    )
  )
})

test_that("OQ-APP-085 | the Word export through a template tells the user which placeholder stayed in the document, and still delivers it | REQ-APP-066", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()
  lib <- qapp_with_library(c(
    "exports:", "  bundled_word_templates: false", "  document: [word_template]"
  ))
  dir.create(file.path(lib, "export-templates"))
  # One placeholder the exporter can fill, one block placeholder that names a
  # dataset the document does not contain, so it stays as written.
  template <- officer::read_docx()
  template <- officer::body_add_par(template, "Agreement {DTA_TITLE}", style = "Normal")
  template <- officer::body_add_par(template, "{COLUMN_SPECS:NOPE}", style = "Normal")
  template <- officer::body_add_par(template, "Hello {NOT_A_FIELD}", style = "Normal")
  print(template, target = file.path(lib, "export-templates", "house.docx"))
  # And one the exporter fills completely.
  clean <- officer::read_docx()
  clean <- officer::body_add_par(clean, "Agreement {DTA_TITLE}", style = "Normal")
  clean <- officer::body_add_par(clean, "{COLUMN_SPECS}", style = "Normal")
  print(clean, target = file.path(lib, "export-templates", "clean.docx"))

  notices <- list()
  testthat::local_mocked_bindings(
    showNotification = function(ui, ..., type = "default") {
      notices[[length(notices) + 1L]] <<- list(text = paste(as.character(ui), collapse = ""), type = type)
      invisible(NULL)
    },
    .package = "shiny"
  )

  delivered <- NA
  delivered_clean <- NA
  warned_house <- list()
  warned_clean <- list()
  shiny::testServer(app, {
    session$setInputs(dta_client_id = strrep("r", 32))
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    session$setInputs(
      export_format = "word", export_word_mode = "custom",
      export_template_select = "library:house.docx", export_include_yaml_word = FALSE
    )
    session$setInputs(export_do = 1)
    delivered <<- !is.null(export_state$file_path) && file.exists(export_state$file_path)
    warned_house <<- Filter(function(n) identical(n$type, "warning"), notices)

    # The same session, a template that fills completely: no warning.
    notices <<- list()
    session$setInputs(export_template_select = "library:clean.docx")
    session$setInputs(export_do = 2)
    delivered_clean <<- !is.null(export_state$file_path) && file.exists(export_state$file_path)
    warned_clean <<- Filter(function(n) identical(n$type, "warning"), notices)
  })

  qa_step("a block placeholder and an inline one each raise a warning notification", 2L, length(warned_house))
  texts <- paste(vapply(warned_house, function(n) n$text, ""), collapse = " ")
  qa_check(
    "the notifications name both placeholders that stayed in the document",
    grepl("{COLUMN_SPECS:NOPE}", texts, fixed = TRUE) && grepl("{NOT_A_FIELD}", texts, fixed = TRUE)
  )
  qa_step("and the document is still delivered", TRUE, delivered)
  qa_step("a template that fills completely shows no warning", 0L, length(warned_clean))
  qa_step("and its document is delivered", TRUE, delivered_clean)
})
