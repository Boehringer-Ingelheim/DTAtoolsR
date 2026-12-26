test_that("OQ-APP-029 | agreement metadata edits preserve the document and respect read-only mode | REQ-APP-022", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  shiny::testServer(app, {
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    session$setInputs(up_1_1 = qapp_file_input("clinical_data.csv"))
    session$setInputs(check_all = 1)
    qapp_enter_edit_mode(session)

    # A field REQ-META-024 does not name: the setter reports it, and hands
    # back nothing that could replace the document.
    extension <- qapp_fn("dta_set_transmission_field")(
      rv$dta, "vendor_extension", list(route = "x")
    )
    qa_step("a transmission field outside the documented ones is a failure", FALSE, extension$ok)
    qa_check("that names it", grepl("vendor_extension", extension$error, fixed = TRUE))
    qa_check("with no document to replace the one in the session", is.null(extension$value))
    saved_datasets <- DTAtools::datasets(rv$dta)
    saved_status <- rv$status
    session$setInputs(
      md_header = "Qualification header",
      md_study_id = "QUAL-STUDY-001", md_protocol_id = "QUAL-PROTOCOL-001",
      tr_extent = "All scheduled visits", tr_scope = "Laboratory data",
      tr_packaging = "One archive per transfer", tr_security = "Encrypted transfer",
      tr_checksum = "SHA-256", tr_test_requirements = "Send test.\n\nObtain approval.\n",
      tr_blinding_requirements = "Keep treatment allocation concealed.",
      tr_test_upload = "no", tr_blinded = "yes"
    )
    session$elapse(1000)
    md <- DTAtools::metadata(rv$dta)
    qa_step(
      "study and protocol identity are saved separately from the presentation header",
      list(id = "QUAL-STUDY-001", protocol_id = "QUAL-PROTOCOL-001"),
      md@study
    )
    qa_step("the header remains a presentation field", "Qualification header", md@header)
    fields <- c("extent", "scope", "packaging", "security", "checksum", "test_requirements", "blinding_requirements")
    qa_step(
      "all additional transmission fields retain the supplied text and paragraphs",
      list(
        extent = "All scheduled visits", scope = "Laboratory data",
        packaging = "One archive per transfer", security = "Encrypted transfer",
        checksum = "SHA-256", test_requirements = "Send test.\n\nObtain approval.\n",
        blinding_requirements = "Keep treatment allocation concealed."
      ),
      md@transmission[fields]
    )
    qa_step(
      "existing yes and no choices remain logical flags",
      list(test_upload = FALSE, blinded_transfer = TRUE),
      md@transmission[c("test_upload", "blinded_transfer")]
    )
    qa_step(
      "the uploaded first subject is still present",
      "SUBJ0001",
      as.data.frame(DTAtools::datasets(rv$dta)[["clinical_data"]]@tables[[1]])$SUBJECT_ID[[1]]
    )
    qa_check(
      "metadata edits change neither the bound datasets nor their validation state",
      identical(saved_datasets, DTAtools::datasets(rv$dta)) && identical(saved_status, rv$status)
    )

    session$setInputs(md_study_id = "", tr_scope = "  \n ")
    session$elapse(1000)
    qa_step(
      "clearing one study field removes it while keeping its sibling",
      list(protocol_id = "QUAL-PROTOCOL-001"), DTAtools::metadata(rv$dta)@study
    )
    qa_step(
      "blank transmission input removes the field",
      FALSE, "scope" %in% names(DTAtools::metadata(rv$dta)@transmission)
    )

    qapp_leave_edit_mode(session)
    saved_document <- rv$dta
    session$setInputs(
      md_study_id = "Blocked", md_protocol_id = "Blocked",
      tr_extent = "Blocked", tr_scope = "Blocked", tr_packaging = "Blocked",
      tr_security = "Blocked", tr_checksum = "Blocked",
      tr_test_requirements = "Blocked", tr_blinding_requirements = "Blocked"
    )
    session$elapse(1000)
    qa_check("read-only server handlers reject metadata writes", identical(saved_document, rv$dta))
    html <- as.character(output$metadata_editor$html)
    qa_step(
      "read-only metadata shows the retained values without study or transmission controls",
      c(protocol = TRUE, security = TRUE, study_input = FALSE, transmission_input = FALSE),
      c(
        protocol = grepl("QUAL-PROTOCOL-001", html, fixed = TRUE),
        security = grepl("Encrypted transfer", html, fixed = TRUE),
        study_input = grepl('id="md_study_id"', html, fixed = TRUE),
        transmission_input = grepl('id="tr_security"', html, fixed = TRUE)
      )
    )
  })
})

test_that("OQ-APP-030 | ordered agreement section editing is safe and renders plain text | REQ-APP-023", {
  app <- qapp_skip_unless_app_installed()
  qapp_clean_session_files()

  errors <- character()
  testthat::local_mocked_bindings(
    showNotification = function(ui, type = "default", ...) {
      if (identical(type, "error")) errors <<- c(errors, as.character(ui))
      invisible(NULL)
    },
    .package = "shiny"
  )

  shiny::testServer(app, {
    session$setInputs(dta_file = qapp_file_input("clinical_dta.yaml"))
    qapp_enter_edit_mode(session)
    session$setInputs(agreement_add = 1)
    session$setInputs(agreement_id = "scope", agreement_title = "Scope", agreement_text = "First.\n\nSecond.\n")
    session$setInputs(agreement_save = 1)
    session$setInputs(agreement_add = 2)
    session$setInputs(agreement_id = "security", agreement_title = "Security", agreement_text = "")
    session$setInputs(agreement_save = 2)
    qa_step(
      "new sections append in order and blank draft text is allowed",
      list(
        scope = list(title = "Scope", text = "First.\n\nSecond.\n"),
        security = list(title = "Security", text = "")
      ),
      DTAtools::metadata(rv$dta)@sections
    )
    session$setInputs(agreement_up_security = 1)
    qa_step(
      "moving a section up changes only the declared order",
      c("security", "scope"), names(DTAtools::metadata(rv$dta)@sections)
    )
    session$setInputs(agreement_edit_scope = 1)
    session$setInputs(
      agreement_id = "scope", agreement_title = "<em>Scope</em>",
      agreement_text = "<script>unsafe()</script>\n\nAfter.\n"
    )
    session$setInputs(agreement_save = 3)
    qa_step(
      "editing after a move still targets the stable identifier and retains its sibling",
      list(
        security = list(title = "Security", text = ""),
        scope = list(title = "<em>Scope</em>", text = "<script>unsafe()</script>\n\nAfter.\n")
      ),
      DTAtools::metadata(rv$dta)@sections
    )
    html <- as.character(output$agreement_sections$html)
    qa_step(
      "section title and text are escaped, with paragraph-preserving display",
      c(title = TRUE, text = TRUE, executable = FALSE, paragraphs = TRUE),
      c(
        title = grepl("&lt;em&gt;Scope&lt;/em&gt;", html, fixed = TRUE),
        text = grepl("&lt;script&gt;unsafe()&lt;/script&gt;\n\nAfter.\n", html, fixed = TRUE),
        executable = grepl("<script>unsafe()", html, fixed = TRUE),
        paragraphs = grepl("white-space:pre-wrap", html, fixed = TRUE)
      )
    )

    errors <<- character()
    saved_document <- rv$dta
    session$setInputs(agreement_add = 3)
    session$setInputs(agreement_id = "invalid id", agreement_title = "Title", agreement_text = "Draft")
    session$setInputs(agreement_save = 4)
    qa_check("an invalid identifier leaves the document unchanged", identical(saved_document, rv$dta))
    session$setInputs(agreement_id = "scope")
    session$setInputs(agreement_save = 5)
    qa_check("a duplicate identifier does not overwrite an existing section", identical(saved_document, rv$dta))
    session$setInputs(agreement_id = "new_valid", agreement_title = " ")
    session$setInputs(agreement_save = 6)
    qa_check("a blank title leaves the document unchanged", identical(saved_document, rv$dta))
    qa_step("each invalid save reports an error", 3L, length(errors))

    session$setInputs(agreement_edit_scope = 2)
    session$setInputs(agreement_remove_scope = 1)
    qapp_leave_edit_mode(session)
    session$setInputs(agreement_id = "scope", agreement_title = "Blocked", agreement_text = "Blocked")
    session$setInputs(
      agreement_save = 7, agreement_remove_confirm = 1, agreement_add = 4,
      agreement_edit_scope = 3, agreement_remove_scope = 2,
      agreement_up_security = 2, agreement_down_security = 1
    )
    qa_check("read-only mode blocks every section mutation handler", identical(saved_document, rv$dta))
    html <- as.character(output$agreement_sections$html)
    qa_step(
      "read-only sections display retained text without mutation buttons",
      c(content = TRUE, buttons = FALSE),
      c(
        content = grepl("&lt;script&gt;unsafe()&lt;/script&gt;", html, fixed = TRUE),
        buttons = grepl("<button", html, fixed = TRUE)
      )
    )

    qapp_enter_edit_mode(session)
    session$setInputs(agreement_down_security = 2)
    qa_step(
      "moving down restores the declared order",
      c("scope", "security"), names(DTAtools::metadata(rv$dta)@sections)
    )
    session$setInputs(agreement_remove_scope = 3)
    qa_step(
      "requesting deletion does not remove anything before confirmation",
      c("scope", "security"), names(DTAtools::metadata(rv$dta)@sections)
    )
    session$setInputs(agreement_remove_confirm = 2)
    qa_step(
      "confirmation removes only the named section",
      list(security = list(title = "Security", text = "")),
      DTAtools::metadata(rv$dta)@sections
    )
  })
})

test_that("OQ-APP-075 | every saved specification records the release that wrote it, replacing an older one, and saving it again changes nothing | REQ-APP-062 | tags: white-box", {
  qapp_skip_unless_app_installed()
  save_text <- qapp_fn("dta_to_yaml_text")
  read_text <- qapp_fn("dta_read_yaml_text")
  recorded <- function(text) DTAtools::metadata(read_text(text)$value)@dtatools_version

  # The expected release is the one the suite declares for the package it
  # qualifies (IQ-ENV-001 ties that to the installed Version), never one read
  # back from the code under test.
  declared <- qual_read_index(qa_suite_root())$package_version

  dta <- read_dta_from_yaml(system.file("extdata", "clinical_dta.yaml", package = "DTAtools"))
  first <- save_text(dta)
  qa_check("the document saves", isTRUE(first$ok))
  qa_step("the saved text names the release the suite declares", declared, recorded(first$value))

  # A document last saved by another release names that release until it is
  # saved again; saving replaces it.
  older <- dta
  older_md <- DTAtools::metadata(older)
  S7::prop(older_md, "dtatools_version") <- "0.0.1"
  older@metadata <- older_md
  resaved <- save_text(older)
  qa_step("an older recorded release is replaced on save", declared, recorded(resaved$value))

  again <- save_text(read_text(first$value)$value)
  qa_step("saving the saved document again gives identical text", first$value, again$value)

  # A metadata block holding only the stamp would not load, because title and
  # version are required whenever the block is present.
  bare <- save_text(DTA(datasets = list()))
  qa_check("a document with no metadata saves", isTRUE(bare$ok))
  qa_check("without a metadata block", !grepl("metadata:", bare$value, fixed = TRUE))
  qa_check("and so without the release", !grepl("dtatools_version", bare$value, fixed = TRUE))
})
