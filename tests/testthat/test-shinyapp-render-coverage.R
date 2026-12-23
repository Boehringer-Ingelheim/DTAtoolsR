# What the Word export and the validation-messages table hold, and how the
# messages dock behaves. That every output of the app renders at all is checked
# by test-shinyapp-outputs.R.

skip_if_not_installed("shiny")
skip_if_not_installed("bslib")
skip_if_not_installed("DT")
skip_if_not_installed("shinyjs")

test_that("the Word export download produces a real .docx with the document's own content", {
  # output$dl_docx's whole content function is `dta_export(export_dta(), file,
  # "docx")`, gated only on `req(rv$dta)` -- no active dataset, no upload, no
  # check needed. That also makes it the cheapest possible reproduction of the
  # "never read" risk: a typo in that one line ships with nothing to catch it.
  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_file_input("clinical_dta.yaml"))

    path <- output$dl_docx
    expect_true(file.exists(path))

    # The title and the dataset are read from clinical_dta.yaml by hand
    # (metadata.title / the dataset's own name and id), not from anything this
    # test ran -- so a docx that came back empty, truncated, or built from the
    # wrong document would fail here even though the file itself exists. A
    # named dataset is headed "<name> (<id>)".
    text <- .docx_text(path)
    expect_true(any(grepl("Clinical Data Specification", text, fixed = TRUE)))
    expect_true(any(grepl("Clinical data table (clinical_data)", text, fixed = TRUE)))
  })
})

test_that("the validation-messages table renders the empty state before a check", {
  # DT::renderDataTable() defaults to server-side processing, and in that mode
  # the row DATA (including this placeholder's own "No validation messages."
  # text) never reaches the value testServer can read -- it is registered for
  # a later AJAX fetch that shiny's MockShinySession deliberately refuses (see
  # the WHY comment on the escaping test in test-shinyapp-export.R for the
  # full trail). What IS visible without that round trip is which of the two
  # DT::datatable() calls in output$msgs ran: only the empty-state branch sets
  # `options = list(dom = "t")`, the real branch always adds "p" (pagination)
  # to that string. That is what this test pins.
  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_file_input("clinical_dta.yaml"))
    session$setInputs(up_1_1 = app_file_input("clinical_data.csv"))
    expect_equal(unname(rv$status[["clinical_data"]]), "pending")

    out <- unclass(output$msgs)
    expect_match(out, '"dom":"t"', fixed = TRUE)
    expect_no_match(out, '"dom":"tp"', fixed = TRUE)
  })
})

test_that("the messages dock bar is a focusable button that handles keys", {
  # The bar is a div that holds real buttons (downloads), so it cannot be a
  # <button> itself: it must carry the button role, be focusable, and handle
  # Enter/Space.
  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_file_input("clinical_dta.yaml"))
    html <- paste(output$floating_msgs$html, collapse = "\n")
    expect_match(html, 'class="msgs-dock-bar"[^>]*role="button"')
    expect_match(html, 'class="msgs-dock-bar"[^>]*tabindex="0"')
    expect_match(html, 'class="msgs-dock-bar"[^>]*aria-expanded="false"')
    expect_match(html, 'class="msgs-dock-bar"[^>]*onkeydown="DTA_msgsDockKey\\(event\\)"')
  })
  # What the script does needs a browser (the next test). That it sets the
  # attribute at all is checked here too, for a machine without one.
  expect_match(app_r_binding("msgs_dock_js"), "setAttribute('aria-expanded'", fixed = TRUE)
})

test_that("the dock's script keeps aria-expanded in step with the fold", {
  # The script is run in a blank browser page holding the dock's two elements
  # and a stand-in for Shiny's message registry.
  skip_on_cran()
  skip_if_not_installed("chromote")
  page <- tryCatch(
    chromote::ChromoteSession$new(),
    error = function(e) skip(paste("no headless Chrome:", conditionMessage(e)))
  )
  withr::defer(page$close())
  run <- function(js) {
    reply <- page$Runtime$evaluate(js, returnByValue = TRUE)
    expect_null(reply$exceptionDetails)
    reply$result$value
  }
  run(paste0(
    "document.body.innerHTML = '<div id=\"dta-msgs-dock\" class=\"collapsed\">",
    "<div class=\"msgs-dock-bar\" tabindex=\"0\" aria-expanded=\"false\"></div></div>';",
    "window.Shiny = {addCustomMessageHandler: function(name, f) { window[name] = f; }};"
  ))
  run(app_r_binding("msgs_dock_js"))
  state <- function() run("document.querySelector('.msgs-dock-bar').getAttribute('aria-expanded')")
  press <- function(key) {
    run(sprintf(
      "(function() { var b = document.querySelector('.msgs-dock-bar');
         DTA_msgsDockKey({key: '%s', target: b, currentTarget: b, preventDefault: function() {}, stopPropagation: function() {}}); })()",
      key
    ))
  }

  run("DTA_toggleMsgsDock()")
  expect_identical(state(), "true")
  press("Enter")
  expect_identical(state(), "false")
  press(" ")
  expect_identical(state(), "true")
  press("a")
  expect_identical(state(), "true")
  # What the server sends.
  run("window.dta_msgs_dock('close')")
  expect_identical(state(), "false")
  run("window.dta_msgs_dock('open')")
  expect_identical(state(), "true")
})

test_that("the validation-messages table renders genuine rows for a failing check", {
  # clinical_data_error_rules.csv against clinical_dta.yaml is a fixture pair
  # already pinned in test-clinical-error-fixtures.R: exactly 7 rule failures,
  # nothing on the column-spec or import axes, every message's source equal
  # to "rule". That is read here, not re-derived from this test's own run.
  #
  # The server-side wall above rules out reading the table body, but
  # output$msgs turns Dataset/Table/Source into factors before building the
  # widget (so the filter dropdowns have something to offer), and DT computes
  # those dropdown option lists from the real data up front -- unlike the row
  # data itself, they ARE embedded in the initial widget, one JSON string
  # escaped inside another. That is a real, if narrow, window onto genuine
  # content, and what the assertions below read.
  shiny::testServer(app_server_dir(), {
    session$setInputs(dta_file = app_file_input("clinical_dta.yaml"))
    session$setInputs(up_1_1 = app_file_input("clinical_data_error_rules.csv"))
    session$setInputs(check_all = 1)
    expect_equal(unname(rv$status[["clinical_data"]]), "fail")

    out <- unclass(output$msgs)
    expect_match(out, '"dom":"tp"', fixed = TRUE)

    # Column headers, proving messages_display()'s selection/rename ran.
    for (h in c(">ID<", ">Dataset<", ">Table<", ">Rule<", ">Message<")) {
      expect_match(out, h, fixed = TRUE, info = h)
    }

    # Filter-dropdown option lists, proving genuine per-dataset messages (not
    # the empty placeholder, and not another dataset's rows) reached the
    # render: the active dataset's name, the uploaded file's own basename as
    # the source table, and "rule" as the only message source this fixture
    # produces.
    # (The value is quoted here with an escaped `\"` rather than `"`: `out`
    # is the RAW JSON text, one JSON string away from the browser's own
    # JSON.parse(), so the HTML attribute's own quotes are still
    # backslash-escaped at this level.)
    expect_match(out, 'data-options=\\"[&quot;clinical_data&quot;]\\"', fixed = TRUE)
    expect_match(out, 'data-options=\\"[&quot;clinical_data_error_rules&quot;]\\"', fixed = TRUE)
    expect_match(out, 'data-options=\\"[&quot;rule&quot;]\\"', fixed = TRUE)
  })
})
