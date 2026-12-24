# The message a rejected construction gives, on one line; "accepted" when it
# was not rejected. A refusal has to name what is wrong, or any other error
# would satisfy the case.
qm_refusal <- function(expr) {
  tryCatch(
    {
      force(expr)
      "accepted"
    },
    error = function(e) gsub("\\s+", " ", conditionMessage(e))
  )
}

test_that("OQ-META-019 | study identity is structured and independent of presentation | REQ-META-019", {
  md <- DTAMetaData(header = "Presentation", study = list(id = "DEMO-001", protocol_id = "P-01"))
  qa_step("study identity is retained", list(id = "DEMO-001", protocol_id = "P-01"), md@study)
  qa_step("header is not rewritten", "Presentation", md@header)
  # Each invalid study, under the words its refusal has to carry.
  invalid <- list(
    "study$id" = list(id = 1), "study$id" = list(id = NA_character_), "study$id" = list(id = ""),
    "study$id" = list(id = " "), "study$id" = list(id = c("a", "b")),
    "study$protocol_id" = list(protocol_id = 2), "study$protocol_id" = list(protocol_id = NA_character_),
    "study$protocol_id" = list(id = "S", protocol_id = ""), "study$protocol_id" = list(protocol_id = " "),
    "study$protocol_id" = list(protocol_id = c("a", "b")),
    "named list" = list("unnamed"), "sponsor_ref" = list(sponsor_ref = "value"),
    "unique" = stats::setNames(list("a", "b"), c("id", "id"))
  )
  for (i in seq_along(invalid)) {
    words <- names(invalid)[[i]]
    qa_check(
      sprintf("invalid study %d is rejected, naming %s", i, words),
      grepl(words, qm_refusal(DTAMetaData(study = invalid[[i]])), fixed = TRUE)
    )
  }

  # The study of the agreement does not become a constraint on the data: a
  # dataset that permits another STUDYID still permits that one and no other.
  dataset <- DTADataSetTabular(
    id = "dm",
    specs = DTAColumnSpecCollection(columns = list(
      STUDYID = DTAColumnSpec(id = "STUDYID", type = "SAS Char", values = "OTHER-STUDY")
    )),
    files = list(DTAFileCSV(filename = "dm.csv"))
  )
  dta <- DTA(
    datasets = list(dm = dataset),
    metadata = DTAMetaData(title = "Study", version = "1", study = list(id = "DEMO-001"))
  )
  path <- file.path(qa_tempdir(), "dm.csv")
  writeLines(c("STUDYID", "OTHER-STUDY", "DEMO-001"), path)
  # Loaded and checked through the DTA object, which holds the metadata.
  checked <- check(load_file(dta, "dm", path, handler_index = 1), quiet = TRUE, persist = FALSE)
  found <- messages(datasets(checked, "dm"), as_tibble = FALSE)
  qa_step(
    "of the two rows only the one holding the study identifier of the metadata is a finding",
    list(row = 2L, column = "STUDYID"),
    list(row = as.integer(found$row), column = as.character(found$column))
  )
})

test_that("OQ-META-020 | agreement sections validate structure and retain order and paragraphs | REQ-META-020", {
  sections <- list(
    scope = list(title = "Scope", text = "First paragraph.\n\nSecond paragraph."),
    responsibilities = list(title = "Responsibilities", text = "")
  )
  md <- DTAMetaData(sections = sections)
  qa_step("section order is declared order", c("scope", "responsibilities"), names(md@sections))
  qa_step("paragraph breaks remain literal", "First paragraph.\n\nSecond paragraph.", md@sections$scope$text)
  qa_step("unfinished draft text is allowed", "", md@sections$responsibilities$text)
  invalid <- list(
    "named list" = list(list(title = "Missing key", text = "")),
    "unique" = stats::setNames(list(sections$scope, sections$scope), c("scope", "scope")),
    "bad.key" = list("bad.key" = sections$scope),
    "sections$scope$title" = list(scope = list(title = "", text = "")),
    "sections$scope" = list(scope = list(title = "Title")),
    "sections$scope$text" = list(scope = list(title = "Title", text = NA_character_)),
    "sections$scope$text" = list(scope = list(title = "Title", text = c("a", "b"))),
    "sections$scope" = list(scope = list(title = "Title", text = "", unknown = "value"))
  )
  for (i in seq_along(invalid)) {
    words <- names(invalid)[[i]]
    qa_check(
      sprintf("invalid section %d is rejected, naming %s", i, words),
      grepl(words, qm_refusal(DTAMetaData(sections = invalid[[i]])), fixed = TRUE)
    )
  }
})

test_that("OQ-META-021 | extended transmission clauses are text beside the other transmission fields | REQ-META-021", {
  fields <- c("extent", "scope", "packaging", "security", "checksum", "test_requirements", "blinding_requirements")
  transmission <- stats::setNames(rep(list("Agreed procedure"), length(fields)), fields)
  transmission$frequency <- "monthly"
  md <- DTAMetaData(transmission = transmission)
  qa_step("all agreed text is retained", transmission, md@transmission)
  qa_step("empty draft text is accepted", "", DTAMetaData(transmission = list(scope = ""))@transmission$scope)
  for (field in fields) {
    for (value in list(TRUE, 1, NA_character_, c("a", "b"))) {
      qa_check(
        paste("invalid transmission text is rejected, naming the field", field, typeof(value), length(value)),
        grepl(
          paste0("transmission$", field),
          qm_refusal(DTAMetaData(transmission = stats::setNames(list(value), field))),
          fixed = TRUE
        )
      )
    }
  }
})

test_that("OQ-META-022 | new metadata defaults and YAML round trips preserve legacy contracts | REQ-META-022", {
  legacy <- DTAMetaData(
    "Legacy title", "1.0", NULL, "Header", list(), list(), list(), list(),
    "Correction procedure", "Reviewer", list(id = "legacy", version = "1.0")
  )
  qa_step(
    "every positional argument given here keeps its meaning",
    list(
      title = "Legacy title", version = "1.0", header = "Header", error_handling = "Correction procedure",
      authorized_for_corrections = "Reviewer", template = list(id = "legacy", version = "1.0")
    ),
    list(
      title = legacy@title, version = legacy@version, header = legacy@header, error_handling = legacy@error_handling,
      authorized_for_corrections = legacy@authorized_for_corrections, template = legacy@template
    )
  )
  qa_step("empty study defaults to a list", list(), legacy@study)
  qa_step("empty sections defaults to a list", list(), legacy@sections)
  qa_step("new unset properties are omitted", character(), intersect(c("study", "sections"), names(as.list(legacy))))
  legacy@study <- list(id = "DEMO-002")
  legacy@sections <- list(
    second = list(title = "Declared first", text = "A\n\nB"),
    first = list(title = "Declared second", text = "C")
  )
  path <- file.path(qa_tempdir(), "agreement.yaml")
  yaml::write_yaml(list(metadata = as.list(legacy)), path)
  restored <- read_dta_from_yaml(path)@metadata
  qa_step("study round trips", list(id = "DEMO-002"), restored@study)
  qa_step("declared order is not sorted alphabetically", c("second", "first"), names(restored@sections))
  qa_step("paragraphs round trip", "A\n\nB", restored@sections$second$text)
})

test_that("OQ-META-024 | the keys of the mappings nested in metadata are closed, at construction and on assignment | REQ-META-024", {
  # Every key REQ-META-024 names, written out from the requirement.
  contact <- list(
    name = "Jane Doe", role = "Data Manager", email = "jane@example.com", phone = "+49 1",
    department = "DM", address = "Street 1", company = "Example", signature = TRUE,
    reviewer = TRUE, backup = FALSE
  )
  party <- list(affiliation = list(name = "Example", address = "Street 1", country = "DE"), contacts = list(contact))
  transmission <- list(
    type = "SFTP", frequency = "monthly", notification = "mail", test_upload = TRUE,
    blinded_transfer = FALSE, date_first_transfer = "after lock", date_last_transfer = "after lock",
    extent = "all", scope = "all", packaging = "zip", security = "key", checksum = "sha256",
    test_requirements = "one", blinding_requirements = "none"
  )
  history <- list(list(version = "1", date = "2026-01-02", changes = "first"))
  md <- DTAMetaData(
    receiver = party, supplier = party, transmission = transmission,
    version_history = history, authorized_for_corrections = list("Jane Doe", contact)
  )
  qa_step("every contact key is kept", contact, md@receiver$contacts[[1]])
  qa_step("and every transmission key", sort(names(transmission), method = "radix"), sort(names(md@transmission), method = "radix"))
  qa_check(
    "empty mappings are accepted",
    S7::S7_inherits(DTAMetaData(receiver = list(affiliation = list(), contacts = list()), transmission = list()), DTAMetaData)
  )

  condition <- function(expr) {
    tryCatch(
      {
        force(expr)
        NULL
      },
      error = function(e) e
    )
  }
  secret <- "SENTINEL_Q24"
  document <- function(extra) {
    list(
      metadata = c(list(title = "Nested", version = "1"), extra),
      datasets = list(list(id = "report", type = "file", files = list(type = "any", filename = "report.pdf")))
    )
  }
  refused <- function(label, extra, class) {
    built <- condition(do.call(DTAMetaData, extra))
    qa_check(paste(label, "is refused by class"), inherits(built, class))
    found <- lint_dta(document(extra))
    qa_check("and is a metadata_invalid error", "error" %in% found$severity[found$code == "metadata_invalid"])
    qa_check("with no value printed", !any(grepl(secret, c(conditionMessage(built), found$message), fixed = TRUE)))
    built
  }
  unknown <- list(
    nme = list(receiver = list(nme = secret)),
    contcts = list(supplier = list(contcts = list(list(name = secret)))),
    frequncy = list(transmission = list(frequncy = secret)),
    freq = list(transmission = list(freq = secret)),
    cntry = list(receiver = list(affiliation = list(cntry = secret))),
    emial = list(supplier = list(contacts = list(list(name = "J"), list(emial = secret)))),
    chnges = list(version_history = list(list(version = "1", date = "2026-01-02", changes = "a", chnges = secret))),
    rol = list(authorized_for_corrections = list(list(rol = secret)))
  )
  for (key in names(unknown)) {
    qa_step("naming the key", key, refused(key, unknown[[key]], "dta_metadata_unknown_key")$keys)
  }
  refused("a receiver that is no mapping", list(receiver = secret), "dta_metadata_invalid_shape")
  refused("contacts that are one mapping", list(supplier = list(contacts = list(name = secret))), "dta_metadata_invalid_shape")
  refused("a transmission that is no mapping", list(transmission = secret), "dta_metadata_invalid_shape")

  later <- DTAMetaData(title = "Later")
  qa_check(
    "a property assigned afterwards is held to the same keys",
    inherits(condition(later@transmission <- list(frequncy = "monthly")), "dta_metadata_unknown_key")
  )
  qa_check(
    "and to the same shapes",
    inherits(condition(later@supplier <- list(contacts = list(name = "J"))), "dta_metadata_invalid_shape")
  )
})
