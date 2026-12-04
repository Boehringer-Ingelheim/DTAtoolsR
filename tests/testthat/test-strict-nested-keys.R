# The sites test-strict-dataset-keys.R left open: the keys of a file entry, the
# mappings nested in `metadata:`, the dataset entries and patches of a creation
# template, and a key written twice in an R list. Each used to read a key as
# another, as a default or as nothing.
#
# Every case has a typo, an abbreviation or a repeated key as its input.
# Expected key lists are written out by hand from DTA_YAML_GUIDE.md. No
# assertion is on translated text.

nk_secret <- "SENTINEL_VALUE_Q7"
nk_columns <- list(list(id = "A", type = "SAS Char", nullable = FALSE))
nk_dataset <- function(files = list(type = "csv", filename = "a.csv"), ...) {
  list(id = "t", type = "tabular", files = files, columns = nk_columns, ...)
}
nk_document <- function(metadata = list(), ..., dataset = nk_dataset()) {
  list(metadata = c(list(title = "T", version = "1.0"), metadata), datasets = list(dataset), ...)
}
nk_error_codes <- function(x) {
  res <- lint_dta(x)
  res$code[res$severity == "error"]
}
nk_expect_refused <- function(x, code) {
  res <- lint_dta(x)
  expect_true(code %in% res$code[res$severity == "error"], info = paste(res$code, collapse = ","))
  expect_false(any(grepl(nk_secret, res$message, fixed = TRUE)))
  e <- expect_error(dta_from_list(x), class = "dta_lint_error")
  expect_no_match(conditionMessage(e), nk_secret, fixed = TRUE)
}

# ---- The keys of a file entry --------------------------------------------------

test_that("a file entry whose type is abbreviated is refused, not completed", {
  for (key in c("typ", "t")) {
    entry <- stats::setNames(list("csv", "a.csv"), c(key, "filename"))
    nk_expect_refused(nk_document(dataset = nk_dataset(entry)), "file_field_unknown")
    e <- expect_error(dta_file_handlers_from_list(entry), class = "dta_file_unknown_key")
    expect_identical(e$keys, key)
    e <- expect_error(dta_file_handlers_from_list(list(entry)), class = "dta_file_unknown_key")
    expect_identical(e$keys, key)
  }
})

test_that("a misspelt key beside an abbreviated type is named, and its value is never printed", {
  entry <- list(typ = "csv", filename = "a.csv", delimeter = nk_secret)
  nk_expect_refused(nk_document(dataset = nk_dataset(entry)), "file_field_unknown")
  e <- expect_error(dta_dataset_from_list(nk_dataset(entry)), class = "dta_file_unknown_key")
  expect_setequal(e$keys, c("typ", "delimeter"))
  expect_no_match(conditionMessage(e), nk_secret, fixed = TRUE)
})

test_that("DTAFileFactory() reads its argument names as written", {
  e <- expect_error(DTAFileFactory(typ = "csv", filename = "a.csv"), class = "dta_file_unknown_key")
  expect_identical(e$keys, "typ")
  e <- expect_error(DTAFileFactory(type = "csv", file = "a.csv"), class = "dta_file_unknown_key")
  expect_identical(e$keys, "file")
  # A key of another file type is not one of this one.
  e <- expect_error(
    DTAFileFactory(type = "any", filename = "r.pdf", encoding = "UTF-8"),
    class = "dta_file_unknown_key"
  )
  expect_identical(e$keys, "encoding")
  expect_identical(DTAFileFactory("csv", "a.csv")@filename, "a.csv")
})

test_that("the file-entry error lists the keys of the type asked for", {
  e <- expect_error(DTAFileFactory(type = "any", filename = "r.pdf", zz = 1), class = "dta_file_unknown_key")
  for (key in c("type", "filename", "pattern", "extensions", "container")) {
    expect_match(conditionMessage(e), paste0("\"", key, "\""), fixed = TRUE)
  }
  expect_no_match(conditionMessage(e), "\"has_header\"", fixed = TRUE)
})

test_that("a file entry without a type, or with an unsupported one, is a finding and a classed error", {
  for (entry in list(list(filename = "a.csv"), list(type = "csvx", filename = "a.csv"))) {
    nk_expect_refused(nk_document(dataset = nk_dataset(entry)), "file_type_invalid")
    expect_error(dta_file_handlers_from_list(entry), class = "dta_file_type_invalid")
  }
  codes <- nk_error_codes(nk_document(dataset = nk_dataset(list(type = "csvx", filename = "a.csv", delimeter = ";"))))
  expect_true(all(c("file_type_invalid", "file_field_unknown") %in% codes))
})

test_that("a file entry with an unnamed value among its keys is refused, not read by position", {
  entry <- list(type = "csv", filename = "a.csv", nk_secret)
  e <- expect_error(dta_file_handlers_from_list(list(entry)), class = "dta_file_unknown_key")
  expect_no_match(conditionMessage(e), nk_secret, fixed = TRUE)
})

# ---- The mappings nested in metadata ------------------------------------------

nk_nested <- list(
  list(md = list(receiver = list(nme = nk_secret)), key = "nme"),
  list(md = list(supplier = list(contcts = list(list(name = nk_secret)))), key = "contcts"),
  list(md = list(transmission = list(frequncy = nk_secret)), key = "frequncy"),
  list(md = list(transmission = list(freq = nk_secret)), key = "freq"),
  list(md = list(receiver = list(affiliation = list(nme = nk_secret))), key = "nme"),
  list(md = list(supplier = list(contacts = list(list(name = "J"), list(nme = nk_secret)))), key = "nme"),
  list(
    md = list(version_history = list(list(version = "1.0", date = "2026-01-02", changes = "a", chnges = nk_secret))),
    key = "chnges"
  ),
  list(md = list(authorized_for_corrections = list(list(nme = nk_secret))), key = "nme"),
  list(md = list(authorized_for_corrections = list(nme = nk_secret)), key = "nme")
)

test_that("a misspelt key in a mapping nested in metadata is refused and named", {
  for (case in nk_nested) {
    e <- expect_error(
      do.call(DTAMetaData, c(list(title = "T"), case$md)),
      class = "dta_metadata_unknown_key"
    )
    expect_identical(e$keys, case$key, info = paste(names(case$md), case$key))
    expect_no_match(conditionMessage(e), nk_secret, fixed = TRUE)
    nk_expect_refused(nk_document(case$md), "metadata_invalid")
  }
})

test_that("a nested metadata mapping of the wrong shape is refused without printing it", {
  shapes <- list(
    list(receiver = nk_secret), list(receiver = list(nk_secret)),
    list(receiver = list(affiliation = nk_secret)),
    list(supplier = list(contacts = list(nk_secret))),
    list(supplier = list(contacts = list(name = nk_secret))),
    list(supplier = list(contacts = nk_secret)),
    list(transmission = nk_secret), list(transmission = list(nk_secret))
  )
  for (md in shapes) {
    e <- expect_error(do.call(DTAMetaData, c(list(title = "T"), md)), class = "dta_metadata_invalid_shape")
    expect_no_match(conditionMessage(e), nk_secret, fixed = TRUE)
    nk_expect_refused(nk_document(md), "metadata_invalid")
  }
})

test_that("a nested metadata mapping assigned after construction is held to the same keys", {
  md <- DTAMetaData(title = "T")
  expect_error(md@transmission <- list(frequncy = "monthly"), class = "dta_metadata_unknown_key")
  expect_error(md@receiver$contacts <- list(list(nme = "J")), class = "dta_metadata_unknown_key")
  expect_error(md@supplier <- list(contacts = list(name = "J")), class = "dta_metadata_invalid_shape")
})

nk_contact <- list(
  name = "Jane Doe", role = "Data Manager", email = "jane@example.com", phone = "+49 1",
  department = "DM", address = "Str. 1", company = "Example", signature = TRUE,
  reviewer = TRUE, backup = FALSE
)
nk_party <- list(affiliation = list(name = "Example", address = "Str. 1", country = "Germany"), contacts = list(nk_contact))
nk_transmission <- list(
  type = "SFTP", frequency = "monthly", notification = "mail", test_upload = TRUE,
  blinded_transfer = FALSE, date_first_transfer = "2026-01-02", date_last_transfer = "after database lock",
  extent = "all", scope = "all", packaging = "zip", security = "key", checksum = "sha256",
  test_requirements = "one", blinding_requirements = "none"
)

test_that("every documented key of the nested metadata mappings is read", {
  md <- list(
    receiver = nk_party, supplier = nk_party, transmission = nk_transmission,
    version_history = list(list(version = "1.0", date = "2026-01-02", changes = "first")),
    authorized_for_corrections = list("Jane Doe", nk_contact)
  )
  expect_identical(nk_error_codes(nk_document(md)), character(0))
  built <- metadata(dta_from_list(nk_document(md)))
  expect_identical(built@receiver$contacts[[1]]$backup, FALSE)
  expect_identical(built@transmission$frequency, "monthly")
  # Empty ones stay readable: a draft leaves them to be filled.
  empty <- list(receiver = list(affiliation = list(), contacts = list()), transmission = list())
  expect_identical(nk_error_codes(nk_document(empty)), character(0))
  expect_identical(DTAMetaData(authorized_for_corrections = c("A", "B"))@authorized_for_corrections, c("A", "B"))
})

# ---- A key written twice -------------------------------------------------------

test_that("a document that writes a top-level key twice is refused, not read as the first", {
  x <- list(datasets = list(), datasets = list(nk_dataset()))
  nk_expect_refused(x, "key_duplicate")
  x <- c(nk_document(), list(metadata = list(title = "U", version = "1.0")))
  nk_expect_refused(x, "key_duplicate")
})

test_that("a repeated key is a finding that names it, at every level the keys are checked", {
  cases <- list(
    metadata = nk_document(list(title = nk_secret)),
    dataset = nk_document(dataset = nk_dataset(description = "a", description = nk_secret)),
    file_name = nk_document(dataset = nk_dataset(list(type = "csv", filename = "a.csv", filename = nk_secret))),
    file_type = nk_document(dataset = nk_dataset(list(list(type = "csv", type = "csv", filename = "a.csv")))),
    container = nk_document(containers = list(list(id = "c", filename = "a.zip", filename = nk_secret)))
  )
  for (level in names(cases)) {
    nk_expect_refused(cases[[level]], "key_duplicate")
  }
  nk_expect_refused(
    nk_document(list(transmission = list(type = "a", type = nk_secret))),
    "metadata_invalid"
  )
})

test_that("the dataset, file and metadata builders refuse a repeated key by class", {
  e <- expect_error(
    dta_dataset_from_list(nk_dataset(description = "a", description = nk_secret)),
    class = "dta_duplicate_key"
  )
  expect_identical(e$keys, "description")
  expect_no_match(conditionMessage(e), nk_secret, fixed = TRUE)
  e <- expect_error(
    dta_file_handlers_from_list(list(type = "csv", filename = "a.csv", filename = "b.csv")),
    class = "dta_duplicate_key"
  )
  expect_identical(e$keys, "filename")
  expect_error(DTAMetaData(transmission = list(type = "a", type = "b")), class = "dta_duplicate_key")
  expect_error(DTAMetaData(receiver = list(contacts = list(), contacts = list())), class = "dta_duplicate_key")
})

test_that("a column, a rule or a template record that writes a key twice is refused by that name", {
  columns <- list(list(id = "A", type = "SAS Char", type = nk_secret))
  rules <- list(list(id = "r", type = "col_unique", columns = "A", columns = nk_secret))
  with_columns <- nk_dataset()
  with_columns$columns <- columns
  for (case in list(list(with_columns, "type"), list(nk_dataset(rules = rules), "columns"))) {
    nk_expect_refused(nk_document(dataset = case[[1]]), "key_duplicate")
    e <- expect_error(dta_dataset_from_list(case[[1]]), class = "dta_duplicate_key")
    expect_identical(e$keys, case[[2]])
    expect_no_match(conditionMessage(e), nk_secret, fixed = TRUE)
  }
  record <- list(id = "a", id = nk_secret, version = "1")
  nk_expect_refused(nk_document(list(template = record)), "metadata_invalid")
  e <- expect_error(DTAMetaData(template = record), class = "dta_duplicate_key")
  expect_identical(e$keys, "id")
})

# ---- The dataset entries and patches of a creation template --------------------

nk_dataset_template <- c(
  "kind: dta_dataset_template", "id: dstpl", "version: \"1.0\"",
  "options:",
  "  - {id: vendor, label: Vendor, type: text, default: DEF, target: dataset.columns.A.values}",
  "dataset:", "  id: gf", "  type: tabular",
  "  files: {filename: x.csv, type: csv}",
  "  columns:",
  "    - {id: A, type: SAS Char}",
  "    - {id: B, type: SAS Char}"
)
# A library of one dataset template and a creation template with these
# `datasets:` lines; `child` extends it and adds its own.
nk_library <- function(entries, child = NULL, envir = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = envir)
  dir.create(file.path(root, "templates"))
  put <- function(name, lines) writeLines(lines, file.path(root, "templates", name))
  put("dstpl.dta-dataset-template.yaml", nk_dataset_template)
  put("ct.dta-template.yaml", c(
    "kind: dta_creation_template", "id: ct", "version: \"1.0\"",
    "base:", "  metadata: {title: T, version: \"1.0\"}",
    "datasets:", entries
  ))
  if (!is.null(child)) {
    put("child.dta-template.yaml", c(
      "kind: dta_creation_template", "id: child", "version: \"1.0\"", "extends: ct", "datasets:", child
    ))
  }
  root
}
nk_create <- function(root, id = "ct") {
  files <- list.files(file.path(root, "templates"), full.names = TRUE)
  index <- .dta_template_build_index_df(stats::setNames(lapply(files, .dta_template_read_raw), files))
  row <- app_fn("resolve_template_ref")(index, id, kind = "dta_creation_template")
  read <- app_fn("read_dta_creation_template")(row$path[[1]])
  expect_true(read$ok)
  resolved <- app_fn("resolve_template_inheritance")(read$value, .dta_template_extends_resolver(index))
  def <- app_fn("dta_template_finalize_def")(resolved$def)
  app_fn("create_dta_from_template")(def, row$path[[1]], selections = list(), index = index)
}

nk_bad_entries <- list(
  list(entry = "  - {template: dstpl, descripton: SENTINEL_VALUE_Q7}", code = "dataset_entry_unknown_key", key = "descripton"),
  list(entry = "  - {template: dstpl, patchh: {remove_columns: [A]}}", code = "dataset_entry_unknown_key", key = "patchh"),
  list(entry = "  - {template: dstpl, options_x: {vendor: ACME}}", code = "dataset_entry_unknown_key", key = "options_x"),
  list(entry = "  - {template: dstpl, as_name: renamed}", code = "dataset_entry_unknown_key", key = "as_name"),
  list(entry = "  - {templatex: dstpl}", code = "dataset_entry_unknown_key", key = "templatex"),
  list(entry = "  - {sourcex: gf_dataset.yaml}", code = "dataset_entry_unknown_key", key = "sourcex"),
  list(entry = "  - {source: gf_dataset.yaml, patch: {remove_columns: [A]}}", code = "dataset_entry_unknown_key", key = "patch"),
  list(entry = "  - {template: dstpl, patch: {remove_column: [A]}}", code = "patch_unknown_key", key = "remove_column"),
  list(entry = "  - {template: dstpl, patch: {descripton: SENTINEL_VALUE_Q7}}", code = "patch_unknown_key", key = "descripton"),
  list(entry = "  - {template: dstpl, options: {vendr: SENTINEL_VALUE_Q7}}", code = "dataset_option_unknown", key = "vendr")
)

test_that("validate_template() reports an unknown key of a dataset entry, its patch or its options", {
  for (case in nk_bad_entries) {
    res <- validate_template(nk_library(case$entry))
    hit <- res[res$code == case$code, ]
    expect_identical(nrow(hit), 1L, info = paste(case$entry, paste(res$code, collapse = ",")))
    expect_identical(hit$severity, "error", info = case$entry)
    expect_match(hit$message, case$key, fixed = TRUE)
    expect_false(any(grepl(nk_secret, res$message, fixed = TRUE)), info = case$entry)
  }
})

test_that("creating from a template with an unknown entry, patch or option key is refused by name", {
  for (case in nk_bad_entries) {
    res <- nk_create(nk_library(case$entry))
    expect_false(res$ok, info = case$entry)
    expect_match(res$error, case$key, fixed = TRUE)
    expect_no_match(res$error, nk_secret, fixed = TRUE)
  }
})

test_that("a child entry that misspells remove is refused, not read as remove", {
  entries <- c("  - {template: dstpl, as: gf2}", "  - {template: dstpl, as: gf3}")
  res <- nk_create(nk_library(entries, child = "  - {as: gf2, removed: true}"), "child")
  expect_false(res$ok)
  expect_match(res$error, "removed", fixed = TRUE)
  res <- nk_create(nk_library(entries, child = "  - {as: gf2, remove: true}"), "child")
  expect_true(res$ok, info = res$error)
  expect_identical(names(datasets(res$value)), "gf3")
})

test_that("a dataset entry and its patch are read when every key is one of theirs", {
  root <- nk_library(c(
    "  - template: dstpl",
    "    as: renamed",
    "    options: {vendor: ACME}",
    "    patch:",
    "      remove_columns: [B]",
    "      add_columns: [{id: C, type: SAS Char}]",
    "      modify_columns: [{id: C, label: Third}]",
    "      set: {description: changed}"
  ))
  codes <- validate_template(root)$code
  expect_false(any(c("dataset_entry_unknown_key", "patch_unknown_key", "dataset_option_unknown") %in% codes))
  res <- nk_create(root)
  expect_true(res$ok, info = res$error)
  built <- datasets(res$value)[["renamed"]]
  expect_identical(names(built@specs@columns), c("A", "C"))
  expect_identical(built@specs@columns[["A"]]@values, "ACME")
})

test_that("apply_dataset_patch() refuses a key it does not apply, and one written twice", {
  ds <- list(id = "gf", type = "tabular", columns = list(list(id = "A", type = "SAS Char")))
  apply_patch <- app_fn("apply_dataset_patch")
  for (key in c("remove_column", "remove_columnsx", "set_x", "junk")) {
    patch <- stats::setNames(list(list(nk_secret)), key)
    e <- expect_error(apply_patch(ds, patch), class = "dta_template_unknown_key")
    expect_identical(e$keys, key)
    expect_no_match(conditionMessage(e), nk_secret, fixed = TRUE)
  }
  expect_error(apply_patch(ds, list(remove_columns = "A", remove_columns = "B")), class = "dta_template_unknown_key")
  expect_error(apply_patch(ds, list(list("A"))), class = "dta_template_unknown_key")
  expect_error(apply_patch(ds, "A"), class = "dta_template_unknown_key")
  expect_identical(apply_patch(ds, list(remove_columns = "A"))$dataset$columns, list())
})

test_that("an option target below a metadata mapping must name one of its keys", {
  library_with <- function(target, envir = parent.frame()) {
    root <- nk_library("  - {template: dstpl}", envir = envir)
    path <- file.path(root, "templates", "ct.dta-template.yaml")
    writeLines(c(readLines(path), "options:", "  - {id: o, type: text, default: x,", paste0("     target: ", target, "}")), path)
    root
  }
  refused <- c(
    "metadata.transmission.frequncy", "metadata.receiver.nme", "metadata.supplier.affiliation.nme",
    "metadata.supplier.contacts.1.emial", "metadata.supplier.contacts.first",
    "metadata.supplier.contacts.0.email", "metadata.supplier.contacts.1.email.x"
  )
  for (target in refused) {
    res <- validate_template(library_with(target))
    expect_true("target_invalid" %in% res$code, info = target)
  }
  # A contact is addressed by its position in the list.
  accepted <- c(
    "metadata.transmission.frequency", "metadata.supplier.affiliation.name", "metadata.study.id",
    "metadata.supplier.contacts", "metadata.supplier.contacts.1",
    "metadata.supplier.contacts.1.email", "metadata.receiver.contacts.12.name"
  )
  for (target in accepted) {
    expect_false("target_invalid" %in% validate_template(library_with(target))$code, info = target)
  }
})

test_that("validate_template() returns findings, not an error, for a malformed shape beside the key checks", {
  options <- c("  - abc", "  - {id: [a, b], type: text, default: DEF, target: dataset.columns.A.values}")
  for (option in options) {
    root <- nk_library("  - {template: dstpl, patch: {remove_columns: [A]}}")
    lines <- nk_dataset_template
    lines[[5]] <- option
    writeLines(lines, file.path(root, "templates", "dstpl.dta-dataset-template.yaml"))
    res <- validate_template(root)
    expect_true("error" %in% res$severity, info = option)
  }
  res <- validate_template(nk_library("  - {source: [a, b]}"))
  expect_true("error" %in% res$severity)
})

test_that("a key written as ~ to take an inherited one away is not an unknown key", {
  root <- nk_library("  - {template: dstpl, as: gf2}", child = "  - {as: gf2, source: ~, template: dstpl}")
  res <- validate_template(root)
  expect_false("dataset_entry_unknown_key" %in% res$code, info = paste(res$message, collapse = " | "))
  expect_true(nk_create(root, "child")$ok)
  # A name no entry has is still named, whatever its value.
  root <- nk_library("  - {template: dstpl, as: gf2}", child = "  - {as: gf2, descripton: ~}")
  expect_true("dataset_entry_unknown_key" %in% validate_template(root)$code)
})

test_that("a patch entry without an id is refused with the names of the keys it writes", {
  ds <- list(id = "gf", type = "tabular", columns = list(list(id = "A", type = "SAS Char")))
  for (op in c("add_columns", "modify_columns")) {
    patch <- stats::setNames(list(list(list(idd = nk_secret, type = "SAS Char"))), op)
    e <- expect_error(app_fn("apply_dataset_patch")(ds, patch), class = "dta_template_patch_without_id")
    expect_identical(e$keys, c("idd", "type"))
    expect_match(conditionMessage(e), "idd", fixed = TRUE)
    expect_no_match(conditionMessage(e), nk_secret, fixed = TRUE)
  }
})

test_that("a party profile with a misspelt contact key is reported, not taken into a document", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, "parties"))
  writeLines(
    c("kind: dta_party_profile", "id: p", "version: \"1.0\"", "contacts:", "  - {nme: SENTINEL_VALUE_Q7}"),
    file.path(root, "parties", "p.dta-party.yaml")
  )
  res <- validate_template(root)
  expect_true("party_profile_invalid" %in% res$code, info = paste(res$code, collapse = ","))
  expect_false(any(grepl(nk_secret, res$message, fixed = TRUE)))
})

nk_party_findings <- function(lines, role = "supplier", envir = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = envir)
  dir.create(file.path(root, "parties"))
  head <- c("kind: dta_party_profile", "id: p", "version: \"1.0\"", paste0("role: ", role))
  writeLines(c(head, lines), file.path(root, "parties", "p.dta-party.yaml"))
  validate_template(root)
}

test_that("a party profile takes only its own keys, none completed from its first letters", {
  cases <- list(
    contactss = "contactss: [{name: SENTINEL_VALUE_Q7}]",
    affiliations = "affiliations: {name: SENTINEL_VALUE_Q7}",
    affiliaton = "affiliaton: {name: SENTINEL_VALUE_Q7}",
    contcts = "contcts: [{name: SENTINEL_VALUE_Q7}]"
  )
  for (key in names(cases)) {
    res <- nk_party_findings(cases[[key]])
    hit <- res[res$code == "party_profile_invalid", ]
    expect_identical(nrow(hit), 1L, info = key)
    expect_match(hit$message, key, fixed = TRUE)
    expect_false(any(grepl(nk_secret, res$message, fixed = TRUE)), info = key)
  }
  every <- c(
    "label: P", "description: D", "date: 2026-01-02",
    "affiliation: {name: Example, address: Str. 1, country: Germany}",
    "contacts: [{name: Jane, role: DM}]"
  )
  expect_false("party_profile_invalid" %in% nk_party_findings(every)$code)
})

test_that("a party profile's mapping where its list of contacts belongs is refused, not dropped", {
  res <- nk_party_findings("contacts: {name: J, emial: SENTINEL_VALUE_Q7}")
  hit <- res[res$code == "party_profile_invalid", ]
  expect_identical(nrow(hit), 1L, info = paste(res$code, collapse = ","))
  expect_match(hit$message, "contacts", fixed = TRUE)
  expect_false(any(grepl(nk_secret, res$message, fixed = TRUE)))
})

test_that("a receiver profile's finding names the receiver", {
  res <- nk_party_findings("contacts: [{nme: SENTINEL_VALUE_Q7}]", role = "receiver")
  hit <- res[res$code == "party_profile_invalid", ]
  expect_identical(nrow(hit), 1L)
  expect_match(hit$message, "receiver$contacts", fixed = TRUE)
})
