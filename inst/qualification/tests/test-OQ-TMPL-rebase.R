# The application's template history and rebase over templates with a required
# party slot, and the rebase of metadata fields that are lists of records
# (REQ-TMPL-073, REQ-TMPL-074).
#
# All of it is application code, reached through the template engine the package
# loads for validate_template() (white-box). Every expected value is read off
# the fixture lines written in this file or off the requirement text, never off
# the engine's own output.

# A library root in a fresh temporary directory: the files written by trb_*()
# below go into its templates/ and parties/ folders.
trb_root <- function(env = parent.frame()) {
  root <- file.path(qa_tempdir(env), "library")
  dir.create(file.path(root, "templates"), recursive = TRUE)
  dir.create(file.path(root, "parties"))
  root
}

# One creation template version. `slot` adds a required supplier party slot
# (offering only `allow` when given); `contacts` is a list of c(name =, email =)
# put in base.metadata.supplier.contacts; `options` are the lines of an
# `options:` list.
trb_template <- function(root, id, version, header, slot = FALSE, allow = character(0),
                         contacts = list(), options = character(0)) {
  lines <- c(
    "kind: dta_creation_template", paste0("id: ", id), sprintf('version: "%s"', version),
    "label: Rebase fixture",
    "base:", "  metadata:", '    title: "Rebase fixture"', sprintf('    header: "%s"', header)
  )
  if (length(contacts) > 0) {
    lines <- c(
      lines, "    supplier:", "      contacts:",
      unlist(lapply(contacts, function(ct) {
        c(paste0("        - name: ", ct[["name"]]), paste0("          email: ", ct[["email"]]))
      }))
    )
  }
  if (slot) {
    lines <- c(
      lines, "party_slots:",
      "  - id: supplier_choice", "    target: metadata.supplier", "    role: supplier",
      "    required: true",
      if (length(allow) > 0) sprintf("    profiles: [%s]", paste(allow, collapse = ", "))
    )
  }
  lines <- c(
    lines, "datasets:",
    "  - id: mini_ds", "    type: file", "    files: { filename: mini.csv, type: csv }",
    if (length(options) > 0) c("options:", options) else "options: []"
  )
  writeLines(lines, file.path(root, "templates", sprintf("%s_%s.dta-template.yaml", id, gsub(".", "_", version, fixed = TRUE))))
}

trb_party <- function(root, id, role, label) {
  writeLines(
    c(
      "kind: dta_party_profile", paste0("id: ", id), 'version: "1.0"', paste0("role: ", role),
      paste0("label: ", label), "affiliation:", paste0("  name: ", label)
    ),
    file.path(root, "parties", paste0(id, ".dta-party.yaml"))
  )
}

# The template engine and an index over `root` alone (no bundled templates).
trb_engine <- function(root, env = parent.frame()) {
  withr::local_envvar(
    c(DTATOOLS_TEMPLATE_SOURCES = paste0("qualification=dir:", root), DTATOOLS_TEMPLATE_INCLUDE_BUILTIN = "false"),
    .local_envir = env
  )
  engine <- getFromNamespace(".dta_template_engine", "DTAtools")()
  list(engine = engine, index = engine$build_template_index())
}

# The document an author makes from `ref`, with provenance, as the application
# stamps it. `party` is the profile the author chose for supplier_choice.
trb_document <- function(ctx, ref, party = NULL) {
  loaded <- ctx$engine$load_template_definition(ref, index = ctx$index)
  built <- ctx$engine$create_dta_from_template(
    loaded$value$def, loaded$value$path,
    selections = list(), index = ctx$index,
    party_selections = if (!is.null(party)) list(supplier_choice = party),
    provenance = ctx$engine$template_provenance(loaded$value$def, loaded$value)
  )
  qa_check(paste("the document builds from", ref), isTRUE(built$ok))
  built$value
}

test_that("OQ-TMPL-170 | the history of a template with a required party slot lists each version's changes | REQ-TMPL-073 REQ-TMPL-061 | tags: white-box", {
  root <- trb_root()
  trb_template(root, "req_hist", "1.0", "Header A", slot = TRUE)
  trb_template(root, "req_hist", "1.1", "Header B", slot = TRUE)
  trb_party(root, "p_acme", "supplier", "ACME Labs")
  ctx <- trb_engine(root)

  history <- ctx$engine$template_history(ctx$index, "req_hist")
  entry <- Filter(function(e) identical(e$type, "version") && identical(e$version, "1.1"), history)[[1]]
  qa_check("the entry of 1.1 carries no error", is.null(entry$error))
  qa_step("its one change is the header", "header", entry$changes$what)
  qa_step("from the first text to the second", c("Header A", "Header B"), c(entry$changes$from, entry$changes$to))

  # No profile can fill the slot (the only one is a receiver's): the entry says so.
  root2 <- trb_root()
  trb_template(root2, "req_hist", "1.0", "Header A", slot = TRUE)
  trb_template(root2, "req_hist", "1.1", "Header B", slot = TRUE)
  trb_party(root2, "r_one", "receiver", "Receiver Ltd")
  ctx2 <- trb_engine(root2)
  entry2 <- Filter(function(e) identical(e$type, "version") && identical(e$version, "1.1"), ctx2$engine$template_history(ctx2$index, "req_hist"))[[1]]
  qa_check("the entry names the slot as required", grepl("is required", gsub("\\s+", " ", entry2$error), fixed = TRUE))

  # 1.1 allows only Beta where 1.0 allowed both, so the stand-in profile moves
  # from ACME (first by label) to Beta. The history says the slot changed, once,
  # and does not report the supplier a document would get as a change.
  root3 <- trb_root()
  trb_template(root3, "req_hist", "1.0", "Header A", slot = TRUE)
  trb_template(root3, "req_hist", "1.1", "Header A", slot = TRUE, allow = "p_beta")
  trb_party(root3, "p_acme", "supplier", "ACME Labs")
  trb_party(root3, "p_beta", "supplier", "Beta Corp")
  ctx3 <- trb_engine(root3)
  entry3 <- Filter(function(e) identical(e$type, "version") && identical(e$version, "1.1"), ctx3$engine$template_history(ctx3$index, "req_hist"))[[1]]
  qa_step("only the template's own slot is listed as changed", "Template", unique(entry3$changes$area))
  qa_check("and it is the slot", all(grepl("Party slot 'supplier_choice'", entry3$changes$what, fixed = TRUE)))
})

test_that("OQ-TMPL-171 | a rebase of a template with a required party slot keeps the supplier the author chose and adds none | REQ-TMPL-073 | tags: white-box", {
  # By label the first profile is Alpha; the author chose Beta.
  root <- trb_root()
  trb_template(root, "req_reb", "1.0", "Header A", slot = TRUE)
  trb_template(root, "req_reb", "1.1", "Header B", slot = TRUE)
  trb_party(root, "p_alpha", "supplier", "Alpha Labs")
  trb_party(root, "p_beta", "supplier", "Beta Corp")
  ctx <- trb_engine(root)
  doc <- trb_document(ctx, "req_reb@1.0", party = "p_beta")
  qa_step("the author's document has Beta as supplier", "Beta Corp", doc@metadata@supplier$affiliation$name)

  plan <- ctx$engine$rebase_plan(doc, "1.1", index = ctx$index)
  qa_check("the rebase plan is made", isTRUE(plan$ok))
  qa_step("the template's header change is taken", "header", plan$changes$key[plan$changes$resolution == "take_template"])
  qa_check("no supplier field is a change or a conflict", !any(grepl("^supplier", c(plan$changes$key, plan$conflicts$key))))
  qa_check("the supplier fields are listed as not rebased", any(grepl("^supplier", plan$not_rebased$key)))
  applied <- ctx$engine$rebase_apply(doc, plan, resolutions = list())
  qa_check("the plan applies", isTRUE(applied$ok))
  qa_step("the header is the new version's", "Header B", applied$value@metadata@header)
  qa_step("the supplier is still the author's choice", "Beta Corp", applied$value@metadata@supplier$affiliation$name)

  # 1.0 has no supplier slot, 1.1 requires one: the document has no supplier and
  # a rebase cannot choose one for it.
  root2 <- trb_root()
  trb_template(root2, "req_reb", "1.0", "Header A", slot = FALSE)
  trb_template(root2, "req_reb", "1.1", "Header B", slot = TRUE)
  trb_party(root2, "p_alpha", "supplier", "Alpha Labs")
  ctx2 <- trb_engine(root2)
  doc2 <- trb_document(ctx2, "req_reb@1.0")
  plan2 <- ctx2$engine$rebase_plan(doc2, "1.1", index = ctx2$index)
  qa_check("a rebase onto the version that requires a supplier is planned", isTRUE(plan2$ok))
  applied2 <- ctx2$engine$rebase_apply(doc2, plan2, resolutions = list())
  qa_step("the rebased document has the new header", "Header B", applied2$value@metadata@header)
  qa_step("and still no supplier", 0L, length(applied2$value@metadata@supplier))

  # And the other way round: 1.1 drops the slot; the supplier stays.
  root3 <- trb_root()
  trb_template(root3, "req_reb", "1.0", "Header A", slot = TRUE)
  trb_template(root3, "req_reb", "1.1", "Header B", slot = FALSE)
  trb_party(root3, "p_alpha", "supplier", "Alpha Labs")
  ctx3 <- trb_engine(root3)
  doc3 <- trb_document(ctx3, "req_reb@1.0", party = "p_alpha")
  plan3 <- ctx3$engine$rebase_plan(doc3, "1.1", index = ctx3$index)
  applied3 <- ctx3$engine$rebase_apply(doc3, plan3, resolutions = list())
  qa_step("a version that drops the slot leaves the supplier", "Alpha Labs", applied3$value@metadata@supplier$affiliation$name)
})

test_that("OQ-TMPL-172 | a rebase writes the fields of a list of contacts by position | REQ-TMPL-074 | tags: white-box", {
  contact <- function(name, email) c(name = name, email = email)
  # name/email pairs of the contacts a document holds, whatever the order of the
  # fields inside one record.
  pairs <- function(dta) {
    lapply(dta@metadata@supplier$contacts, function(ct) unlist(ct[c("name", "email")]))
  }

  root <- trb_root()
  trb_template(root, "req_cts", "1.0", "H", contacts = list(contact("Data Desk", "dd@acme.com")))
  trb_template(root, "req_cts", "1.1", "H", contacts = list(
    contact("Data Desk", "desk@acme.com"), contact("Backup", "bk@acme.com")
  ))
  ctx <- trb_engine(root)
  doc <- trb_document(ctx, "req_cts@1.0")
  plan <- ctx$engine$rebase_plan(doc, "1.1", index = ctx$index)
  applied <- ctx$engine$rebase_apply(doc, plan, resolutions = list())
  qa_check("the rebase applies", isTRUE(applied$ok))
  contacts <- applied$value@metadata@supplier$contacts
  qa_check("the contacts carry no name: a record is never named by its position", is.null(names(contacts)))
  qa_step(
    "the first contact has the new email, the second is appended whole",
    list(c(name = "Data Desk", email = "desk@acme.com"), c(name = "Backup", email = "bk@acme.com")),
    pairs(applied$value)
  )
  parsed <- yaml::yaml.load(ctx$engine$dta_to_yaml_text(applied$value)$value)$metadata$supplier$contacts
  qa_step(
    "the saved YAML holds them as one sequence of two records",
    list(c(name = "Data Desk", email = "desk@acme.com"), c(name = "Backup", email = "bk@acme.com")),
    lapply(parsed, function(ct) unlist(ct[c("name", "email")]))
  )

  # A record the new version drops goes whole; the one before it stays.
  root2 <- trb_root()
  trb_template(root2, "req_cts", "1.0", "H", contacts = list(
    contact("Data Desk", "dd@acme.com"), contact("Backup", "bk@acme.com"), contact("Third", "t@acme.com")
  ))
  trb_template(root2, "req_cts", "1.1", "H", contacts = list(contact("Data Desk", "dd@acme.com")))
  ctx2 <- trb_engine(root2)
  doc2 <- trb_document(ctx2, "req_cts@1.0")
  dropped <- ctx2$engine$rebase_apply(doc2, ctx2$engine$rebase_plan(doc2, "1.1", index = ctx2$index), resolutions = list())
  qa_step("two dropped contacts leave one, with no empty record", list(c(name = "Data Desk", email = "dd@acme.com")), pairs(dropped$value))

  # More than nine records are one list: position 10 sorts after position 9.
  root3 <- trb_root()
  trb_template(root3, "req_cts", "1.0", "H", contacts = list(contact("C1", "c1@acme.com")))
  trb_template(root3, "req_cts", "1.1", "H", contacts = lapply(1:12, function(i) contact(paste0("C", i), sprintf("c%d@acme.com", i))))
  ctx3 <- trb_engine(root3)
  doc3 <- trb_document(ctx3, "req_cts@1.0")
  many <- ctx3$engine$rebase_apply(doc3, ctx3$engine$rebase_plan(doc3, "1.1", index = ctx3$index), resolutions = list())
  qa_check("twelve contacts are written", isTRUE(many$ok))
  qa_step(
    "in the order of the template",
    vapply(1:12, function(i) paste0("C", i), ""),
    vapply(pairs(many$value), function(p) p[["name"]], "")
  )

  # An option may target a field of a listed record by the same position: its
  # default is the template's own value there, so nobody answering it changes
  # nothing, and an answer is written to that record.
  root5 <- trb_root()
  trb_template(root5, "req_cts", "1.0", "H",
    contacts = list(contact("Data Desk", "dd@acme.com")),
    options = c("  - id: desk_email", "    type: text", "    label: Desk email", "    target: metadata.supplier.contacts.1.email")
  )
  ctx5 <- trb_engine(root5)
  loaded5 <- ctx5$engine$load_template_definition("req_cts@1.0", index = ctx5$index)
  build5 <- function(selections) {
    ctx5$engine$create_dta_from_template(loaded5$value$def, loaded5$value$path, selections = selections, index = ctx5$index)$value
  }
  qa_step("an unanswered option leaves the template's email", list(c(name = "Data Desk", email = "dd@acme.com")), pairs(build5(list())))
  qa_step("an answer replaces it in that record", list(c(name = "Data Desk", email = "new@acme.com")), pairs(build5(list(desk_email = "new@acme.com"))))

  # A write past the end of the list would leave a gap: refused, by class...
  err <- tryCatch(ctx$engine$list_set_path(list(list(name = "Data Desk")), c("3", "name"), "Far"), error = function(e) e)
  qa_check("a gap is refused with class dta_list_path_gap", inherits(err, "dta_list_path_gap"))

  # ...and a rebase that needs one fails instead: the author deleted contact 2
  # of 1.0's two, and 1.1 keeps it and adds a third.
  root4 <- trb_root()
  both <- list(contact("Data Desk", "dd@acme.com"), contact("Backup", "bk@acme.com"))
  trb_template(root4, "req_cts", "1.0", "H", contacts = both)
  trb_template(root4, "req_cts", "1.1", "H", contacts = c(both, list(contact("Third", "t@acme.com"))))
  ctx4 <- trb_engine(root4)
  doc4 <- trb_document(ctx4, "req_cts@1.0")
  md4 <- doc4@metadata
  supplier4 <- md4@supplier
  supplier4$contacts <- supplier4$contacts[1]
  md4@supplier <- supplier4
  doc4@metadata <- md4
  gap <- ctx4$engine$rebase_apply(doc4, ctx4$engine$rebase_plan(doc4, "1.1", index = ctx4$index), resolutions = list())
  qa_check("a rebase that would leave a gap fails", isFALSE(gap$ok))
  qa_check("saying which position cannot be written", grepl("position 3", gsub("\\s+", " ", gap$error), fixed = TRUE))
})
