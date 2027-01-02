# SAS transport (XPORT) files and libraries. REQ-CONT-003, REQ-CONT-004,
# REQ-CONT-005 and, for a library inside a zip, REQ-CONT-011.
#
# Every expected value is written down from the data the fixtures were built
# from, or from byte offsets of the library, never captured from a run. The
# fixtures live in fx/container/, built by .github/scripts/build_container_fixtures.R:
#
#   sdtm.xpt       a version 5 library of 3280 bytes, 41 records of 80:
#                  AE (bytes 240-1280), DM (1280-2160) and VS (2160-3280)
#   sdtm_v8.xpt    a version 8 library: `adverse_events` (the AE data) and DM
#   adverse.xpt    one member, AE
#   sdtm_xpt.zip   ae.xpt and dm.xpt, each a one-member file
#   lib_in_zip.zip sdtm.xpt and define.xml
#
#   AE  USUBJID  AETERM    AESEQ        DM  USUBJID  AGE
#       S-001    HEADACHE  1                S-001    34
#       S-002    NAUSEA    2                S-002    51
#   VS  USUBJID  VSTESTCD  VSSTRESN  VSDT (a SAS date, shown as DATE9.)
#       S-001    SYSBP     120       15AUG2025
#       S-001    DIABP     80        15AUG2025
#       S-002    SYSBP     135       16AUG2025
#
# haven::read_xpt() on a three-member library returned 102 rows of the first
# member's columns (observed with haven 2.5.5 when the feature was designed),
# which is why each case here states the rows and the columns of every member.
#
# LIM-013 (transport members are found by their header records) is pinned in
# OQ-CONT-008.

# ---- local helpers --------------------------------------------------------------

# Columns of a table in the order the member stored them.
xp_cols <- function(d, id, table = id) names(cont_table(d, id, table))

# The three header records of a member, as 80-character values a column can hold.
XP_HDR <- "HEADER RECORD*******MEMBER  HEADER RECORD!!!!!!!000000000000000001600000000140  "
XP_DSC <- "HEADER RECORD*******DSCRPTR HEADER RECORD!!!!!!!000000000000000000000000000000  "
XP_NAM <- "HEADER RECORD*******NAMESTR HEADER RECORD!!!!!!!000000000000000000000000000000  "
XP_MREC <- sprintf("%-80s", "SAS     ZZ      SASDATA 9.4     X64_10HO                        01JAN26:00:00:00")

# A one-column transport file whose values are `x`, written as member `name`.
xp_write <- function(x, name, file = "forged.xpt", env = parent.frame()) {
  p <- file.path(qa_tempdir(env), file)
  haven::write_xpt(data.frame(X = x), p, version = 5, name = name)
  p
}

# The nine-value AE file: values that look like the header records of a second
# member, written as ae.xpt.
xp_forged_ae <- function(env = parent.frame()) {
  xp_write(
    c(sprintf("%-80s", paste0("ROW", 1:3)), XP_HDR, XP_DSC, XP_MREC, sprintf("%-80s", paste0("ROW", 7:9))),
    name = "AE", file = "ae.xpt", env = env
  )
}

# ---- reading a library --------------------------------------------------------------

test_that("OQ-CONT-006 | each member of a V5 library is read exactly | REQ-CONT-003", {
  r <- cont_run(cont_dta("xpt"), cont_fx("sdtm.xpt"), exdir = cont_exdir("OQ-CONT-006"))
  qa_check("the library is accepted", is.null(r$error), r$error)
  d <- r$result
  loaded <- cont_rows(r$plan, "loaded")

  qa_step("each member is offered as a file named after it in lower case", c("ae.xpt", "dm.xpt", "vs.xpt"), loaded$name)
  qa_step("with the member's own name recorded", c("AE", "DM", "VS"), loaded$member)
  qa_step("inside the library as container", rep("sdtm.xpt", 3), loaded$container)
  qa_step("and routed to the datasets of the same names", c("ae", "dm", "vs"), loaded$dataset)

  # Rows and columns of each member are its own, none of another's.
  qa_step("AE keeps its three variables", c("USUBJID", "AETERM", "AESEQ"), xp_cols(d, "ae"))
  qa_step("and its two observations", 2L, nrow(cont_table(d, "ae", "ae")))
  qa_step("AETERM holds the AE values", c("HEADACHE", "NAUSEA"), cont_table(d, "ae", "ae")$AETERM)
  qa_step("DM keeps its two variables", c("USUBJID", "AGE"), xp_cols(d, "dm"))
  qa_step("and its two observations", 2L, nrow(cont_table(d, "dm", "dm")))
  qa_step("AGE holds the DM values", c(34, 51), cont_table(d, "dm", "dm")$AGE, tolerance = 0)
  vs <- cont_table(d, "vs", "vs")
  qa_step("VS keeps its four variables", c("USUBJID", "VSTESTCD", "VSSTRESN", "VSDT"), names(vs))
  qa_step("and its three observations", 3L, nrow(vs))
  qa_step("VSTESTCD holds the VS values", c("SYSBP", "DIABP", "SYSBP"), vs$VSTESTCD)
  qa_step("VSSTRESN holds the VS values", c(120, 80, 135), vs$VSSTRESN, tolerance = 0)
  qa_step("VSDT, declared a SAS date under DATE9., is read as the text SAS displays", c("15AUG2025", "15AUG2025", "16AUG2025"), vs$VSDT)
})

test_that("OQ-CONT-007 | a V8 library keeps a long member name | REQ-CONT-003", {
  dta <- cont_of(cont_tab("ae", list(DTAtools::DTAFileXPT("adverse_events.xpt")), cont_specs("ae")))
  r <- cont_run(dta, cont_fx("sdtm_v8.xpt"), exdir = cont_exdir("OQ-CONT-007"))
  qa_check("the library is accepted", is.null(r$error), r$error)
  d <- r$result
  qa_step("the member whose name has 14 characters is bound under it", "adverse_events", names(tables(datasets(d, "ae"))))
  t <- cont_table(d, "ae", "adverse_events")
  qa_step("with its two observations", 2L, nrow(t))
  qa_step("and its own variables", c("USUBJID", "AETERM", "AESEQ"), names(t))
  qa_step("and values", c("HEADACHE", "NAUSEA"), t$AETERM)
  qa_step("the other member is offered as dm.xpt and, matching no entry, unused", "dm.xpt", cont_rows(r$plan, "unused")$name)
})

test_that("OQ-CONT-008 | split members are the library's own member blocks, byte for byte | REQ-CONT-003 | tags: white-box", {
  src <- cont_fx("sdtm.xpt")
  whole <- readBin(src, "raw", file.size(src))
  members <- DTAtools:::dta_xpt_members(src)
  qa_step("the members are listed in file order", c("AE", "DM", "VS"), members$member)
  qa_step("as lower-case .xpt names", c("ae.xpt", "dm.xpt", "vs.xpt"), members$name)
  qa_step("starting at the byte offsets of the library", c(240, 1280, 2160), members$start, tolerance = 0)
  qa_step("and ending where the next member starts", c(1280, 2160, 3280), members$end, tolerance = 0)
  qa_step("all version 5", c(5, 5, 5), members$version, tolerance = 0)

  d <- qa_tempdir()
  parts <- DTAtools:::dta_xpt_split(src, members, d)
  qa_step("three single-member files are written", c("ae.xpt", "dm.xpt", "vs.xpt"), sort(list.files(d)))
  for (k in seq_len(nrow(members))) {
    b <- readBin(parts[[k]], "raw", file.size(parts[[k]]))
    qa_step(
      sprintf("%s begins with the 240 bytes of the library header", members$name[[k]]),
      whole[1:240], b[1:240]
    )
    qa_step(
      sprintf("%s continues with bytes %d to %d of the library", members$name[[k]], members$start[[k]] + 1, members$end[[k]]),
      whole[(members$start[[k]] + 1):members$end[[k]]], b[-(1:240)]
    )
  }
  # haven adds label and format attributes to every column it reads; the values
  # are what is compared.
  vs <- haven::read_xpt(parts[[3]])
  qa_step("haven reads VSSTRESN of the VS part", c(120, 80, 135), as.numeric(vs$VSSTRESN))
  qa_step(
    "and VSDT as the dates of the VS observations",
    as.Date(c("2025-08-15", "2025-08-15", "2025-08-16")),
    as.Date(as.numeric(vs$VSDT), origin = "1970-01-01")
  )

  # LIM-013: the scan finds a member by its header records. Values that copy
  # them only in part are data: the library has one member in each case.
  qa_step(
    "LIM-013: a value that copies a member header record alone starts no member",
    "ODD",
    DTAtools:::dta_xpt_members(xp_write(c(XP_HDR, XP_HDR, "x"), "ODD"))$member
  )
  qa_step(
    "LIM-013: values that copy a member header, a descriptor header and a member record, but no NAMESTR header, start no member",
    "AE",
    DTAtools:::dta_xpt_members(xp_write(
      c(sprintf("%-80s", paste0("ROW", 1:3)), XP_HDR, XP_DSC, XP_MREC, sprintf("%-80s", paste0("ROW", 7:9))),
      "AE"
    ))$member
  )
  fill <- strrep("y", 80)
  qa_step(
    "LIM-013: values that copy a member header and a NAMESTR header, but no descriptor header, start no member",
    "AE",
    DTAtools:::dta_xpt_members(xp_write(
      c(sprintf("%-80s", paste0("ROW", 1:3)), XP_HDR, fill, XP_MREC, fill, XP_NAM, "z"),
      "AE"
    ))$member
  )

  # LIM-013: a file that a type: xpt entry names is never split, so the same
  # forged values give all nine observations.
  forged <- xp_forged_ae()
  f <- cont_run(cont_dta("xpt"), forged, exdir = cont_exdir("OQ-CONT-008"))
  qa_check("LIM-013: the forged file named by its entry is accepted", is.null(f$error), f$error)
  qa_step("LIM-013: and read whole, with all nine values", 9L, nrow(cont_table(f$result, "ae", "ae")))
})

test_that("OQ-CONT-009 | a library named by a type: xpt entry is refused, naming every member | REQ-CONT-004", {
  e <- cont_catch(read_file(DTAtools::DTAFileXPT("sdtm.xpt"), cont_fx("sdtm.xpt")))
  qa_step("the handler refuses a three-member library", TRUE, cont_is(e, "dta_xpt_multiple_members"))
  qa_step("naming every member", c("AE", "DM", "VS"), e$members)

  # An entry named like the file it receives: a two-member file called ae.xpt
  # (AE and DM are the first 2160 bytes of the library).
  two <- cont_cut("sdtm.xpt", 2160, "ae.xpt")
  a <- cont_run(cont_dta("xpt"), two, exdir = cont_exdir("OQ-CONT-009"))
  qa_step("load_delivery refuses it in abort mode as a load error", TRUE, cont_is(a$error, "dta_delivery_load_error"))
  qa_step(
    "whose cause is the handler's refusal, naming the two members",
    list(cause = TRUE, members = c("AE", "DM")),
    list(cause = cont_is(a$error$parent, "dta_xpt_multiple_members"), members = a$error$parent$members)
  )
  qa_step("and binds no table", NULL, a$result)

  s <- cont_run(cont_dta("xpt"), two, on_error = "skip", exdir = cont_exdir("OQ-CONT-009"))
  qa_step("in skip mode nothing is left to load", TRUE, cont_is(s$error, "dta_delivery_nothing_loaded"))
  qa_step("and the file is listed as refused, not split", "refused", s$plan$status[s$plan$name == "ae.xpt"])
})

test_that("OQ-CONT-010 | DTAFileXPT is built three ways, accepted by a tabular dataset and held in memory | REQ-CONT-005", {
  direct <- DTAtools::DTAFileXPT(filename = "ae.xpt")
  via_factory <- DTAtools::DTAFileFactory(type = "xpt", filename = "ae.xpt")
  via_yaml <- DTAtools::dta_file_handlers_from_list(list(type = "xpt", filename = "ae.xpt"))
  qa_step("the YAML declaration yields exactly one handler", 1L, length(via_yaml))
  built <- list(direct = direct, factory = via_factory, yaml = via_yaml[[1]])
  for (how in names(built)) {
    h <- built[[how]]
    qa_step(
      sprintf("built by %s: a transport handler, a SAS handler and no delimited-text handler", how),
      list(class = "DTAtools::DTAFileXPT", sas = TRUE, tabular = FALSE, filename = "ae.xpt"),
      list(
        class = class(h)[[1]],
        sas = S7::S7_inherits(h, DTAtools::DTAFileSAS7BDAT),
        tabular = S7::S7_inherits(h, DTAtools::DTAFileTabular),
        filename = h@filename
      )
    )
  }

  ds <- DTAtools::DTADataSetTabular(id = "ae", specs = cont_specs("ae"), files = list(direct))
  qa_check("a tabular dataset accepts the handler", S7::S7_inherits(ds, DTAtools::DTADataSetTabular))

  # With a one-byte threshold every file is large, the case where a delimited
  # file would be streamed. A transport file is read into memory and the load
  # says so (LIM-010 records the consequence).
  withr::local_options(DTAtools.stream_threshold = 1)
  seen <- character(0)
  one <- DTAtools::DTADataSetTabular(id = "adverse", specs = cont_specs("ae"), files = list(DTAtools::DTAFileXPT("adverse.xpt")))
  loaded <- withCallingHandlers(
    load_file(one, file = cont_fx("adverse.xpt")),
    message = function(m) {
      seen <<- c(seen, class(m))
      invokeRestart("muffleMessage")
    }
  )
  held <- tables(loaded)[["adverse"]]
  qa_step(
    "stream = 'auto' above the threshold holds an in-memory table of both rows and says so",
    list(message = TRUE, in_memory_table = TRUE, lazy_dataset = FALSE, rows = 2L),
    list(
      message = "dta_sas7bdat_in_memory" %in% seen,
      in_memory_table = inherits(held, "Table"),
      lazy_dataset = inherits(held, "Dataset"),
      rows = nrow(held)
    )
  )
})

test_that("OQ-CONT-011 | a library inside a zip is opened, and a zip of single-dataset files is not probed | REQ-CONT-011 REQ-CONT-003", {
  ex <- cont_exdir("OQ-CONT-011")
  r <- cont_run(cont_dta("xpt"), cont_fx("lib_in_zip.zip"), exdir = ex)
  qa_check("the archive is accepted", is.null(r$error), r$error)
  loaded <- cont_rows(r$plan, "loaded")
  qa_step("the three members of the library inside are loaded", 3L, nrow(loaded))
  qa_step("each recording the archive and the library as its containers", rep("lib_in_zip.zip > sdtm.xpt", 3), loaded$container)
  qa_step("define.xml, which no entry takes, is unused", "define.xml", cont_rows(r$plan, "unused")$name)
  qa_step(
    "only the split members are on disk",
    c("ae.xpt", "dm.xpt", "vs.xpt"),
    sort(basename(list.files(ex, recursive = TRUE)))
  )
  qa_step("in a directory named after the library", "2-sdtm.xpt", unique(basename(dirname(loaded$path))))

  # An archive whose .xpt files are named by the specification is not probed
  # for libraries: lb.xpt is not an entry's file, so it is not extracted.
  dd <- qa_tempdir()
  zip::unzip(cont_fx("sdtm_xpt.zip"), files = "dm.xpt", exdir = dd)
  dm_bytes <- readBin(file.path(dd, "dm.xpt"), "raw", file.size(file.path(dd, "dm.xpt")))
  z <- cont_zip(list(ae.xpt = cont_bytes("adverse.xpt"), dm.xpt = dm_bytes, lb.xpt = cont_bytes("adverse.xpt")))
  ex2 <- cont_exdir("OQ-CONT-011")
  p <- cont_run(cont_dta("xpt"), z, exdir = ex2)
  qa_step("ae and dm are loaded", c("ae", "dm"), sort(cont_rows(p$plan, "loaded")$dataset))
  lb <- p$plan[p$plan$name == "lb.xpt", ]
  qa_step(
    "lb.xpt is unused and was never extracted",
    list(status = "unused", path = NA_character_),
    list(status = lb$status, path = lb$path)
  )
  qa_step("only the two bound files are on disk", c("ae.xpt", "dm.xpt"), sort(basename(list.files(ex2, recursive = TRUE))))

  # 1280 + 1120 bytes fit under 3000; the 1280 more of lb.xpt would not.
  withr::local_options(DTAtools.container_max_bytes = 3000)
  q <- cont_run(cont_dta("xpt"), z, exdir = cont_exdir("OQ-CONT-011"))
  qa_step(
    "a byte limit that only a probe of lb.xpt would exceed does not refuse the delivery",
    c("ae", "dm"),
    sort(cont_rows(q$plan, "loaded")$dataset)
  )
})

test_that("OQ-CONT-012 | a single-dataset transport file is matched by its own name | REQ-CONT-003", {
  dta <- cont_of(cont_tab("adverse", list(DTAtools::DTAFileXPT("adverse.xpt")), cont_empty_specs()))
  r <- cont_run(dta, cont_fx("adverse.xpt"), exdir = cont_exdir("OQ-CONT-012"))
  qa_check("a one-dataset file named as declared is accepted", is.null(r$error), r$error)
  qa_step("it is read whole, not opened", 0L, nrow(cont_rows(r$plan, "opened")))
  loaded <- cont_rows(r$plan, "loaded")
  qa_step("it is one loaded row without a container", list(rows = 1L, container = NA_character_), list(rows = nrow(loaded), container = loaded$container))
  qa_step(
    "read from the path it was given",
    normalizePath(cont_fx("adverse.xpt"), winslash = "/"),
    normalizePath(loaded$path, winslash = "/")
  )
  qa_step("with both observations", 2L, nrow(cont_table(r$result, "adverse", "adverse")))

  # Named otherwise, the same file matches no entry and is not used.
  o <- cont_run(cont_dta("xpt"), cont_fx("adverse.xpt"), exdir = cont_exdir("OQ-CONT-012"))
  qa_step("a one-dataset file called adverse.xpt matches none of ae.xpt, dm.xpt and vs.xpt", TRUE, cont_is(o$error, "dta_delivery_nothing_loaded"))
  qa_step(
    "and is listed with that reason",
    "matches no file entry of the specification",
    o$plan$reason[o$plan$name == "adverse.xpt"]
  )
  # A declaration of the file as a container opens it, and member AE fills ae.
  c1 <- cont_run(cont_dta("xpt", container = "adverse.xpt"), cont_fx("adverse.xpt"), exdir = cont_exdir("OQ-CONT-012"))
  qa_step("declared as a container, the file is opened and member AE fills ae", "ae", names(tables(datasets(c1$result, "ae"))))
})

# ---- text encoding and trailing blank rows ---------------------------------------------
#
# A transport file records no character encoding, so only UTF-8 (and ASCII) text is
# read (LIM-018); and a V5 file whose rows are shorter than 80 bytes does not say how
# many rows it holds (LIM-017). The files below are written with haven at test
# time, so every expected value is the data frame written here.

# A one-member transport file `ae.xpt` of the data frame `df`, in a fresh directory.
xp_file <- function(df, version = 5, name = "AE", file = "ae.xpt", env = parent.frame()) {
  p <- file.path(qa_tempdir(env), file)
  haven::write_xpt(df, p, version = version, name = name)
  p
}

# A library of one-member files: the first one's library header, then every
# file's member blocks (the way the container fixtures are built).
xp_library <- function(paths) {
  bytes <- lapply(paths, function(p) readBin(p, "raw", file.size(p)))
  c(bytes[[1]][1:240], unlist(lapply(bytes, function(b) b[241:length(b)])))
}

# SUBJID and TERM, both required.
xp_required_specs <- function() {
  DTAtools::DTAColumnSpecCollection(columns = list(
    SUBJID = DTAtools::DTAColumnSpec(id = "SUBJID", type = "SAS Char", nullable = FALSE),
    TERM = DTAtools::DTAColumnSpec(id = "TERM", type = "SAS Char", nullable = FALSE)
  ))
}

test_that("OQ-CONT-030 | transport text that is not valid UTF-8 is refused naming the column and row, UTF-8 text is read | REQ-CONT-018", {
  # "MXLLER" is written, then its second byte is overwritten by 0xDC, the Latin-1
  # umlaut a Latin-1 SAS session writes: the file holds one non-UTF-8 value, in
  # column NAME, row 2.
  p <- xp_file(data.frame(SUBJ = c("S1", "S2"), NAME = c("ABC", "MXLLER"), stringsAsFactors = FALSE))
  b <- readBin(p, "raw", file.size(p))
  b[grepRaw("MXLLER", b, fixed = TRUE) + 1L] <- as.raw(0xDC)
  writeBin(b, p)
  e <- cont_catch(DTAtools::read_file(DTAtools::DTAFileXPT("ae.xpt"), p))
  qa_step("a value that is not UTF-8 is refused as a transport read error", TRUE, cont_is(e, "dta_xpt_read_error"))
  msg <- if (is.null(e)) "" else cont_flat(e)
  qa_step(
    "the message names column NAME, row 2 and the encoding",
    list(column = TRUE, row = TRUE, encoding = TRUE),
    list(column = grepl("NAME", msg, fixed = TRUE), row = grepl("row 2", msg, fixed = TRUE), encoding = grepl("UTF-8", msg, fixed = TRUE))
  )
  qa_step("the message is itself valid text, so it does not repeat the bad byte", TRUE, validUTF8(msg))
  qa_step(
    "and it names the file but not the directory it lies in",
    list(file = TRUE, directory = FALSE),
    list(file = grepl(basename(p), msg, fixed = TRUE), directory = cont_names_dir(msg, dirname(p)))
  )

  # A delivery of the same file aborts as a load error caused by that refusal.
  d <- cont_run(cont_of(cont_tab("ae", list(DTAtools::DTAFileXPT("ae.xpt")), cont_empty_specs())), p, exdir = cont_exdir("OQ-CONT-030"))
  qa_step(
    "load_delivery() aborts as a load error whose cause is the transport read error",
    list(class = TRUE, cause = TRUE),
    list(class = cont_is(d$error, "dta_delivery_load_error"), cause = cont_is(d$error$parent, "dta_xpt_read_error"))
  )

  # A variable name that is not UTF-8 is refused as well: the name NAMX has its
  # last letter overwritten wherever the file stores it.
  pn <- xp_file(data.frame(NAMX = c("a", "b"), stringsAsFactors = FALSE), file = "ae.xpt")
  bn <- readBin(pn, "raw", file.size(pn))
  at <- grepRaw("NAMX", bn, fixed = TRUE, all = TRUE)
  qa_check("the variable name is stored in the file", length(at) > 0)
  for (h in at) bn[h + 3L] <- as.raw(0xDC)
  writeBin(bn, pn)
  en <- cont_catch(DTAtools::read_file(DTAtools::DTAFileXPT("ae.xpt"), pn))
  qa_step("a variable name that is not UTF-8 is refused as a transport read error", TRUE, cont_is(en, "dta_xpt_read_error"))
  qa_step(
    "and the message says the name is not valid UTF-8 text",
    TRUE, !is.null(en) && grepl("not valid UTF-8", cont_flat(en), fixed = TRUE)
  )

  # LIM-018 states the consequence; UTF-8 text with non-ASCII characters is read.
  ok <- xp_file(data.frame(NAME = c("Müller", "Abc"), stringsAsFactors = FALSE))
  qa_step(
    "LIM-018: UTF-8 text with an umlaut is read as written",
    c("Müller", "Abc"),
    as.data.frame(DTAtools::read_file(DTAtools::DTAFileXPT("ae.xpt"), ok))$NAME
  )
})

test_that("OQ-CONT-031 | trailing all-blank text rows are counted from the file's own layout, so a required column reports them | REQ-CONT-018", {
  # Four rows are written, the last two all blank.
  # The V8 header records the count; V5 does only when a row is 80 bytes or longer.
  # Expected: 4 rows, with SUBJID c("S1", "S2", NA, NA) (a blank value is missing,
  # REQ-FILE-036), and two missing values in each of two required columns, which
  # are 4 column-specification errors.
  written <- function(width) {
    data.frame(SUBJID = c("S1", "S2", "", ""), TERM = c("A", strrep("x", width), "", ""), stringsAsFactors = FALSE)
  }
  dta <- cont_of(cont_tab("ae", list(DTAtools::DTAFileXPT("ae.xpt")), xp_required_specs()))
  for (case in list(list(v = 5, w = 100), list(v = 8, w = 100), list(v = 8, w = 5))) {
    label <- sprintf("version %d, a value of %d characters", case$v, case$w)
    p <- xp_file(written(case$w), version = case$v)
    t <- as.data.frame(DTAtools::read_file(DTAtools::DTAFileXPT("ae.xpt"), p))
    qa_step(sprintf("%s: four rows are read", label), 4L, nrow(t))
    qa_step(sprintf("%s: SUBJID holds S1, S2 and two missing values", label), c("S1", "S2", NA, NA), t$SUBJID)
    r <- cont_run(dta, p, exdir = cont_exdir("OQ-CONT-031"))
    qa_check(sprintf("%s: the delivery is accepted", label), is.null(r$error), r$error)
    res <- suppressWarnings(DTAtools::check(r$result, quiet = TRUE, persist = FALSE))
    qa_step(
      sprintf("%s: the two blank rows are four column-specification errors", label),
      4L,
      sum(DTAtools::validation_status(DTAtools::datasets(res, "ae"))$n_columnspec_errors)
    )
  }

  # A V8 count the bytes cannot hold is ignored: three one-character rows are
  # written and the header's count (bytes 49-63 of the OBSV8 record) is replaced
  # by 100 000 000, and by a placeholder 0. Expected: the three rows written.
  for (cnt in c("100000000", "0")) {
    p <- xp_file(data.frame(A = c("x", "y", "z"), stringsAsFactors = FALSE), version = 8)
    b <- readBin(p, "raw", file.size(p))
    at <- grepRaw("OBSV8   HEADER RECORD!!!!!!!", b, fixed = TRUE)
    b[(at + 28L):(at + 42L)] <- charToRaw(formatC(cnt, width = 15))
    writeBin(b, p)
    qa_step(
      sprintf("a V8 header that states %s rows for three written is ignored: the three rows are read", cnt),
      c("x", "y", "z"),
      # The warning about 100 000 000 rows is the subject of OQ-CONT-073.
      suppressWarnings(
        as.data.frame(DTAtools::read_file(DTAtools::DTAFileXPT("ae.xpt"), p))$A,
        classes = "dta_xpt_rows_missing"
      )
    )
  }

  # Three rows of 100 characters take 320 bytes. A V8 count of 1 would leave 220
  # of them over, more than the padding can be, so it is not believed either, and
  # the observation bytes divided by the row length give the three rows written.
  long <- paste0(c("a", "b", "c"), strrep("x", 99))
  p <- xp_file(data.frame(A = long, stringsAsFactors = FALSE), version = 8)
  b <- readBin(p, "raw", file.size(p))
  at <- grepRaw("OBSV8   HEADER RECORD!!!!!!!", b, fixed = TRUE)
  b[(at + 28L):(at + 42L)] <- charToRaw(formatC("1", width = 15))
  writeBin(b, p)
  qa_step(
    "a V8 header that states 1 row for three rows of 100 characters written is ignored: the three rows are read",
    long,
    as.data.frame(DTAtools::read_file(DTAtools::DTAFileXPT("ae.xpt"), p))$A
  )

  # The count is 15 characters long: the zeros some writers put after it are not
  # part of it. Four rows of 7 bytes, the last two blank, of a file whose count
  # is written "4", 14 blanks, 15 zeros.
  p <- xp_file(written(5), version = 8)
  b <- readBin(p, "raw", file.size(p))
  at <- grepRaw("OBSV8   HEADER RECORD!!!!!!!", b, fixed = TRUE)
  b[(at + 28L):(at + 57L)] <- charToRaw(paste0(formatC("4", width = -15), strrep("0", 15)))
  writeBin(b, p)
  qa_step(
    "a V8 count written left-justified with zeros after it is read as 4: the two blank rows are kept",
    c("S1", "S2", NA, NA),
    as.data.frame(DTAtools::read_file(DTAtools::DTAFileXPT("ae.xpt"), p))$SUBJID
  )

  # LIM-017: a V5 row of 4 bytes cannot be told from the padding of the last 80-byte
  # record, so the two trailing blank rows stay lost. Pinned, not endorsed.
  short <- xp_file(written(2), version = 5)
  qa_step(
    "LIM-017: a V5 file with 4-byte rows reads without its two trailing blank rows",
    2L,
    nrow(DTAtools::read_file(DTAtools::DTAFileXPT("ae.xpt"), short))
  )
})

test_that("OQ-CONT-032 | a library member named like a Windows device is refused only when it is split out for an entry, and a single-member file of that name is read in place | REQ-CONT-003", {
  ae <- xp_file(data.frame(USUBJID = c("S-001", "S-002"), AETERM = c("HEADACHE", "NAUSEA"), stringsAsFactors = FALSE), name = "AE")
  con <- xp_file(data.frame(X = c("a", "b"), stringsAsFactors = FALSE), name = "CON", file = "con.xpt")
  lib <- cont_write("sdtm.xpt", xp_library(c(ae, con)))

  # Nothing wants member CON: the library is split for ae and CON is not refused.
  ex <- cont_exdir("OQ-CONT-032")
  r <- cont_run(cont_of(cont_tab("ae", list(DTAtools::DTAFileXPT("ae.xpt")), cont_empty_specs())), lib, exdir = ex)
  qa_check("a member nothing wants, named CON, does not refuse the library", is.null(r$error), r$error)
  qa_step("the wanted member AE is loaded", "ae", cont_rows(r$plan, "loaded")$dataset)
  qa_step("and the member CON is listed as unused", "con.xpt", cont_rows(r$plan, "unused")$name)
  qa_step("only the member that was wanted is written", "ae.xpt", basename(list.files(ex, recursive = TRUE)))

  # An entry wants member CON: it would be written as con.xpt, a device name.
  ex <- cont_exdir("OQ-CONT-032")
  w <- cont_run(cont_of(cont_tab("con", list(DTAtools::DTAFileXPT("con.xpt")), cont_empty_specs())), lib, exdir = ex)
  qa_step("a wanted member named CON is refused as an unsafe member", TRUE, cont_is(w$error, "dta_container_unsafe_member"))
  qa_step(
    "the message says it is a reserved Windows device name",
    TRUE, !is.null(w$error) && grepl("reserved Windows device name", cont_flat(w$error), fixed = TRUE)
  )
  qa_step("nothing is written", character(0), list.files(ex, recursive = TRUE))

  # A one-member file is read where it lies, and nothing is written for it.
  s <- cont_run(cont_of(cont_tab("con", list(DTAtools::DTAFileXPT("con.xpt")), cont_empty_specs())), con, exdir = cont_exdir("OQ-CONT-032"))
  qa_check("a single-member file con.xpt is accepted", is.null(s$error), s$error)
  qa_step("and read with its two rows", c("a", "b"), cont_table(s$result, "con", "con")$X)
})

# ---- a date variable declared in the R vocabulary -----------------------------------
#
# REQ-CONT-033. The VS variable VSDT holds the SAS days 23968, 23968 and 23969,
# which are 2025-08-15, 2025-08-15 and 2025-08-16 (see the table at the top).

test_that("OQ-CONT-063 | a transport member's date variable declared R Date reads as the date text of the column's format, and R numeric as the SAS days | REQ-CONT-033", {
  # The VS dataset described in the R vocabulary; `...` is what VSDT declares.
  vs_r <- function(...) {
    col <- function(id, type, ...) DTAtools::DTAColumnSpec(id = id, type = type, nullable = FALSE, ...)
    DTAtools::DTAColumnSpecCollection(
      columns = list(
        USUBJID = col("USUBJID", "R character"),
        VSTESTCD = col("VSTESTCD", "R character"),
        VSSTRESN = col("VSSTRESN", "R numeric"),
        VSDT = col("VSDT", ...)
      ),
      rules = list()
    )
  }
  vsdt <- function(id, ...) {
    dta <- cont_of(cont_tab("vs", list(DTAtools::DTAFileXPT("vs.xpt")), vs_r(...)))
    r <- cont_run(dta, cont_fx("sdtm.xpt"), exdir = cont_exdir(id))
    qa_check(paste("the library is accepted:", id), is.null(r$error), r$error)
    list(table = cont_table(r$result, "vs", "vs"), result = r$result)
  }

  default <- vsdt("OQ-CONT-063-default", type = "R Date")
  qa_step(
    "R Date with no format is read as %Y-%m-%d text",
    c("2025-08-15", "2025-08-15", "2025-08-16"), default$table$VSDT
  )
  qa_step("the other variables are the VS values", c(120, 80, 135), default$table$VSSTRESN, tolerance = 0)

  named <- vsdt("OQ-CONT-063-named", type = "R Date", format = "R %d/%m/%Y")
  qa_step(
    "R Date under R %d/%m/%Y is read as that text",
    c("15/08/2025", "15/08/2025", "16/08/2025"), named$table$VSDT
  )

  number <- vsdt("OQ-CONT-063-number", type = "R numeric")
  qa_step(
    "R numeric is read as the SAS days since 1960-01-01",
    c(23968, 23968, 23969), number$table$VSDT,
    tolerance = 0
  )

  checked <- check(default$result, persist = FALSE, quiet = TRUE)
  qa_check(
    "the date text satisfies the format it was written in",
    isTRUE(validation_status(datasets(checked, "vs"))$ok)
  )
})

# ---- transport files built byte by byte ------------------------------------------
#
# From "Record Layout of a SAS Version 5 or 6 Data Set in SAS Transport (XPORT)
# Format" (SAS TS-140) and its version 8 counterpart; no writer is involved.
# Every record is 80 bytes. An IBM number is a byte 0x40 + the count of hex
# digits before the point, then the digits: 1 is 41 10 00.., 24000 = 0x5DC0 is
# 44 5D C0 00..

# A whole number given by its hex digits, as the 8 bytes of an IBM double.
xp_ibm <- function(hex) {
  digits <- substr(paste0(hex, strrep("0", 14)), 1, 14)
  if (!nzchar(hex)) {
    return(raw(8)) # zero is eight zero bytes
  }
  at <- seq(1, 13, by = 2)
  as.raw(c(0x40 + nchar(hex), strtoi(substring(digits, at, at + 1), 16L)))
}

xp_text <- function(x, width) charToRaw(formatC(x, width = -width))

# `vars`: a list of list(name, type (1 number, 2 text), length, format, width).
# `obs`: the raw observation bytes, padded here with blanks to 80. `count`: the
# V8 count field with what follows it, 32 characters.
xp_build <- function(path, vars, obs, version = 5, count = strrep("0", 30), pad = TRUE) {
  v8 <- version == 8
  u2 <- function(n) as.raw(c(n %/% 256, n %% 256))
  header <- function(v5, v8_name, tail) {
    xp_text(sprintf("HEADER RECORD*******%-8sHEADER RECORD!!!!!!!%s", if (v8) v8_name else v5, tail), 80)
  }
  stamp <- "01JAN26:00:00:00"
  zeros <- strrep("0", 30)
  namestr <- function(v) {
    out <- c(
      u2(v$type), u2(0), u2(v$length), u2(1),
      xp_text(v$name, 8), xp_text("", 40), xp_text(v$format, 8), u2(v$width), u2(0),
      raw(4), xp_text("", 8), raw(8),
      if (v8) c(xp_text(v$name, 32), raw(20)) else raw(52)
    )
    stopifnot(length(out) == 140)
    out
  }
  blanks <- function(n) rep(as.raw(0x20), -n %% 80)
  names <- unlist(lapply(vars, namestr))
  bytes <- c(
    header("LIBRARY", "LIBV8", zeros),
    xp_text(paste0("SAS     SAS     SASLIB  9.4     X64_10HO", strrep(" ", 24), stamp), 80),
    xp_text(stamp, 80),
    header("MEMBER", "MEMBV8", "000000000000000001600000000140"),
    header("DSCRPTR", "DSCPTV8", zeros),
    if (v8) {
      xp_text(paste0("SAS     ", formatC("X", width = -32), "SASDATA 9.4     X64_10HO", stamp), 80)
    } else {
      xp_text(paste0("SAS     X       SASDATA 9.4     X64_10HO", strrep(" ", 24), stamp), 80)
    },
    xp_text(stamp, 80),
    header("NAMESTR", "NAMSTV8", sprintf("000000%04d%s", length(vars), strrep("0", 20))),
    names, blanks(length(names)),
    header("OBS", "OBSV8", count),
    obs, if (pad) blanks(length(obs))
  )
  writeBin(bytes, path)
  path
}

# One observation of ID (text, 4 characters) and N (a number given in hex).
xp_row <- function(id, hex) c(xp_text(id, 4), xp_ibm(hex))
XP_NUMBER <- list(name = "N", type = 1, length = 8, format = "", width = 0)
XP_ID_N <- list(list(name = "ID", type = 2, length = 4, format = "", width = 0), XP_NUMBER)
# The V8 count: 15 characters, right-justified, then blanks.
xp_count <- function(n) paste0(formatC(n, width = 15), strrep(" ", 17))
xp_built <- function(..., env = parent.frame()) xp_build(file.path(qa_tempdir(env), "ae.xpt"), ...)
xp_read <- function(p) as.data.frame(DTAtools::read_file(DTAtools::DTAFileXPT("ae.xpt"), p))
# The refusal of a file: its class and text, or what was read instead.
xp_refused <- function(p) {
  e <- tryCatch(
    {
      n <- nrow(xp_read(p))
      sprintf("read as %d rows", n)
    },
    error = function(e) e
  )
  list(
    class = inherits(e, "dta_xpt_read_error"),
    text = if (inherits(e, "condition")) gsub("\\s+", " ", conditionMessage(e)) else e
  )
}
xp_expect_refused <- function(what, p, text) {
  r <- xp_refused(p)
  qa_check(sprintf("%s: refused with class dta_xpt_read_error", what), r$class, r$text)
  qa_check(sprintf("%s: the message says '%s'", what, text), grepl(text, r$text, fixed = TRUE), r$text)
}

test_that("OQ-CONT-071 | a transport file with zero bytes in its text, or a rest that is not blank, is refused instead of read as rows | REQ-CONT-036", {
  # 20 observations of 12 bytes are 240 bytes, three whole 80-byte records:
  # observation 11 starts at byte 121, and what is appended starts observation 21.
  ids <- sprintf("S%03d", 1:20)
  obs <- unlist(lapply(ids, xp_row, hex = "1"))
  specs <- DTAtools::DTAColumnSpecCollection(columns = list(
    ID = DTAtools::DTAColumnSpec(id = "ID", type = "SAS Char", nullable = TRUE),
    N = DTAtools::DTAColumnSpec(id = "N", type = "SAS Num", nullable = TRUE)
  ))
  dta <- cont_of(cont_tab("ae", list(DTAtools::DTAFileXPT("ae.xpt")), specs))
  for (v in list(list(5, strrep("0", 30)), list(8, xp_count("20")))) {
    label <- function(x) sprintf("version %d, %s", v[[1]], x)
    whole <- xp_read(xp_built(XP_ID_N, obs, v[[1]], v[[2]]))
    qa_step(label("the whole file: the 20 identifiers"), ids, whole$ID)
    qa_step(label("the whole file: 20 ones"), rep(1, 20), whole$N, tolerance = 0)
    appended <- xp_built(XP_ID_N, c(obs, raw(800)), v[[1]], v[[2]])
    xp_expect_refused(label("800 zero bytes appended"), appended, "zero byte in row 21")
    r <- cont_run(dta, appended, exdir = cont_exdir("OQ-CONT-071"))
    qa_check(label("a delivery of that file, all columns nullable, loads nothing"), is.null(r$result))
    xp_expect_refused(
      label("the second half overwritten with zero bytes"),
      xp_built(XP_ID_N, replace(obs, 121:240, as.raw(0)), v[[1]], v[[2]]), "zero byte in row 11"
    )
    xp_expect_refused(
      label("one zero byte inside the identifier of row 2"),
      xp_built(XP_ID_N, replace(obs, 14, as.raw(0)), v[[1]], v[[2]]), "Variable number 1, a character variable, holds a zero byte in row 2"
    )
  }

  # Cut after two records: 160 bytes are 13 observations and 4 bytes of the next.
  xp_expect_refused(
    "a version 5 file cut inside a row", xp_built(XP_ID_N, obs[1:160]),
    "4 bytes that are not all blank follow row 13"
  )
})

test_that("OQ-CONT-072 | numeric zeros and blank padding are read, and zero bytes past the rows a version 8 header announces are refused | REQ-CONT-036", {
  # The number 0 is stored as eight zero bytes; 24000 is 0x5DC0.
  obs <- c(xp_row("S1", "1"), xp_row("", ""), xp_row("S3", "5DC0"))
  t <- xp_read(xp_built(XP_ID_N, obs))
  qa_step("the identifiers", c("S1", NA, "S3"), t$ID)
  qa_step("the numbers, the zero included", c(1, 0, 24000), t$N, tolerance = 0)
  # 36 bytes of rows and 800 blanks, filled up to 880.
  xp_expect_refused(
    "800 blanks appended",
    xp_built(XP_ID_N, c(obs, rep(as.raw(0x20), 800))),
    "844 bytes of blanks follow the last row that holds data (row 3)"
  )

  # Ten numbers fill one record of 80 bytes.
  ones <- rep(xp_ibm("1"), 10)
  qa_step(
    "a version 8 file of ten numbers reads as ten ones", rep(1, 10),
    xp_read(xp_built(list(XP_NUMBER), ones, 8, xp_count("10")))$N,
    tolerance = 0
  )
  xp_expect_refused(
    "160 zero bytes after them", xp_built(list(XP_NUMBER), c(ones, raw(160)), 8, xp_count("10")),
    "announces 10 rows, and zero bytes follow the last one"
  )

  # LIM-090: zeros among further rows, and zeros under a count of 0, are read.
  qa_step(
    "LIM-090: ten ones, ten zeros and ten ones under a header that announces 10 rows are 30 rows", rep(c(1, 0, 1), each = 10),
    xp_read(xp_built(list(XP_NUMBER), c(ones, raw(80), ones), 8, xp_count("10")))$N,
    tolerance = 0
  )
  qa_step(
    "LIM-090: 80 zero bytes under a header that announces 0 rows are ten zeros", rep(0, 10),
    xp_read(xp_built(list(XP_NUMBER), raw(80), 8, xp_count("0")))$N,
    tolerance = 0
  )

  # LIM-090: a version 5 file announces nothing, so ten more zeros are read.
  qa_step(
    "LIM-090: a version 5 file of numbers with 80 zero bytes appended reads ten further zeros", rep(c(1, 0), each = 10),
    xp_read(xp_built(list(XP_NUMBER), c(ones, raw(80))))$N,
    tolerance = 0
  )
})

test_that("OQ-CONT-073 | a version 8 file that states more rows than it holds is read with a warning naming both numbers and the file | REQ-CONT-018", {
  # The warnings of a read, and the number of rows read.
  read <- function(p) {
    seen <- list()
    rows <- withCallingHandlers(nrow(xp_read(p)), warning = function(w) {
      seen[[length(seen) + 1L]] <<- w
      invokeRestart("muffleWarning")
    })
    list(rows = rows, warnings = seen)
  }
  # Ten numbers fill one record of 80 bytes, so no eleventh row fits. A row of
  # 100 characters is longer than a record: three of them, 320 bytes with padding.
  long <- list(list(name = "T", type = 2, length = 100, format = "", width = 0))
  cases <- list(
    list("ten rows of 8 bytes under a count of 20", list(XP_NUMBER), rep(xp_ibm("1"), 10), "20", 10L),
    list("three rows of 100 bytes under a count of 5", long, xp_text(strrep("x", 300), 300), "5", 3L),
    # Eight numbers are 64 bytes; two more rows would be the 16 blanks of padding,
    # and blanks are no number.
    list("eight rows of 8 bytes under a count of 10", list(XP_NUMBER), rep(xp_ibm("1"), 8), "10", 8L)
  )
  for (case in cases) {
    r <- read(xp_built(case[[2]], case[[3]], 8, xp_count(case[[4]])))
    qa_step(sprintf("%s: the rows held are read", case[[1]]), case[[5]], r$rows)
    qa_step(sprintf("%s: one warning", case[[1]]), 1L, length(r$warnings))
    w <- r$warnings[[1]]
    qa_check(sprintf("%s: of class dta_xpt_rows_missing", case[[1]]), inherits(w, "dta_xpt_rows_missing"), class(w))
    qa_step(sprintf("%s: the stated and the read number", case[[1]]), c(as.numeric(case[[4]]), case[[5]]), c(w$stated, w$read), tolerance = 0)
    text <- gsub("\\s+", " ", conditionMessage(w))
    want <- sprintf("states %s as its number of rows, but %d rows could be read", case[[4]], case[[5]])
    qa_check(sprintf("%s: the message says '%s'", case[[1]], want), grepl(want, text, fixed = TRUE), text)
    qa_check(sprintf("%s: the message names the file", case[[1]]), grepl("ae.xpt", text, fixed = TRUE), text)
  }

  # Blanks of 80 bytes or more are no padding: seven rows of 100 bytes and three
  # blanked ones, and ten numbers whose record was blanked.
  mixed <- list(XP_NUMBER, list(name = "T", type = 2, length = 92, format = "", width = 0))
  xp_expect_refused(
    "three of ten rows of 100 bytes blanked",
    xp_built(mixed, c(rep(c(xp_ibm("1"), xp_text("a", 92)), 7), rep(as.raw(0x20), 300)), 8, xp_count("10")),
    "340 bytes of blanks follow the last row that holds data (row 7)"
  )
  xp_expect_refused(
    "the same rows in a version 5 file",
    xp_built(mixed, c(rep(c(xp_ibm("1"), xp_text("a", 92)), 7), rep(as.raw(0x20), 300))),
    "340 bytes of blanks follow the last row that holds data (row 7)"
  )
  xp_expect_refused(
    "ten rows of 8 bytes blanked",
    xp_built(list(XP_NUMBER), rep(as.raw(0x20), 80), 8, xp_count("10")),
    "No row holds data: 80 bytes of blanks follow the OBS header."
  )
  # Twenty rows of 8 bytes, the last ten blanked, where nothing gives the count.
  half <- c(rep(xp_ibm("1"), 10), rep(as.raw(0x20), 80))
  said <- "80 bytes of blanks follow the last row that holds data (row 10)"
  xp_expect_refused("ten of twenty 8-byte rows blanked, version 5", xp_built(list(XP_NUMBER), half), said)
  xp_expect_refused("the same under a count of 0", xp_built(list(XP_NUMBER), half, 8, xp_count("0")), said)

  ten <- rep(xp_ibm("1"), 10)
  # A count that equals the rows with data: none is missing.
  confirmed <- read(xp_built(list(XP_NUMBER), c(ten, rep(as.raw(0x20), 80)), 8, xp_count("10")))
  qa_step("ten rows, a blank record and a count of 10: rows read", 10L, confirmed$rows)
  qa_step("ten rows, a blank record and a count of 10: no warning", 0L, length(confirmed$warnings))
  qa_step("a count equal to the rows: no warning", 0L, length(read(xp_built(list(XP_NUMBER), ten, 8, xp_count("10")))$warnings))
  qa_step("a version 5 file states no count: no warning", 0L, length(read(xp_built(list(XP_NUMBER), ten))$warnings))
})
