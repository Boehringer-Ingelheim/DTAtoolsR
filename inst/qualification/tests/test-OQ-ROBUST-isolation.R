# Integrity of what is written, and isolation from everything else.
# REQ-ROBUST-004 .. REQ-ROBUST-009.
#
# A validation run happens inside somebody else's session, usually inside a
# larger pipeline. What it writes has to be exactly what it says it wrote, and
# what it touches has to be exactly what it was pointed at. A function that
# leaves the session subtly different damages work that has nothing to do with
# it, and the damage surfaces somewhere else entirely.

rs_specs <- function() {
  DTAColumnSpecCollection(
    columns = list(
      ID = DTAColumnSpec(id = "ID", type = "SAS Char", length = 8, nullable = FALSE),
      AGE = DTAColumnSpec(id = "AGE", type = "SAS Num", nullable = TRUE)
    )
  )
}

rs_checked <- function(dir, name = "iso.csv", stream = "never", persist = FALSE) {
  path <- file.path(dir, name)
  utils::write.csv(
    data.frame(
      ID = c("A0000001", "A0000002", "A0000003"),
      AGE = c("30", "40", "50"), stringsAsFactors = FALSE
    ),
    path,
    row.names = FALSE, na = ""
  )
  ds <- DTADataSetTabular(
    id = "iso", specs = rs_specs(),
    files = list(DTAFileCSV(filename = basename(path)))
  )
  ds <- load_file(ds, file = path, handler_index = 1, stream = stream)
  check(ds, persist = persist, quiet = TRUE)
}

# Validate one delivery every way there is: held in memory, scanned in batches
# (with the store check() persists by default) and straight from the file.
rs_validate_every_way <- function(dir, name) {
  rs_checked(dir, name)
  rs_checked(dir, name, stream = "always", persist = TRUE)
  validate_file_stream(rs_specs(), file.path(dir, name), verbose = FALSE)
  invisible(NULL)
}

test_that("OQ-ROBUST-004 | a refused overwrite leaves the existing file untouched | REQ-ROBUST-004", {
  dir <- qa_tempdir()
  ds <- rs_checked(dir)
  table_name <- names(tables(ds))[[1]]
  target <- file.path(dir, "export.tsv")

  invisible(write_table_to_file(ds, table = table_name, filename = target, quiet = TRUE))
  original <- unname(tools::md5sum(target))
  qa_check("the first write produces a file", file.exists(target))

  err <- tryCatch(
    write_table_to_file(ds, table = table_name, filename = target, quiet = TRUE),
    error = function(e) e
  )
  qa_check("writing again without permission raises a condition", inherits(err, "condition"))

  # The important half. An overwrite guard that raised after truncating the
  # file would have destroyed the record it was protecting.
  qa_step(
    "and the existing file is byte-for-byte what it was",
    original, unname(tools::md5sum(target))
  )

  invisible(write_table_to_file(
    ds,
    table = table_name, filename = target, quiet = TRUE, overwrite = TRUE
  ))
  qa_check("while an explicit overwrite is allowed", file.exists(target))
})

test_that("OQ-ROBUST-005 | a write that cannot complete leaves nothing that looks complete | REQ-ROBUST-005", {
  dir <- qa_tempdir()

  # A path whose parent does not exist: the write cannot begin, and leaves
  # neither a file nor a checksum sidecar, nor makes the directory.
  good <- rs_checked(qa_tempdir())
  target <- file.path(dir, "no-such-directory", "export.tsv")
  err <- tryCatch(
    write_table_to_file(good, table = names(tables(good))[[1]], filename = target, quiet = TRUE),
    error = function(e) e
  )
  qa_check("a write into a directory that does not exist raises a condition", inherits(err, "condition"))
  qa_step(
    "and leaves no file, no checksum sidecar and no directory",
    c(FALSE, FALSE, FALSE), file.exists(c(target, paste0(target, ".md5"), dirname(target)))
  )

  # A value that cannot be turned into text, in the column after ID: the write
  # fails after it has begun, with the header already written.
  method <- "as.character.qa_robust_poison"
  assign(method, function(x, ...) stop("qaConversionFailure"), envir = globalenv())
  withr::defer(rm(list = method, envir = globalenv()))
  ds <- DTADataSetTabular(
    id = "iso", specs = rs_specs(),
    tables = list(t1 = data.frame(ID = "A0000001", EXTRA = structure(1L, class = "qa_robust_poison")))
  )

  contents <- function() {
    files <- list.files(dir, all.files = TRUE, no.. = TRUE)
    stats::setNames(lapply(file.path(dir, files), readBin, what = "raw", n = 1e4), files)
  }
  writeLines("an earlier, complete delivery", file.path(dir, "export.tsv"))
  before <- contents()

  for (name in c("export.tsv", "new-export.tsv")) {
    outcome <- tryCatch(
      write_table_to_file(ds, table = "t1", filename = file.path(dir, name), arrange_by = NULL, overwrite = TRUE, quiet = TRUE),
      error = function(e) conditionMessage(e)
    )
    qa_check(
      paste(name, "- the write fails part way"),
      is.character(outcome) && grepl("qaConversionFailure", outcome, fixed = TRUE)
    )
    qa_step(
      paste(name, "- the folder holds the earlier delivery, unchanged, and nothing else"),
      before, contents()
    )
  }
})

test_that("OQ-ROBUST-006 | the recorded checksum follows the bytes on disk | REQ-ROBUST-006", {
  dir <- qa_tempdir()
  target <- file.path(dir, "checked.tsv")
  # Two deliveries to the same path that differ in one value.
  export <- function(first_id) {
    ds <- DTADataSetTabular(
      id = "iso", specs = rs_specs(),
      tables = list(t1 = data.frame(ID = c(first_id, "A0000002"), AGE = c(30, 40), stringsAsFactors = FALSE))
    )
    written <- write_table_to_file(ds, table = "t1", filename = target, arrange_by = NULL, quiet = TRUE, overwrite = TRUE)
    list(
      returned = written$md5sum,
      sidecar = sub("^md5sum: ", "", readLines(paste0(target, ".md5"))[[1]]),
      disk = unname(tools::md5sum(target)),
      first_value = utils::read.delim(target)$ID[[1]]
    )
  }

  first <- export("A0000001")
  second <- export("B0000001")
  for (run in list(list("the first export", first, "A0000001"), list("the changed export", second, "B0000001"))) {
    qa_step(paste(run[[1]], "holds its own data"), run[[3]], run[[2]]$first_value)
    qa_step(
      paste(run[[1]], "- the returned and the recorded checksum are that of the file"),
      c(returned = run[[2]]$disk, sidecar = run[[2]]$disk),
      c(returned = run[[2]]$returned, sidecar = run[[2]]$sidecar)
    )
  }
  qa_check("and changing one value changed the checksum", !identical(first$returned, second$returned))
})

test_that("OQ-ROBUST-007 | validating leaves the session exactly as it was | REQ-ROBUST-007", {
  dir <- qa_tempdir()

  # Loading a dependency sets options of its own; that is not the validation.
  for (pkg in c("arrow", "dplyr", "readr")) requireNamespace(pkg, quietly = TRUE)
  environment_now <- function() {
    env <- Sys.getenv()
    stats::setNames(as.character(env), names(env))[sort(names(env), method = "radix")]
  }

  options_before <- options()
  locale_before <- Sys.getlocale()
  wd_before <- getwd()
  env_before <- environment_now()

  rs_validate_every_way(dir, "session.csv")

  # Comparing the whole option list, not a chosen few: a package that set an
  # option nobody thought to look for would still change how unrelated code
  # behaves for the rest of the session.
  qa_step(
    "no option is added",
    character(0), setdiff(names(options()), names(options_before))
  )
  changed <- names(options_before)[
    !vapply(
      names(options_before),
      function(n) identical(options_before[[n]], getOption(n)),
      logical(1)
    )
  ]
  qa_step("and none is altered", character(0), changed)
  qa_step("the locale is unchanged", locale_before, Sys.getlocale())
  qa_step("the working directory is unchanged", wd_before, getwd())
  env_after <- environment_now()
  # Differences only: the evidence must not list the machine's variables.
  qa_step("no environment variable is added", character(0), setdiff(names(env_after), names(env_before)))
  qa_step("none is removed", character(0), setdiff(names(env_before), names(env_after)))
  kept <- intersect(names(env_before), names(env_after))
  qa_step("and none is altered", character(0), kept[env_before[kept] != env_after[kept]])
})

test_that("OQ-ROBUST-008 | validating writes only where it was pointed | REQ-ROBUST-008", {
  # Places the run is not told to write to: the folder the delivery is in, the
  # working directory, and the user's R directories. (All of them sit below the
  # temporary directory, so the package is only free to write there under a
  # name of its own.)
  delivery <- qa_tempdir()
  elsewhere <- list(working = qa_tempdir(), cache = qa_tempdir(), config = qa_tempdir(), data = qa_tempdir())
  out <- qa_tempdir()
  withr::local_envvar(
    R_USER_CACHE_DIR = elsewhere$cache, R_USER_CONFIG_DIR = elsewhere$config, R_USER_DATA_DIR = elsewhere$data
  )
  withr::local_dir(elsewhere$working)
  listing <- function(dir) sort(list.files(dir, recursive = TRUE, all.files = TRUE, include.dirs = TRUE), method = "radix")
  # A file already there, which a run that writes nothing leaves as it is.
  for (place in elsewhere) writeLines("sentinel", file.path(place, "sentinel.txt"))

  # check() with its default persist = TRUE, on both holdings, then an export
  # into the one folder that is named.
  rs_validate_every_way(delivery, "scoped.csv")
  in_memory <- rs_checked(delivery, "scoped.csv", persist = TRUE)
  write_table_to_file(
    in_memory,
    table = names(tables(in_memory))[[1]], filename = file.path(out, "export.tsv"), quiet = TRUE
  )

  qa_check("the export is in the named output folder", "export.tsv" %in% listing(out))
  qa_step("beside the delivery there is still only the delivery", "scoped.csv", listing(delivery))
  for (place in names(elsewhere)) {
    qa_step(sprintf("nothing is written to the %s directory", place), "sentinel.txt", listing(elsewhere[[place]]))
    qa_step(
      sprintf("and the file in it is unchanged (%s)", place),
      "sentinel", readLines(file.path(elsewhere[[place]], "sentinel.txt"))
    )
  }
})

test_that("OQ-ROBUST-009 | validating does not disturb the random number stream | REQ-ROBUST-009", {
  dir <- qa_tempdir()

  # A pipeline that seeds a random process, validates a delivery, and then
  # draws its sample must get the sample it would have got without the
  # validation. Consuming the stream would make an analysis depend on whether a
  # check happened to run first.
  set.seed(4242)
  expected <- stats::runif(3)

  set.seed(4242)
  rs_validate_every_way(dir, "rng.csv")
  observed <- stats::runif(3)

  qa_step(
    "the same seed yields the same draw whether or not a validation ran",
    expected, observed
  )
})
