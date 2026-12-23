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
  ds <- rs_checked(dir)
  table_name <- names(tables(ds))[[1]]

  # A path whose parent does not exist. The write cannot succeed, and what
  # matters is that it does not leave a partial file a later reader would take
  # for a whole one.
  target <- file.path(dir, "no-such-directory", "export.tsv")
  err <- tryCatch(
    write_table_to_file(ds, table = table_name, filename = target, quiet = TRUE),
    error = function(e) e
  )
  qa_check("the write raises a condition", inherits(err, "condition"))
  qa_step("and no file is left behind", FALSE, file.exists(target))
  qa_step(
    "nor is a checksum sidecar left claiming one exists",
    FALSE, file.exists(paste0(target, ".md5"))
  )
})

test_that("OQ-ROBUST-006 | the recorded checksum follows the bytes on disk | REQ-ROBUST-006", {
  dir <- qa_tempdir()
  ds <- rs_checked(dir)
  table_name <- names(tables(ds))[[1]]
  target <- file.path(dir, "checked.tsv")

  written <- write_table_to_file(
    ds,
    table = table_name, filename = target, quiet = TRUE, overwrite = TRUE
  )
  recorded <- written$md5sum

  qa_step(
    "the recorded checksum is the checksum of the file",
    unname(tools::md5sum(target)), recorded
  )

  # And it has to be a checksum of the contents, not of the name or the size.
  # A digest that did not change when the bytes did would certify a corrupted
  # transfer as intact, which is worse than shipping no checksum at all.
  altered <- readLines(target)
  altered[[2]] <- sub("A0000001", "B0000001", altered[[2]])
  writeLines(altered, target)
  qa_step(
    "and changing one value in the file changes it",
    FALSE, identical(recorded, unname(tools::md5sum(target)))
  )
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
