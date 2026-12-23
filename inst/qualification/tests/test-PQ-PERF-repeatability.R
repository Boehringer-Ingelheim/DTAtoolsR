# Repeatability and isolation. REQ-PERF-012 .. REQ-PERF-016.
#
# A verdict that depends on when, where or how a check was run is not a verdict
# anyone can defend. These cases vary everything that ought not to matter --
# how many times the check runs, how many threads it uses, how large a batch it
# reads, what locale the session is in -- and require the answer to stay the
# same, and to be the one the delivery was built to give.

# The smallest tier read in this block size arrives as many batches, so that a
# run, a thread count or a batch size has something to get wrong.
pr_block_bytes <- 65536L

pr_delivery <- function(dir, name = "repeat.csv") {
  path <- file.path(dir, name)
  qa_write_large_csv(min(qa_tier_rows()), path)
  path
}

pr_checked <- function(path, stream = "always", ...) {
  check(qa_dta(path, stream = stream), persist = FALSE, quiet = TRUE, ...)
}

# Everything a run reports, in the order it reports it. The id is a running
# number and says nothing about the data.
pr_messages <- function(x) {
  msgs <- as.data.frame(messages(x))
  msgs[setdiff(names(msgs), "id")]
}

# What the delivery has to report follows from where the defects were planted,
# not from any run.
pr_expect_plan <- function(label, x) {
  msgs <- qa_messages_norm(x)
  qa_step(
    sprintf("%s reports the planted defects on their rows", label),
    qa_oracle_locations(min(qa_tier_rows())),
    qa_sort_locations(msgs[msgs$source != "rule", ])
  )
  qa_step(
    sprintf("%s counts the rows breaking each rule", label),
    qa_oracle_rule_rows(),
    qa_rule_rows(msgs[msgs$source == "rule", ])
  )
}

# A child process has to run the copy of the package this session is running:
# the source tree where this session loaded one, the installed library
# otherwise.
pr_child_env <- function(...) {
  pkg <- getNamespaceInfo("DTAtools", "path")
  load <- if (length(list.files(file.path(pkg, "R"), pattern = "[.]R$")) > 0) {
    sprintf("suppressMessages(pkgload::load_all(%s, quiet = TRUE))", encodeString(pkg, quote = '"'))
  } else {
    sprintf("library(DTAtools, lib.loc = %s)", encodeString(dirname(pkg), quote = '"'))
  }
  c(QA_LOAD = load, R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep), ...)
}

test_that("PQ-PERF-030 | repeated validations of one delivery agree exactly | REQ-PERF-012", {
  dir <- qa_tempdir()
  path <- pr_delivery(dir)
  withr::local_options(DTAtools.stream_block_size = pr_block_bytes)
  qa_check("the delivery spans many read blocks", file.size(path) > 8 * pr_block_bytes)

  for (stream in c("always", "never")) {
    first <- pr_checked(path, stream)
    pr_expect_plan(sprintf("run 1 (stream = \"%s\")", stream), first)
    # A verdict that varied between runs would mean a delivery could be accepted
    # or rejected by the luck of when it was checked, and no report of either
    # outcome would be worth signing.
    for (run in 2:4) {
      qa_step(
        sprintf("run %d (stream = \"%s\") reports exactly what run 1 reported", run, stream),
        pr_messages(first), pr_messages(pr_checked(path, stream))
      )
    }
  }
})

test_that("PQ-PERF-031 | the verdict does not depend on the thread count | REQ-PERF-013", {
  dir <- qa_tempdir()
  path <- pr_delivery(dir)
  withr::local_options(DTAtools.stream_block_size = pr_block_bytes)
  original <- set_dta_compute_threads(1L)
  withr::defer(set_dta_compute_threads(original))

  single <- pr_checked(path, use_threads = FALSE)
  pr_expect_plan("one thread", single)
  set_dta_compute_threads(4L)
  several <- pr_checked(path, use_threads = TRUE)
  pr_expect_plan("four threads", several)

  qa_step("one thread and four report the same messages", pr_messages(single), pr_messages(several))
})

test_that("PQ-PERF-032 | the verdict does not depend on the batch size | REQ-PERF-013", {
  dir <- qa_tempdir()
  path <- pr_delivery(dir)

  # A small batch splits the delivery into many pieces, so every decision the
  # streaming engine makes at a boundary is taken many times rather than once.
  # If any of them depended on what happened to be in the same batch, these
  # would disagree.
  reference <- pr_checked(path, batch_rows = 131072L)
  pr_expect_plan("the default batch size", reference)
  for (batch in c(3L, 64L, 1000L)) {
    qa_step(
      sprintf("a batch size of %d reports the same messages as the default", batch),
      pr_messages(reference),
      pr_messages(pr_checked(path, batch_rows = batch))
    )
  }
})

test_that("PQ-PERF-033 | the verdict does not depend on the Arrow compute path | REQ-PERF-013 | tags: white-box", {
  dir <- qa_tempdir()
  path <- pr_delivery(dir)
  withr::local_options(
    DTAtools.stream_block_size = pr_block_bytes,
    DTAtools.arrow_min_rows = 1L,
    DTAtools.stream_arrow_numeric_min_rows = 0L
  )

  # Two runs that report the same prove nothing unless they took different
  # code, so both pieces of work that Arrow can take over are counted: the
  # duplicate keys R builds, and the columns Arrow turns into numbers.
  keyed <- 0L
  parsed <- 0L
  build_keys <- utils::getFromNamespace("dta_unique_key", "DTAtools")
  parse_batch <- utils::getFromNamespace("dta_arrow_parse_numeric_batch", "DTAtools")
  testthat::local_mocked_bindings(
    dta_unique_key = function(df, cols) {
      keyed <<- keyed + 1L
      build_keys(df, cols)
    },
    dta_arrow_parse_numeric_batch = function(batch, state) {
      out <- parse_batch(batch, state)
      for (column in names(out)) {
        if (out[[column]]$type$ToString() != batch[[column]]$type$ToString()) {
          parsed <<- parsed + 1L
        }
      }
      out
    },
    .package = "DTAtools"
  )
  run <- function(option, value, stream) {
    keyed <<- 0L
    parsed <<- 0L
    result <- withr::with_options(stats::setNames(list(value), option), pr_checked(path, stream))
    list(result = result, keyed = keyed, parsed = parsed)
  }

  # In memory: the uniqueness rule counts with Arrow instead of building keys.
  off <- run("DTAtools.use_arrow_compute", FALSE, "never")
  on <- run("DTAtools.use_arrow_compute", TRUE, "never")
  qa_check("with compute off, the duplicate keys are built in R", off$keyed > 0)
  qa_step("with compute on, Arrow counts the duplicates instead", 0L, on$keyed)
  pr_expect_plan("in memory with compute on", on$result)
  qa_step("in memory, both settings report the same messages", pr_messages(off$result), pr_messages(on$result))

  # Streamed: two switches of their own.
  on <- run("DTAtools.stream_arrow_unique", TRUE, "always")
  off <- run("DTAtools.stream_arrow_unique", FALSE, "always")
  qa_step("streamed with Arrow uniqueness, no keys are built in R", 0L, on$keyed)
  qa_check("and without it they are", off$keyed > 0)
  pr_expect_plan("streamed with Arrow uniqueness", on$result)
  qa_step("streamed, both uniqueness settings report the same messages", pr_messages(off$result), pr_messages(on$result))

  on <- run("DTAtools.stream_arrow_numeric", TRUE, "always")
  off <- run("DTAtools.stream_arrow_numeric", FALSE, "always")
  qa_check("streamed with Arrow number parsing, Arrow parses columns", on$parsed > 0)
  qa_step("and without it R parses them all", 0L, off$parsed)
  pr_expect_plan("streamed with Arrow number parsing", on$result)
  qa_step("streamed, both parsing settings report the same messages", pr_messages(off$result), pr_messages(on$result))
})

test_that("PQ-PERF-034 | the verdict does not depend on the session locale | REQ-PERF-014 | tags: subprocess", {
  dir <- qa_tempdir()

  # Built so that collation could change the answer: group keys that a C
  # collation and a language collation put in different orders, a key outside
  # ASCII, and two findings in one row in columns whose names differ in case.
  # Each of the three groups holds a failure and a result.
  path <- file.path(dir, "locale.csv")
  lines <- enc2utf8(c(
    "SUBJ,FLAG,RESULT,age,Weight",
    "Zoe,F,,30,70",
    "Zoe,,12,thirty,seventy",
    "adam,F,,30,70",
    "adam,,12,30,70",
    "\u00c9mile,F,,30,70",
    "\u00c9mile,,12,30,70"
  ))
  con <- file(path, "wb")
  writeLines(lines, con, useBytes = TRUE)
  close(con)

  text <- function(id) DTAColumnSpec(id = id, type = "SAS Char", nullable = TRUE)
  number <- function(id) DTAColumnSpec(id = id, type = "SAS Num", nullable = TRUE)
  specs <- DTAColumnSpecCollection(
    columns = list(
      SUBJ = text("SUBJ"), FLAG = text("FLAG"), RESULT = text("RESULT"),
      age = number("age"), Weight = number("Weight")
    ),
    rules = list(DTARuleGroupCondition(
      id = "one_outcome", group_by = "SUBJ",
      conditions = list(
        failed = list(FLAG = list(equals = "F")),
        reported = list(RESULT = list(empty = FALSE))
      ),
      constraints = list(list(type = "mutually_exclusive", left = "failed", right = "reported"))
    ))
  )
  specs_file <- file.path(dir, "specs.rds")
  saveRDS(specs, specs_file)

  # The test harness collates in C. This side of the comparison has to collate
  # as a language does, or both sides sort alike whatever the package asks for.
  collate <- Sys.getlocale("LC_COLLATE")
  withr::defer(Sys.setlocale("LC_COLLATE", collate))
  for (locale in c("en_US.UTF-8", "English_United States.utf8", "")) {
    suppressWarnings(Sys.setlocale("LC_COLLATE", locale))
    if (identical(sort(c("Z", "a")), c("a", "Z"))) break
  }
  qa_step("this session collates a before Z", c("a", "Z"), sort(c("Z", "a")))

  here <- lapply(c(streamed = "always", in_memory = "never"), function(stream) {
    pr_messages(check(qa_dta(path, specs, stream = stream), persist = FALSE, quiet = TRUE))
  })

  # A child that cannot run fails the case: a locale-dependent failure is
  # exactly what would stop it.
  child <- withr::with_envvar(
    pr_child_env(
      LC_ALL = "C", LANGUAGE = "C", QA_DELIVERY = path, QA_SPECS = specs_file,
      QA_GENERATORS = normalizePath(testthat::test_path("helper-generators.R"), winslash = "/")
    ),
    qa_subprocess(
      {
        eval(parse(text = Sys.getenv("QA_LOAD")))
        source(Sys.getenv("QA_GENERATORS"))
        specs <- readRDS(Sys.getenv("QA_SPECS"))
        findings <- lapply(c(streamed = "always", in_memory = "never"), function(stream) {
          ds <- qa_dta(Sys.getenv("QA_DELIVERY"), specs, stream = stream)
          msgs <- as.data.frame(messages(check(ds, persist = FALSE, quiet = TRUE)))
          msgs[setdiff(names(msgs), "id")]
        })
        list(collate = Sys.getlocale("LC_COLLATE"), findings = findings)
      },
      timeout_sec = 900
    )
  )
  qa_step("the child ran with C collation", "C", child$collate)

  for (holding in names(here)) {
    found <- here[[holding]]
    # Findings are listed by row and then by column name in byte order, where an
    # upper-case letter comes before every lower-case one; a rule follows.
    qa_step(
      sprintf("%s: the two unreadable numbers and the grouped rule, in that order", holding),
      c("import|Weight|2", "import|age|2", "rule|NA|NA"),
      paste(found$source, found$column, found$row, sep = "|")
    )
    # Z is byte 0x5A, a is 0x61, and an accented E starts with 0xC3.
    qa_step(
      sprintf("%s: the groups are named in byte order", holding),
      c("SUBJ=Zoe", "SUBJ=adam", "SUBJ=\u00c9mile"),
      regmatches(found$message[[3]], gregexpr("SUBJ=[^]]+", found$message[[3]]))[[1]]
    )
    qa_step(
      sprintf("%s: a C-collation session reports what this session reports", holding),
      found, child$findings[[holding]]
    )
  }
})

test_that("PQ-PERF-035 | repeated validations leave nothing behind | REQ-PERF-015", {
  dir <- qa_tempdir()
  path <- pr_delivery(dir)
  listing <- function() {
    list.files(tempdir(), recursive = TRUE, include.dirs = TRUE, all.files = TRUE, no.. = TRUE)
  }
  both <- function() for (stream in c("always", "never")) pr_checked(path, stream)

  # The first validation of a session sets up what is set up once.
  both()
  before <- listing()
  for (i in seq_len(5)) both()
  qa_step("ten validations leave no file or directory behind", character(0), setdiff(listing(), before))

  # The two things the package does keep for the session. A delivery in another
  # encoding is read through one UTF-8 copy.
  latin <- file.path(dir, "latin1.csv")
  lines <- readLines(path)
  lines[[3]] <- sub("TXT", "T\u00e9X", lines[[3]], fixed = TRUE)
  con <- file(latin, "wb")
  writeLines(iconv(enc2utf8(lines), "UTF-8", "latin1"), con, useBytes = TRUE)
  close(con)
  check_latin <- function() {
    ds <- DTADataSetTabular(
      id = "ds", specs = qa_specs(),
      files = list(DTAFileCSV(filename = basename(latin), encoding = "latin1"))
    )
    ds <- load_file(ds, file = latin, handler_index = 1, stream = "always")
    check(ds, persist = FALSE, quiet = TRUE)
  }
  before <- listing()
  pr_expect_plan("the Latin-1 delivery", check_latin())
  added <- setdiff(listing(), before)
  qa_check(
    "its first validation adds one UTF-8 copy and nothing else",
    length(added) == 1 && grepl("^dta_transcode_[^/]*[.]csv$", added),
    detail = added
  )
  before <- listing()
  for (i in seq_len(5)) check_latin()
  qa_step("five more validations of it add nothing", character(0), setdiff(listing(), before))

  # Row errors past the limit are written out, to directories the result names.
  before <- listing()
  result <- validate_file_stream(qa_specs(), path, max_errors = 1, verbose = FALSE)
  added <- setdiff(listing(), before)
  named <- c(
    attr(result$columnspec_errors$full_error, "spill_dir"),
    attr(result$import_errors, "spill_dir")
  )
  qa_step("both kinds of row error overflowed", 2L, length(named))
  qa_step(
    "the new directories are the ones the result names",
    sort(basename(named), method = "radix"),
    sort(added[!grepl("/", added)], method = "radix")
  )
  qa_check(
    "and they hold nothing but the written-out rows",
    all(grepl("^dta_error_spill_[^/]+/part-[0-9]{6}[.]rds$", added[grepl("/", added)])),
    detail = added
  )

  # Memory held by R and by Arrow after a collection.
  held <- function() {
    used <- gc(full = TRUE)
    sum(used[, 2]) + arrow::default_memory_pool()$bytes_allocated / 1024^2
  }
  growth <- function(each) {
    start <- held()
    for (i in seq_len(20)) each(i)
    held() - start
  }
  grown <- growth(function(i) both())
  # Keeping a copy of the delivery per turn is the leak this has to see.
  kept <- list()
  control <- growth(function(i) {
    kept[[i]] <<- list(
      arrow::read_csv_arrow(path, as_data_frame = FALSE),
      as.data.frame(arrow::read_csv_arrow(path))
    )
  })
  qa_check(
    sprintf("forty validations hold no more than 10 MB more than before (%.1f MB)", grown),
    grown < 10,
    detail = c(grown = grown)
  )
  qa_check(
    sprintf("and the same measure sees twenty retained copies (%.1f MB)", control),
    control > 10,
    detail = c(control = control)
  )
})

test_that("PQ-PERF-036 | validating a delivery leaves the session as it found it | REQ-PERF-015 | tags: subprocess", {
  dir <- qa_tempdir()
  path <- pr_delivery(dir)

  # In a process of its own: in this one the package has run many times
  # already, and whatever it changes every time would be part of the picture
  # taken before.
  seen <- withr::with_envvar(
    pr_child_env(
      QA_DELIVERY = path,
      QA_GENERATORS = normalizePath(testthat::test_path("helper-generators.R"), winslash = "/")
    ),
    qa_subprocess(
      {
        eval(parse(text = Sys.getenv("QA_LOAD")))
        source(Sys.getenv("QA_GENERATORS"))
        # What merely loading a dependency sets is not what a validation does.
        needs <- utils::packageDescription("DTAtools")$Imports
        for (name in trimws(sub("\\(.*", "", strsplit(needs, ",")[[1]]))) loadNamespace(name)
        state <- function() {
          list(
            options = options(), locale = Sys.getlocale(), directory = getwd(),
            environment = Sys.getenv(), threads = c(arrow::cpu_count(), arrow::io_thread_count()),
            connections = nrow(showConnections()),
            seed = get0(".Random.seed", envir = globalenv())
          )
        }
        before <- state()
        for (stream in c("always", "never")) {
          check(qa_dta(Sys.getenv("QA_DELIVERY"), stream = stream), persist = FALSE, quiet = TRUE)
        }
        list(before = before, after = state())
      },
      timeout_sec = 900
    )
  )
  before <- seen$before
  after <- seen$after

  # A function that changes global state damages work that has nothing to do
  # with it, and the damage surfaces somewhere else entirely.
  names_all <- union(names(before$options), names(after$options))
  changed <- Filter(function(name) !identical(before$options[[name]], after$options[[name]]), names_all)
  qa_step("no option is added, removed or changed", character(0), as.character(changed))
  for (part in setdiff(names(before), "options")) {
    qa_step(sprintf("the %s is left as it was", part), before[[part]], after[[part]])
  }
})

test_that("PQ-PERF-037 | run_dta_app() starts in its own process and serves its first page | REQ-PERF-016 | tags: subprocess", {
  qa_requires("shiny", "bslib", "DT", "shinyjs", "httpuv")

  dir <- qa_tempdir()
  # A port that is free now, so that the page fetched is this process's.
  port <- httpuv::randomPort(host = "127.0.0.1")
  script <- file.path(dir, "launch.R")
  pid_file <- file.path(dir, "app.pid")
  log <- file.path(dir, "app.log")
  writeLines(
    c(
      "eval(parse(text = Sys.getenv(\"QA_LOAD\")))",
      sprintf("writeLines(as.character(Sys.getpid()), %s)", encodeString(pid_file, quote = '"')),
      sprintf("run_dta_app(launch.browser = FALSE, port = %d, host = \"127.0.0.1\")", port)
    ),
    script
  )

  stop_app <- function() {
    if (file.exists(pid_file)) tools::pskill(as.integer(readLines(pid_file)[[1]]))
  }
  withr::defer(stop_app())
  withr::with_envvar(
    # Without a template library, whose configuration may rename the page.
    pr_child_env(DTATOOLS_TEMPLATE_SOURCES = NA),
    system2(
      file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript"),
      c("--vanilla", shQuote(normalizePath(script, winslash = "/"))),
      wait = FALSE, stdout = log, stderr = log
    )
  )

  fetch <- function() {
    tryCatch(
      suppressWarnings(readLines(sprintf("http://127.0.0.1:%d", port), warn = FALSE)),
      error = function(e) NULL
    )
  }
  deadline <- Sys.time() + 120
  page <- NULL
  while (is.null(page) && Sys.time() < deadline) {
    Sys.sleep(1)
    page <- fetch()
  }
  # What the process printed is worth having only when it served nothing, and
  # Windows will not give it up while the process holds the file.
  output <- NULL
  if (is.null(page)) {
    stop_app()
    Sys.sleep(2)
    output <- tryCatch(utils::tail(readLines(log, warn = FALSE), 20), error = conditionMessage)
  }
  qa_check("the application served a page within two minutes", !is.null(page), detail = output)
  qa_check("the page is the application's", any(grepl("<title>DTAtools</title>", page, fixed = TRUE)))

  stop_app()
  deadline <- Sys.time() + 30
  while (!is.null(fetch()) && Sys.time() < deadline) Sys.sleep(1)
  qa_check("stopping that process stops the page", is.null(fetch()))
})
