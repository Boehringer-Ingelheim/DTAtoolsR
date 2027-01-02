# Development-time guard for the qualification suite.
#
# The suite itself is run by hand on a target system and takes as long as it
# takes. This file is what runs on every pull request instead: it proves the
# runner still works and that the suite is internally consistent, without
# executing the operational or performance stages.
#
# It deliberately does NOT assert that the overall verdict is PASS. Until every
# area package has landed, the export-coverage check reports the functions no
# requirement claims yet, and that failure is the truth about the suite's
# completeness. What must always hold is everything below.

test_that("the test-title grammar accepts well-formed names and rejects the rest", {
  ok <- qual_parse_test_name("OQ-VAL-007 | codelist violation reported per row | REQ-VAL-001 REQ-VAL-009")
  expect_true(ok$ok)
  expect_identical(ok$tc_id, "OQ-VAL-007")
  expect_identical(ok$stage, "OQ")
  expect_identical(ok$area, "VAL")
  expect_identical(ok$title, "codelist violation reported per row")
  expect_identical(ok$req_ids, c("REQ-VAL-001", "REQ-VAL-009"))

  tagged <- qual_parse_test_name(
    "PQ-PERF-001 | ten million rows | REQ-PERF-001 | tags: slow,scale-full"
  )
  expect_true(tagged$ok)
  expect_identical(tagged$tags, c("slow", "scale-full"))

  # Each of these is a way a real test name has gone wrong: no requirement, a
  # malformed id, a lower-case area, and a plain sentence.
  for (bad in c(
    "OQ-VAL-007 | no requirements named",
    "OQ-VAL-7 | sequence is not three digits | REQ-VAL-001",
    "OQ-val-007 | area must be upper case | REQ-VAL-001",
    "checks that the thing works"
  )) {
    expect_false(qual_parse_test_name(bad)$ok, info = bad)
  }
})

test_that("a requirement a live deviation affects is verified with deviation, not verified", {
  req_df <- data.frame(id = c("R-1", "R-2", "R-3", "R-4"), area = "X", risk = "high")
  disc_df <- data.frame(
    tc_id = c("T-1", "T-2", "T-3", "T-4"), req_ids = c("R-1", "R-2", "R-3", "R-4"), stage = "OQ"
  )
  tests_df <- data.frame(tc_id = c("T-1", "T-2", "T-3", "T-4"), status = c("pass", "pass", "pass", "fail"))
  dev_df <- data.frame(
    id = c("D-1", "D-2", "D-3"), status = c("open", "pending", "closed"),
    affects = c("R-2 R-4", "R-2", "R-3")
  )

  req <- attr(qual_traceability(req_df, disc_df, tests_df, "OQ", dev_df), "requirements")
  expect_identical(req$status, c("verified", "verified_with_deviation", "verified", "failed"))
  expect_identical(req$deviations, c("", "D-1 D-2", "", "D-1"))

  # Without a register the status is decided by the test cases alone.
  plain <- attr(qual_traceability(req_df, disc_df, tests_df, "OQ"), "requirements")
  expect_identical(plain$status, c("verified", "verified", "verified", "failed"))
  expect_identical(plain$deviations, rep("", 4))
})

test_that("every shipped requirement satisfies the schema and is reachable", {
  reqs <- qualification_requirements()
  expect_gt(nrow(reqs), 0)
  expect_false(any(duplicated(reqs$id)))
  expect_true(all(grepl("^REQ-[A-Z]{2,8}-[0-9]{3}$", reqs$id)))
  expect_true(all(reqs$risk %in% c("high", "medium", "low")))
  expect_true(all(nzchar(reqs$text)))
  expect_true(all(lengths(reqs$covers) > 0))

  # `covers` names the exported symbols a requirement constrains. A name that
  # is not exported means the requirement is about something a user cannot
  # call, which is a mistake in the requirement rather than in the code.
  api <- qual_read_api(qual_root())
  expect_setequal(api, declared_exports())
  expect_true(all(unique(unlist(reqs$covers)) %in% api))
})

test_that("every test case in the suite is traced to a requirement that exists", {
  root <- qual_root()
  discovered <- qual_discover_tests(file.path(root, "tests"))
  expect_gt(nrow(discovered), 0)

  untagged <- discovered[!discovered$ok, c("file", "line")]
  expect_identical(nrow(untagged), 0L, info = paste(capture.output(print(untagged)), collapse = "\n"))
  expect_false(any(duplicated(discovered$tc_id)))

  referenced <- unique(unlist(strsplit(discovered$req_ids, " ")))
  expect_true(all(referenced %in% qualification_requirements()$id))

  # A test file must live in the stage and area its cases claim, or a stage
  # filter would silently skip them.
  expect_true(all(mapply(
    function(file, stage, area) startsWith(file, paste0("test-", stage, "-", area)),
    discovered$file, discovered$stage, discovered$area
  )))
})

test_that("no expected value in the qualification suite comes from a snapshot", {
  expect_identical(
    qual_find_snapshot_calls(file.path(qual_root(), "tests")),
    character(0)
  )
})

test_that("every open deviation is bound to a test and every id is unique", {
  devs <- qual_deviations_df(qual_root())
  ids <- c(devs$deviations$id, devs$limitations$id)
  expect_false(any(duplicated(ids)))
  expect_true(all(devs$deviations$status %in% c("open", "pending", "closed")))

  bound <- qual_discover_deviation_refs(file.path(qual_root(), "tests"))
  open <- devs$deviations$id[devs$deviations$status == "open"]
  # sort() of both: an id bound twice is in `bound` twice.
  expect_identical(sort(bound[bound %in% open]), sort(open))
})

test_that("the runner produces a complete evidence bundle", {
  skip_on_cran()
  out <- withr::local_tempdir()
  bundle <- run_qualification(
    out,
    stages = character(0), scale = "quick", formats = "md", quiet = TRUE
  )

  expected <- c(
    "SUMMARY.txt", "run.log", "report/qualification-report.md",
    "results/results.json", "results/tests.csv", "results/expectations.csv",
    "results/traceability.csv", "results/requirements.csv",
    "results/coverage.csv", "results/meta_checks.csv",
    "results/environment.json", "results/sessioninfo.txt"
  )
  expect_true(all(file.exists(file.path(bundle$bundle_dir, expected))))

  # The manifest must cover the evidence, and its hashes must be of the files
  # as they stand: a manifest that lists the wrong digest is worse than none.
  manifest <- list.files(bundle$bundle_dir, pattern = "^(SHA256|MD5)SUMS$", full.names = TRUE)
  expect_length(manifest, 1)
  listed <- readLines(manifest)
  paths <- sub("^[0-9a-f]+  ", "", listed)
  expect_setequal(
    paths,
    setdiff(list.files(bundle$bundle_dir, recursive = TRUE), basename(manifest))
  )
  # Every file, not a sample. The manifest is the tamper evidence, and the one
  # way it can be wrong that matters is a digest taken before the file was
  # finished -- which is exactly what a check of a single arbitrary entry
  # misses, because the file still being written when the manifest is taken is
  # the log, and the log is not the first entry.
  recomputed <- vapply(
    file.path(bundle$bundle_dir, paths), qual_hash_one, character(1),
    USE.NAMES = FALSE
  )
  mismatched <- paths[recomputed != sub("  .*$", "", listed)]
  expect_identical(mismatched, character(0))

  json <- jsonlite::read_json(file.path(bundle$bundle_dir, "results", "results.json"))
  expect_identical(json$schema_version, 1L)
  expect_identical(json$generator$package, "DTAtools")
  expect_true(nzchar(json$run$id))
})

# A minimal `dta_qualification`-shaped object, just enough for
# qual_write_bundle() to walk without needing a real run. Every data frame is
# a stand-in; what these tests exercise is which files get written, not what
# is in them.
qual_bundle_fixture <- function() {
  # Each slot gets its own value, so a file written from the wrong slot shows.
  stub <- function(v) data.frame(a = v, stringsAsFactors = FALSE)
  trace <- stub(3)
  attr(trace, "requirements") <- stub(2)
  structure(
    list(
      run = list(id = "Q-fixture", hash_algorithm = "md5"),
      environment = list(package = list(version = "9.9.9")),
      summary = list(verdict = "PASS"),
      tests = stub(1), expectations = stub(4), traceability = trace,
      requirements = stub(5), deviations = stub(6), limitations = stub(7),
      deviation_status = stub(8), meta_checks = stub(9), performance = NULL,
      unit_tests = list(run = FALSE, results = NULL)
    ),
    class = "dta_qualification"
  )
}

test_that("qual_write_bundle() records a failed evidence write and still writes the rest", {
  dir <- withr::local_tempdir()
  x <- qual_bundle_fixture()

  real_write_csv <- qual_write_csv
  testthat::local_mocked_bindings(
    qual_write_csv = function(x, path) {
      if (identical(basename(path), "tests.csv")) {
        stop("disk full")
      }
      real_write_csv(x, path)
    }
  )

  bundle <- qual_write_bundle(x, dir)

  expect_identical(bundle$failed, "tests.csv")
  expect_false(file.exists(file.path(dir, "results", "tests.csv")))
  # The surviving files must hold the fixture's content, not merely exist.
  # Expected values are the fixture's per-slot constants: coverage.csv comes
  # from the traceability "requirements" attribute, the rest from their slot.
  expected <- c(
    expectations.csv = 4L, coverage.csv = 2L, traceability.csv = 3L,
    requirements.csv = 5L, deviations.csv = 6L, limitations.csv = 7L,
    meta_checks.csv = 9L
  )
  for (nm in names(expected)) {
    csv <- utils::read.csv(file.path(dir, "results", nm))
    expect_identical(names(csv), "a")
    expect_identical(csv$a, unname(expected[[nm]]))
  }
  json <- jsonlite::read_json(file.path(dir, "results", "results.json"))
  expect_identical(json$schema_version, 1L)
  expect_identical(json$run$id, "Q-fixture")
  expect_identical(unlist(json$run$evidence_write_failures), "tests.csv")
  expect_identical(json$expectations[[1]]$a, 4L)
  expect_identical(json$coverage[[1]]$a, 2L)
})

test_that("qual_write_bundle() leaves no results.json when it fails to serialise, and reports it", {
  dir <- withr::local_tempdir()
  x <- qual_bundle_fixture()
  # An environment has no jsonlite method, so payload$run fails to serialise
  # while environment.json (built from x$environment alone) still succeeds.
  x$run$unserialisable <- new.env()

  bundle <- qual_write_bundle(x, dir)

  expect_identical(bundle$failed, "results.json")
  expect_false(file.exists(file.path(dir, "results", "results.json")))
  # qual_hash_one() must not error over a file that was never written.
  expect_true(is.na(qual_hash_one(bundle$json_path)))
})

test_that("a failed evidence write downgrades the run verdict to FAIL and is recorded everywhere", {
  skip_on_cran()
  out <- withr::local_tempdir()

  real_write_csv <- qual_write_csv
  testthat::local_mocked_bindings(
    qual_write_csv = function(x, path) {
      if (identical(basename(path), "meta_checks.csv")) {
        stop("disk full")
      }
      real_write_csv(x, path)
    }
  )

  bundle <- run_qualification(
    out,
    stages = character(0), scale = "quick", formats = "md", quiet = TRUE
  )

  expect_match(bundle$verdict, "^FAIL")
  expect_identical(bundle$summary$verdict, bundle$verdict)
  expect_identical(bundle$run$evidence_write_failures, "meta_checks.csv")
  expect_false(file.exists(file.path(bundle$bundle_dir, "results", "meta_checks.csv")))

  run_json <- jsonlite::read_json(file.path(bundle$bundle_dir, "results", "run.json"))
  expect_identical(unlist(run_json$evidence_write_failures), "meta_checks.csv")

  # results.json is written inside the bundle step, after the CSVs: it must
  # already carry the downgraded verdict, not the one the tests produced.
  results_json <- jsonlite::read_json(file.path(bundle$bundle_dir, "results", "results.json"))
  expect_identical(results_json$summary$verdict, bundle$verdict)
  expect_identical(unlist(results_json$run$evidence_write_failures), "meta_checks.csv")

  summary_txt <- readLines(file.path(bundle$bundle_dir, "SUMMARY.txt"))
  expect_true(any(grepl("EVIDENCE BUNDLE INCOMPLETE", summary_txt, fixed = TRUE)))

  report_md <- readLines(file.path(bundle$bundle_dir, "report", "qualification-report.md"))
  expect_true(any(grepl("Evidence bundle incomplete", report_md, fixed = TRUE)))
})

test_that("the runner refuses to overwrite an existing evidence bundle", {
  skip_on_cran()
  out <- withr::local_tempdir()
  ids <- qual_run_id(time = Sys.time() + seq(0, 20))
  for (id in ids) {
    dir.create(file.path(out, id), recursive = TRUE, showWarnings = FALSE)
    writeLines("precious", file.path(out, id, "marker.txt"))
  }
  expect_error(
    run_qualification(out, stages = character(0), formats = "md", quiet = TRUE),
    "evidence bundle already exists",
    class = "rlang_error"
  )
  # Refusing means leaving every existing bundle exactly as it was.
  for (id in ids) {
    expect_identical(list.files(file.path(out, id)), "marker.txt")
    expect_identical(readLines(file.path(out, id, "marker.txt")), "precious")
  }
})

test_that("bad arguments to the runner are rejected by name", {
  expect_error(
    run_qualification(1L), "must be a single directory path",
    class = "rlang_error", fixed = TRUE
  )
  expect_error(
    run_qualification(tempfile(), stages = "SIT"), "`stages` must be a subset",
    class = "rlang_error", fixed = TRUE
  )
  expect_error(
    run_qualification(tempfile(), formats = "epub"), "`formats` must be a subset",
    class = "rlang_error", fixed = TRUE
  )
  expect_error(
    run_qualification(tempfile(), filter = c("a", "b")),
    "`filter` must be `NULL` or a single regular expression",
    class = "rlang_error", fixed = TRUE
  )
  expect_error(
    run_qualification(tempfile(), filter = NA_character_),
    "`filter` must be `NULL` or a single regular expression",
    class = "rlang_error", fixed = TRUE
  )
  # `scale` and `include_unit_tests` used base::match.arg(), whose failure is a
  # plain simpleError carrying a message in the system language -- so the only
  # thing assertable about it was "some base R error happened", which a typo in
  # the call satisfies just as well as the rejection. They now fail the way
  # their four siblings above do, which is what REQ-ROBUST-015 requires of a
  # user-facing error.
  expect_error(
    run_qualification(tempfile(), scale = "enormous"), "must be one of",
    class = "rlang_error", fixed = TRUE
  )
  expect_error(
    run_qualification(tempfile(), include_unit_tests = "sometimes"),
    "must be one of",
    class = "rlang_error", fixed = TRUE
  )
})

test_that("the runner still accepts the abbreviations match.arg() accepted", {
  # Changing HOW an argument is rejected must not change WHICH values it
  # accepts. match.arg() resolves a prefix that fits exactly one choice, so
  # `scale = "qu"` has always meant "quick"; a caller's script that spelled it
  # that way is not a caller this change is entitled to break.
  expect_identical(qual_match_arg("qu", qual_scales(), "scale"), "quick")
  expect_identical(qual_match_arg("st", qual_scales(), "scale"), "standard")
  expect_identical(qual_match_arg("f", qual_scales(), "scale"), "full")
  expect_identical(
    qual_match_arg("n", qual_unit_test_modes(), "include_unit_tests"), "never"
  )
  # Exact spellings, the whole default vector (meaning "not supplied"), and an
  # ambiguous prefix -- "a" fits both "auto" and "always", which match.arg()
  # refuses too.
  expect_identical(qual_match_arg("quick", qual_scales(), "scale"), "quick")
  expect_identical(qual_match_arg(qual_scales(), qual_scales(), "scale"), "full")
  expect_error(
    qual_match_arg("a", qual_unit_test_modes(), "include_unit_tests"),
    "must be one of",
    class = "rlang_error", fixed = TRUE
  )

  # And through the exported function: an abbreviated `scale` gets past the
  # matcher, leaving the deliberately bad `formats` to be the thing that
  # aborts. Were the abbreviation rejected, the message would name `scale`.
  err <- expect_error(
    run_qualification(tempfile(), scale = "qu", formats = "epub"),
    "`formats` must be a subset",
    fixed = TRUE
  )
  expect_false(grepl("`scale` must", conditionMessage(err), fixed = TRUE))
  err <- expect_error(
    run_qualification(tempfile(), include_unit_tests = "n", formats = "epub"),
    "`formats` must be a subset",
    fixed = TRUE
  )
  expect_false(grepl("`include_unit_tests` must", conditionMessage(err), fixed = TRUE))
})

test_that("the runner's declared defaults are the vocabulary they are checked against", {
  # `qual_match_arg()` treats a value identical to the whole choice vector as
  # "not supplied", which is only correct while the signature's default and the
  # vocabulary function are the same vector. Nothing else would notice them
  # drifting apart: the default would simply stop being recognised as one.
  expect_identical(eval(formals(run_qualification)$scale), qual_scales())
  expect_identical(
    eval(formals(run_qualification)$include_unit_tests), qual_unit_test_modes()
  )
  expect_identical(eval(formals(run_qualification)$stages), qual_stages())
  expect_identical(eval(formals(run_qualification)$formats), qual_formats())
})

test_that("the generated fixture's expected result is arithmetic, not a recording", {
  skip_on_cran()
  # The oracle must agree with a real validation, or every correctness claim in
  # the performance stage rests on nothing. It is checked here at the smallest
  # size so that a pull request notices a drift in the validation engine's
  # counting the same day it lands.
  suite <- file.path(qual_root(), "tests")
  # Parented on the namespace, not on the global environment. The helpers call
  # the package's own constructors unqualified, which resolve through
  # globalenv() only while the package happens to be attached -- true under
  # devtools::test(), false when this suite is run from an installed library,
  # where the failure is a bare "could not find function".
  env <- new.env(parent = asNamespace("DTAtools"))
  sys.source(file.path(suite, "helper-00-qa.R"), envir = env)
  sys.source(file.path(suite, "helper-generators.R"), envir = env)

  dir <- withr::local_tempdir()
  path <- file.path(dir, "oracle.csv")
  env$qa_write_large_csv(1000L, path)

  expected <- env$qa_oracle()
  # Small read blocks, so that the streaming engine scans the file in many
  # batches and has to carry the row numbers across them.
  withr::local_options(DTAtools.stream_block_size = 4096L)

  for (stream in c("never", "always")) {
    ds <- check(env$qa_dta(path, stream = stream), persist = FALSE, quiet = TRUE)
    status <- validation_status(ds)

    expect_identical(as.integer(status$n_columnspec_errors), as.integer(expected$n_columnspec_errors))
    expect_identical(as.integer(status$n_rule_errors), as.integer(expected$n_rule_errors))
    expect_identical(as.integer(status$n_import_errors), as.integer(expected$n_import_errors))
    expect_false(status$ok)
    expect_equal(
      env$qa_counts(ds),
      env$qa_oracle_counts(status$table[[1]]),
      ignore_attr = TRUE
    )
    expect_identical(env$qa_locations(ds), env$qa_oracle_locations(1000L))
    expect_identical(env$qa_rule_rows(env$qa_messages_norm(ds)), env$qa_oracle_rule_rows())
  }
})

test_that("the report's evidence-inventory section claims only what it contains", {
  # The section said "Every file below is covered by SHA256SUMS", but it
  # listed no files, so the sentence promised an inventory the report never
  # held. The hash manifest IS the inventory; the section has to say that and
  # tell the reader how to verify it.
  run <- list(hash_manifest = "SHA256SUMS", hash_algorithm = "sha256")
  out <- qual_report_inventory(list(run = run))
  text <- paste(out, collapse = "\n")

  expect_equal(out[[1]], "## 12. Evidence inventory")
  expect_no_match(text, "below", fixed = TRUE)
  expect_match(text, "`SHA256SUMS` lists", fixed = TRUE)
  expect_match(text, "sha256sum -c SHA256SUMS", fixed = TRUE)
})

test_that("the evidence-inventory section still reads sensibly with no manifest recorded", {
  out <- qual_report_inventory(list(run = list(hash_algorithm = "sha256")))
  text <- paste(out, collapse = "\n")

  expect_match(text, "the hash manifest", fixed = TRUE)
  expect_no_match(text, "below", fixed = TRUE)
})

test_that("report cells and failure messages are escaped, so rendered documents keep the evidence verbatim", {
  skip_on_cran()
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available(), "pandoc is not available")

  path <- "C:\\Users\\someone\\data\\x.csv"
  re <- "\\d+ *a* b"
  msg <- paste0("Expected <data.frame> got <script>alert(1)</script> at ", path, "; pattern ", re, " | c")
  # The failure line comes from the real report code, fed a fixture holding the
  # hostile message, so dropping qual_md_escape() there fails this test.
  fixture <- list(
    expectations = data.frame(
      tc_id = "OQ-X-001", type = "failure", file = "f.R", line = 1L, message = msg,
      stringsAsFactors = FALSE
    )
  )
  rows <- data.frame(tc_id = "OQ-X-001", status = "fail", title = "t", stringsAsFactors = FALSE)
  detail <- qual_report_stage_detail(fixture, rows)
  expect_true(any(grepl("`f.R:1` [failure]", detail, fixed = TRUE)))
  md <- c(
    "# t", "",
    qual_md_table(data.frame(id = "OQ-X-001", message = msg)),
    "",
    detail
  )
  dir <- withr::local_tempdir()
  md_path <- file.path(dir, "r.md")
  writeLines(md, md_path)
  html_path <- rmarkdown::render(
    md_path,
    output_format = rmarkdown::html_document(self_contained = FALSE),
    quiet = TRUE
  )
  html <- paste(readLines(html_path, warn = FALSE), collapse = "\n")
  body <- gsub("[[:space:]]+", " ", sub("(?s)^.*<body[^>]*>", "", html, perl = TRUE))

  # No element was created out of the message, and nothing was emphasised.
  expect_no_match(body, "<script>alert", fixed = TRUE)
  expect_no_match(body, "<em>", fixed = TRUE)
  # Both renderings keep the literal characters: the path, the regular
  # expression, the asterisks and the text after the angle brackets.
  expect_gte(lengths(regmatches(body, gregexpr("&lt;script&gt;alert(1)&lt;/script&gt;", body, fixed = TRUE))), 2L)
  expect_gte(lengths(regmatches(body, gregexpr(path, body, fixed = TRUE))), 2L)
  expect_gte(lengths(regmatches(body, gregexpr(re, body, fixed = TRUE))), 2L)
  expect_gte(lengths(regmatches(body, gregexpr("<td>", body, fixed = TRUE))), 2L)
})

test_that("a run filter that selects no file in a stage is an empty stage, not an aborted one", {
  skip_on_cran()
  tests_dir <- withr::local_tempdir()
  writeLines(
    'test_that("OQ-AAA-001 | one | REQ-AAA-001", { testthat::expect_true(TRUE) })',
    file.path(tests_dir, "test-OQ-AAA-one.R")
  )
  writeLines(
    'test_that("OQ-BBB-001 | two | REQ-BBB-001", { testthat::expect_true(TRUE) })',
    file.path(tests_dir, "test-OQ-BBB-two.R")
  )

  expect_identical(qual_stage_files("OQ", tests_dir), c("OQ-AAA-one", "OQ-BBB-two"))
  expect_identical(qual_stage_files("IQ", tests_dir, "AAA"), character(0))
  # An anchored filter is applied to the whole name, as written.
  expect_identical(qual_stage_files("OQ", tests_dir, "^OQ-BBB"), "OQ-BBB-two")

  # No IQ file exists, so the stage is empty rather than "No test files found".
  expect_identical(qual_run_stage("IQ", tests_dir, "AAA"), list())

  res <- qual_run_stage("OQ", tests_dir, "^OQ-AAA")
  expect_false(inherits(res, "qual_stage_abort"))
  expect_identical(vapply(res, function(r) r$file, character(1)), "test-OQ-AAA-one.R")
})

test_that("the installed-file hash honours the manifest's algorithm and never substitutes md5 for sha256", {
  f <- withr::local_tempfile()
  writeLines("abc", f)

  # Expected value from the independent base-R implementation, not from the
  # function under test.
  expect_identical(qual_hash_one(f, algo = "md5"), unname(tools::md5sum(f)))

  # An R before 4.5 has no tools::sha256sum (simulated here).
  testthat::local_mocked_bindings(qual_has_sha256 = function() FALSE)
  expect_identical(qual_hash_algorithm(), "md5")
  expect_error(qual_hash_one(f, algo = "sha256"), "sha256 is not available", fixed = TRUE)
  expect_identical(qual_hash_one(f), unname(tools::md5sum(f)))
})

test_that("a run filter that selects no test in any stage aborts instead of passing", {
  skip_on_cran()
  out <- withr::local_tempdir()
  expect_error(
    run_qualification(
      out,
      stages = "IQ", filter = "ZZZNOPE", include_unit_tests = "never",
      scale = "quick", formats = "md", quiet = TRUE
    ),
    "matched no qualification test",
    class = "rlang_error"
  )
  # The abort comes after the bundle was created (it needs the stage results),
  # so the bundle is removed on that path: no half-written evidence is left.
  expect_length(list.files(out), 0L)
  # Not a filter run, or no stage to select from: nothing to mistype.
  # A second run needs its own output dir: the first leaves a bundle behind and
  # bundle names carry a one-second timestamp.
  bundle <- run_qualification(
    withr::local_tempdir(),
    stages = character(0), filter = "ZZZNOPE", scale = "quick", formats = "md", quiet = TRUE
  )
  expect_s3_class(bundle, "dta_qualification")
})

# ---- a run that executed nothing is not a pass (c4-tmpl-export-03) -----------
#
# The verdict was derived from the ABSENCE of failures, so a run that executed
# no test at all (stages = character(0), a documented mode) had none and read
# "PASS (PARTIAL)" -- printed green, and accepted by the CI gate. A verdict that
# begins with PASS is a claim that something was shown to hold: it needs at
# least one test case that passed.

test_that("a run in which no test case passed is NOT EXECUTED, never a PASS", {
  meta_ok <- data.frame(ok = TRUE)
  dev_ok <- data.frame(state = "open", status_run = "reproduced")

  # Nothing ran, partial or not.
  none <- qual_tests_empty()
  expect_identical(qual_verdict(none, meta_ok, dev_ok, partial = TRUE), "NOT EXECUTED")
  expect_identical(qual_verdict(none, meta_ok, dev_ok, partial = FALSE), "NOT EXECUTED")
  # Everything that ran was skipped: nothing was shown to hold either.
  skipped <- data.frame(status = c("skip", "skip"))
  expect_identical(qual_verdict(skipped, meta_ok, dev_ok, partial = FALSE), "NOT EXECUTED")

  # A failure still outranks it, and one passing case is enough to be a PASS.
  expect_identical(qual_verdict(none, data.frame(ok = FALSE), dev_ok, partial = TRUE), "FAIL (PARTIAL)")
  expect_identical(
    qual_verdict(data.frame(status = c("pass", "skip")), meta_ok, dev_ok, partial = FALSE),
    "PASS WITH NOT-EXECUTED TESTS"
  )
  expect_identical(qual_verdict(data.frame(status = "pass"), meta_ok, dev_ok, partial = TRUE), "PASS (PARTIAL)")
})

test_that("run_qualification(stages = character()) ends NOT EXECUTED in the object, SUMMARY.txt and the report", {
  skip_on_cran()
  dir <- withr::local_tempdir()
  res <- run_qualification(
    dir,
    stages = character(0), formats = "md", quiet = TRUE, include_unit_tests = "never"
  )

  expect_identical(res$verdict, "NOT EXECUTED")
  summary_lines <- readLines(file.path(res$bundle_dir, "SUMMARY.txt"))
  expect_true(any(grepl("^Verdict +: NOT EXECUTED$", summary_lines)))
  report <- readLines(file.path(res$bundle_dir, "report", "qualification-report.md"))
  expect_true(any(grepl("NOT EXECUTED", report, fixed = TRUE)))
  expect_false(any(grepl("PASS", summary_lines[grepl("^Verdict", summary_lines)], fixed = TRUE)))
})

test_that("the CI gate passes a complete run, or one whose every skip is on the allow-list", {
  skip_if_no_source_tree("the CI gate script lives in the source tree")
  script <- test_path("..", "..", ".github", "scripts", "qualification_verdict.R")
  skip_if_not(file.exists(script), "the .github scripts are not part of this copy of the package")
  # Absolute: the script runs from another working directory.
  script <- normalizePath(script)

  # `skips` is named by test case id and holds the recorded skip reasons.
  gate_status <- function(verdict, skips = character(0)) {
    dir <- withr::local_tempdir(.local_envir = parent.frame())
    out_dir <- file.path(dir, "qualification-output", "bundle")
    dir.create(file.path(out_dir, "results"), recursive = TRUE)
    writeLines(
      c("DTAtools qualification QUAL-x", "", paste("Verdict          :", verdict)),
      file.path(out_dir, "SUMMARY.txt")
    )
    file.create(file.path(out_dir, "run.log"))
    utils::write.csv(
      data.frame(
        tc_id = c("T-0", names(skips)),
        status = c("pass", rep("skip", length(skips))),
        skip_reason = c(NA, unname(skips))
      ),
      file.path(out_dir, "results", "tests.csv"),
      row.names = FALSE
    )
    dir.create(file.path(dir, ".github"))
    writeLines(
      c("# a comment", "tc_id,reason,why", "T-1,^no browser$,none on this runner"),
      file.path(dir, ".github", "qualification-allowed-skips.csv")
    )
    res <- withr::with_dir(
      dir,
      suppressWarnings(system2(
        file.path(R.home("bin"), "Rscript"), c("--no-init-file", shQuote(script)),
        stdout = TRUE, stderr = TRUE
      ))
    )
    attr(res, "status") %||% 0L
  }

  incomplete <- "PASS WITH NOT-EXECUTED TESTS"
  expect_identical(gate_status("PASS"), 0L)
  expect_identical(gate_status(incomplete, c("T-1" = "no browser")), 0L)

  # The listed case for another reason, an unlisted case with a listed reason,
  # and an unlisted case beside a listed one.
  expect_false(identical(gate_status(incomplete, c("T-1" = "no browser found today")), 0L))
  expect_false(identical(gate_status(incomplete, c("T-2" = "no browser")), 0L))
  expect_false(identical(gate_status(incomplete, c("T-1" = "no browser", "T-2" = "x")), 0L))

  for (bad in c(
    "FAIL", "FAIL (PARTIAL)", "NOT EXECUTED", "PASS (PARTIAL)",
    "PASS WITH NOT-EXECUTED TESTS (PARTIAL)"
  )) {
    expect_false(identical(gate_status(bad), 0L), label = bad)
  }
})

test_that("every allow-listed skip names an existing case and an anchored reason", {
  skip_if_no_source_tree("the allow-list lives in the source tree")
  path <- test_path("..", "..", ".github", "qualification-allowed-skips.csv")
  skip_if_not(file.exists(path), "the .github files are not part of this copy of the package")
  allowed <- utils::read.csv(path, comment.char = "#")
  cases <- qual_discover_tests(file.path(qual_root(), "tests"))$tc_id

  expect_identical(names(allowed), c("tc_id", "reason", "why"))
  expect_identical(setdiff(allowed$tc_id, cases), character(0))
  # A pattern open at either end would also cover a reason nobody looked at.
  expect_identical(allowed$reason[!grepl("^\\^.*\\$$", allowed$reason)], character(0))
  expect_true(all(nzchar(allowed$why)))
})

# ---- the report names the manifest it tells the auditor to check (c4-tmpl-export-02)
#
# The report was written before run$hash_manifest was set, so every real
# report's evidence inventory read "Verify with `sha256sum -c ` from the bundle
# directory." -- a command with no file in it, in the signed document. The
# helper test above passes a hand-built `run` list that run_qualification()
# never produces; this one reads the report of an actual run.

test_that("the report of a real run quotes a complete verification command naming the manifest", {
  skip_on_cran()
  dir <- withr::local_tempdir()
  res <- run_qualification(
    dir,
    stages = character(0), formats = "md", quiet = TRUE, include_unit_tests = "never"
  )
  # What the manifest is called follows from the hash algorithm tools offers.
  has_sha256 <- "sha256sum" %in% getNamespaceExports("tools")
  manifest <- if (has_sha256) "SHA256SUMS" else "MD5SUMS"
  tool <- if (has_sha256) "sha256sum" else "md5sum"
  report <- readLines(file.path(res$bundle_dir, "report", "qualification-report.md"))

  expect_true(file.exists(file.path(res$bundle_dir, manifest)))
  expect_true(any(report == sprintf("Verify with `%s -c %s` from the bundle directory.", tool, manifest)))
  expect_true(any(startsWith(report, sprintf("`%s` lists every file in this evidence bundle", manifest))))
  expect_false(any(grepl("sum -c `", report, fixed = TRUE)))
  expect_false(any(grepl("`the hash manifest`", report, fixed = TRUE)))
})

test_that("the report renderer keeps a PDF that a fallback backend made, and logs the fallback", {
  # qual_safe() returns its default for ANY warning. The fallback warning of the
  # PDF conversion (c4-tmpl-export-16) would therefore have discarded a good PDF
  # and sent the report down the Unicode-engine route instead.
  dir <- withr::local_tempdir()
  md <- file.path(dir, "qualification-report.md")
  writeLines("# report", md)
  docx <- file.path(dir, "qualification-report.docx")
  print(officer::read_docx(), target = docx)
  logged <- character(0)
  local_mocked_bindings(
    dta_pdf_backend = function() list(name = "word", engine = "", available = c("word", "pandoc")),
    .pdf_backends_available = function() c("word", "pandoc"),
    .word_docx_to_pdf = function(docx_file, pdf_file) cli::cli_abort("word down"),
    .pandoc_docx_to_pdf = function(docx_file, pdf_file) {
      writeBin(charToRaw("%PDF-1.7\n1 0 obj\n<<>>\nendobj\n%%EOF\n"), pdf_file)
      invisible(pdf_file)
    },
    qual_log = function(...) logged <<- c(logged, paste(unlist(list(...)), collapse = " "))
  )
  local_mocked_bindings(
    render = function(...) stop("the Unicode-engine route must not run"),
    .package = "rmarkdown"
  )

  got <- qual_render_pdf(md, docx)

  expect_identical(
    normalizePath(got, winslash = "/"),
    normalizePath(file.path(dir, "qualification-report.pdf"), winslash = "/")
  )
  expect_identical(readBin(got, "raw", n = 4L), charToRaw("%PDF"))
  expect_true(any(grepl("render pdf-fallback made by pandoc after word failed", logged, fixed = TRUE)))
})

# ---- a requirement is verified only by cases that all ran and passed ---------

test_that("one passing case does not verify a requirement whose other case did not run", {
  req_df <- data.frame(id = c("R-1", "R-2", "R-3"), area = "X", risk = "high")
  disc_df <- data.frame(
    tc_id = c("T-1", "T-2", "T-3", "T-4", "T-5"),
    req_ids = c("R-1", "R-1", "R-2", "R-2", "R-3"), stage = "OQ"
  )
  # T-4 is discovered and absent from the results: it was never run.
  tests_df <- data.frame(tc_id = c("T-1", "T-2", "T-3", "T-5"), status = c("pass", "skip", "pass", "pass"))

  req <- attr(qual_traceability(req_df, disc_df, tests_df, "OQ"), "requirements")

  expect_identical(req$status, c("partially_verified", "partially_verified", "verified"))
})

test_that("a run counts partially verified requirements in the result, SUMMARY.txt and the report", {
  skip_on_cran()
  real <- qual_traceability
  # A run of no stage verifies nothing, so the statuses are set here: what is
  # under test is that the run counts and prints them.
  local_mocked_bindings(qual_traceability = function(...) {
    out <- real(...)
    req <- attr(out, "requirements")
    req$status[] <- "verified"
    req$status[1:3] <- "partially_verified"
    attr(out, "requirements") <- req
    out
  })
  res <- run_qualification(withr::local_tempdir(), stages = character(0), formats = "md", quiet = TRUE)
  n <- nrow(res$requirements)

  expect_identical(res$summary$n_partially_verified, 3L)
  expect_true(sprintf(
    "Requirements     : %d total, %d verified, 0 verified with deviation, 3 partially verified, 0 failed, 0 not verified",
    n, n - 3L
  ) %in% readLines(file.path(res$bundle_dir, "SUMMARY.txt")))
  expect_true(sprintf(
    "%d requirements; %d verified, 0 verified with deviation, 3 partially verified, 0 failed, 0 not verified, 0 uncovered.",
    n, n - 3L
  ) %in% readLines(file.path(res$bundle_dir, "report", "qualification-report.md")))
})

test_that("an open deviation whose binding did not run fails a run of the whole suite", {
  register <- data.frame(id = c("D-1", "D-2"), status = c("open", "pending"))
  unrun <- qual_deviation_status(register, qual_expectations_df(NULL, "OQ"))
  tests <- data.frame(status = "pass")
  meta_ok <- data.frame(ok = TRUE)

  expect_identical(qual_verdict(tests, meta_ok, unrun, partial = FALSE), "FAIL")
  expect_identical(qual_verdict(tests, meta_ok, unrun, partial = TRUE), "PASS (PARTIAL)")
  expect_identical(qual_verdict(tests, meta_ok, unrun[unrun$state == "pending", ], partial = FALSE), "PASS")
})

test_that("a run shows each documented limitation against the requirements it affects", {
  skip_on_cran()
  res <- run_qualification(withr::local_tempdir(), stages = character(0), formats = "md", quiet = TRUE)
  req <- attr(res$traceability, "requirements")

  # Read from deviations.yaml: LIM-003 affects REQ-VAL-026.
  expect_identical(req$limitations[req$req_id == "REQ-VAL-026"], "LIM-003")
  expect_identical(req$limitations[req$req_id == "REQ-CORE-001"], "")
})

# ---- a lost evidence base fails the installation stage (q1-qual-infra-03) ------

test_that("a missing or unreadable file manifest fails IQ-ENV-016 instead of skipping it", {
  skip_on_cran()
  source_root <- system.file("qualification", package = "DTAtools")

  status_with <- function(manifest) {
    root <- withr::local_tempdir(.local_envir = parent.frame())
    file.copy(list.files(source_root, full.names = TRUE), root, recursive = TRUE)
    path <- file.path(root, "baseline", "inst-files.sha256")
    if (is.null(manifest)) {
      file.rename(path, paste0(path, ".gone"))
    } else {
      writeLines(manifest, path)
    }
    local_mocked_bindings(qual_root = function(dir = NULL) root)
    res <- run_qualification(
      withr::local_tempdir(.local_envir = parent.frame()),
      stages = "IQ", filter = "IQ-ENV", formats = "md", quiet = TRUE,
      include_unit_tests = "never"
    )
    tests <- utils::read.csv(file.path(res$bundle_dir, "results", "tests.csv"))
    tests$status[tests$tc_id == "IQ-ENV-016"]
  }

  expect_identical(status_with(NULL), "fail")
  expect_identical(status_with("0000  some/file"), "fail")
})

# ---- what the report and the abort messages do with the text they are given --

test_that("a schema violation quotes ids and parser messages instead of evaluating them", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, "requirements"))
  writeLines(
    c("area: BAD", "title: t", "requirements:", "  - id: \"REQ-{Sys.getenv('QA_PROBE')}\""),
    file.path(root, "requirements", "REQ-BAD.yaml")
  )
  writeLines(c("\"{x\": 1", "\"{x\": 2"), file.path(root, "requirements", "REQ-DUP.yaml"))
  withr::local_envvar(QA_PROBE = "evaluated")

  err <- expect_error(qual_requirements_df(root), "do not satisfy their schema")

  expect_match(conditionMessage(err), "REQ-{Sys.getenv('QA_PROBE')}", fixed = TRUE)
  expect_match(conditionMessage(err), "{x", fixed = TRUE)
  expect_false(grepl("REQ-evaluated", conditionMessage(err), fixed = TRUE))
})

test_that("an invalid filter aborts before an evidence bundle is created", {
  out <- withr::local_tempdir()

  expect_error(
    run_qualification(out, stages = "IQ", scale = "quick", formats = "md", filter = "OQ-(VAL", quiet = TRUE),
    "not a valid regular expression"
  )
  expect_identical(list.files(out), character(0))
})

test_that("the HTML and Word reports keep evidence text as it was recorded", {
  skip_if_not(rmarkdown::pandoc_available())
  tester <- "x^2^ --no-manual a---b ... \"q\" [1] https://x.org/a_b"

  res <- run_qualification(
    withr::local_tempdir(),
    stages = character(0), scale = "quick", formats = c("md", "html", "docx"),
    tester = tester, quiet = TRUE
  )

  report <- file.path(res$bundle_dir, "report", "qualification-report")
  # pandoc wraps the HTML source, so the line breaks are not part of the text.
  html <- paste(readLines(paste0(report, ".html"), encoding = "UTF-8"), collapse = " ")
  expect_true(grepl(tester, gsub("&quot;", "\"", html, fixed = TRUE), fixed = TRUE))
  docx <- officer::docx_summary(officer::read_docx(paste0(report, ".docx")))
  expect_true(tester %in% docx$text)
})

test_that("a PDF asked for without the Word report still goes by way of Word", {
  skip_if_not(rmarkdown::pandoc_available())
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "report"))
  converted <- character(0)
  local_mocked_bindings(
    qual_report_md = function(x) "# report",
    dta_pdf_backend = function() list(name = "word"),
    .convert_docx_to_pdf = function(docx_file, pdf_file) {
      converted <<- officer::docx_summary(officer::read_docx(docx_file))$text
      writeBin(charToRaw("%PDF-1.7\n"), pdf_file)
      # A converter that warns has still made its file.
      warning("slow backend")
    }
  )

  rendered <- qual_write_report(list(), dir, c("md", "pdf"))

  expect_true("report" %in% converted)
  # The converter's own file, not a LaTeX rendering written over it.
  expect_identical(readBin(rendered$pdf, "raw", n = 100L), charToRaw("%PDF-1.7\n"))
  expect_true(is.na(rendered$docx))
  expect_identical(
    list.files(file.path(dir, "report")),
    c("qualification-report.md", "qualification-report.pdf")
  )
})

test_that("a renderer that warns keeps its file, and the warning is in the log", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "report"))
  logged <- character(0)
  local_mocked_bindings(
    qual_report_md = function(x) "# report",
    qual_log = function(...) logged <<- c(logged, paste(unlist(list(...)), collapse = " "))
  )
  local_mocked_bindings(
    pandoc_available = function(...) TRUE,
    render = function(input, output_format, output_file, output_dir = dirname(input), ...) {
      out <- file.path(output_dir, output_file)
      writeLines("x", out)
      warning("font not found")
      out
    },
    .package = "rmarkdown"
  )

  rendered <- qual_write_report(list(), dir, c("md", "html"))

  expect_identical(basename(rendered$html), "qualification-report.html")
  expect_true(file.exists(rendered$html))
  expect_true("render html warning: font not found" %in% logged)
})

# ---- what the evidence says of skips, warnings and missing values ------------

test_that("SUMMARY.txt does not count a skipped case as executed", {
  coverage <- data.frame(status = "verified")
  x <- list(
    verdict = "PASS WITH NOT-EXECUTED TESTS",
    run = list(id = "Q-1", hash_algorithm = "sha256", hash_manifest = "SHA256SUMS", stages_run = "OQ"),
    environment = list(package = list(version = "9.9.9"), system = list(hostname = "h")),
    tests = data.frame(status = c("pass", "pass", "skip", "fail", "file_error")),
    requirements = coverage, traceability = structure(list(), requirements = coverage),
    meta_checks = data.frame(ok = TRUE)
  )
  lines <- readLines(qual_write_summary_txt(x, withr::local_tempdir()))
  # Five cases: one skipped, so four executed.
  expect_true(
    "Test cases       : 4 executed, 2 passed, 1 failed, 1 errored, 1 not executed" %in% lines
  )
})

test_that("the report lists a warning no case expected, without its passing neighbours", {
  x <- list(expectations = data.frame(
    tc_id = c("OQ-X-001", "OQ-X-001", "OQ-X-002"), type = c("success", "warning", "warning"),
    message = c("fine", "odd", "odder"), file = c("a.R", "a.R", NA), line = c(1L, 2L, NA)
  ))
  got <- qual_report_warnings(x)
  expect_identical(got$`Test case`, c("OQ-X-001", "OQ-X-002"))
  expect_identical(got$Location, c("a.R:2", ""))
  expect_identical(got$Warning, c("odd", "odder"))

  x$expectations <- x$expectations[0, ]
  expect_identical(qual_md_table(qual_report_warnings(x)), "_No entries._")
})

test_that("the report's evidence of a failed case is its failure, not an earlier warning or skip", {
  x <- list(
    tests = data.frame(
      tc_id = c("OQ-X-001", "OQ-X-002", "OQ-X-003"), req_ids = "REQ-X-001", status = c("fail", "error", "pass")
    ),
    expectations = data.frame(
      tc_id = c("OQ-X-001", "OQ-X-001", "OQ-X-001", "OQ-X-002", "OQ-X-002", "OQ-X-003"),
      type = c("success", "warning", "failure", "skip", "error", "warning"),
      message = c("fine", "odd", "wrong", "left out", "broken", "odd"),
      file = "a.R", line = 1:6
    )
  )
  expect_identical(qual_report_failures(x)$Evidence, c("a.R:3 wrong", "a.R:5 broken"))

  # summary() names the same evidence, and for a skipped case the reason.
  x$tests$status[[3]] <- "skip"
  x$expectations <- rbind(
    x$expectations,
    data.frame(tc_id = "OQ-X-003", type = "skip", message = "no browser", file = "a.R", line = 7L)
  )
  x$summary <- list(per_stage = "none")
  said <- cli::ansi_strip(cli::cli_fmt(utils::capture.output(summary(structure(x, class = "dta_qualification")))))
  expect_match(said, "OQ-X-001 [fail] wrong", fixed = TRUE, all = FALSE)
  expect_match(said, "OQ-X-002 [error] broken", fixed = TRUE, all = FALSE)
  expect_match(said, "OQ-X-003 [skip] no browser", fixed = TRUE, all = FALSE)
})

test_that("a section of the deviation register under another name stops the read", {
  read_with <- function(line) {
    dir <- withr::local_tempdir()
    writeLines(line, file.path(dir, "deviations.yaml"))
    qual_deviations_df(dir)
  }
  expect_error(read_with("Limitations: [{id: LIM-901}]"), "unknown key Limitations")
  expect_error(read_with("Deviations: [{id: DEV-901, status: open}]"), "unknown key Deviations")
  expect_error(read_with("deviations_old: []"), "unknown key deviations_old")
  expect_error(read_with("nothing"), "must be a mapping")
  expect_error(read_with("deviations: [DEV-901]"), "an entry must be a mapping")
  expect_error(read_with("deviations: [{status: open}]"), "id is absent")
  for (bad in c("''", "' '", ".na", ".na.character", "[DEV-901, DEV-902]", "{a: DEV-901}", "901")) {
    expect_error(read_with(sprintf("deviations: [{id: %s, status: open}]", bad)), "id must be one text", info = bad)
    expect_error(read_with(sprintf("limitations: [{id: %s}]", bad)), "id must be one text", info = bad)
  }
  # A list or a map is named as what it is, not quoted as if it were one text.
  for (fault in list(
    c("[DEV-901, DEV-902]", "a list"), c("[DEV-901, ~]", "a list"), c("[]", "a list"), c("{a: DEV-901}", "a map"), c("{}", "a map")
  )) {
    said <- tryCatch(read_with(sprintf("deviations: [{id: %s, status: open}]", fault[[1]])), error = conditionMessage)
    said <- gsub("[[:space:]]+", " ", cli::ansi_strip(said))
    expect_match(said, paste0("that is not blank, not ", fault[[2]]), fixed = TRUE, info = fault[[1]])
  }
  # Both sections written and empty is a register that says it is empty.
  expect_identical(nrow(read_with(c("deviations:", "limitations:"))$limitations), 0L)

  closed_on <- function(date) {
    read_with(sprintf("deviations: [{id: DEV-901, status: closed, closed: %s}]", date))$deviations$closed
  }
  expect_identical(closed_on("2028-02-29"), "2028-02-29")
  for (bad in c("soon", "''", "2026-13-45", "2026-02-29", "2026", "2026-01-02x")) {
    expect_error(closed_on(bad), "closed must be a date YYYY-MM-DD")
  }
})

test_that("a missing value in the report's key tables is shown as one, not as NA", {
  got <- qual_md_kv(list(
    text = "x", none = NA_character_, flag = NA, empty = NULL, some = c("a", NA), n = 3L
  ))
  values <- .md_unescape(sub("^[|] [a-z]+ [|] (.*) [|]$", "\\1", got[-(1:2)]))
  expect_identical(
    values,
    c("x", "(not specified)", "(not specified)", "(not specified)", "a, (not specified)", "3")
  )
})

test_that("the developer suite's child process runs what skip_on_cran() would leave out", {
  skip_on_cran()
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "test_that(\"needs NOT_CRAN\", {",
      "  skip_on_cran()",
      "  expect_identical(Sys.getenv(\"NOT_CRAN\"), \"true\")",
      "})"
    ),
    file.path(dir, "test-cran.R")
  )
  # The child inherits the environment: a target system does not set NOT_CRAN.
  withr::local_envvar(NOT_CRAN = NA)
  res <- qual_unit_tests_run(dir, timeout_sec = 300)
  expect_identical(res$reason, NA_character_)
  expect_identical(res$results$skipped, FALSE)
  expect_identical(res$results$passed, 1L)
})
