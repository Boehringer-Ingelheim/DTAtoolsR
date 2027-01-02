# Qualification of the qualification runner. REQ-CORE-001 .. REQ-CORE-011.
#
# The runner is the instrument every other measurement in this suite is taken
# with, so it is checked like anything else the package exports. Most cases
# here drive a synthetic two-test suite in a temporary directory rather than
# the real one: that keeps the evidence about the runner's mechanics separate
# from whatever the real suite happens to contain today.

# A throwaway suite whose outcomes are known because this function wrote them.
qa_core_fixture <- function(dir, file_error = FALSE) {
  writeLines(
    c(
      "test_that(\"OQ-XX-001 | a passing case | REQ-XX-001\", {",
      "  qa_step(\"two is two\", 2L, 2L)",
      "})",
      "",
      "test_that(\"OQ-XX-002 | a failing case | REQ-XX-002\", {",
      "  qa_step(\"deliberate mismatch\", 5L, 4L)",
      "})"
    ),
    file.path(dir, "test-OQ-XX-basic.R")
  )
  if (file_error) {
    writeLines(
      c(
        "stop(\"deliberate top-level failure\")",
        "",
        "test_that(\"OQ-XX-003 | never reached | REQ-XX-003\", {",
        "  qa_step(\"unreachable\", 1L, 1L)",
        "})"
      ),
      file.path(dir, "test-OQ-XX-broken.R")
    )
  }
  file.copy(
    file.path(qa_suite_root(), "tests", "helper-00-qa.R"),
    file.path(dir, "helper-00-qa.R")
  )
  dir
}

qa_core_run <- function(dir) {
  withr::with_envvar(
    c(TESTTHAT_PARALLEL = "FALSE"),
    testthat::test_dir(
      dir,
      reporter = "silent", stop_on_failure = FALSE, stop_on_warning = FALSE,
      package = "DTAtools", load_package = "none"
    )
  )
}

test_that("OQ-CORE-001 | the evidence bundle contains every required file | REQ-CORE-001", {
  out <- qa_tempdir()
  bundle <- run_qualification(
    out,
    stages = character(0), scale = "quick", formats = "md", quiet = TRUE
  )

  expected <- c(
    "SUMMARY.txt", "run.log",
    "report/qualification-report.md",
    "results/results.json", "results/tests.csv", "results/expectations.csv",
    "results/traceability.csv", "results/requirements.csv",
    "results/coverage.csv", "results/deviations.csv",
    "results/meta_checks.csv", "results/environment.json",
    "results/sessioninfo.txt"
  )
  present <- file.exists(file.path(bundle$bundle_dir, expected))
  qa_step(
    "every required bundle file is written",
    expected, expected[present]
  )

  manifest <- file.path(bundle$bundle_dir, "SHA256SUMS")
  if (!file.exists(manifest)) manifest <- file.path(bundle$bundle_dir, "MD5SUMS")
  qa_check("a hash manifest is written", file.exists(manifest))

  # The manifest is worthless if it does not actually cover the evidence, so
  # the covered set is compared against the files on disk rather than counted.
  listed <- sub("^[0-9a-f]+  ", "", readLines(manifest))
  on_disk <- setdiff(
    list.files(bundle$bundle_dir, recursive = TRUE),
    basename(manifest)
  )
  qa_step(
    "the hash manifest covers every other file in the bundle",
    sort(on_disk), sort(listed)
  )

  # And the hashes must be of the files as they stand, not of anything else:
  # every one of them, the run log among them.
  recorded <- sub("  .*$", "", readLines(manifest))
  actual <- vapply(file.path(bundle$bundle_dir, listed), qa_hash_file, character(1), USE.NAMES = FALSE)
  qa_step("every recorded hash matches its file", character(0), listed[actual != recorded])
})

test_that("OQ-CORE-002 | an existing evidence bundle is never overwritten | REQ-CORE-002", {
  out <- qa_tempdir()
  first <- run_qualification(
    out,
    stages = character(0), scale = "quick", formats = "md", quiet = TRUE
  )
  marker <- file.path(first$bundle_dir, "results", "results.json")
  before <- qa_hash_file(marker)

  # A run id carries the time to the second, so two ordinary runs never
  # collide. Forcing the collision means occupying the directory the next run
  # will want: the ids for the next few seconds are claimed in advance, which
  # makes the collision certain rather than a race.
  claimed <- setdiff(qual_run_id(time = Sys.time() + seq(0, 20)), basename(first$bundle_dir))
  for (id in claimed) {
    dir.create(file.path(out, id), showWarnings = FALSE, recursive = TRUE)
  }
  err <- tryCatch(
    run_qualification(
      out,
      stages = character(0), scale = "quick", formats = "md", quiet = TRUE
    ),
    error = function(e) e
  )
  qa_check(
    "a run whose bundle directory already exists aborts, saying so",
    inherits(err, "error") && grepl("already exists", conditionMessage(err), fixed = TRUE)
  )
  qa_step(
    "nothing is written into the occupied directory",
    character(0), list.files(file.path(out, claimed), recursive = TRUE, all.files = TRUE)
  )
  qa_step(
    "the first run's results are untouched",
    before, qa_hash_file(marker)
  )
})

test_that("OQ-CORE-003 | a step records its expected and observed values with a source line | REQ-CORE-003", {
  dir <- qa_core_fixture(qa_tempdir())
  results <- qa_core_run(dir)
  exps <- qual_expectations_df(results, "OQ")

  passing <- exps[exps$tc_id == "OQ-XX-001", , drop = FALSE]
  qa_step(
    "a passing step is recorded with its expected and observed values",
    "two is two | expected: 2 | actual: 2",
    passing$message[[1]]
  )
  failing <- exps[exps$tc_id == "OQ-XX-002", , drop = FALSE]
  qa_step(
    "a failing step is recorded with its expected and observed values",
    "deliberate mismatch | expected: 5 | actual: 4",
    failing$message[[1]]
  )
  qa_step(
    "the step is anchored to the test file that called it",
    "test-OQ-XX-basic.R", failing$file[[1]]
  )
  # The fixture puts the failing qa_step() on line 6. The line that must be
  # recorded is that one, not a line inside qa_step() itself: a reviewer
  # following the evidence has to land on the check, not on the helper every
  # check in the suite goes through.
  qa_step(
    "the step is anchored to the calling line, not to the helper",
    6L, as.integer(failing$line[[1]])
  )
})

test_that("OQ-CORE-004 | the verdict is FAIL whenever any evidence says so | REQ-CORE-004", {
  clean <- data.frame(status = c("pass", "pass"), stringsAsFactors = FALSE)
  meta_ok <- data.frame(ok = TRUE, stringsAsFactors = FALSE)
  dev_ok <- data.frame(state = "open", status_run = "reproduced", stringsAsFactors = FALSE)

  qa_step(
    "all evidence clean gives PASS",
    "PASS", qual_verdict(clean, meta_ok, dev_ok, FALSE)
  )
  qa_step(
    "a skipped test is reported, not hidden",
    "PASS WITH NOT-EXECUTED TESTS",
    qual_verdict(
      data.frame(status = c("pass", "skip"), stringsAsFactors = FALSE),
      meta_ok, dev_ok, FALSE
    )
  )
  qa_step(
    "a failing test gives FAIL",
    "FAIL",
    qual_verdict(
      data.frame(status = c("pass", "fail"), stringsAsFactors = FALSE),
      meta_ok, dev_ok, FALSE
    )
  )
  # REQ-CORE-004 says "fails or errors": a case that throws and a stage that
  # could not run at all are not statuses the first step above tries.
  qa_step(
    "a test case that raised an error gives FAIL",
    "FAIL",
    qual_verdict(
      data.frame(status = c("pass", "error"), stringsAsFactors = FALSE),
      meta_ok, dev_ok, FALSE
    )
  )
  qa_step(
    "a file that failed outside any test case gives FAIL",
    "FAIL",
    qual_verdict(
      data.frame(status = c("pass", "file_error"), stringsAsFactors = FALSE),
      meta_ok, dev_ok, FALSE
    )
  )
  qa_step(
    "a failing meta check gives FAIL even when every test passed",
    "FAIL",
    qual_verdict(clean, data.frame(ok = FALSE), dev_ok, FALSE)
  )
  qa_step(
    "a deviation that stopped reproducing gives FAIL",
    "FAIL",
    qual_verdict(clean, meta_ok, data.frame(state = "open", status_run = "not_reproduced"), FALSE)
  )
  qa_step(
    "a filtered run is marked partial",
    "PASS (PARTIAL)", qual_verdict(clean, meta_ok, dev_ok, TRUE)
  )

  # An open deviation whose binding never ran has not been shown to reproduce,
  # which is the fourth acceptance criterion of the Validation Plan.
  unrun <- qual_deviation_status(
    data.frame(id = c("DEV-901", "DEV-902", "DEV-903"), status = c("open", "pending", "closed")),
    qual_expectations_df(NULL, "OQ")
  )
  qa_step(
    "the run result of each register entry carries its register status",
    c("open", "pending", "closed"), unrun$state
  )
  qa_step(
    "an open deviation whose binding did not run fails a run of the whole suite",
    "FAIL", qual_verdict(clean, meta_ok, unrun, FALSE)
  )
  qa_step(
    "a partial run, which may have excluded the binding, is not failed by it",
    "PASS (PARTIAL)", qual_verdict(clean, meta_ok, unrun, TRUE)
  )
  qa_step(
    "a pending or closed entry whose binding did not run fails nothing",
    "PASS", qual_verdict(clean, meta_ok, unrun[unrun$state != "open", ], FALSE)
  )

  # A failure must stop neither the steps of its case nor the cases after it,
  # or a run would report only its first defect.
  dir <- qa_core_fixture(qa_tempdir())
  writeLines(
    c(
      "test_that(\"OQ-XX-007 | a step after a failing one | REQ-XX-002\", {",
      "  qa_step(\"deliberate mismatch\", 5L, 4L)",
      "  qa_step(\"the step after it\", 1L, 1L)",
      "})",
      "",
      "test_that(\"OQ-XX-008 | a case after the failing one | REQ-XX-001\", {",
      "  qa_step(\"one is one\", 1L, 1L)",
      "})"
    ),
    file.path(dir, "test-OQ-XX-order.R")
  )
  results <- qa_core_run(dir)
  tests <- qual_tests_df(results, "OQ")
  exps <- qual_expectations_df(results, "OQ")
  qa_step(
    "a failing case does not stop the ones after it",
    c("OQ-XX-001", "OQ-XX-002", "OQ-XX-007", "OQ-XX-008"), sort(tests$tc_id)
  )
  qa_step(
    "nor does a failing step the steps after it",
    c("failure", "success"), exps$type[exps$tc_id == "OQ-XX-007"]
  )
  qa_step(
    "the failing case is recorded as failed",
    "fail", tests$status[tests$tc_id == "OQ-XX-002"]
  )
})

test_that("OQ-CORE-005 | a file that errors outside a test case is reported, not silently dropped | REQ-CORE-005", {
  dir <- qa_core_fixture(qa_tempdir(), file_error = TRUE)
  results <- qa_core_run(dir)
  tests <- qual_tests_df(results, "OQ")

  qa_check(
    "the broken file is recorded as a file-level failure",
    "file_error" %in% tests$status
  )
  qa_step(
    "the file-level failure names the file it came from",
    "test-OQ-XX-broken.R",
    tests$tc_id[tests$status == "file_error"][[1]]
  )

  # The case declared below the error never ran. Static discovery is what
  # notices, and the meta check is what turns that into a failure.
  discovered <- qual_discover_tests(dir)
  qa_step(
    "static discovery finds the case the broken file never reached",
    "OQ-XX-003",
    setdiff(discovered$tc_id[discovered$ok], tests$tc_id)
  )
  meta <- qual_meta_checks(
    req_df = qualification_requirements()[0, ],
    dev_df = data.frame(id = character(0), status = character(0)),
    lim_df = data.frame(id = character(0)),
    disc_df = discovered, tests_df = tests,
    exp_df = qual_expectations_df(results, "OQ"),
    api = character(0), index = list(), tests_dir = dir, stages_run = "OQ"
  )
  qa_step(
    "the unreached case fails the completeness check",
    FALSE, meta$ok[meta$check_id == "M10"]
  )
  # Without the meta checks too: the broken file alone is enough.
  qa_step(
    "the run's own results give FAIL",
    "FAIL",
    qual_verdict(
      tests, data.frame(ok = TRUE),
      data.frame(state = character(0), status_run = character(0)), FALSE
    )
  )
})

test_that("OQ-CORE-006 | a registered deviation is reported as reproduced while it still occurs | REQ-CORE-006", {
  # The mechanism is exercised against a fixture register holding two
  # synthetic open entries, so the test never depends on a real defect staying
  # open. The nested run reads the register named by the `root` option.
  fixture_root <- qa_tempdir()
  writeLines(
    c(
      "deviations:",
      "  - id: DEV-901",
      "    status: open",
      "  - id: DEV-902",
      "    status: open"
    ),
    file.path(fixture_root, "deviations.yaml")
  )
  dir <- qa_core_fixture(qa_tempdir())
  writeLines(
    c(
      "test_that(\"OQ-XX-004 | a reproduced deviation | REQ-XX-004\", {",
      "  qa_known_deviation(\"DEV-901\", TRUE)",
      "})",
      "",
      "test_that(\"OQ-XX-005 | a deviation that no longer reproduces | REQ-XX-005\", {",
      "  qa_known_deviation(\"DEV-902\", FALSE)",
      "})"
    ),
    file.path(dir, "test-OQ-XX-deviation.R")
  )
  results <- withr::with_options(
    list(DTAtools.qualification = utils::modifyList(qa_config(), list(root = fixture_root))),
    qa_core_run(dir)
  )
  exps <- qual_expectations_df(results, "OQ")

  qa_step(
    "a deviation whose condition holds is recorded as reproduced",
    c(type = "success", reproduced = TRUE),
    c(
      type = exps$type[exps$tc_id == "OQ-XX-004"][[1]],
      reproduced = grepl("DEV-901 reproduced", exps$message[exps$tc_id == "OQ-XX-004"][[1]], fixed = TRUE)
    )
  )
  qa_step(
    "a deviation whose condition no longer holds is recorded as a failure",
    c(type = "failure", names_it = TRUE),
    c(
      type = exps$type[exps$tc_id == "OQ-XX-005"][[1]],
      names_it = grepl("DEV-902 no longer reproduces", exps$message[exps$tc_id == "OQ-XX-005"][[1]], fixed = TRUE)
    )
  )

  # What the verdict and the report read of those two expectations.
  held <- qual_deviation_status(
    data.frame(id = c("DEV-901", "DEV-902"), status = c("open", "open")), exps
  )
  qa_step(
    "the register entries are reported as reproduced and not reproduced",
    c("reproduced", "not_reproduced"), held$status_run
  )

  # And the other half of the contract: an unregistered id is a mistake in the
  # test, not a silent pass.
  err <- tryCatch(qa_known_deviation("DEV-999", TRUE), error = function(e) e)
  qa_check(
    "an unregistered deviation id aborts, saying it is not open",
    inherits(err, "error") && grepl("is not an open deviation", conditionMessage(err), fixed = TRUE)
  )
})

test_that("OQ-CORE-007 | the requirements load completely or not at all | REQ-CORE-007", {
  reqs <- qualification_requirements()
  qa_check("requirements are returned", nrow(reqs) > 0)
  qa_step(
    "every requirement carries the columns the report needs",
    c("id", "area", "text", "risk", "category", "covers"),
    intersect(c("id", "area", "text", "risk", "category", "covers"), names(reqs))
  )
  # The expected set is read out of the shipped files by an independent means --
  # a regex over their text rather than the YAML loader under test -- so that a
  # loader which silently drops entries is caught, and so that adding a
  # requirement does not require editing a number here. The floor in
  # _index.yaml is what stops an area being emptied.
  files <- list.files(
    file.path(qa_suite_root(), "requirements"), "^REQ-.*[.]yaml$",
    full.names = TRUE
  )
  declared <- unlist(lapply(files, function(file) {
    sub("^[[:space:]]*- id:[[:space:]]*", "", grep(
      "^[[:space:]]*- id:[[:space:]]*REQ-[A-Z]+-[0-9]{3}[[:space:]]*$",
      readLines(file, warn = FALSE),
      value = TRUE
    ))
  }))
  qa_check("the shipped files declare requirements at all", length(declared) > 0)
  qa_step(
    "every requirement the files declare is returned, and no other",
    sort(declared, method = "radix"), sort(reqs$id, method = "radix")
  )
  qa_check(
    "every requirement names at least one exported symbol",
    all(lengths(reqs$covers) > 0)
  )

  # A malformed requirement file must stop the run rather than shrink the set
  # it reports on: a silently truncated requirement list would report full
  # coverage of a subset.
  # One fault per fixture, so that each check is the only one that can refuse.
  complete <- c(
    text = "    text: complete", risk = "    risk: low",
    category = "    category: functional", covers = "    covers: [check]"
  )
  read_with <- function(lines) {
    dir <- qa_tempdir()
    dir.create(file.path(dir, "requirements"))
    writeLines(
      c("area: BAD", "title: Broken", "requirements:", "  - id: REQ-BAD-001", lines),
      file.path(dir, "requirements", "REQ-BAD.yaml")
    )
    tryCatch(qual_requirements_df(dir), error = function(e) e)
  }
  qa_step("control: the complete fixture is read", "REQ-BAD-001", read_with(complete)$id)
  refusals <- c(
    text = "text is empty", risk = "risk must be one of",
    category = "category is not one of the permitted values",
    covers = "covers must name at least one exported symbol"
  )
  for (field in names(refusals)) {
    err <- read_with(complete[names(complete) != field])
    said <- if (inherits(err, "error")) gsub("[[:space:]]+", " ", cli::ansi_strip(conditionMessage(err))) else ""
    qa_check(
      sprintf("a requirement missing its %s aborts the read, naming that fault", field),
      grepl("do not satisfy their schema", said, fixed = TRUE) && grepl(refusals[[field]], said, fixed = TRUE)
    )
  }

  # What the files hold is quoted in the abort, never read as markup.
  quoted <- qa_tempdir()
  dir.create(file.path(quoted, "requirements"))
  writeLines(
    c("area: BAD", "title: Quoted", "requirements:", "  - id: \"REQ-{1+1}\""),
    file.path(quoted, "requirements", "REQ-BAD.yaml")
  )
  said <- tryCatch(qual_requirements_df(quoted), error = conditionMessage)
  qa_check(
    "the abort names the id as the file writes it",
    grepl("REQ-BAD.yaml [REQ-{1+1}]", said, fixed = TRUE)
  )
})

test_that("OQ-CORE-008 | no expected value in this suite comes from a snapshot | REQ-CORE-008", {
  tests_dir <- file.path(qa_suite_root(), "tests")
  qa_step(
    "the suite contains no snapshot expectations",
    character(0), qual_find_snapshot_calls(tests_dir)
  )

  # The check has to be able to see one, or it proves nothing.
  planted <- qa_tempdir()
  writeLines(
    c("test_that(\"x\", {", "  expect_snapshot(print(1))", "})"),
    file.path(planted, "test-planted.R")
  )
  qa_step(
    "the check detects a snapshot expectation when one is there",
    1L, length(qual_find_snapshot_calls(planted))
  )

  # And it must not be fooled by a mention. This very file names the forbidden
  # function in prose and in a string; a text search would report the check
  # that enforces the rule as the first thing violating it.
  mention <- qa_tempdir()
  writeLines(
    c("# expect_snapshot is what this file must not call.", "x <- \"expect_snapshot\""),
    file.path(mention, "test-mention.R")
  )
  qa_step(
    "a mention in a comment or a string is not a violation",
    character(0), qual_find_snapshot_calls(mention)
  )
})

test_that("OQ-CORE-009 | developer evidence is reported by name, and says it does not gate the verdict | REQ-CORE-009", {
  # Built directly rather than by running the developer suite: that suite takes
  # tens of minutes, and what is being qualified here is how its result is
  # reported, not the result itself.
  failures <- data.frame(
    file = c("test-thing.R", "test-other.R"),
    test = c("a thing holds", "another thing holds"),
    type = c("failure", "error"),
    message = c("expected 1 got 2", "could not find function 'nope'"),
    stringsAsFactors = FALSE
  )
  summary <- list(
    path = "/some/library/DTAtools/tests/testthat",
    n_tests = 1897L, passed = 8911L, failed = 2L, errors = 1L, skipped = 1L
  )

  with_failures <- qual_report_unit(
    list(unit_tests = list(run = TRUE, reason = NA_character_, summary = summary, failures = failures))
  )
  text <- paste(with_failures, collapse = "
")

  qa_step(
    "every failing developer test is named in the report",
    c(TRUE, TRUE),
    c(grepl("test-thing.R", text, fixed = TRUE), grepl("test-other.R", text, fixed = TRUE))
  )
  qa_step(
    "with the assertion that failed, not only the file",
    c(TRUE, TRUE),
    c(grepl("a thing holds", text, fixed = TRUE), grepl("expected 1 got 2", text, fixed = TRUE))
  )
  # The reviewer has to be able to tell, from the document alone, that a
  # failure here is not a failure of the qualification. Leaving that to be
  # inferred invites the opposite reading of a report a quality unit signs.
  qa_step(
    "and the report states that these do not contribute to the verdict",
    TRUE,
    grepl("not because they change the verdict", text, fixed = TRUE)
  )
  # REQ-CORE-010 fails a run whose evidence is incomplete, this file included.
  said <- gsub("[[:space:]]+", " ", text)
  qa_step(
    "the one thing here that does change it is a result file that cannot be written",
    c(results = TRUE, file = TRUE, nothing = FALSE),
    c(
      results = grepl("no result of a developer test changes the verdict", said, fixed = TRUE),
      file = grepl("Only a failure to write `results/unit-tests.csv` does", said, fixed = TRUE),
      nothing = grepl("nothing here contributes", said, fixed = TRUE)
    )
  )

  clean <- qual_report_unit(
    list(unit_tests = list(run = TRUE, reason = NA_character_, summary = summary, failures = NULL))
  )
  qa_step(
    "a suite that passed adds no failure list",
    FALSE,
    grepl("did not pass", paste(clean, collapse = "
"), fixed = TRUE)
  )

  not_run <- qual_report_unit(
    list(unit_tests = list(run = FALSE, reason = "the package was installed without its tests"))
  )
  qa_step(
    "and a suite that did not run reports why",
    TRUE,
    grepl("installed without its tests", paste(not_run, collapse = "
"), fixed = TRUE)
  )
})

test_that("OQ-CORE-010 | one unwritable evidence file does not cost the run its evidence, and forces a FAIL verdict recorded in the run, SUMMARY.txt and the report | REQ-CORE-010 | tags: white-box", {
  dir <- qa_tempdir()

  # testthat's own per-test frame carries a list column, which is exactly the
  # shape that a plain write.csv() refuses. The developer suite produces this
  # frame on every run that executes it, so the flattening is not a defensive
  # nicety -- without it the bundle write aborts after every stage has passed.
  awkward <- data.frame(file = "test-a.R", passed = 1L, stringsAsFactors = FALSE)
  awkward$result <- list(list(structure(list(), class = "expectation_success")))
  qa_check("a frame carrying a list column is a real case", is.list(awkward$result))

  written <- file.path(dir, "awkward.csv")
  qa_step("it is written rather than refused", TRUE, qual_write_evidence(awkward, written))
  qa_step("and reads back with its rows intact", 1L, nrow(utils::read.csv(written)))

  # The path that matters more: a write that cannot succeed must not take the
  # run down with it.
  unwritable <- file.path(dir, "no-such-directory", "deeper", "x.csv")
  outcome <- tryCatch(qual_write_evidence(awkward, unwritable), error = function(e) "aborted")
  qa_step("an impossible write reports failure rather than aborting", FALSE, outcome)
  qa_step("and leaves no file behind", FALSE, file.exists(unwritable))

  # The same frame reaches results.json, where the list column is worse than
  # awkward: the expectation objects it holds are conditions, and jsonlite has
  # no representation for one. The frame belongs in the CSV and not in the
  # JSON, so the machine-readable evidence carries the counts and the names
  # rather than the objects.
  unit <- list(
    run = TRUE, reason = NA_character_,
    summary = list(n_tests = 1L, passed = 1L, failed = 0L, errors = 0L, skipped = 0L, path = dir),
    failures = NULL,
    results = awkward
  )
  qa_check(
    "the raw frame is not serialisable, which is why it is dropped",
    inherits(tryCatch(jsonlite::toJSON(unit), error = function(e) e), "condition")
  )
  stripped <- qual_unit_tests_json(unit)
  qa_step("the per-test frame is dropped for the JSON", TRUE, is.null(stripped$results))
  qa_step(
    "while the counts a machine reader needs are kept",
    c(n_tests = 1L, passed = 1L, failed = 0L),
    c(
      n_tests = stripped$summary$n_tests,
      passed = stripped$summary$passed,
      failed = stripped$summary$failed
    )
  )
  qa_check(
    "and what is left serialises",
    !inherits(tryCatch(jsonlite::toJSON(stripped), error = function(e) e), "condition")
  )

  # The verdict-forcing side: a real evidence-write failure, injected by
  # mocking the write primitive rather than pointing at an impossible path,
  # so the run proceeds all the way through the stages (there are none here,
  # stages = character(0), which keeps this cheap) and into qual_write_bundle()
  # exactly as run_qualification() calls it.
  real_write_csv <- qual_write_csv
  testthat::local_mocked_bindings(
    qual_write_csv = function(x, path) {
      if (identical(basename(path), "meta_checks.csv")) {
        stop("disk full")
      }
      real_write_csv(x, path)
    }
  )

  out <- qa_tempdir()
  bundle <- run_qualification(
    out,
    stages = character(0), scale = "quick", formats = "md", quiet = TRUE
  )

  # stages = character(0) already makes this a partial run on its own account
  # (nothing was asked to run), so the verdict is "FAIL (PARTIAL)" here rather
  # than a bare "FAIL" -- either way it must start with FAIL, which is the
  # part the evidence-write failure is responsible for forcing.
  qa_check("the verdict is downgraded to FAIL even though every stage that ran passed", grepl("^FAIL", bundle$verdict))
  qa_step("the summary object carries the identical verdict", bundle$verdict, bundle$summary$verdict)
  qa_step("the file that could not be written is named in the run record", "meta_checks.csv", bundle$run$evidence_write_failures)
  qa_check(
    "and no file was left at the path that failed to write",
    !file.exists(file.path(bundle$bundle_dir, "results", "meta_checks.csv"))
  )

  run_json <- jsonlite::read_json(file.path(bundle$bundle_dir, "results", "run.json"))
  qa_step(
    "the JSON run record on disk also names it, not just the in-memory result",
    "meta_checks.csv", unlist(run_json$evidence_write_failures)
  )

  summary_txt <- readLines(file.path(bundle$bundle_dir, "SUMMARY.txt"))
  qa_check(
    "SUMMARY.txt states the bundle is incomplete",
    any(grepl("EVIDENCE BUNDLE INCOMPLETE", summary_txt, fixed = TRUE))
  )

  report_md <- readLines(file.path(bundle$bundle_dir, "report", "qualification-report.md"))
  qa_check(
    "and the rendered report states it too",
    any(grepl("Evidence bundle incomplete", report_md, fixed = TRUE))
  )

  results_json <- jsonlite::read_json(file.path(bundle$bundle_dir, "results", "results.json"))
  qa_step(
    "results.json, the machine-readable record, carries the same verdict and names the file",
    list(verdict = bundle$verdict, failures = "meta_checks.csv"),
    list(
      verdict = results_json$summary$verdict,
      failures = unlist(results_json$run$evidence_write_failures)
    )
  )
})

test_that("OQ-CORE-011 | a requirement a live deviation affects is reported as verified with deviation, and named | REQ-CORE-011 | tags: white-box", {
  # Four requirements, one test case each, and a register of two deviations.
  # Every expected status below is read off REQ-CORE-011, not off the runner.
  req_df <- data.frame(
    id = c("REQ-X-001", "REQ-X-002", "REQ-X-003", "REQ-X-004"),
    area = "X", risk = "high", stringsAsFactors = FALSE
  )
  disc_df <- data.frame(
    tc_id = c("OQ-X-001", "OQ-X-002", "OQ-X-003", "OQ-X-004"),
    req_ids = c("REQ-X-001", "REQ-X-002", "REQ-X-003", "REQ-X-004"),
    stage = "OQ", stringsAsFactors = FALSE
  )
  tests_df <- data.frame(
    tc_id = c("OQ-X-001", "OQ-X-002", "OQ-X-003", "OQ-X-004"),
    status = c("pass", "pass", "pass", "fail"), stringsAsFactors = FALSE
  )
  dev_df <- data.frame(
    id = c("DEV-901", "DEV-902"),
    status = c("open", "closed"),
    affects = c("REQ-X-002 REQ-X-004", "REQ-X-003"),
    stringsAsFactors = FALSE
  )

  trace <- qual_traceability(req_df, disc_df, tests_df, "OQ", dev_df)
  req <- attr(trace, "requirements")
  qa_step(
    "no deviation: verified; open deviation: verified with deviation; closed only: verified; failing: failed",
    c("verified", "verified_with_deviation", "verified", "failed"),
    req$status
  )
  qa_step(
    "each requirement names the deviations not yet closed against it, and only those",
    c("", "DEV-901", "", "DEV-901"),
    req$deviations
  )

  # The report's matrix is what a reviewer signs from, so the names must reach it.
  x <- list(requirements = data.frame(id = req_df$id, text = "a statement", stringsAsFactors = FALSE))
  matrix <- qual_report_trace_table(x, req)
  qa_step(
    "the traceability matrix in the report carries the status and the deviation",
    list(status = "verified_with_deviation", deviations = "DEV-901"),
    list(status = matrix$Status[[2]], deviations = matrix$Deviations[[2]])
  )

  # A pending deviation is still a live defect: only `closed` releases it.
  dev_df$status[[1]] <- "pending"
  pending <- attr(qual_traceability(req_df, disc_df, tests_df, "OQ", dev_df), "requirements")
  qa_step("a pending deviation counts as live", "verified_with_deviation", pending$status[[2]])
})

# A synthetic tests directory whose files are named so that anchored filters
# have something to tell apart. Each file holds one case with its own id, so
# which cases ran identifies which files were selected.
qa_core_filter_fixture <- function(dir) {
  files <- c(
    "OQ-A-demo" = "OQ-XX-001", "OQ-B" = "OQ-XX-002",
    "OQ-B-demo" = "OQ-XX-003", "OQ-C-OQ-A-late" = "OQ-XX-004"
  )
  for (nm in names(files)) {
    writeLines(
      c(
        sprintf("test_that(\"%s | a passing case | REQ-XX-001\", {", files[[nm]]),
        "  qa_step(\"two is two\", 2L, 2L)",
        "})"
      ),
      file.path(dir, paste0("test-", nm, ".R"))
    )
  }
  file.copy(
    file.path(qa_suite_root(), "tests", "helper-00-qa.R"),
    file.path(dir, "helper-00-qa.R")
  )
  dir
}

test_that("OQ-CORE-012 | the run filter is a regular expression matched against the whole test name | REQ-CORE-012 | tags: white-box", {
  dir <- qa_core_filter_fixture(qa_tempdir())
  ran <- function(filter) {
    sort(qual_tests_df(qual_run_stage("OQ", dir, filter), "OQ")$tc_id)
  }

  qa_step(
    "no filter runs every file",
    c("OQ-XX-001", "OQ-XX-002", "OQ-XX-003", "OQ-XX-004"), ran(NULL)
  )
  qa_step(
    "a start anchor selects only names that begin with the pattern",
    "OQ-XX-001", ran("^OQ-A")
  )
  qa_step(
    "an end anchor selects only the name that ends with the pattern, not the longer one",
    "OQ-XX-002", ran("OQ-B$")
  )
  qa_step(
    "an unanchored pattern selects every name containing it",
    c("OQ-XX-001", "OQ-XX-004"), ran("OQ-A")
  )
  qa_step(
    "an alternation is a regular expression, not a literal",
    c("OQ-XX-001", "OQ-XX-002"), ran("^OQ-A-demo$|^OQ-B$")
  )
})

test_that("OQ-CORE-013 | a filter that matches no test file in any stage aborts the run | REQ-CORE-013", {
  out <- qa_tempdir()
  err <- tryCatch(
    run_qualification(
      out,
      stages = "OQ", scale = "quick", formats = "md", quiet = TRUE,
      filter = "^NO-SUCH-TEST-FILE$"
    ),
    error = function(e) e
  )
  qa_check("the run aborts instead of returning a verdict", inherits(err, "error"))
  qa_check(
    "and the message names the filter that matched nothing",
    inherits(err, "condition") && grepl("^NO-SUCH-TEST-FILE$", conditionMessage(err), fixed = TRUE)
  )
  qa_step("and no evidence bundle is left in the output directory", 0L, length(list.files(out)))
})

test_that("OQ-CORE-014 | a run in which no test case passed is NOT EXECUTED, never a PASS | REQ-CORE-014 | tags: white-box", {
  meta_ok <- data.frame(ok = TRUE, stringsAsFactors = FALSE)
  dev_ok <- data.frame(status_run = "reproduced", stringsAsFactors = FALSE)

  qa_step(
    "no test case at all gives NOT EXECUTED, partial or not",
    c("NOT EXECUTED", "NOT EXECUTED"),
    c(
      qual_verdict(qual_tests_empty(), meta_ok, dev_ok, TRUE),
      qual_verdict(qual_tests_empty(), meta_ok, dev_ok, FALSE)
    )
  )
  qa_step(
    "a run in which every case was skipped is NOT EXECUTED too",
    "NOT EXECUTED",
    qual_verdict(data.frame(status = c("skip", "skip"), stringsAsFactors = FALSE), meta_ok, dev_ok, FALSE)
  )
  qa_step(
    "a failing meta check still outranks it",
    "FAIL (PARTIAL)",
    qual_verdict(qual_tests_empty(), data.frame(ok = FALSE), dev_ok, TRUE)
  )
  qa_step(
    "one case that passed, and one skipped, is a PASS that says so",
    "PASS WITH NOT-EXECUTED TESTS",
    qual_verdict(data.frame(status = c("pass", "skip"), stringsAsFactors = FALSE), meta_ok, dev_ok, FALSE)
  )

  # The real run, end to end: nothing was executed, so nothing may read as a pass.
  bundle <- run_qualification(
    qa_tempdir(),
    stages = character(0), scale = "quick", formats = "md", quiet = TRUE
  )
  qa_step("a run of no stage ends NOT EXECUTED", "NOT EXECUTED", bundle$verdict)
  summary_lines <- readLines(file.path(bundle$bundle_dir, "SUMMARY.txt"))
  qa_check(
    "SUMMARY.txt carries that verdict",
    any(grepl("^Verdict +: NOT EXECUTED$", summary_lines))
  )
})

test_that("OQ-CORE-015 | the report names the hash manifest and quotes the command that verifies it | REQ-CORE-015", {
  bundle <- run_qualification(
    qa_tempdir(),
    stages = character(0), scale = "quick", formats = "md", quiet = TRUE
  )
  # Which manifest and tool follow from whether this R offers SHA-256.
  has_sha256 <- "sha256sum" %in% getNamespaceExports("tools")
  manifest <- if (has_sha256) "SHA256SUMS" else "MD5SUMS"
  tool <- if (has_sha256) "sha256sum" else "md5sum"
  report <- readLines(file.path(bundle$bundle_dir, "report", "qualification-report.md"))

  qa_check("that manifest is in the bundle", file.exists(file.path(bundle$bundle_dir, manifest)))
  qa_step(
    "the report quotes the command with the manifest as its argument",
    sprintf("Verify with `%s -c %s` from the bundle directory.", tool, manifest),
    report[startsWith(report, "Verify with")]
  )
  qa_check(
    "and names the manifest where it says what the manifest covers",
    any(startsWith(report, sprintf("`%s` lists every file in this evidence bundle", manifest)))
  )
})

test_that("OQ-CORE-016 | the scale generator's clean rows satisfy its own specification up to the largest tier | REQ-CORE-016", {
  # No row of a 1e7-row file is generated here: each case builds only the last
  # two rows of that tier's largest table, with no defect injected into them.
  # They are clean by construction, so the specification the generator ships
  # with allows no column-specification error on them, whatever the row number.
  largest <- vapply(
    c("quick", "standard", "full"),
    function(tier) max(qa_tier_rows(tier)),
    numeric(1)
  )
  for (tier in names(largest)) {
    n <- largest[[tier]]
    frame <- qa_frame(2L, plan = list(), offset = n - 2, n_total = n)
    path <- qa_write_csv(frame, file.path(qa_tempdir(), "tail.csv"))
    checked <- check(qa_dta(path, qa_specs()), persist = FALSE, quiet = TRUE)
    qa_step(
      sprintf("the last two rows of the %s tier have no column-specification error", tier),
      0L, as.integer(validation_status(checked)$n_columnspec_errors)
    )
    qa_step(
      sprintf("their subject ids differ at the %s tier", tier),
      2L, length(unique(frame$SUBJID))
    )
  }
})

test_that("OQ-CORE-017 | a requirement is verified only when every case tracing to it passed | REQ-CORE-017 | tags: white-box", {
  # One requirement per shape of evidence. A case that is discovered but absent
  # from the results (OQ-X-004, OQ-X-009, OQ-X-010) was not run at all.
  req_df <- data.frame(id = sprintf("REQ-X-%03d", 1:8), area = "X", risk = "high", stringsAsFactors = FALSE)
  disc_df <- data.frame(
    tc_id = sprintf("OQ-X-%03d", 1:14),
    req_ids = sprintf("REQ-X-%03d", c(1, 1, 2, 2, 3, 4, 4, 5, 5, 7, 6, 6, 8, 8)),
    stage = "OQ", stringsAsFactors = FALSE
  )
  ran <- c(1, 2, 3, 5, 6, 7, 8, 11, 12, 13, 14)
  tests_df <- data.frame(
    tc_id = sprintf("OQ-X-%03d", ran),
    status = c("pass", "skip", "pass", "skip", "pass", "pass", "skip", "fail", "skip", "pass", "skip"),
    stringsAsFactors = FALSE
  )
  dev_df <- data.frame(id = "DEV-901", status = "open", affects = "REQ-X-004 REQ-X-008", stringsAsFactors = FALSE)

  req <- attr(qual_traceability(req_df, disc_df, tests_df, "OQ", dev_df), "requirements")
  qa_step(
    "passed+skipped, passed+not run, skipped, all passed, skipped+not run, failed+skipped, not run, passed+skipped",
    c(
      "partially_verified", "partially_verified", "not_verified", "verified_with_deviation",
      "not_verified", "failed", "not_executed", "partially_verified"
    ),
    req$status
  )
  qa_step(
    "a partially verified requirement still names the deviation against it",
    "DEV-901", req$deviations[[8]]
  )
  x <- list(requirements = data.frame(id = req_df$id, text = "a statement", stringsAsFactors = FALSE))
  qa_step(
    "the matrix in the report carries the status",
    "partially_verified", qual_report_trace_table(x, req)$Status[[1]]
  )
})

test_that("OQ-CORE-018 | the traceability matrix names the documented limitations against each requirement | REQ-CORE-018 | tags: white-box", {
  req_df <- data.frame(id = c("REQ-X-001", "REQ-X-002", "REQ-X-003"), area = "X", risk = "high", stringsAsFactors = FALSE)
  disc_df <- data.frame(
    tc_id = c("OQ-X-001", "OQ-X-002", "OQ-X-003"), req_ids = req_df$id,
    stage = "OQ", stringsAsFactors = FALSE
  )
  tests_df <- data.frame(tc_id = disc_df$tc_id, status = c("pass", "skip", "pass"), stringsAsFactors = FALSE)
  lim_df <- data.frame(
    id = c("LIM-901", "LIM-902"), affects = c("REQ-X-001 REQ-X-002", "REQ-X-001"),
    stringsAsFactors = FALSE
  )

  req <- attr(qual_traceability(req_df, disc_df, tests_df, "OQ", lim_df = lim_df), "requirements")
  qa_step("each requirement names its limitations, and only those", c("LIM-901 LIM-902", "LIM-901", ""), req$limitations)
  qa_step("a limitation changes no status", c("verified", "not_verified", "verified"), req$status)
  x <- list(requirements = data.frame(id = req_df$id, text = "a statement", stringsAsFactors = FALSE))
  qa_step(
    "the matrix in the report carries them",
    "LIM-901 LIM-902", qual_report_trace_table(x, req)$Limitations[[1]]
  )

  # A real run of the shipped register: LIM-003 affects REQ-VAL-026, and LIM-004
  # and LIM-009 affect REQ-PERF-011, as the register states.
  bundle <- run_qualification(
    qa_tempdir(),
    stages = character(0), scale = "quick", formats = "md", quiet = TRUE
  )
  shipped <- attr(bundle$traceability, "requirements")
  qa_step(
    "a run puts the shipped register's limitations on the requirements they affect",
    c("LIM-003", "LIM-004 LIM-009"),
    shipped$limitations[match(c("REQ-VAL-026", "REQ-PERF-011"), shipped$req_id)]
  )
  report <- readLines(file.path(bundle$bundle_dir, "report", "qualification-report.md"))
  qa_check(
    "and the report's limitation table says which requirements each affects",
    any(grepl("^[|] LIM-003 [|].*REQ-VAL-026", report))
  )
})

test_that("OQ-CORE-034 | a filter that is no regular expression aborts before a bundle exists | REQ-CORE-012", {
  out <- qa_tempdir()
  err <- tryCatch(
    run_qualification(
      out,
      stages = "OQ", scale = "quick", formats = "md", quiet = TRUE,
      filter = "OQ-(VAL"
    ),
    error = conditionMessage
  )
  qa_check(
    "the abort says the filter is not a regular expression",
    grepl("is not a valid regular expression", err, fixed = TRUE)
  )
  qa_step("and nothing is left in the output directory", 0L, length(list.files(out)))
})

test_that("OQ-CORE-035 | the HTML and Word reports show recorded text as written | REQ-CORE-020", {
  qa_requires("rmarkdown")
  if (!rmarkdown::pandoc_available()) testthat::skip("dependency absent: pandoc")
  # Read by pandoc's default Markdown this would gain a superscript, two kinds of
  # dash, an ellipsis, curly quotes, a formula, and a backslash in the address.
  tester <- "x^2^ --no-manual a---b ... \"q\" [1] https://x.org/a_b"
  bundle <- run_qualification(
    qa_tempdir(),
    stages = character(0), scale = "quick", formats = c("md", "html", "docx"),
    tester = tester, quiet = TRUE
  )
  report <- file.path(bundle$bundle_dir, "report", "qualification-report")
  # pandoc wraps the HTML source, so the line breaks are not part of the text.
  page <- gsub("\\s+", " ", xml2::xml_text(xml2::read_html(paste0(report, ".html"))))
  qa_check("the HTML report shows the text", grepl(tester, page, fixed = TRUE))
  qa_check(
    "the Word report shows the text",
    tester %in% officer::docx_summary(officer::read_docx(paste0(report, ".docx")))$text
  )
})

test_that("OQ-CORE-036 | a skipped case is not counted as executed, and a warning no case expected is listed in the report and never stands for a failure | REQ-CORE-003 REQ-CORE-005 | tags: white-box", {
  dir <- qa_tempdir()
  writeLines(
    c(
      "test_that(\"OQ-XX-001 | passes | REQ-XX-001\", {",
      "  qa_step(\"one is one\", 1L, 1L)",
      "})",
      "test_that(\"OQ-XX-002 | passes and warns | REQ-XX-001\", {",
      "  warning(\"a planted warning\")",
      "  qa_step(\"two is two\", 2L, 2L)",
      "})",
      "test_that(\"OQ-XX-003 | skips | REQ-XX-001\", {",
      "  testthat::skip(\"a planted reason\")",
      "})",
      "test_that(\"OQ-XX-004 | warns and fails | REQ-XX-001\", {",
      "  warning(\"an earlier warning\")",
      "  qa_step(\"three is four\", 4L, 3L)",
      "})"
    ),
    file.path(dir, "test-OQ-XX-warn.R")
  )
  file.copy(
    file.path(qa_suite_root(), "tests", "helper-00-qa.R"),
    file.path(dir, "helper-00-qa.R")
  )
  results <- qa_core_run(dir)

  # The frame of a real run, carrying the results of those four cases.
  run <- run_qualification(
    qa_tempdir(),
    stages = character(0), scale = "quick", formats = "md", quiet = TRUE
  )
  run$tests <- qual_tests_df(results, "OQ")
  run$expectations <- qual_expectations_df(results, "OQ")

  summary <- readLines(qual_write_summary_txt(run, qa_tempdir()))
  qa_step(
    "four cases, one skipped: three executed, one not",
    "Test cases       : 3 executed, 2 passed, 1 failed, 0 errored, 1 not executed",
    grep("^Test cases", summary, value = TRUE)
  )

  report <- qual_report_md(run)
  from <- grep("^### 8.4 Warnings raised by test cases$", report)
  qa_step("the report has one section for warnings", 1L, length(from))
  section <- report[seq(from, grep("^## 9", report))]
  rows <- grep("^[|] OQ", section, value = TRUE)
  # The warning() calls stand on lines 5 and 12 of the file written above.
  qa_step("it has one row for each of the two warnings", 2L, length(rows))
  qa_step(
    "a row names the case, the file and line, and the warning",
    c(TRUE, TRUE),
    c(
      any(grepl("OQ-XX-002.*test-OQ-XX-warn.R:5 .*a planted warning", rows)),
      any(grepl("OQ-XX-004.*test-OQ-XX-warn.R:12 .*an earlier warning", rows))
    )
  )

  # The failing step stands on line 13.
  failures <- report[seq(grep("^### 8.2", report), grep("^### 8.3", report))]
  failures <- grep("^[|] OQ", failures, value = TRUE)
  qa_step("one case failed", 1L, length(failures))
  qa_step(
    "its evidence is the step that failed, not the warning before it",
    c(step = TRUE, warning = FALSE),
    c(
      step = any(grepl("OQ-XX-004.*test-OQ-XX-warn.R:13 .*three is four", failures)),
      warning = any(grepl("an earlier warning", failures, fixed = TRUE))
    )
  )
})

test_that("OQ-CORE-037 | a deviation register with an unknown status, a closing date that is missing or no date, an entry without one id or an unknown key aborts the read | REQ-CORE-007 | tags: white-box", {
  read_with <- function(...) {
    dir <- qa_tempdir()
    writeLines(c(...), file.path(dir, "deviations.yaml"))
    tryCatch(qual_deviations_df(dir), error = function(e) e)
  }
  good <- read_with(
    "deviations:",
    "  - {id: DEV-901, status: open}",
    "  - {id: DEV-902, status: closed, closed: 2026-01-02, resolution: repaired}",
    "limitations:",
    "  - {id: LIM-901, consequence: none}"
  )
  qa_step("control: a register within the schema is read", c("open", "closed"), good$deviations$status)
  qa_step("with how an entry was closed", c(NA, "repaired"), good$deviations$resolution)

  faults <- list(
    list("deviations: [{id: DEV-901, status: Open}]", "DEV-901: status must be open, pending or closed, not Open"),
    list("deviations: [{id: DEV-901}]", "DEV-901: status must be open, pending or closed, not absent"),
    list("deviations: [{id: DEV-901, status: closed}]", "DEV-901: the date closed belongs to"),
    list("deviations: [{id: DEV-901, status: open, closed: 2026-01-02}]", "DEV-901: the date closed belongs to"),
    list("deviations: [{id: DEV-901, status: open, imapct: high}]", "DEV-901: unknown key imapct"),
    list("deviations: [{id: DEV-901, status: closed, closed: soon}]", "DEV-901: closed must be a date YYYY-MM-DD, not 'soon'"),
    list("deviations: [{id: DEV-901, status: closed, closed: ''}]", "DEV-901: closed must be a date YYYY-MM-DD, not ''"),
    list("deviations: [{id: DEV-901, status: closed, closed: 2026-13-45}]", "DEV-901: closed must be a date YYYY-MM-DD, not '2026-13-45'"),
    list("deviations: [{status: open}]", "(no id): id is absent"),
    list("deviations: [{id: '', status: open}]", "(no id): id must be one text that is not blank, not ''"),
    list("deviations: [{id: ' ', status: open}]", "(no id): id must be one text that is not blank, not ' '"),
    list("deviations: [{id: .na, status: open}]", "(no id): id must be one text that is not blank, not 'NA'"),
    list("deviations: [{id: [DEV-901, DEV-902], status: open}]", "(no id): id must be one text that is not blank, not a list"),
    list("deviations: [{id: {a: DEV-901}, status: open}]", "(no id): id must be one text that is not blank, not a map"),
    list("limitations: [{id: ' '}]", "(no id): id must be one text that is not blank, not ' '"),
    list("limitations: [{id: LIM-901, status: open}]", "LIM-901: unknown key status"),
    # The top level: a section under another name would be read as an empty one.
    list("Limitations: [{id: LIM-901}]", "the register: unknown key Limitations"),
    list("Deviations: [{id: DEV-901, status: open}]", "the register: unknown key Deviations"),
    list("deviations_old: [{id: DEV-901, status: open}]", "the register: unknown key deviations_old"),
    list("- {id: DEV-901, status: open}", "the register must be a mapping"),
    list("# nothing but a comment", "the register must be a mapping")
  )
  for (fault in faults) {
    err <- read_with(fault[[1]])
    said <- if (inherits(err, "error")) gsub("[[:space:]]+", " ", cli::ansi_strip(conditionMessage(err))) else ""
    qa_check(paste("aborts, saying:", fault[[2]]), grepl(fault[[2]], said, fixed = TRUE))
  }
})
