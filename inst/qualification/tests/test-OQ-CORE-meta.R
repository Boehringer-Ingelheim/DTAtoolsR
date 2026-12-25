# The meta checks, each shown able to fail. REQ-CORE-019.
#
# The shipped suite satisfies all of them, so running it says nothing about
# whether a check can go red. Each case here writes a minimal one-area suite to
# disk, spoils exactly one thing, and reads it back with the runner's own
# loaders. Every expected detail is read off the fixture by hand.

qa_meta_files <- function() {
  list(
    "requirements/REQ-XX.yaml" = c(
      "area: XX",
      "title: Fixture",
      "requirements:",
      "  - {id: REQ-XX-001, text: one, risk: low, category: functional, covers: [alpha]}",
      "  - {id: REQ-XX-002, text: two, risk: low, category: functional, covers: [beta]}"
    ),
    "requirements/_api.yaml" = "exports: [alpha, beta]",
    "requirements/_index.yaml" = c(
      paste0("package_version: ", utils::packageVersion("DTAtools")),
      "areas: [{area: XX, min_tests: 2}]"
    ),
    "deviations.yaml" = c(
      "deviations: [{id: DEV-901, status: open}, {id: DEV-902, status: closed, closed: 2026-01-01}, {id: DEV-903, status: pending}]",
      "limitations: [{id: LIM-901}]"
    ),
    "tests/test-OQ-XX-a.R" = c(
      "test_that(\"OQ-XX-001 | first | REQ-XX-001\", {",
      "  qa_known_deviation(\"DEV-901\", TRUE)",
      "})",
      "test_that(\"OQ-XX-002 | second | REQ-XX-002 | tags: slow\", {",
      "})"
    )
  )
}

# The meta checks over that suite; `unreported` names cases without a result.
qa_meta <- function(files = qa_meta_files(), unreported = character(0),
                    stages_run = "OQ", performance = NULL, perf_floor = NULL,
                    filter = NULL) {
  root <- qa_tempdir()
  dir.create(file.path(root, "requirements"))
  dir.create(file.path(root, "tests"))
  for (path in names(files)) writeLines(files[[path]], file.path(root, path))
  tests_dir <- file.path(root, "tests")
  api <- qual_read_api(root)
  register <- qual_deviations_df(root)
  disc <- qual_discover_tests(tests_dir)
  qual_meta_checks(
    req_df = qual_requirements_df(root, api), dev_df = register$deviations,
    lim_df = register$limitations, disc_df = disc,
    tests_df = data.frame(tc_id = setdiff(disc$tc_id[disc$ok], unreported)),
    exp_df = NULL, api = api, index = qual_read_index(root),
    tests_dir = tests_dir, stages_run = stages_run,
    performance = performance, perf_floor = perf_floor, filter = filter
  )
}

qa_meta_red <- function(meta, id, detail) {
  qa_step(paste(id, "and no other check fails"), id, meta$check_id[!meta$ok])
  qa_step(
    paste(id, "names what violates it"),
    detail, meta$detail[meta$check_id == id]
  )
}

qa_meta_green <- function(description, meta) {
  qa_step(description, character(0), meta$check_id[!meta$ok])
}

# The fixture with one more case appended to its test file, on line 6.
qa_meta_case <- function(title, file = "tests/test-OQ-XX-a.R") {
  files <- qa_meta_files()
  files[[file]] <- c(files[[file]], sprintf("test_that(\"%s\", {", title), "})")
  files
}

test_that("OQ-CORE-019 | a suite that violates nothing passes all fourteen meta checks | REQ-CORE-019 | tags: white-box", {
  meta <- qa_meta()
  qa_step("the fourteen checks are evaluated", paste0("M", 1:14), meta$check_id)
  qa_step("none fails", character(0), meta$check_id[!meta$ok])
})

test_that("OQ-CORE-020 | M1 fails on a test title outside the grammar | REQ-CORE-019 | tags: white-box", {
  qa_meta_red(qa_meta(qa_meta_case("not a case title")), "M1", "test-OQ-XX-a.R:6")
})

test_that("OQ-CORE-021 | M2 fails on a repeated test case id and on an id filed under another stage or area | REQ-CORE-019 | tags: white-box", {
  qa_meta_red(
    qa_meta(qa_meta_case("OQ-XX-001 | again | REQ-XX-001")), "M2", "OQ-XX-001"
  )

  files <- qa_meta_files()
  files[["tests/test-OQ-XXL.R"]] <- c("test_that(\"OQ-XX-003 | area | REQ-XX-001\", {", "})")
  files[["tests/test-PQ-XX-a.R"]] <- c("test_that(\"OQ-XX-004 | stage | REQ-XX-001\", {", "})")
  qa_meta_red(
    qa_meta(files), "M2",
    "OQ-XX-003 in test-OQ-XXL.R, OQ-XX-004 in test-PQ-XX-a.R"
  )

  files <- qa_meta_files()
  files[["tests/test-OQ-XX.R"]] <- c("test_that(\"OQ-XX-003 | no topic | REQ-XX-001\", {", "})")
  meta <- qa_meta(files)
  qa_step("a file named after stage and area alone is in place", character(0), meta$check_id[!meta$ok])
})

test_that("OQ-CORE-022 | M3 fails on a test naming a requirement that does not exist | REQ-CORE-019 | tags: white-box", {
  files <- qa_meta_case("OQ-XX-003 | unknown | REQ-XX-001 REQ-XX-999")
  qa_meta_red(qa_meta(files), "M3", "REQ-XX-999")
})

test_that("OQ-CORE-023 | M4 fails on a requirement no test case names | REQ-CORE-019 | tags: white-box", {
  files <- qa_meta_files()
  files[["requirements/REQ-XX.yaml"]] <- c(
    files[["requirements/REQ-XX.yaml"]],
    "  - {id: REQ-XX-003, text: three, risk: low, category: functional, covers: [alpha]}"
  )
  qa_meta_red(qa_meta(files), "M4", "REQ-XX-003")
})

test_that("OQ-CORE-024 | M5 fails on an exported symbol no requirement covers | REQ-CORE-019 | tags: white-box", {
  files <- qa_meta_files()
  files[["requirements/_api.yaml"]] <- "exports: [alpha, beta, gamma]"
  qa_meta_red(qa_meta(files), "M5", "gamma")
})

test_that("OQ-CORE-025 | M6 fails on a covered symbol that is not exported | REQ-CORE-019 | tags: white-box", {
  files <- qa_meta_files()
  files[["requirements/_api.yaml"]] <- "exports: [alpha]"
  qa_meta_red(qa_meta(files), "M6", "beta")
})

test_that("OQ-CORE-026 | M7 fails on an open deviation that is only mentioned, not bound, or bound twice | REQ-CORE-019 | tags: white-box", {
  files <- qa_meta_files()
  files[["tests/test-OQ-XX-a.R"]][[2]] <- "  # qa_known_deviation(\"DEV-901\", TRUE)"
  qa_meta_red(qa_meta(files), "M7", "DEV-901 is bound 0 times")

  files <- qa_meta_files()
  files[["tests/test-OQ-XX-b.R"]] <- c(
    "test_that(\"OQ-XX-003 | a second binding | REQ-XX-001\", {",
    "  qa_known_deviation(\"DEV-901\", TRUE)",
    "})"
  )
  qa_meta_red(qa_meta(files), "M7", "DEV-901 is bound 2 times")
})

test_that("OQ-CORE-027 | M8 fails on a snapshot expectation anywhere in the suite | REQ-CORE-019 | tags: white-box", {
  files <- qa_meta_files()
  files[["tests/helper-planted.R"]] <- c(
    "planted <- function() {", "  expect_snapshot(1)", "  expect_snapshot_value(1)",
    "  expect_snapshot_file(\"x\")", "}"
  )
  qa_meta_red(qa_meta(files), "M8", "helper-planted.R:2,3,4")
})

test_that("OQ-CORE-028 | M9 fails on an id used by both a deviation and a limitation | REQ-CORE-019 | tags: white-box", {
  files <- qa_meta_files()
  files[["deviations.yaml"]][[2]] <- "limitations: [{id: DEV-901}]"
  qa_meta_red(qa_meta(files), "M9", "DEV-901")

  files <- qa_meta_files()
  files[["deviations.yaml"]][[1]] <-
    "deviations: [{id: DEV-901, status: open}, {id: DEV-901, status: closed, closed: 2026-01-01}]"
  qa_meta_red(qa_meta(files), "M9", "DEV-901")
})

test_that("OQ-CORE-029 | M10 fails on a selected test case that reported no result | REQ-CORE-019 | tags: white-box", {
  qa_meta_red(qa_meta(unreported = "OQ-XX-002"), "M10", "OQ-XX-002")
  qa_meta_red(qa_meta(unreported = "OQ-XX-002", filter = "XX-a"), "M10", "OQ-XX-002")
  qa_meta_green(
    "a case of a stage that did not run owes no result",
    qa_meta(unreported = "OQ-XX-002", stages_run = "IQ")
  )
  qa_meta_green(
    "a case the filter left out owes no result",
    qa_meta(unreported = "OQ-XX-002", filter = "XX-b")
  )
})

test_that("OQ-CORE-030 | M11 fails on an area below its minimum number of test cases | REQ-CORE-019 | tags: white-box", {
  files <- qa_meta_files()
  files[["requirements/_index.yaml"]][[2]] <- "areas: [{area: XX, min_tests: 3}]"
  qa_meta_red(qa_meta(files), "M11", "XX has 2 of 3")

  files[["requirements/_index.yaml"]][[2]] <-
    "areas: [{area: XX, min_tests: 2}, {area: YY, min_tests: 1}]"
  qa_meta_red(qa_meta(files), "M11", "YY has 0 of 1")
})

test_that("OQ-CORE-031 | M12 fails on a suite written for another package version | REQ-CORE-019 | tags: white-box", {
  files <- qa_meta_files()
  files[["requirements/_index.yaml"]][[1]] <- "package_version: 0.0.0"
  qa_meta_red(
    qa_meta(files), "M12",
    paste0("suite 0.0.0, installed ", utils::packageVersion("DTAtools"))
  )
})

test_that("OQ-CORE-032 | M13 fails on a tag that is not permitted | REQ-CORE-019 | tags: white-box", {
  files <- qa_meta_case("OQ-XX-003 | tagged | REQ-XX-001 | tags: slow,sluggish")
  qa_meta_red(qa_meta(files), "M13", "sluggish")
})

test_that("OQ-CORE-033 | M14 fails below the throughput floor, and on a performance stage that measured nothing | REQ-CORE-019 | tags: white-box", {
  measured <- data.frame(tc_id = c("PQ-XX-001", "PQ-XX-002"), rows_per_sec = c(2000, 500))
  qa_meta_red(
    qa_meta(stages_run = "PQ", performance = measured, perf_floor = 1000),
    "M14", "PQ-XX-002: 500 rows/sec"
  )
  qa_meta_red(
    qa_meta(stages_run = "PQ", perf_floor = 1000),
    "M14", "a floor of 1000 rows/sec was given but the run measured no throughput to hold to it"
  )
  qa_meta_green(
    "a filtered run that selected no measurement is not held to the floor",
    qa_meta(stages_run = "PQ", perf_floor = 1000, filter = "XX-a")
  )
})
