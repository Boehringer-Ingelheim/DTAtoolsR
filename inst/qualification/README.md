# DTAtools qualification suite

This directory holds the qualification suite: a second, separately-run test
suite whose job is not to help develop the package but to produce **evidence
that the copy installed on a particular machine behaves as specified**.

It ships inside the package, so it is available wherever the package is
installed, including a server you cannot check out a git repository onto.

It has requirements in seventeen functional areas: the runner itself, the
installed environment, specifications, declared types, the validation engine,
rules, file handlers, container deliveries, matrix datasets, streaming,
metadata, templates and controlled vocabulary, export, the standalone report,
the application, robustness, and end-to-end behaviour at scale. Every exported
function is listed as covered by at least one requirement; the suite checks
that listing, not that a case calls the function. Run
`qualification_requirements()` for the current list, and the report's
traceability matrix for what verified each of them on a given run.

## Running it

```r
DTAtools::run_qualification("~/dta-qualification")
```

That is the whole procedure. It runs all three stages at the `full` scale
tier and writes an evidence bundle into the directory you name.

From a shell:

```bash
Rscript -e 'DTAtools::run_qualification("~/dta-qualification")'
```

Useful variations:

```r
# Faster tiers. Correctness is checked identically in all three; the tier
# controls how much data the performance stage generates.
run_qualification("out", scale = "standard")
run_qualification("out", scale = "quick")

# One stage only.
run_qualification("out", stages = "IQ")

# Record who performed and who will review the run. Both appear in the
# report's approval block.
run_qualification("out", tester = "A. Operator", reviewer = "B. Reviewer")

# Require the machine to reach a throughput. Without this the performance
# stage records what it measured and passes no judgement on it, which is the
# right default when the target hardware is unknown. With it, a measurement
# below the floor fails the run and the report names it.
run_qualification("out", perf_floor = 20000)
```

### What it needs

R, the package and its dependencies, plus `testthat` and `withr`. The package has to be
installed from a built tarball or a binary: an installation made straight from
a source directory has no vignette and fails the installation stage. Everything
else is optional and its absence is recorded rather than fatal:

| Optional | What it adds | Without it |
| --- | --- | --- |
| R 4.5 or later | the check of the installed files against the sha256 manifest | reported as not executed |
| `rmarkdown` + pandoc | HTML and Word reports | Markdown report only |
| a PDF backend (Microsoft Word on Windows, LibreOffice, TinyTeX, LaTeX) | PDF report | no PDF |
| `R6` | the live event log during the run | results are unaffected |
| `shiny`, `bslib`, `DT`, `shinyjs` | the application tests | reported as not executed |
| `chromote` + Chrome | the installation stage records the browser found; no test case drives one | recorded as not available |
| links in the temporary folder (a symbolic link; for OQ-APP-099 on Windows a junction) | the cases that a link out of a template or library folder is not followed (OQ-APP-099, OQ-TMPL-097) | reported as not executed |
| `ps` | memory measurements | those figures are blank |
| package installed with `--install-tests` | the developer suite as supplementary evidence | reported as unavailable |
| Windows: installed from a binary, or with `--build` | a check of every installed file against R's MD5 sums | reported as not executed |

A test that cannot run is never silently dropped. It appears in the report
under "Tests not executed" with the reason, and a requirement it names reads
`partially_verified` when another of its tests passed, and `not_verified` when
none did.

To get the fullest evidence from a target system, install like this:

```bash
R CMD INSTALL --install-tests --build DTAtools_<version>.tar.gz
```

`--install-tests` ships the developer suite. On Windows, `--build` writes R's
MD5 sums into the library, which IQ-ENV-015 compares the installed files
against, and a package installed from such a binary carries them. R writes none
on Linux or macOS, where that case is reported as not executed; IQ-ENV-016
checks the installed files against the suite's own manifest on every
platform.

### Time and space

| Tier | Largest table | Roughly |
| --- | --- | --- |
| `quick` | 10 thousand rows | minutes |
| `standard` | 1 million rows | tens of minutes, under 1 GB |
| `full` | 10 million rows | hours, and several GB of disk and memory |

The installation stage records the free disk and memory it found, and the
performance stage skips a tier it does not have the memory for rather than
failing.

## What you get

```
<output_dir>/QUAL-<version>-<timestamp>/
  SUMMARY.txt      the verdict, the counts, and how to verify the bundle
  run.log          every event as it happened
  report/          the Validation Summary Report (.md, and .html/.docx/.pdf when possible)
  results/         results.json, run.json, environment.json, sessioninfo.txt and
                   CSVs: tests, expectations, traceability, requirements,
                   coverage, deviations, limitations, meta checks and, when
                   collected, performance and unit tests
  artifacts/       files individual test cases chose to keep
  SHA256SUMS       a hash of the other files in the bundle (MD5SUMS on a version
                   of R older than 4.5)
```

The report is the document a reviewer reads and signs. The CSVs and
`results.json` are the same information in a form a spreadsheet or a script can
read, so that nothing in the report has to be taken on trust.

## Reviewing and signing

1. Read `SUMMARY.txt`. The verdict is `PASS`, `PASS WITH NOT-EXECUTED TESTS`,
   `NOT EXECUTED` or `FAIL`. `NOT EXECUTED` means no test case passed (a run of
   no stage, or one whose every case was skipped): nothing was shown to hold,
   and it is no more a success than a failure. A run marked `(PARTIAL)` used a
   filter or ran only some stages, and cannot support a complete claim. A run
   of every stage without a filter also reads `FAIL` when the case bound to an
   open deviation did not run its binding.
2. Open `report/qualification-report.md` (or the HTML or Word rendering).
3. Check section 3 describes the system you intended to qualify.
4. Check section 7, the traceability matrix, for requirements that are not
   `verified`, and section 9 for tests that did not run. A requirement is
   `verified` only when every one of its cases ran and passed;
   `partially_verified` means some passed and others did not run. Decide
   whether each is acceptable for your intended use. A requirement marked
   `verified_with_deviation` passed its tests but has a registered defect
   against it, and the Limitations column names documented limitations that
   affect a requirement, whatever its status; judge both together with their
   entries in section 8.
5. Check section 8 for deviations. Known deviations are defects that were
   already assessed and accepted; anything under "New failures" was not.
6. Sign the approval table in section 1.

## Verifying the bundle has not been altered

From inside the bundle directory:

```bash
sha256sum -c SHA256SUMS
```

On R older than 4.5 the file is `MD5SUMS`; use `md5sum -c MD5SUMS`. The manifest
covers every file except itself and dot-files, and is written last. The report
also quotes the hash of `results.json`, computed before the report was
rendered, which ties the document to the data it describes.

## What is in this directory

| Path | Contents |
| --- | --- |
| `requirements/` | one file per functional area; each requirement has an id, a text, a risk rating and the exported symbols it constrains |
| `requirements/_api.yaml` | the frozen list of exported symbols the installation stage checks against |
| `deviations.yaml` | known defects and documented limitations |
| `risk-assessment.yaml` | severity, probability, detectability and intended test depth per area |
| `docs/` | the Validation Plan and supporting documents |
| `docs/maintaining.md` | what to change in this suite when the package changes, and how |
| `tests/` | the test cases, one file per stage and area |
| `fx/` | small fixed inputs, some written by scripts in `.github/scripts/` (short names keep paths under the 100-byte tar limit); anything large is generated at run time |
| `baseline/` | the hash manifest of the installed files, checked by the installation stage |

## How a test case is written

Test titles carry their own traceability:

```r
test_that("OQ-VAL-007 | codelist violation reported per row | REQ-VAL-001", {
  qa_step("a value outside the codelist is reported", 1L, observed_count)
})
```

`qa_step()` records the description, the expected value and the observed value
in one expectation, so the evidence shows all three without anyone having to
read the test code. The requirements named in the title are how the
traceability matrix is built, so it cannot drift from the tests.

If you are changing the package and need to know what that means for this
suite, read [docs/maintaining.md](docs/maintaining.md). It covers adding an
export, changing a behaviour, closing a defect, and what each meta-check
failure is telling you.

Two rules matter more than the rest. Expected values are written down before
the run, never captured from the software's own output: the suite contains no
snapshot expectations and a meta-check enforces that. And a known defect is
bound with `qa_known_deviation()`, which fails when the defect stops
reproducing, so the register cannot quietly become a description of software
that no longer exists.
