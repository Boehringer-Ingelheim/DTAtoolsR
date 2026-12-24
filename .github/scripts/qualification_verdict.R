#!/usr/bin/env Rscript
# CI step: fail the job unless the qualification run's evidence is complete --
# the verdict is PASS, or it is PASS WITH NOT-EXECUTED TESTS and every case
# that was not executed is listed in .github/qualification-allowed-skips.csv.
#
# A file rather than `Rscript -e '...'` in the workflow: a multi-line -e
# argument is cut at the first newline by Rscript on Windows, and R's unix
# front-end re-evaluates -e arguments so that a backslash is halved on the way
# in. A script file avoids both.

summaries <- list.files(
  "qualification-output",
  pattern = "^SUMMARY[.]txt$", recursive = TRUE, full.names = TRUE
)
if (length(summaries) == 0) stop("No qualification summary was produced.")
bundle <- dirname(summaries[[1]])
text <- readLines(summaries[[1]])
verdict <- sub("^Verdict[[:space:]]*:[[:space:]]*", "", grep("^Verdict", text, value = TRUE)[[1]])
cat("Verdict:", verdict, "\n")
# Everything else is refused: a failure, a run that executed nothing, and a
# "(PARTIAL)" run, which by its own wording supports no complete claim.
if (!verdict %in% c("PASS", "PASS WITH NOT-EXECUTED TESTS")) {
  # Name what failed: the job log is readable without fetching the evidence.
  log <- readLines(file.path(bundle, "run.log"), warn = FALSE)
  for (f in list.files(bundle, "^expectations[.]csv$", recursive = TRUE, full.names = TRUE)) {
    e <- read.csv(f)
    for (m in e$message[e$type %in% c("failure", "error")]) cat("FULL[", nchar(m), "] ...", substr(m, max(1, nchar(m) - 3000), nchar(m)), "\n")
  }
  stop("The qualification run did not pass (verdict: ", verdict, ").")
}

# A case that did not run showed nothing. It is accepted only where the
# repository says in advance which case may be left out, and for what reason.
tests <- utils::read.csv(file.path(bundle, "results", "tests.csv"))
skipped <- tests[tests$status == "skip", c("tc_id", "skip_reason")]
allowed <- utils::read.csv(".github/qualification-allowed-skips.csv", comment.char = "#")
listed <- vapply(seq_len(nrow(skipped)), function(i) {
  patterns <- allowed$reason[allowed$tc_id == skipped$tc_id[[i]]]
  any(vapply(patterns, grepl, logical(1), x = skipped$skip_reason[[i]]))
}, logical(1))
cat(sprintf(
  "Not executed: %s | %s | %s\n",
  skipped$tc_id, ifelse(listed, "allowed", "NOT ALLOWED"), skipped$skip_reason
), sep = "")
if (!all(listed)) {
  stop(sum(!listed), " case(s) were not executed and are not on the allow-list.")
}
