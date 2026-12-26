#!/usr/bin/env Rscript
#
# How does peak memory grow with the input, streamed and in memory?
#
# The streamed check never builds the table as one object, but its memory is
# not independent of the file: Arrow reads ahead of the check, and the rules
# keep state per distinct key and group. How much that leaves decides whether
# a very large file is checkable at all - so it is worth measuring rather than
# asserting.
#
# The test is a scaling one: both paths at several sizes. A single measurement
# at one size would show nothing.
#
# This benchmark exercises the streaming path's actual error-accumulation
# machinery: a dirty fraction of rows produce real validation violations, which
# are retained in error sinks. Two rule types - uniqueness constraints (keyed
# on SUBJID) and group conditions (grouped by SITE) - exercise the two
# accumulators that leaked memory via R symbol-table interning.
#
# Previous runs used a fixture with no violations and no keyed/grouped rules,
# which silently bypassed the accumulators. Three real, measured memory bugs
# went undetected as a result.
#
# EACH MEASUREMENT RUNS IN A FRESH R PROCESS. The operating system's peak
# working set is a per-process high-water mark, and whatever one path leaves
# behind (a whole table, Arrow's buffer pool) would otherwise be charged to the
# next. This is why the script re-invokes itself rather than looping. A third
# child per size only loads the package and builds the specs, so the figure for
# doing nothing is on record beside the two that do the work.
#
# Usage:
#   Rscript benchmarks/bench_streaming.R
#   Rscript benchmarks/bench_streaming.R --rows 100000,400000,1600000 --cols 20
#   Rscript benchmarks/bench_streaming.R --rows 50000 --out benchmarks/streaming_test.csv

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(flag, default) {
  hit <- which(args == flag)
  if (length(hit) == 0 || hit[[1]] == length(args)) {
    return(default)
  }
  args[[hit[[1]] + 1]]
}

row_counts <- as.numeric(strsplit(arg_value("--rows", "50000,200000,800000"), ",")[[1]])
n_cols <- as.integer(arg_value("--cols", "20"))
batch_rows <- as.integer(arg_value("--batch", "16384"))
dirty_fraction <- as.numeric(arg_value("--dirty", "0.02"))
out_path <- arg_value("--out", "benchmarks/streaming.csv")

# ---- fixture -----------------------------------------------------------------

make_file <- function(n_rows, n_cols, dirty = 0.02) {
  set.seed(7)
  base <- data.frame(
    ID = sprintf("S%07d", seq_len(n_rows)),
    SUBJID = sprintf("SUBJ%010d", seq_len(n_rows)),
    # Roughly n_rows/50 distinct sites, so the grouped accumulator holds a
    # number of groups that GROWS with the input -- which is the whole point of
    # measuring it. Fixed width, because a site id wider than the declared
    # length would flood the run with length violations that are an artefact of
    # the fixture rather than of anything under test.
    SITE = sprintf("SITE%06d", ((seq_len(n_rows) - 1L) %% max(1L, n_rows %/% 50L)) + 1L),
    SEX = sample(c("M", "F"), n_rows, replace = TRUE),
    AGE = sample(18:70, n_rows, replace = TRUE),
    stringsAsFactors = FALSE
  )

  # Corrupt a fraction of rows to produce real validation errors. This exercises
  # the error-accumulation sinks, which were previously unbounded or leaked memory.
  if (dirty > 0 && dirty < 1) {
    n_dirty <- max(1L, as.integer(n_rows * dirty))
    dirty_rows <- sample.int(n_rows, n_dirty, replace = FALSE)

    # Write AGE values outside the 18-70 range to violate the range rule.
    base$AGE[dirty_rows] <- sample(c(-1, 100), n_dirty, replace = TRUE)

    # Write ID values longer than the declared 8 characters to violate the length constraint.
    base$ID[dirty_rows] <- sprintf("S%010d", seq_len(n_dirty) + 10000)
  }

  n_filler <- max(0L, n_cols - ncol(base))
  if (n_filler > 0) {
    filler <- lapply(seq_len(n_filler), function(i) sprintf("TXT%05d", sample.int(99999, n_rows, TRUE)))
    names(filler) <- sprintf("FILL%02d", seq_len(n_filler))
    base <- cbind(base, as.data.frame(filler, stringsAsFactors = FALSE))
  }

  path <- file.path(tempdir(), sprintf("stream_bench_%d.csv", n_rows))
  utils::write.csv(base, path, row.names = FALSE)
  path
}

make_specs <- function(path) {
  header <- names(utils::read.csv(path, nrows = 1))
  cols <- list(
    DTAColumnSpec(id = "ID", type = "SAS Char", length = 8, nullable = FALSE),
    DTAColumnSpec(id = "SUBJID", type = "SAS Char", length = 13, nullable = FALSE),
    DTAColumnSpec(id = "SITE", type = "SAS Char", length = 10, nullable = FALSE),
    DTAColumnSpec(id = "SEX", type = "SAS Char", length = 1, nullable = FALSE, values = c("M", "F")),
    DTAColumnSpec(id = "AGE", type = "SAS Num", nullable = TRUE)
  )
  filler <- setdiff(header, c("ID", "SUBJID", "SITE", "SEX", "AGE"))
  cols <- c(cols, lapply(filler, function(nm) {
    DTAColumnSpec(id = nm, type = "SAS Char", length = 12, nullable = TRUE)
  }))

  DTAColumnSpecCollection(
    columns = stats::setNames(cols, vapply(cols, function(x) x@id, character(1))),
    rules = list(
      DTARuleColRange(id = "age_range", columns = "AGE", range = c(18, 70)),
      DTARuleColUnique(id = "subjid_unique", columns = "SUBJID"),
      # Two genuinely different conditions, so the constraint is violated only
      # by a site that received both kinds of corruption -- not by every site.
      # A constraint that every group breaks would make the run measure the
      # cost of ASSEMBLING violation messages rather than the cost of holding
      # the group accumulator, which is the thing under test. The any/any
      # `mutually_exclusive` shape is also the one `fail_fast` can decide
      # mid-scan, so this exercises that path too.
      DTARuleGroupCondition(
        id = "site_age_extremes",
        group_by = "SITE",
        conditions = list(
          under_age = list(AGE = list(less = 18)),
          over_age = list(AGE = list(greater = 70))
        ),
        constraints = list(
          list(type = "mutually_exclusive", left = "under_age", right = "over_age")
        )
      )
    )
  )
}

# Peak resident memory of this process, in MB: the OS high-water mark, so it
# includes Arrow's C++ pool, which gc() does not report. NA where neither
# source is available.
process_peak_mb <- function() {
  if (file.exists("/proc/self/status")) {
    line <- grep("^VmHWM:", readLines("/proc/self/status", warn = FALSE), value = TRUE)
    return(as.numeric(gsub("[^0-9]", "", line)) / 1024)
  }
  info <- tryCatch(ps::ps_memory_info(), error = function(e) NULL)
  if (is.null(info) || !"peak_wset" %in% names(info)) {
    return(NA_real_)
  }
  as.numeric(info[["peak_wset"]]) / 1024^2
}

# ---- one measurement, in this process ----------------------------------------
# Reached only via the self-invocation below, never from the sweep driver.

if ("--one" %in% args) {
  suppressMessages(pkgload::load_all(quiet = TRUE))
  mode <- arg_value("--one", NA)
  path <- arg_value("--file", NA)
  specs <- make_specs(path)
  invisible(gc(reset = TRUE, full = TRUE))
  started <- proc.time()[["elapsed"]]

  # Both paths must do the SAME work or the comparison is meaningless. The
  # streaming driver types each batch against the specs, so the eager path
  # types the table too - otherwise streaming is charged for work its rival
  # never does.
  if (mode == "eager") {
    tbl <- dta_read_delim_normalized(
      path,
      delim = ",",
      quote = "\"",
      has_header = TRUE,
      specs = specs
    )
    typed <- dta_coerce_table_to_specs(as.data.frame(tbl), specs)
    invisible(validate_table_detailed(specs, typed$table, verbose = FALSE))
  } else if (mode == "stream") {
    invisible(validate_file_stream(specs, path, batch_rows = batch_rows, verbose = FALSE))
  }

  elapsed <- proc.time()[["elapsed"]] - started
  # Column 6 of gc() is "max used (Mb)", summed over the Ncells and Vcells rows.
  heap_mb <- sum(gc()[, 6])
  cat(sprintf("RESULT,%.1f,%.1f,%.2f\n", process_peak_mb(), heap_mb, elapsed))
  quit(save = "no", status = 0)
}

# ---- the sweep ---------------------------------------------------------------

rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
# As in bench_block_size.R: under renv the child needs .Rprofile to find its
# packages; outside it, --vanilla keeps a stale one out of the measurement.
child_flags <- if (nzchar(Sys.getenv("RENV_PROJECT"))) c("--no-save", "--no-restore") else "--vanilla"

run_one <- function(mode, path) {
  out <- system2(
    rscript,
    c(
      child_flags,
      shQuote(normalizePath(file.path("benchmarks", "bench_streaming.R"))),
      "--one", mode, "--file", shQuote(path), "--batch", batch_rows
    ),
    stdout = TRUE,
    stderr = TRUE
  )
  tagged <- grep("^RESULT,", out, value = TRUE)
  if (length(tagged) != 1) {
    stop("the ", mode, " child gave no result:\n", paste(utils::tail(out, 8), collapse = "\n"))
  }
  as.numeric(strsplit(tagged, ",", fixed = TRUE)[[1]][-1])
}

suppressMessages(pkgload::load_all(quiet = TRUE))
message("How does peak memory grow, streamed and in memory?")
message(sprintf("arrow %s | batch_rows = %s", utils::packageVersion("arrow"), format(batch_rows, big.mark = ",")))
message("")

results <- do.call(rbind, lapply(row_counts, function(n) {
  n <- as.integer(n)
  path <- make_file(n, n_cols, dirty = dirty_fraction)
  mb <- file.info(path)$size / 1024^2

  load_only <- run_one("load", path)
  eager <- run_one("eager", path)
  streamed <- run_one("stream", path)
  unlink(path)

  message(sprintf("  %s rows: eager %.1f s, stream %.1f s", format(n, big.mark = ","), eager[[3]], streamed[[3]]))
  out <- data.frame(
    n_rows = n,
    mb_on_disk = round(mb, 1),
    load_peak_rss_mb = load_only[[1]],
    eager_peak_rss_mb = eager[[1]],
    stream_peak_rss_mb = streamed[[1]],
    load_peak_heap_mb = load_only[[2]],
    eager_peak_heap_mb = eager[[2]],
    stream_peak_heap_mb = streamed[[2]],
    eager_s = eager[[3]],
    stream_s = streamed[[3]],
    stringsAsFactors = FALSE
  )
  print(out, row.names = FALSE)
  out
}))

message("")
message("peak_rss is what the process had to find in memory, Arrow's pool included;")
message("peak_heap is R's own garbage-collected heap. load_* is the same process")
message("doing nothing but loading the package and building the specs.")

utils::write.csv(results, out_path, row.names = FALSE)
message("wrote ", out_path)
