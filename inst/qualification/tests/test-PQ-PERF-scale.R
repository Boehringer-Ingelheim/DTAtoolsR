# Correctness and resource behaviour at scale. REQ-PERF-006 .. REQ-PERF-011.
#
# The claim being tested is that the answer does not depend on the size of the
# delivery. The generator injects the same defects at the same relative
# positions whatever the row count, so the expected result is a small fixed set
# of errors at every tier; if a larger file reports different errors, the
# engine is doing something the specification does not describe.
#
# The measurements taken along the way are recorded rather than judged. What is
# judged is the SHAPE of the growth, with deliberately wide bounds: the purpose
# is to catch a change of complexity class, not to police the speed of whatever
# machine the qualification happens to run on.

# One measured validation.
#
# The measurement is taken through check() on a whole transfer object rather
# than on the dataset alone: check() for a dataset takes no benchmark argument
# and does not honour the option either, so validation_benchmark() would return
# nothing (LIM-004). Routing through the transfer object gets the correctness
# answer and the cost of getting it from the same call, which also means the
# figures describe the run whose verdict is being reported.
ps_measure <- function(path, stream, tc_id, tier, rows) {
  # The in-memory engine reads the file when it loads it, the streamed one
  # during the check. Only load and check together cost both the same work.
  load <- system.time(ds <- qa_dta(path, id = "qual", stream = stream))
  dta <- DTA(datasets = list(qual = ds), metadata = create_example_DTAMetaData())
  dta <- check(dta, benchmark = TRUE, persist = FALSE, quiet = TRUE)

  metrics <- validation_benchmark(dta)
  checked <- datasets(dta)[["qual"]]
  status <- validation_status(checked)
  if (!is.null(metrics) && nrow(metrics) > 0) {
    # The row count comes from the caller, which wrote the file: the engine
    # reports NA at this level by design (LIM-009).
    # The file is labelled with the engine: a case may measure both.
    recorded <- metrics
    recorded$elapsed_sec <- metrics$elapsed_sec + load[["elapsed"]]
    recorded$cpu_user_sec <- metrics$cpu_user_sec + load[["user.self"]]
    recorded$cpu_sys_sec <- metrics$cpu_sys_sec + load[["sys.self"]]
    # Left for qa_perf() to derive from the longer time.
    recorded$rows_per_sec <- NA_real_
    qa_perf(tc_id, tier, as.numeric(rows), sprintf("%s (stream = %s, load and check)", basename(path), stream), recorded)
  }
  list(
    counts = qa_counts(checked),
    locations = qa_locations(checked),
    findings = qa_messages_norm(checked),
    rows_read = attr(validation_errors(checked, table = 1), "n_rows_scanned"),
    axes = c(
      columnspec = as.integer(status$n_columnspec_errors),
      rule = as.integer(status$n_rule_errors),
      import = as.integer(status$n_import_errors)
    ),
    ok = isTRUE(status$ok),
    metrics = metrics
  )
}

test_that("PQ-PERF-020 | the injected defects are reported exactly, at every tier | REQ-PERF-006", {
  expected <- qa_oracle()

  for (rows in qa_tier_rows()) {
    if (rows >= 1e7) {
      qa_skip_unless_memory_gb(12)
    }
    dir <- qa_tempdir()
    path <- file.path(dir, sprintf("scale-%d.csv", rows))
    qa_write_large_csv(rows, path)

    run <- ps_measure(path, "always", "PQ-PERF-020", as.character(rows), rows)

    # A scan that stopped short would lose only a few redundant findings.
    qa_step(sprintf("at %d rows, the scan read every row", rows), as.numeric(rows), as.numeric(run$rows_read))

    # The counts are arithmetic from the injection plan, not a recording of a
    # previous run. Ten million rows must produce the same nine, three and two.
    qa_step(
      sprintf("at %d rows, the three axis counts are the injected ones", rows),
      c(
        columnspec = as.integer(expected$n_columnspec_errors),
        rule = as.integer(expected$n_rule_errors),
        import = as.integer(expected$n_import_errors)
      ),
      run$axes
    )
    qa_step(
      sprintf("at %d rows, each constraint is broken exactly as often as planned", rows),
      qa_oracle_counts(sprintf("scale-%d", rows)), run$counts
    )
    qa_step(
      sprintf("at %d rows, every bad value is reported on its planned row and column", rows),
      qa_oracle_locations(rows), run$locations
    )
    qa_step(
      sprintf("at %d rows, each planned rule is broken by its planned number of rows", rows),
      qa_oracle_rule_rows(), qa_rule_rows(run$findings)
    )
    qa_step(sprintf("and the delivery is invalid at %d rows", rows), FALSE, run$ok)
  }
})

test_that("PQ-PERF-021 | the two engines agree at every tier | REQ-PERF-007", {
  for (rows in qa_tier_rows()) {
    # The whole-column engine holds the table in memory, so the largest tier is
    # only attempted where there is memory for it.
    if (rows >= 1e6) {
      qa_skip_unless_memory_gb(8)
    }
    dir <- qa_tempdir()
    path <- file.path(dir, sprintf("parity-%d.csv", rows))
    qa_write_large_csv(rows, path)

    eager <- ps_measure(path, "never", "PQ-PERF-021", as.character(rows), rows)
    streamed <- ps_measure(path, "always", "PQ-PERF-021", as.character(rows), rows)

    qa_step(
      sprintf("at %d rows the two engines report the same errors", rows),
      eager$findings, streamed$findings
    )
    qa_step(
      sprintf("and the same axis counts at %d rows", rows),
      eager$axes, streamed$axes
    )
  }
})

test_that("PQ-PERF-022 | a compressed delivery reaches the verdict of its plain twin at scale | REQ-PERF-008", {
  rows <- max(qa_tier_rows())
  if (rows >= 1e7) {
    rows <- 1e6L
  }
  dir <- qa_tempdir()
  plain <- file.path(dir, "plain.csv")
  gzipped <- file.path(dir, "compressed.csv.gz")
  qa_write_large_csv(rows, plain)
  qa_write_large_csv(rows, gzipped, gzip = TRUE)

  # Compression is a property of the delivery, never of its contents. A
  # supplier choosing to compress must not change what the check finds.
  runs <- list(
    plain = ps_measure(plain, "always", "PQ-PERF-022", "plain", rows),
    compressed = ps_measure(gzipped, "always", "PQ-PERF-022", "gzip", rows)
  )
  for (name in names(runs)) {
    run <- runs[[name]]
    qa_step(sprintf("%s: the scan read all %d rows", name, rows), as.numeric(rows), as.numeric(run$rows_read))
    qa_step(sprintf("%s: every bad value on its planned row and column", name), qa_oracle_locations(rows), run$locations)
    qa_step(sprintf("%s: each rule broken by its planned number of rows", name), qa_oracle_rule_rows(), qa_rule_rows(run$findings))
  }
  # The two files are two tables, so their names are all that may differ.
  said <- function(run) run$findings[setdiff(names(run$findings), "target")]
  qa_step(
    sprintf("at %d rows the compressed and plain deliveries report the same, finding by finding", rows),
    said(runs$plain), said(runs$compressed)
  )
})

test_that("PQ-PERF-023 | every measured run records its cost | REQ-PERF-011 | tags: subprocess", {
  dir <- qa_tempdir()
  path <- file.path(dir, "measured.csv")
  qa_write_large_csv(min(qa_tier_rows()), path)

  # Readings of this process's own, taken around the run, to hold the
  # recorded figures against.
  clock <- system.time(run <- ps_measure(path, "always", "PQ-PERF-023", "measure", min(qa_tier_rows())))
  qa_check("a measured run returns its metrics", !is.null(run$metrics) && nrow(run$metrics) == 1)

  # LIM-004, pinned: the same measurement is not available from check() on the
  # dataset alone, which takes no benchmark argument and ignores the option, so
  # a caller measuring one dataset has to route through the transfer object or
  # through validate_file_stream().
  withr::local_options(list(DTAtools.benchmark = TRUE))
  dataset_only <- check(qa_dta(path, stream = "always"), persist = FALSE, quiet = TRUE)
  qa_step(
    "checking a dataset on its own records no metrics, even with the option set",
    TRUE, is.null(validation_benchmark(dataset_only))
  )

  # These are the figures a capacity decision is made from. A report that
  # cannot say what a run cost cannot support a claim about what a larger one
  # would cost.
  qa_step(
    "the metrics carry every documented field",
    c(
      "elapsed_sec", "cpu_user_sec", "cpu_sys_sec", "r_peak_mb",
      "rss_start_mb", "rss_end_mb", "arrow_pool_peak_mb", "arrow_call_mb",
      "arrow_call_exact", "rows", "rows_per_sec", "benchmarked_at",
      "metrics_version"
    ),
    intersect(
      c(
        "elapsed_sec", "cpu_user_sec", "cpu_sys_sec", "r_peak_mb",
        "rss_start_mb", "rss_end_mb", "arrow_pool_peak_mb", "arrow_call_mb",
        "arrow_call_exact", "rows", "rows_per_sec", "benchmarked_at",
        "metrics_version"
      ),
      names(run$metrics)
    )
  )
  qa_step(
    "the metrics schema is the one this suite was written against",
    1L, as.integer(run$metrics$metrics_version)
  )
  # Naming a field is not the same as filling it. A throughput column full of
  # missing values would let a capacity claim rest on a number nobody measured,
  # so the two rate fields are asserted on their values, not their presence.
  # LIM-009, pinned: at transfer level the engine reports no row total, by a
  # documented choice (R/DTA-class.R passes rows = NA_real_ because there is no
  # cheap, trustworthy total across every dataset), so both rate fields arrive
  # empty however long the run took.
  qa_step(
    "the engine reports no row count at transfer level, and so no rate",
    c(rows = TRUE, rows_per_sec = TRUE),
    c(rows = is.na(run$metrics$rows), rows_per_sec = is.na(run$metrics$rows_per_sec))
  )
  # validate_file_stream() scans one file, so there it counts: the generator
  # wrote exactly this many rows.
  streamed <- attr(
    validate_file_stream(qa_specs(), path, benchmark = TRUE, verbose = FALSE),
    "benchmark",
    exact = TRUE
  )
  qa_step(
    "validate_file_stream() records the rows it read",
    as.integer(min(qa_tier_rows())), as.integer(streamed$rows)
  )
  qa_step(
    "and the throughput is those rows over the elapsed time",
    min(qa_tier_rows()) / streamed$elapsed_sec, streamed$rows_per_sec
  )
  perf <- qa_perf_recorded("PQ-PERF-023")
  qa_check(
    "the recorded evidence nonetheless carries a finite, positive throughput",
    nrow(perf) > 0 && all(is.finite(perf$rows_per_sec)) && all(perf$rows_per_sec > 0)
  )
  qa_step(
    "and says the suite derived it, because the engine reported none",
    "suite", unique(perf$throughput_source)
  )
  m <- run$metrics
  within <- function(value, low, high) length(value) == 1 && is.finite(value) && value >= low && value <= high
  # The clock of R ticks in hundredths of a second or so.
  qa_check(
    "the elapsed time is positive and no longer than the call took",
    within(m$elapsed_sec, .Machine$double.eps, clock[["elapsed"]] + 0.05),
    detail = c(recorded = m$elapsed_sec, call = clock[["elapsed"]])
  )
  cpu <- m$cpu_user_sec + m$cpu_sys_sec
  spent <- sum(clock[c("user.self", "sys.self")])
  qa_check(
    "the processor time is positive and no more than the call used",
    within(cpu, .Machine$double.eps, spent + 0.05),
    detail = c(recorded = cpu, call = spent)
  )
  # The two peaks, in a process where this is the first thing Arrow does, so
  # that the run sets the pool's high-water mark; and with a block of 190 MB the
  # check allocates and drops on its way, which only a peak still knows of.
  own <- withr::with_envvar(
    qa_child_env(
      QA_DELIVERY = path,
      QA_GENERATORS = normalizePath(testthat::test_path("helper-generators.R"), winslash = "/")
    ),
    qa_subprocess({
      eval(parse(text = Sys.getenv("QA_LOAD")))
      source(Sys.getenv("QA_GENERATORS"))
      specs <- qa_specs()
      check_batch <- get("dta_columnspec_errors", asNamespace("DTAtools"))
      spiked <- FALSE
      utils::assignInNamespace("dta_columnspec_errors", function(specs, table, ...) {
        if (!spiked) {
          spiked <<- TRUE
          block <- numeric(25e6)
          invisible(gc())
          rm(block)
        }
        check_batch(specs, table, ...)
      }, ns = "DTAtools")
      mark <- function() as.numeric(arrow::default_memory_pool()$max_memory)
      used <- sum(gc()[, 2])
      marked <- mark()
      result <- validate_file_stream(specs, Sys.getenv("QA_DELIVERY"), benchmark = TRUE, verbose = FALSE)
      list(metrics = attr(result, "benchmark", exact = TRUE), used = used, marked = marked, mark = mark())
    })
  )
  block_mb <- 25e6 * 8 / 1024^2
  qa_check(
    "the R heap peak includes the block the check allocated and dropped",
    own$metrics$r_peak_mb >= own$used + block_mb - 1,
    detail = c(recorded = own$metrics$r_peak_mb, before = own$used, block = block_mb)
  )
  added_mb <- (own$mark - own$marked) / 1024^2
  qa_check(
    "the Arrow figure of the call is what the call added to the pool's high-water mark",
    added_mb > 0 && abs(own$metrics$arrow_call_mb - added_mb) < 0.001 && isTRUE(own$metrics$arrow_call_exact),
    detail = c(recorded = own$metrics$arrow_call_mb, added = added_mb)
  )
  qa_check(
    "the Arrow pool peak is positive, and covers what the run added to it",
    within(m$arrow_pool_peak_mb, .Machine$double.eps, Inf) && within(m$arrow_call_mb, 0, m$arrow_pool_peak_mb),
    detail = c(peak = m$arrow_pool_peak_mb, call = m$arrow_call_mb)
  )
  # Resident memory is read through ps; without it the two fields are empty.
  if (requireNamespace("ps", quietly = TRUE)) {
    now <- as.numeric(ps::ps_memory_info()[["rss"]]) / 1024^2
    qa_check(
      "resident memory at the start and the end is of the size this process has",
      within(m$rss_start_mb, now / 4, now * 4) && within(m$rss_end_mb, now / 4, now * 4),
      detail = c(start = m$rss_start_mb, end = m$rss_end_mb, now = now)
    )
  } else {
    qa_step("without ps, resident memory is recorded as unknown", c(TRUE, TRUE), is.na(c(m$rss_start_mb, m$rss_end_mb)))
  }
})

test_that("PQ-PERF-024 | time grows no faster than twice as fast as the data | REQ-PERF-009 | tags: slow,scale-standard", {
  qa_skip_unless_scale("standard")

  dir <- qa_tempdir()
  tiers <- utils::head(sort(qa_tier_rows()), 3)
  elapsed <- numeric(0)
  for (rows in tiers) {
    path <- file.path(dir, sprintf("time-%d.csv", rows))
    qa_write_large_csv(rows, path)
    run <- ps_measure(path, "always", "PQ-PERF-024", as.character(rows), rows)
    elapsed <- c(elapsed, run$metrics$elapsed_sec)
  }

  # A tenfold increase in rows costing twenty times the time still allows a
  # generous constant factor and some superlinearity; what it does not allow is
  # quadratic behaviour, which at transfer scale is the difference between a
  # check that finishes and one that does not.
  for (i in seq_len(length(tiers) - 1)) {
    growth <- tiers[[i + 1]] / tiers[[i]]
    qa_check(
      sprintf(
        "from %d to %d rows (x%.0f), time grew by at most x%.0f",
        tiers[[i]], tiers[[i + 1]], growth, 2 * growth
      ),
      elapsed[[i]] > 0 && elapsed[[i + 1]] / elapsed[[i]] <= 2 * growth,
      detail = c(elapsed[[i]], elapsed[[i + 1]])
    )
  }
})

# What one check adds to the memory of a process of its own, loading included.
# A fresh process per run, so that nothing an earlier case left behind is in the
# figures, and a small read block, so that even the middle tier is many batches.
#
# Memory in use is read after a full collection as each batch reaches the column
# checks: R's heap, and what Arrow's pool holds. `peak` is R's high-water mark
# over the whole run. `hold` makes the check keep what it must not, to show that
# the readings see it.
ps_memory <- function(path, stream, hold = "nothing") {
  generators <- normalizePath(testthat::test_path("helper-generators.R"), winslash = "/")
  withr::with_envvar(
    qa_child_env(QA_DELIVERY = path, QA_STREAM = stream, QA_HOLD = hold, QA_GENERATORS = generators),
    qa_subprocess(
      {
        eval(parse(text = Sys.getenv("QA_LOAD")))
        source(Sys.getenv("QA_GENERATORS"))
        options(DTAtools.stream_block_size = 262144L)
        delivery <- Sys.getenv("QA_DELIVERY")
        specs <- qa_specs()
        for (ns in c("arrow", "dplyr", "vroom")) loadNamespace(ns)
        used <- function() sum(gc(full = TRUE)[, 2])
        pooled <- function() arrow::default_memory_pool()$bytes_allocated / 1024^2
        heap <- numeric(0)
        pool <- numeric(0)
        kept <- list()
        check_batch <- get("dta_columnspec_errors", asNamespace("DTAtools"))
        utils::assignInNamespace("dta_columnspec_errors", function(specs, table, ...) {
          if (Sys.getenv("QA_HOLD") == "column") {
            kept[[length(kept) + 1L]] <<- paste0(table$SUBJID)
          }
          if (Sys.getenv("QA_HOLD") == "table" && length(kept) == 0L) {
            kept[[1L]] <<- arrow::read_csv_arrow(delivery, as_data_frame = FALSE)
          }
          heap[[length(heap) + 1L]] <<- used()
          pool[[length(pool) + 1L]] <<- pooled()
          check_batch(specs, table, ...)
        }, ns = "DTAtools")
        before <- sum(gc(reset = TRUE, full = TRUE)[, 2])
        pool_before <- pooled()
        metrics <- NULL
        if (Sys.getenv("QA_STREAM") == "always") {
          details <- validate_file_stream(specs, delivery, benchmark = TRUE, verbose = FALSE)
          metrics <- attr(details, "benchmark")
        } else {
          checked <- check(qa_dta(delivery, specs, stream = "never"), persist = FALSE, quiet = TRUE)
        }
        g <- gc()
        list(
          batches = length(heap),
          in_use = max(heap) - before,
          pool_at_end = pool[[length(pool)]] - pool_before,
          peak = sum(g[, which(colnames(g) == "max used") + 1L]) - before,
          metrics = metrics
        )
      },
      timeout_sec = 900
    )
  )
}

test_that("PQ-PERF-025 | the memory a streamed check holds does not grow with the delivery | REQ-PERF-010 | tags: slow,scale-standard,subprocess", {
  qa_skip_unless_scale("standard")

  dir <- qa_tempdir()
  tiers <- range(utils::head(sort(qa_tier_rows()), 3))
  paths <- file.path(dir, sprintf("mem-%d.csv", tiers))
  for (i in 1:2) qa_write_large_csv(tiers[[i]], paths[[i]])
  # What a process holding the larger delivery would have to add at least.
  size_mb <- file.size(paths[[2]]) / 1024^2
  # Keeping one text or number of every row takes 8 bytes a row; half of that is
  # the most the added rows may cost.
  limit_mb <- 4 * diff(tiers) / 1024^2

  # What one process adds over another is the difference the rows make: what
  # the package and a first check cost is in both.
  run <- function(i, stream, hold = "nothing") {
    seen <- ps_memory(paths[[i]], stream, hold)
    if (hold == "nothing" && !is.null(seen$metrics)) {
      # The run stops to collect at every batch, so its times are not recorded.
      recorded <- seen$metrics
      recorded[c("elapsed_sec", "cpu_user_sec", "cpu_sys_sec", "rows_per_sec")] <- NA_real_
      qa_perf("PQ-PERF-025", as.character(tiers[[i]]), tiers[[i]], sprintf("%s (stream = %s, memory sampled per batch)", basename(paths[[i]]), stream), recorded)
    }
    seen
  }
  small <- run(1, "always")
  large <- run(2, "always")
  grown <- function(what) large[[what]] - small[[what]]

  # A reading for every block of the file, or the figures are not of the run.
  qa_check(
    "memory is read throughout the check, at least once for every block of the delivery",
    large$batches >= floor(file.size(paths[[2]]) / 262144),
    detail = c(batches = large$batches, size_mb = size_mb)
  )
  qa_check(
    sprintf("from %d to %d rows, what R holds during a streamed check grew by less than %.1f MB", tiers[[1]], tiers[[2]], limit_mb),
    grown("in_use") < limit_mb,
    detail = c(grown_mb = grown("in_use"), limit_mb = limit_mb)
  )
  qa_check(
    sprintf("and what Arrow holds by the last batch grew by less than %.1f MB", limit_mb),
    grown("pool_at_end") < limit_mb,
    detail = c(grown_mb = grown("pool_at_end"), limit_mb = limit_mb)
  )
  qa_check(
    sprintf("the peak of R's heap grew by less than the %.0f MB of the delivery", size_mb),
    grown("peak") < size_mb,
    detail = c(grown_mb = grown("peak"), delivery_mb = size_mb)
  )

  # Each measure has to be able to fail.
  column <- run(2, "always", hold = "column")
  qa_check(
    "a check keeping one column of every row is seen in what R holds",
    column$in_use - small$in_use > limit_mb,
    detail = c(grown_mb = column$in_use - small$in_use, limit_mb = limit_mb)
  )
  table <- run(2, "always", hold = "table")
  qa_check(
    "a check holding the delivery as an Arrow table is seen in what Arrow holds",
    table$pool_at_end - small$pool_at_end > limit_mb,
    detail = c(grown_mb = table$pool_at_end - small$pool_at_end, limit_mb = limit_mb)
  )
  in_memory <- run(2, "never")$peak - run(1, "never")$peak
  qa_check(
    "and the in-memory engine is seen to hold the delivery in R's peak",
    in_memory > size_mb,
    detail = c(grown_mb = in_memory, delivery_mb = size_mb)
  )
})
