# One pass over the bytes Arrow is about to parse. Arrow does not say how many
# rows a delimited file holds, accepts a value whose quote is never closed,
# drops the quote characters of a value that goes on after its closing quote,
# and loses the LF of a quoted CR LF that starts a read block. This pass finds
# all of them, so that none of it can pass a check.

# The attribute on a lazily opened `Dataset` that says how to count its rows:
# the parsed file, how it is read, its fingerprint and the count.
dta_dataset_read_key <- "dta_dataset_read"

# How many block sizes are tried, from the configured one upwards, for a file
# holding a quoted CR LF. With rows of one width up to this, one of them fits
# unless the first LF's position is itself a multiple of the width. With rows of
# many widths, a file of many more blocks than a row has bytes may fit none.
`__DTAtools_block_candidates__` <- 4096L

# A line this long cannot be read: it is longer than any read block, and longer
# than the largest header DTAtools takes.
`__DTAtools_max_line__` <- 64 * 1048576

#' @title The Bytes of a Delivery, Decompressed
#' @description
#' The one way the scan and the transcoder read a file. A compressed file goes
#' through Arrow's decompression stream, which raises on a truncated or damaged
#' archive and on bytes after it; base R's `gzfile()` returns what it has and
#' says nothing.
#' @param path Character path, optionally compressed.
#' @return A list with `read(n)`, returning a raw vector that is empty at the
#'   end, `close()`, and `compressed`.
#' @keywords internal
dta_byte_source <- function(path) {
  # Arrow decompresses a delimited file by its suffix, so the scan must too.
  codec <- unname(c(gz = "gzip", bz2 = "bz2", lz4 = "lz4_frame")[tolower(tools::file_ext(path))])
  if (is.na(codec)) {
    con <- file(path, open = "rb")
    return(list(
      read = function(n) readBin(con, "raw", n = n),
      close = function() close(con),
      compressed = FALSE
    ))
  }
  handle <- arrow::ReadableFile$create(path)
  stream <- arrow::CompressedInputStream$create(handle, codec = arrow::Codec$create(codec))
  list(
    read = function(n) {
      tryCatch(as.raw(stream$Read(n)), error = function(e) {
        cli::cli_abort(
          c(
            "{.path {path}} is truncated or damaged.",
            "x" = "{conditionMessage(e)}",
            "i" = "Deliver the file again."
          ),
          class = "dta_archive_truncated", path = path, parent = e
        )
      })
    },
    close = function() {
      stream$close()
      handle$close()
    },
    compressed = TRUE
  )
}

#' @title Count the Rows of a Delimited File the Way Arrow Parses It
#' @description
#' Reads the decompressed bytes once, in bounded memory, and follows the quoting
#' rules of the parser: a quote opens a value only at the start of a field, and
#' two quotes inside one are a literal quote. A record is a line, or several
#' when a quoted value holds line breaks; empty lines are none.
#' @param path Path of the file Arrow reads, UTF-8.
#' @param delim,quote Delimiter and quote character; `quote = ""` disables
#'   quoting.
#' @param blocks Candidate read block sizes.
#' @param chunk Bytes read per pass.
#' @param source The delivered file, for messages.
#' @param max_line Bytes a line may have; a longer one is refused.
#' @return A list with `records` (header included), `open` (the last record has
#'   no line end), `unterminated`, `after_quote` and `nul` (byte position of the
#'   first closing quote that is followed by more text, and of the first 0x00
#'   byte; `NA` when there is none), `cut` (for each of `blocks`, whether a
#'   block of that size would start on a quoted CR LF's LF) and `head_end`
#'   (byte position of the first line end outside quotes, `NA` without one).
#' @keywords internal
dta_scan_delim <- function(path, delim = ",", quote = "\"", blocks = integer(0), chunk = 8 * 1048576,
                           source = path, max_line = max(`__DTAtools_max_line__`, 2 * blocks)) {
  input <- dta_byte_source(path)
  on.exit(input$close())

  lf <- as.raw(0x0a)
  cr <- as.raw(0x0d)
  q <- if (nzchar(quote)) charToRaw(quote) else NULL
  d <- charToRaw(delim)
  find <- function(byte, x) grepRaw(byte, x, all = TRUE, fixed = TRUE)

  records <- 0
  inside <- FALSE
  open <- FALSE
  after_quote <- NA_real_
  nul <- NA_real_
  head_end <- NA_real_ # where the first line that holds something ends
  cut <- logical(length(blocks))
  base <- 0 # position of the piece's first byte in the stream

  # The byte after a closing quote has to end the field.
  check_after <- function(piece, closing, escaped = NULL) {
    closing <- closing[closing < length(piece)]
    if (!length(closing)) {
      return(invisible())
    }
    nxt <- piece[closing + 1L]
    ok <- nxt == d | nxt == lf | nxt == cr
    if (!is.null(escaped)) ok <- ok | nxt == escaped
    if (!all(ok)) after_quote <<- min(after_quote, base + closing[!ok][[1L]], na.rm = TRUE)
  }

  # For every line end: is it inside quotes? Sets `inside` for the next piece.
  quote_state <- function(piece, pq, nl) {
    # Fast path: every quote that opens by parity follows a delimiter, a line
    # end or a quote, so no quote is a literal and parity is the state.
    opening <- pq[seq.int(1L + inside, by = 2L, length.out = (length(pq) + !inside) %/% 2L)]
    prev <- piece[opening[opening > 1L] - 1L]
    if (all(prev == d | prev == q | prev == lf | prev == cr)) {
      was <- inside
      closing <- pq[seq.int(if (was) 1L else 2L, by = 2L, length.out = (length(pq) + was) %/% 2L)]
      check_after(piece, closing, escaped = q)
      inside <<- xor(was, length(pq) %% 2L == 1L)
      return(xor(was, findInterval(nl, pq) %% 2L == 1L))
    }
    # Literal quotes: take runs of adjacent quotes. Only a run of odd length
    # changes the state, and one in the middle of an unquoted field is text.
    first <- c(TRUE, diff(pq) != 1L)
    start <- pq[first]
    len <- diff(c(which(first), length(pq) + 1L))
    odd <- len %% 2L == 1L
    at <- start[odd]
    before <- logical(0)
    state <- logical(0)
    if (length(at)) {
      prev <- piece[pmax(at - 1L, 1L)]
      opens <- at == 1L | prev == d | prev == lf | prev == cr
      toggles <- cumsum(opens)
      forced <- cummax(ifelse(opens, 0L, seq_along(at)))
      state <- ((toggles - c(0L, toggles)[forced + 1L]) %% 2L) == 1L
      if (inside) state[forced == 0L] <- !state[forced == 0L]
      before <- c(inside, state[-length(state)])
      # An odd run that leaves the quoted state closes a value at its last quote.
      check_after(piece, (start + len - 1L)[odd][before & !state])
    }
    # A run of even length opens and closes a value within itself when it starts
    # a field.
    even <- start[!odd]
    if (length(even)) {
      was_in <- c(inside, state)[findInterval(even, at) + 1L]
      prev <- piece[pmax(even - 1L, 1L)]
      shuts <- !was_in & (even == 1L | prev == d | prev == lf | prev == cr)
      check_after(piece, (even + len[!odd] - 1L)[shuts])
    }
    out <- c(inside, state)[findInterval(nl, at) + 1L]
    if (length(state)) inside <<- state[[length(state)]]
    out
  }

  # Which candidate block sizes divide one of these 0-based positions.
  mark_cuts <- function(positions, from, to) {
    open <- which(!cut)
    b <- blocks[open]
    first <- ceiling(from / b) * b
    n <- pmax(0, ceiling((to - first) / b))
    if (sum(n) <= 1e6) {
      # One lookup for every multiple of every candidate in the piece: a lookup
      # per candidate hashes `positions` again each time.
      hit <- (rep(first, n) + (sequence(n) - 1) * rep(b, n)) %in% positions
      cut[rep(open, n)[hit]] <<- TRUE
    } else {
      # Tiny blocks, so many multiples.
      for (i in open) {
        if (any(positions %% blocks[[i]] == 0)) cut[[i]] <<- TRUE
      }
    }
  }

  take <- function(piece, n = length(piece)) {
    zero <- grepRaw(as.raw(0L), piece, fixed = TRUE)
    if (length(zero) && zero <= n && is.na(nul)) nul <<- base + zero
    nl <- find(lf, piece)
    at_cr <- find(cr, piece)
    if (length(at_cr)) nl <- sort.int(c(nl, at_cr), method = "radix")
    pq <- if (is.null(q)) integer(0) else find(q, piece)
    if (n < length(piece)) {
      nl <- nl[nl <= n]
      pq <- pq[pq <= n]
    }
    is_in <- if (length(pq)) quote_state(piece, pq, nl) else rep(inside, length(nl))
    if (length(blocks) && any(is_in)) {
      inner <- nl[is_in]
      inner <- inner[inner > 1L]
      inner <- inner[piece[inner] == lf & piece[inner - 1L] == cr]
      if (length(inner)) mark_cuts(base + inner - 1, base, base + n)
    }
    ends <- nl[!is_in]
    # A line end closes a record unless the byte before it is a line end too.
    before <- ends - 1L
    before <- before[before > 0L]
    prev <- piece[before]
    closed <- before[!(prev == lf | prev == cr)]
    if (is.na(head_end) && length(closed)) head_end <<- base + closed[[1L]] + 1
    records <<- records + length(closed)
    open <<- !length(ends) || ends[[length(ends)]] < n
  }

  buf <- raw(0)
  started <- FALSE
  repeat {
    # Never far past the longest line, so that a longer one is met as one.
    got <- input$read(max(1, min(max(chunk, length(buf)), max_line + 1 - length(buf))))
    eof <- length(got) == 0L
    buf <- if (length(buf)) c(buf, got) else got
    if (!started) {
      if (length(buf) < 3L && !eof) next
      started <- TRUE
      if (length(buf) >= 3L && all(buf[1:3] == as.raw(c(0xef, 0xbb, 0xbf)))) {
        buf <- buf[-(1:3)]
        base <- 3
      }
    }
    if (eof) {
      if (length(buf)) take(buf)
      records <- records + open
      break
    }
    # Cut after the last line end that is certainly complete.
    end <- length(buf)
    if (end > 0L && buf[[end]] == cr) end <- end - 1L
    step <- 65536L
    repeat {
      from <- max(1L, end - step + 1L)
      hit <- if (end) which(buf[from:end] == lf | buf[from:end] == cr) else integer(0)
      if (length(hit) || from <= 1L) break
      step <- step * 4L
    }
    if (length(hit)) {
      at <- from + hit[[length(hit)]] - 1L
      take(buf, at)
      buf <- if (at < length(buf)) buf[(at + 1L):length(buf)] else raw(0)
      base <- base + at
    }
    if (length(buf) > max_line) {
      # Before the next read: a small archive can hold a line of any length.
      cli::cli_abort(
        c(
          "{.path {source}} has a line of more than {dta_format_count(max_line)} bytes, which cannot be read.",
          "i" = "Is it a delimited file, and are its lines ended by a line feed or a carriage return?"
        ),
        class = if (records == 0) "dta_header_too_large" else "dta_line_too_long", path = source
      )
    }
  }
  list(
    records = records, open = open, unterminated = inside,
    after_quote = after_quote, nul = nul, cut = cut, head_end = head_end
  )
}

# The candidate read block sizes, the configured one first.
dta_block_candidates <- function() {
  first <- dta_stream_block_size()
  first + (seq_len(min(`__DTAtools_block_candidates__`, .Machine$integer.max - first + 1)) - 1L)
}

#' @title The Scan of a Delivery
#' @description
#' [dta_scan_delim()] with the refusals raised. Its result is not kept: a file's
#' size and modification time do not say what it holds.
#' @param path Path of the file Arrow reads.
#' @param delim,quote Parse settings.
#' @param source The delivered file, for messages.
#' @param blocks Read block sizes to choose from, the preferred one first.
#' @return The scan, with `block`: the read block size to use.
#' @keywords internal
dta_scan_file <- function(path, delim = ",", quote = "\"", source = path, blocks = dta_block_candidates()) {
  scan <- dta_scan_delim(path, delim = delim, quote = quote, blocks = blocks, source = source)

  # A malformed quote in the first line is also a header that cannot be read;
  # for a 0x00 byte see dta_nul_in_header().
  in_header <- function(at) {
    if (is.na(scan$head_end) || isTRUE(at <= scan$head_end)) "dta_header_unreadable"
  }
  if (!is.na(scan$nul)) {
    at <- dta_format_count(scan$nul)
    cli::cli_abort(
      c(
        "{.path {source}} holds a {.val 0x00} byte, which text cannot.",
        "x" = "The first one is at byte {at}.",
        "i" = "This is usually a damaged or binary file, or a wide encoding declared as a narrow one."
      ),
      class = c("dta_nul_byte", if (dta_nul_in_header(path, scan$nul)) "dta_header_unreadable"), path = source
    )
  }
  if (!is.na(scan$after_quote) || scan$unterminated) {
    why <- if (!is.na(scan$after_quote)) {
      paste0("The quote at byte ", dta_format_count(scan$after_quote), " closes a value that goes on after it.")
    } else {
      "The file ends inside a quoted value: a quote is never closed."
    }
    cli::cli_abort(
      c(
        "{.path {source}} is not well-formed delimited text.",
        "x" = "{why}",
        "i" = "A quote inside a quoted value is written twice; a value that holds one is quoted as a whole."
      ),
      class = c("dta_quote_malformed", in_header(scan$after_quote)), path = source
    )
  }

  usable <- which(!scan$cut)
  if (!length(usable)) {
    cli::cli_abort(
      c(
        "{.path {source}} cannot be read without losing part of a value.",
        "x" = "Every read block size from {dta_format_count(blocks[[1L]])} to {dta_format_count(blocks[[length(blocks)]])} bytes starts a block inside a quoted CR LF.",
        "i" = "Load it with {.code options(DTAtools.stream_block_size = )} set to a much larger size."
      ),
      class = "dta_block_size_unusable", path = source
    )
  }
  scan$block <- blocks[[usable[[1L]]]]
  scan
}

#' @title What Arrow Parses for a Delivery
#' @description
#' The file both readers are given, and the scan of it. That file is the
#' delivery itself, or a UTF-8 copy of it: for another encoding, for a
#' compression suffix Arrow does not recognise (`.GZ`), and for a header without
#' a line end, which Arrow cannot read.
#' @param source The delivered file.
#' @param encoding The declared encoding.
#' @param delim,quote,has_header Parse settings.
#' @return A list with `path`, `transcoded`, `scan`, `rows`, the number of data
#'   rows, and `fingerprint`, the state of `path` before it was scanned.
#' @keywords internal
dta_parse_input <- function(source, encoding, delim = ",", quote = "\"", has_header = TRUE) {
  suffix <- tools::file_ext(source)
  copy <- !dta_encoding_is_utf8(encoding) ||
    (tolower(suffix) %in% dta_compression_extensions() && suffix != tolower(suffix))
  path <- if (copy) dta_transcode_to_utf8(source, encoding) else source
  # Taken before the scan, so a file rewritten from here on counts as changed.
  fingerprint <- dta_source_fingerprint(path)
  scan <- dta_scan_file(path, delim = delim, quote = quote, source = source)
  # Arrow cannot skip a header line that has no line end: end it in the copy.
  if (isTRUE(has_header) && scan$records == 1 && scan$open) {
    path <- dta_transcode_to_utf8(source, encoding)
    copy <- TRUE
    if (dta_scan_file(path, delim = delim, quote = quote, source = source)$open) {
      con <- file(path, open = "ab")
      writeBin(as.raw(0x0a), con)
      close(con)
    }
    fingerprint <- dta_source_fingerprint(path)
    scan <- dta_scan_file(path, delim = delim, quote = quote, source = source)
  }
  list(
    path = path, transcoded = copy, scan = scan, fingerprint = fingerprint,
    rows = max(0, scan$records - isTRUE(has_header))
  )
}

# Whether the 0x00 byte at `at` of `path` also says that the header cannot be
# read: it is in the first line that holds something, or a control byte ahead
# of it, which no text has, says that the file is binary. The first 64 KiB
# are asked.
dta_nul_in_header <- function(path, at) {
  input <- dta_byte_source(path)
  on.exit(input$close())
  wanted <- min(at - 1, 65536)
  before <- raw(0)
  while (length(before) < wanted) {
    got <- input$read(wanted - length(before))
    if (!length(got)) break
    before <- c(before, got)
  }
  ends <- which(before == as.raw(10L) | before == as.raw(13L))
  held <- which(!(before == as.raw(10L) | before == as.raw(13L)))
  !length(held) || !any(ends > held[[1L]]) || any(before %in% as.raw(c(1:8, 14:31)))
}

# The one way a lazy table is scanned, so that a test can end a scan early.
dta_batch_reader <- function(x, ...) {
  arrow::Scanner$create(x, ...)$ToRecordBatchReader()
}

# The data rows a complete read of `x` gives: the count of the pre-scan. Refused
# when the file changed since. NULL when `x` is not a dataset DTAtools opened on a
# delimited file -- Parquet, Arrow IPC and data in memory lose no rows unseen,
# and of a record batch reader or a query nothing is known.
dta_expected_rows <- function(x) {
  if (!inherits(x, "Dataset") || inherits(x, "UnionDataset")) {
    return(NULL)
  }
  read <- attr(x, dta_dataset_read_key, exact = TRUE)
  if (is.null(read)) {
    return(NULL)
  }
  # A converted copy would still be read when its delivery is gone.
  if (!identical(read$source, read$path) && !file.exists(read$source)) {
    delivered <- basename(read$source)
    cli::cli_abort(
      "{.file {delivered}} is not there any more; load the delivery again.",
      class = "dta_file_not_found"
    )
  }
  # A converted copy does not change with its delivery, which is asked too.
  outdated <- length(dta_outdated_copy_files(x)) > 0
  if (!outdated && !file.exists(read$path)) {
    return(NULL)
  }
  # Names, types and block size are those of the file as it was opened: a
  # changed one is not read under them.
  if (outdated || !identical(dta_source_fingerprint(read$path), read$fingerprint)) {
    delivered <- basename(read$source)
    cli::cli_abort(
      "{.file {delivered}} changed after it was loaded; run {.fn check} or load it again.",
      class = "dta_delivery_changed"
    )
  }
  read$rows
}

dta_assert_complete_read <- function(n, expected, path = NULL) {
  if (is.null(expected) || n == expected) {
    return(invisible(TRUE))
  }
  cli::cli_abort(
    c(
      "The read of {if (length(path) == 1L) basename(path) else 'the table'} is incomplete, so it gives no result.",
      "x" = "{dta_format_count(n)} of {dta_format_count(expected)} rows were read.",
      "i" = "Run it again. If it fails again, the file holds something its reader cannot parse."
    ),
    class = "dta_read_incomplete"
  )
}

# A reader over `x` that does not end before every counted row was read. A
# caller that stops early is not stopped. `...` goes to the scanner, `of` is the
# table the count is for when `x` is a query over it.
dta_counted_reader <- function(x, ..., of = x) {
  expected <- dta_expected_rows(of)
  path <- dta_single_source_file(of)
  reader <- dta_batch_reader(x, ...)
  seen <- 0
  list(
    schema = reader$schema,
    read_next_batch = function() {
      batch <- reader$read_next_batch()
      if (is.null(batch)) {
        dta_assert_complete_read(seen, expected, path)
      } else {
        seen <<- seen + batch$num_rows
      }
      batch
    },
    read_table = function() {
      table <- reader$read_table()
      dta_assert_complete_read(seen + table$num_rows, expected, path)
      table
    }
  )
}

# A lazy table read into memory, complete or not at all.
dta_collect_table <- function(x) {
  dta_with_read_refusals(dta_counted_reader(x)$read_table(), path = dta_single_source_file(x))
}

# Text that is parsed while it is scanned can lose rows without an error.
dta_is_text_source <- function(source) {
  format <- tryCatch(source$format, error = function(e) NULL)
  !is.null(format) && !inherits(format, c("ParquetFileFormat", "IpcFileFormat", "FeatherFileFormat"))
}

# check() gives no verdict over a text file nobody counted.
dta_refuse_uncounted <- function(x) {
  if (inherits(x, "Dataset") && !is.null(attr(x, dta_dataset_read_key, exact = TRUE))) {
    return(invisible(TRUE))
  }
  if (!any(vapply(dta_lazy_sources(x), dta_is_text_source, logical(1)))) {
    return(invisible(TRUE))
  }
  cli::cli_abort(
    c(
      "This table scans a text file that DTAtools did not open, so a complete read of it cannot be told from a partial one.",
      "i" = "Load the file with {.fn load_file}, or convert it once with {.fn cache_as_parquet}."
    ),
    class = "dta_dataset_not_counted"
  )
}
