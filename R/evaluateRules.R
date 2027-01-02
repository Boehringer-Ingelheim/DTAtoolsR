#' @keywords internal
rule_get_slot <- function(rule, name) {
  fields <- tryCatch(as.list(rule), error = function(e) NULL)
  if (is.null(fields) || !name %in% names(fields)) {
    return(NULL)
  }
  fields[[name]]
}

#' @title Strict Numeric Conversion
#' @description
#' Converts a column to numeric while keeping apart the three cases that a bare
#' `as.numeric()` collapses into a single `NA`:
#'
#' * **missing** -- `NA` or an empty string in the *source*. Not an error: a
#'   missing value neither passes nor violates a numeric rule.
#' * **unconvertible** -- present in the source but not representable as a
#'   number (`"ninety"`, `"N/A"`, `">65"`, the factor level `"high"`). This is
#'   an import error, and the row must not be treated as passing the rule.
#' * **convertible** -- the numeric value is used.
#'
#' Factors are converted through `as.character()` **first**. `as.numeric()` on a
#' factor returns its *integer level codes*, so `factor(c("500", "600", "700"))`
#' reads as `1, 2, 3` and sails through any range rule that admits small
#' integers.
#'
#' Only unrecoverable values are reported as unconvertible. A value that
#' converts but changes representation (`"007"` to `7`, `"1.50"` to `1.5`) is a
#' clean conversion, not an import error.
#'
#' Dates and date-times are converted through their own numeric representation
#' and can never be unconvertible; they are never text that failed to parse.
#' @param x A vector taken from a table column.
#' @return A list with `values` (numeric), `missing` (logical) and
#'   `unconvertible` (logical) -- each the same length as `x` -- together with
#'   `source`, which is `x` itself. The source text of row `i` is *derived* from
#'   `source` on demand by [dta_numeric_raw()] rather than stored as a second,
#'   eagerly built character copy of the whole column.
#' @keywords internal
dta_as_numeric_strict <- function(x) {
  if (inherits(x, "Date") || inherits(x, "POSIXt")) {
    values <- as.numeric(x)
    return(list(
      values = values,
      source = x,
      missing = is.na(values),
      unconvertible = rep(FALSE, length(values))
    ))
  }

  raw <- if (is.factor(x)) as.character(x) else x

  if (is.numeric(raw) || is.logical(raw)) {
    # A 64-bit integer stays one: as a double it would be rounded past 2^53.
    values <- if (inherits(raw, "integer64")) raw else as.numeric(raw)
    return(list(
      values = values,
      source = x,
      missing = is.na(values),
      unconvertible = rep(FALSE, length(values))
    ))
  }

  raw_chr <- as.character(raw)
  # Parsed untrimmed: as.numeric() itself skips surrounding whitespace, so
  # trimming first changes no value -- it only mattered for telling a blank
  # string (missing) from text that failed to parse (unconvertible). That
  # distinction is needed only where parsing yielded NA, which on real data is
  # a handful of rows, so the trimws() pass -- two regex substitutions and a
  # full character-vector reallocation per numeric column per batch on the
  # streaming path -- runs on that subset instead of the whole column.
  values <- dta_cell_number(raw_chr)
  missing <- is.na(raw_chr)
  # as.numeric() also reads hex ("0x1A" is 26) and "Inf" spellings. That is
  # deliberate: the oracle matrix (vc_numeric_edges) and the qualification
  # matrix OQ-TYPE-numeric pin them as valid numbers.
  failed <- is.na(values) & !missing
  if (any(failed)) {
    idx <- which(failed)
    # A blank ("" or whitespace-only) value never parses, so blank rows are a
    # subset of `failed` -- reclassifying them here reproduces the old
    # whole-column `trimws(raw_chr) %in% ""` exactly.
    missing[idx[trimws(raw_chr[idx]) %in% ""]] <- TRUE
  }

  list(
    values = values,
    source = x,
    missing = missing,
    unconvertible = is.na(values) & !missing
  )
}

# A number written as text, read as a data cell is: what a cell is compared with
# goes through here too. A list member by member.
dta_cell_number <- function(x) {
  if (is.list(x)) {
    return(vapply(x, dta_cell_number, numeric(1), USE.NAMES = FALSE))
  }
  if (is.factor(x)) {
    x <- as.character(x)
  }
  values <- suppressWarnings(as.numeric(x))
  if (is.character(x)) dta_reread_overflow(x, values) else values
}

#' @title Re-read Numbers R's Parser Gets Wrong
#' @description
#' R's own text-to-number conversion is not correctly rounded (what was
#' measured is in [columns_specs_from_word()]). It accumulates the digits in a
#' `long double`, which on macOS arm64 is a plain `double`. This function
#' repairs the two cases where that changes what a number is.
#'
#' A whole number written in plain digits whose magnitude is between 2^53 and
#' 2^64 is read again with a correctly rounded reader (arrow's). An 80-bit
#' `long double` holds every such number exactly, so on x86 this changes no
#' reading below 2^64; where the `long double` is a `double`, `as.numeric()` can miss the
#' nearest one. Other spellings (a fraction, an exponent) keep their first
#' reading. On macOS arm64 `as.numeric()` also reads the largest finite double,
#' `"1.7976931348623157e308"`, as `Inf`.
#'
#' The rows that came back infinite and whose text holds a digit are read again
#' with `jsonlite::parse_json()`, which uses the C library's `strtod`. It is not
#' a correctly rounded reader (measured on Windows, it misreads some texts next
#' to a power of two, so the value read can be a neighbour of the number the
#' text denotes), and replacing it by one is a known follow-up. The value is
#' replaced only when that read yields exactly one finite
#' number. A genuine overflow (`"1e400"`) is infinite under both readers, and a
#' spelling the JSON grammar refuses (`"Inf"`, hex, a leading zero) keeps its
#' first reading, so nothing that converted before converts differently on a
#' platform whose parser was already correct.
#' @param raw_chr The character vector that was parsed.
#' @param values `as.numeric(raw_chr)`.
#' @return `values`, with the misread numbers replaced.
#' @keywords internal
dta_reread_overflow <- function(raw_chr, values) {
  big <- which(abs(values) >= 2^53 & abs(values) <= 2^64)
  big <- big[grepl("^[+-]?[0-9]+$", trimws(raw_chr[big]))]
  if (length(big) > 0L) {
    values[big] <- dta_read_doubles(trimws(raw_chr[big]))
  }
  idx <- which(is.infinite(values))
  idx <- idx[grepl("[0-9]", raw_chr[idx])]
  for (i in idx) {
    text <- sub("^\\+", "", trimws(raw_chr[[i]]))
    reread <- tryCatch(
      jsonlite::parse_json(paste0("[", text, "]")),
      error = function(e) NULL
    )
    if (length(reread) == 1L && is.numeric(reread[[1]]) && is.finite(reread[[1]])) {
      values[[i]] <- as.double(reread[[1]])
    }
  }
  values
}

#' @title The Source Text Behind a Strict Numeric Conversion
#' @description
#' Returns the verbatim source text of selected rows of a
#' [dta_as_numeric_strict()] result.
#'
#' The conversion keeps the *source vector* rather than a character rendering of
#' the whole column, because the text is only ever read at the handful of rows
#' that failed to convert -- usually none. On a 200,000-row numeric column the
#' eager character copy was 13 MB against a 1.5 MB column, and one was held per
#' cached column simultaneously.
#'
#' Rendering at the index is exactly equivalent to indexing an eagerly rendered
#' vector, branch by branch:
#'
#' * numeric/logical: the text was `as.character(x)`, and `as.character()` is
#'   elementwise, so `as.character(x[i])` is the same string.
#' * factor: the text was `as.character(x)`, which yields the *labels*, not the
#'   integer level codes. `x[i]` on a factor is still a factor carrying its
#'   levels, so `as.character(x[i])` is the same label.
#' * character: the text was the **untrimmed** `as.character(x)`. `source` is
#'   the untrimmed column, so this must stay untrimmed here too -- the trimming
#'   applies to parsing only.
#' * Date/POSIXt: the text was `as.character(x)`; `[` preserves the class and
#'   the time zone, so formatting at the index is unchanged.
#' @param entry A list returned by [dta_as_numeric_strict()].
#' @param idx An index vector into the column.
#' @return A character vector of the source text at `idx`.
#' @keywords internal
dta_numeric_raw <- function(entry, idx) {
  as.character(entry$source[idx])
}

#' @title Build a Shared Numeric Conversion Cache for a Set of Rules
#' @description
#' Rules that compare a column numerically each convert that column through
#' [dta_as_numeric_strict()] independently. When several rules read the same
#' column, `apply_rules()` would otherwise convert it once per rule; this
#' collects the columns every rule in `rules` reads numerically and converts
#' each of them exactly once.
#' @param df A data.frame.
#' @param rules A list of `DTARule` objects, or `NULL`.
#' @param columns Character, or `NULL` (the default). The columns the rules read
#'   numerically, when the caller has already derived them. Deriving them means
#'   re-parsing every rule's clause structure -- for `col_condition` and
#'   `group_condition` rules that is `dta_normalize_conditions()` over
#'   every clause of every rule -- which is invariant across the batches of one
#'   scan. The streaming driver computes the list once before its batch loop and
#'   passes it here so the parse is not repeated per batch. When `NULL` the list
#'   is derived from `rules` exactly as before. A supplied list is filtered
#'   against `names(df)` on the same terms as a derived one, so a rule naming a
#'   column this frame does not have still yields an empty cache.
#' @return A named list mapping column name to the result of
#'   `dta_as_numeric_strict()` for that column. Empty when `rules` is `NULL`,
#'   empty, or names no columns present in `df`.
#' @keywords internal
dta_build_numeric_cache <- function(df, rules, columns = NULL) {
  if (is.null(rules) || length(rules) == 0) {
    return(list())
  }

  if (is.null(columns)) {
    columns <- unique(unlist(lapply(rules, function(rule) {
      tryCatch(dta_rule_numeric_columns(rule), error = function(e) character(0))
    })))
  }
  columns <- columns[columns %in% names(df)]

  if (length(columns) == 0) {
    return(list())
  }

  stats::setNames(
    lapply(columns, function(col) dta_as_numeric_strict(df[[col]])),
    columns
  )
}

#' @title Look Up a Column's Numeric Conversion, Cached or Not
#' @description
#' The single place the fallback to converting on demand lives: when
#' `numeric_cache` already holds the column's conversion, that is reused;
#' otherwise the column is converted directly.
#' @param df A data.frame.
#' @param column Character. The column name.
#' @param numeric_cache A named list produced by
#'   [dta_build_numeric_cache()], or `NULL`.
#' @return The result of `dta_as_numeric_strict()` for that column.
#' @keywords internal
dta_numeric_cache_get <- function(df, column, numeric_cache = NULL) {
  cached <- if (!is.null(numeric_cache)) numeric_cache[[column]] else NULL

  # A cache is only valid for the exact frame it was built from. If a cache
  # built for a larger (or otherwise different) frame is ever passed in
  # alongside a subset of that frame -- e.g. a future refactor that reuses a
  # table-level cache for a filtered copy -- `cached$values` would silently
  # recycle against `df[[column]]`, producing a wrong-length mask and a wrong
  # violation count instead of an error. Checking the length here means a
  # stale-length cache degrades to a correct recomputation rather than a
  # silent wrong verdict.
  if (!is.null(cached) && length(cached$values) == nrow(df)) {
    return(cached)
  }
  dta_as_numeric_strict(df[[column]])
}

#' @title Operands for a Numeric Comparison
#' @description
#' Returns the column and the bound of a numeric comparison as numbers.
#'
#' Comparing a character column with `>` coerces the *bound* to character and
#' applies locale collation, under which `"9" > "65"` is `TRUE`. Converting both
#' sides first is what makes the comparison mean what it says.
#' @param x The column vector taken from the table.
#' @param value The bound supplied in the specification.
#' @param converted The result of `dta_as_numeric_strict(x)`, when already
#'   available, so `x` is not converted twice for the same comparison.
#' @return A list with the numeric `x` and `value`. A text bound that is no
#'   number (on a date or date-time column: no ISO date) raises
#'   `dta_rule_not_applicable`: compared as it is, it would pass or fail every
#'   row without a word. So does a `Date` or date-time bound on a column that
#'   holds text or numbers, which would compare its days or seconds with the
#'   cells.
#' @keywords internal
dta_numeric_operands <- function(x, value, converted = NULL) {
  value <- dta_without_int64(value)
  dated <- inherits(x, "Date") || inherits(x, "POSIXt")
  if (is.character(x) || is.factor(x) || is.numeric(x)) {
    # The text a file holds, not the days or seconds stored behind a date: a
    # cell such as 20240101100000 is a greater number than those.
    value <- dta_dates_written(value, FALSE, zoned = TRUE)
  }
  text <- any(vapply(as.list(value), function(v) is.character(v) || is.factor(v), logical(1)))
  # Dates and date-times carry their own comparison semantics.
  if (dated) {
    read <- function(v) {
      # Beside a text, a number is read as text too, and refused.
      if (text && !inherits(v, c("Date", "POSIXt"))) {
        dta_zoned_bound(x, as.character(v))
      } else {
        dta_temporal_bound(x, v)
      }
    }
    value <- if (is.list(value)) do.call(c, unname(lapply(value, read))) else read(value)
    return(list(x = x, value = value))
  }

  bound <- value
  if (text || is.list(value)) {
    # A list is read member by member, so a number in it keeps all its digits.
    bound <- dta_cell_number(value)
    unread <- is.na(bound) & !is.na(value)
    if (any(unread)) {
      given <- as.character(value)[unread]
      if (!all(grepl(dta_iso_bound_regex, given) | grepl(dta_zoned_bound_regex, given))) {
        cli::cli_abort(
          "The bound {.val {given}} is not a number.",
          class = "dta_rule_not_applicable"
        )
      }
      # A date for a column that holds none. A table without rows has nothing
      # to compare, and a header-only file is not a failed rule. Asked of the
      # rows, not of their values, so that every batch of a scan answers alike.
      if (length(x) > 0L) {
        cli::cli_abort(
          if (is.numeric(x)) {
            "The bound {.val {given}} is a date, but the column holds numbers, not dates."
          } else {
            "The bound {.val {given}} is a date, but the column holds text, not dates. A column read from a text file such as CSV holds its dates as text, even when it is declared as a date."
          },
          class = "dta_rule_not_applicable"
        )
      }
      return(list(x = rep(NA_real_, length(x)), value = bound))
    }
    exact <- dta_exact_numbers(value)
    if (dta_holds_int64(exact)) {
      bound <- if (length(exact) == 1L) exact[[1L]] else exact
    }
  }

  values <- if (!is.null(converted)) converted$values else dta_as_numeric_strict(x)$values
  dta_refuse_rounded_cells(values, c(as.list(value), as.list(bound)))
  list(x = values, value = bound)
}

# How a date is written in a rule: an ISO date, with or without a time.
dta_iso_bound_regex <- "^\\d{4}-\\d{2}-\\d{2}([ T]\\d{2}:\\d{2}(:\\d{2}([.]\\d+)?)?)?$"

# The same with a time and its offset from UTC: one instant in every time zone.
dta_zoned_bound_regex <- "^(\\d{4}-\\d{2}-\\d{2}[ T]\\d{2}:\\d{2}(:\\d{2}([.]\\d+)?)?)(Z|[+-]([01]\\d|2[0-3]):[0-5]\\d)$"

# The text bound of an ordering operator on a date or date-time column: as
# dta_date_bound() reads it, or with an offset from UTC. The equality operators
# take no offset: on a column that holds text they compare the text as written.
dta_zoned_bound <- function(x, value) {
  if (inherits(x, "Date")) {
    return(dta_date_bound(x, dta_zoned_midnight(value)))
  }
  zoned <- grepl(dta_zoned_bound_regex, value)
  if (!any(zoned)) {
    return(dta_date_bound(x, value))
  }
  offset <- sub("Z", "+00:00", sub(dta_zoned_bound_regex, "\\4", value[zoned]), fixed = TRUE)
  minutes <- as.numeric(substr(offset, 2L, 3L)) * 60 + as.numeric(substr(offset, 5L, 6L))
  clock <- sub(dta_zoned_bound_regex, "\\1", value[zoned])
  read <- numeric(length(value))
  read[zoned] <- as.numeric(dta_date_bound(.POSIXct(0, tz = "UTC"), clock)) -
    ifelse(startsWith(offset, "-"), -60, 60) * minutes
  if (!all(zoned)) {
    read[!zoned] <- as.numeric(dta_date_bound(x, value[!zoned]))
  }
  .POSIXct(read, tz = attr(x, "tzone")[1L])
}

# A midnight with an offset is its date, as dta_temporal_bound() reads one.
dta_zoned_midnight <- function(value) {
  sub("^(\\d{4}-\\d{2}-\\d{2})[ T]00:00(:00([.]0+)?)?(Z|[+-]([01]\\d|2[0-3]):[0-5]\\d)$", "\\1", value)
}

# The text bound of a comparison on a date or date-time column: an ISO date, on
# a date-time column also with a time, read in the column's own time zone.
# as.Date() would read "01/02/2025" as a day in the year 1.
dta_date_bound <- function(x, value) {
  day <- inherits(x, "Date")
  shaped <- grepl(if (day) "^\\d{4}-\\d{2}-\\d{2}$" else dta_iso_bound_regex, value)
  read <- function(text, tz) {
    stamp <- sub("T", " ", text, fixed = TRUE)
    as.POSIXct(
      paste0(stamp, substring(" 00:00:00", nchar(stamp) - 9L)),
      format = "%Y-%m-%d %H:%M:%OS", tz = tz
    )
  }
  # In UTC every time of day exists, so what cannot be read there is no date.
  in_utc <- function(text) if (day) as.Date(text, format = "%Y-%m-%d") else read(text, "UTC")
  unread <- !shaped
  if (any(shaped)) {
    unread[shaped] <- is.na(in_utc(value[shaped]))
  }
  if (any(unread)) {
    cli::cli_abort(
      "The bound {.val {value[unread]}} is not an ISO date such as {.val 2025-01-31}.",
      class = "dta_rule_not_applicable"
    )
  }
  utc <- in_utc(value)
  if (day) {
    return(utc)
  }
  tz <- attr(x, "tzone")[1L]
  if (is.null(tz)) {
    tz <- ""
  }
  parsed <- read(value, tz)
  # Where the clocks jump at midnight, the day starts an hour later.
  bare <- nchar(value) == 10L
  late <- bare & is.na(parsed)
  if (any(late)) {
    parsed[late] <- as.POSIXct(paste(value[late], "01:00:00"), format = "%Y-%m-%d %H:%M:%S", tz = tz)
  }
  # A skipped time is NA on one system and moved forward on another.
  wall <- function(time, zone) format(time, "%Y-%m-%d %H:%M", tz = zone)
  skipped <- is.na(parsed) | (!bare & wall(parsed, tz) != wall(utc, "UTC"))
  if (any(skipped)) {
    zone <- if (nzchar(tz)) tz else Sys.timezone()
    cli::cli_abort(
      "The bound {.val {value[skipped]}} is a time that does not exist in the time zone {.val {zone}}, where the clocks are moved forward over it.",
      class = "dta_rule_not_applicable"
    )
  }
  parsed
}

# A Date or date-time bound as the column holds times. One of the other kind is
# read as the text a rule in YAML would hold, so that days are never compared
# with seconds: a Date is its midnight in the column's time zone, and a
# date-time is a date only at midnight. Anything else is returned as it is.
dta_temporal_bound <- function(x, bound) {
  day <- inherits(x, "Date")
  if (!inherits(bound, if (day) "POSIXt" else "Date")) {
    return(bound)
  }
  if (!day) {
    return(dta_date_bound(x, format(bound, "%Y-%m-%d")))
  }
  text <- format(bound, "%Y-%m-%d %H:%M:%OS3")
  dta_date_bound(x, sub(" 00:00:00[.]000$", "", text))
}

# The operand of equals, not_equals, in and not_in on a date or date-time
# column, read member by member as the bound of a comparison is. A number
# counts days or seconds.
dta_date_equality_bound <- function(x, value) {
  # A vector of dates too: a missing entry of one is a missing member.
  members <- as.list(value)
  if (is.list(value)) {
    # A member may be a vector or a nested sequence: its entries are members.
    members <- unlist(lapply(value, as.list), recursive = FALSE)
    # A missing entry of a list that is not text is the text "NA": no date.
    members <- Filter(function(m) is.character(m) || !is.na(m), members)
  }
  day <- inherits(x, "Date")
  read <- vapply(members, function(m) {
    if (is.na(m)) {
      NA_real_
    } else if (is.character(m) || is.factor(m)) {
      as.numeric(dta_date_bound(x, as.character(m)))
    } else if (inherits(m, "Date") || inherits(m, "POSIXt")) {
      m <- dta_temporal_bound(x, m)
      as.numeric(if (day) m else as.POSIXct(m))
    } else {
      as.numeric(m)
    }
  }, numeric(1))
  if (day) {
    structure(read, class = "Date")
  } else {
    .POSIXct(read, tz = attr(x, "tzone")[1L])
  }
}

#' @title Operand of an Equality or Set Operator Against a Logical Column
#' @description
#' Reads a rule's operand so it can be compared with a logical column. A text
#' operand that is a logical token (`T`, `TRUE`, `true`, `True`, `F`, ... see
#' [dta_as_logical_strict()]) becomes `TRUE`/`FALSE`, and an operand that is
#' already logical (YAML `true`) is kept.
#'
#' Text that is not a token (`yes`, `1`, `" T"`, `tRuE`) can never equal a
#' logical value, and must not abort the evaluation. When the operand holds any,
#' the whole operand is returned as canonical text -- tokens as `"TRUE"` /
#' `"FALSE"`, the rest as written -- which R compares with the logical column
#' through `as.character()`: tokens still match, the rest never do, and
#' `not_equals` still holds for every row it should. An operand holding anything
#' else (a number) is returned unchanged, as it compared before.
#'
#' A missing member is handled as it is on every other column: a logical `NA`
#' inside a list (what a YAML sequence parses to) is compared as the text
#' `"NA"`, so it never matches a missing value, while a missing text entry
#' (`.na.character`) and a missing entry of a plain vector stay missing and do.
#' @param value The operand: a scalar, a vector, or the list a YAML sequence
#'   parses to.
#' @return A logical vector, a character vector, or `value` unchanged.
#' @keywords internal
dta_logical_bound <- function(value) {
  in_list <- is.list(value)
  members <- if (in_list) value else as.list(value)

  if (!all(lengths(members) == 1L)) {
    return(value)
  }

  # One canonical text per member: a token spells TRUE/FALSE and text that is not
  # a token is left exactly as written. A logical NA inside a list is the text
  # "NA" -- `as.character(list(NA))` -- every other missing member stays missing.
  canonical <- character(length(members))
  as_text <- logical(length(members))

  for (i in seq_along(members)) {
    member <- members[[i]]

    if (!(is.logical(member) || is.character(member) || is.factor(member))) {
      return(value)
    }

    text <- as.character(member)
    if (is.na(text)) {
      # Only a logical (or numeric) NA inside a list turns into the text; a
      # missing TEXT entry (YAML .na.character) stays a missing value there.
      as_na_text <- in_list && is.logical(member)
      canonical[[i]] <- if (as_na_text) "NA" else NA_character_
      as_text[[i]] <- as_na_text
    } else if (is.logical(member)) {
      canonical[[i]] <- text
    } else if (is.na(dta_as_logical_token(text))) {
      canonical[[i]] <- text
      as_text[[i]] <- TRUE
    } else {
      canonical[[i]] <- as.character(dta_as_logical_token(text))
    }
  }

  if (any(as_text)) {
    return(canonical)
  }
  as.logical(canonical)
}

#' @title Bound of an Equality or Set Operator Against a Numeric Column
#' @description
#' `equals`/`not_equals`/`in`/`not_in` compare `value` against the raw
#' column, so R's implicit coercion decides the outcome whenever the column
#' is numeric: `1e6 == "1000000"` renders the left side via `as.character()`
#' first and is `FALSE`, while `1000000L == "1000000"` is `TRUE` -- the
#' verdict then depends on int-vs-double storage, which legitimately differs
#' between the streamed (per-batch) and eager (whole-table) narrowing
#' decisions. This coerces `value` to numeric first, but only against a
#' numeric column, and only when every element of `value` parses; a bound
#' that does not parse, or a non-numeric column, is returned unchanged so the
#' comparison stays textual exactly as before.
#'
#' Against a **logical** column the text operands are read as logical tokens
#' instead (see [dta_logical_bound()]): `equals: T` has to match a `TRUE`, which
#' `TRUE == "T"` never does. The test is on the column's class at evaluation
#' time -- what it holds, not what its spec declares -- so a text column of
#' `"T"` that nothing has coerced keeps comparing as text.
#' @param x The column vector taken from the table.
#' @param value The bound supplied for `equals`, `not_equals`, `in`, or
#'   `not_in`.
#' @return `value` as numeric when `x` is numeric and every element of
#'   `value` parses as a number; `value` as logical (or canonical text, see
#'   [dta_logical_bound()]) when `x` is logical; a number written as its plain
#'   decimal text when `x` is text, and a factor, date or date-time as
#'   [as.character()] writes it (a date-time at midnight as its date, in its own
#'   time zone); `value` read as dates when `x` holds dates
#'   or date-times; `value` unchanged otherwise.
#' @keywords internal
dta_equality_bound <- function(x, value) {
  if (is.list(value)) {
    value <- dta_without_int64(value)
  }
  if (inherits(x, "Date") || inherits(x, "POSIXt")) {
    return(dta_date_equality_bound(x, value))
  }

  if (is.logical(x)) {
    return(dta_logical_bound(value))
  }

  if (!is.numeric(x)) {
    # A number meets text as `pattern` matches it: R's own coercion writes the
    # double 100000 as "1e+05", which no cell holds.
    if (is.character(x) || is.factor(x)) {
      # A factor or a date is its text, not the number stored behind it.
      as_written <- function(v) {
        if (is.numeric(v)) dta_numeric_text(v) else if (is.object(v)) as.character(v) else v
      }
      return(if (is.list(value)) lapply(value, as_written) else as_written(value))
    }
    return(value)
  }

  # A 64-bit integer on either side, or a whole number past 2^53 written as
  # text, is read member by member: unlist() would read its bits, and
  # as.numeric() would round it. A set of one is its one value.
  exact <- dta_exact_numbers(value)
  # The operand as written too: past 2^63 it is no 64-bit integer.
  dta_refuse_rounded_cells(x, c(as.list(value), exact))
  if (inherits(x, "integer64") || dta_holds_int64(exact)) {
    # As against a double: beside text that is no number, or in a list with no
    # number at all, an NA of a list is the text "NA" and no missing value.
    # NA_character_ (YAML `~`) stays one.
    words <- vapply(exact, function(v) is.character(v) && !is.na(v), logical(1))
    if (is.list(value) && (any(words) || !any(vapply(exact, mode, "") == "numeric"))) {
      exact <- lapply(exact, function(v) if (!is.character(v) && isTRUE(is.na(v))) "NA" else v)
    }
    return(if (length(exact) == 1L) exact[[1L]] else exact)
  }
  # A list is judged member by member: unlist() would coerce the numbers in
  # `[0.30000000000000004, "5"]` or `[0.30000000000000004, ~]` (the missing
  # entry is NA_character_) to text, which keeps only 15 significant digits and
  # drops the match of a value that needs 16 or 17. A number stays as written,
  # text is parsed, a missing entry is a missing number; all-or-nothing as below.
  if (is.list(value) && length(value) > 0L && all(lengths(value) == 1L)) {
    kind <- vapply(value, function(el) {
      if (is.na(el)) {
        "na"
      } else if (is.numeric(el)) {
        "num"
      } else if (is.character(el) || is.factor(el)) {
        "chr"
      } else {
        "other"
      }
    }, character(1))
    if (!any(kind == "other") && any(kind != "na")) {
      parsed <- vapply(seq_along(value), function(i) {
        switch(kind[[i]],
          na = NA_real_,
          num = as.numeric(value[[i]]),
          chr = if (is.numeric(exact[[i]])) exact[[i]] else NA_real_
        )
      }, numeric(1))
      return(if (any(is.na(parsed) & kind != "na")) value else parsed)
    }
  }
  values <- unlist(value, use.names = FALSE)
  if (is.numeric(values)) {
    return(values)
  }
  if (!is.character(values) && !is.factor(values)) {
    return(value)
  }
  parsed <- dta_cell_number(as.character(values))
  # All-or-nothing: only when EVERY non-missing element parses does the
  # comparison go numeric. A mixed set like c("1", "UNK") keeps today's
  # string behaviour, which is predictable and backward compatible.
  if (any(is.na(parsed) & !is.na(values))) {
    return(value)
  }
  parsed
}

#' @title Rule: col_range
#' @param rule A DTARule object of type `"col_range"`. Expected slots:
#'   - `@id` character
#'   - `@type` = "col_range"
#'   - the target column, `@columns` (as [DTARuleColRange()] stores it).
#'     Exactly one column is required.
#'   - the bounds, spelled either `@min` and `@max` (what [DTARuleColRange()]
#'     stores, including when it was constructed from `range =`) or a
#'     `@range` numeric(2) giving inclusive lower and upper bounds.
#'
#'   Both spellings resolve through `dta_range_target()`, so a rule read from
#'   YAML and one built in R behave identically.
#' @param df A data.frame to validate. A lazy table is refused
#'   (condition class `dta_lazy_table_refused`).
#' @param numeric_cache A named list from [dta_build_numeric_cache()] mapping
#'   column name to its cached numeric conversion, or `NULL` to convert on
#'   demand.
#' @description Ensures all non-missing values in the rule's target column
#' (`rule@columns`) fall within an **inclusive** numeric range
#' `[lower, upper]`. Missing values are ignored. A value that is present but
#' cannot be converted to a number counts as a violation.
#' @return A list with elements `id`, `valid`, and `message`.
#' @examples
#' df <- data.frame(AGE = c(34, 71, 12))
#' rule <- DTARuleFactory("adult_age", "col_range", columns = "AGE", min = 18, max = 65)
#'
#' # Two rows fall outside the inclusive band, so the rule fails.
#' rule_check_range(rule, df)
#' @export
rule_check_range <- function(rule, df, numeric_cache = NULL) {
  check_rule_class(rule)
  dta_refuse_lazy_rows(df)
  target <- dta_range_target(rule)
  violated <- dta_range_violated(rule, df, numeric_cache)

  if (any(violated)) {
    list(
      id = rule@id,
      valid = FALSE,
      message = dta_range_violation_message(
        rule@id, sum(violated), target$col, target$range
      )
    )
  } else {
    list(id = rule@id, valid = TRUE, message = NULL)
  }
}

#' @title Target Columns of a Rule
#' @description
#' Reads the `columns` slot of a rule. Four call sites share this one place.
#' @param rule A rule object.
#' @return The slot's value -- a character vector -- or `NULL` when the rule
#'   names no target either way.
#' @keywords internal
dta_rule_target_columns <- function(rule) {
  rule_get_slot(rule, "columns")
}

#' @title Resolved Column and Bounds of a Range Rule
#' @description
#' A range rule may state its bounds as `range` or as `min`/`max`, and its
#' target as `columns`. Resolving that once, here, keeps every
#' caller agreeing about what the rule actually says.
#' @param rule A range rule.
#' @return A list with `col` and `range`.
#' @keywords internal
dta_range_target <- function(rule) {
  col <- dta_rule_target_columns(rule)

  if (length(col) != 1) {
    cli::cli_abort(
      "Range rules require exactly one target column.",
      class = "dta_rule_range_columns"
    )
  }

  range <- rule_get_slot(rule, "range")
  if (is.null(range)) {
    min_value <- rule_get_slot(rule, "min")
    max_value <- rule_get_slot(rule, "max")
    if (!is.null(min_value) && !is.null(max_value)) {
      # A list, not c(): c() of a double and a 64-bit integer reads its bits.
      range <- list(min_value, max_value)
    }
  }

  # Bound by bound: a 64-bit integer past 2^53 stays one, beside a double.
  range <- lapply(as.list(range), dta_without_int64)
  if (length(range) != 2 || !all(vapply(range, is.numeric, logical(1)))) {
    cli::cli_abort("Range rules require numeric bounds via 'range' or 'min'/'max'.")
  }

  list(col = col, range = range)
}

#' @title Rows a Range Rule Counts as Violations
#' @description
#' The per-row violation mask for a range rule.
#'
#' This exists so that evaluating a whole table and evaluating one batch of it
#' cannot drift apart: both go through this function, and a violation is
#' whatever this says it is. A count is an associative reduction over the mask,
#' which is what lets a batched scan reproduce a whole-table answer exactly.
#' @param rule A range rule.
#' @param df A data.frame.
#' @param numeric_cache A named list from [dta_build_numeric_cache()], or
#'   `NULL` to convert the column on demand.
#' @return A logical vector with one element per row.
#' @keywords internal
dta_range_violated <- function(rule, df, numeric_cache = NULL) {
  target <- dta_range_target(rule)
  col <- target$col

  if (!col %in% names(df)) {
    cli::cli_abort(
      "Column '{col}' not found in table.",
      class = "dta_rule_not_applicable"
    )
  }

  converted <- dta_numeric_cache_get(df, col, numeric_cache)
  dta_refuse_rounded_cells(converted$values, target$range)
  in_range <- dta_compare(converted$values, ">=", target$range[[1]]) &
    dta_compare(converted$values, "<=", target$range[[2]])

  # A genuinely missing value is ignored: it neither passes nor violates.
  # A value that is present but not representable as a number is a violation,
  # not a pass -- `any(!in_range, na.rm = TRUE)` used to drop it silently, so
  # c("ninety", "N/A", ">65") reported a clean 18..65 range.
  (in_range %in% FALSE) | converted$unconvertible
}

#' @title Message for a Range Rule Violation
#' @param id Character. The rule id.
#' @param n Integer. Number of violating rows.
#' @param col Character. The column checked.
#' @param range Numeric. The inclusive bounds.
#' @return A single string.
#' @keywords internal
dta_range_violation_message <- function(id, n, col, range) {
  # dta_format_count(), not %d: the streaming path hands in a double counter,
  # and sprintf("%d", <double past .Machine$integer.max>) errors rather than
  # rendering -- after the whole scan has already run.
  sprintf(
    "Rule '%s' violated: %s rows where %s not in range [%s, %s]",
    id, dta_format_count(n), col, range[[1]], range[[2]]
  )
}

#' @title Rule: col_unique
#' @param rule A DTARule object of type `"col_unique"`. Expected slots:
#'   - `@id` character
#'   - `@type` = "col_unique"
#'   - the target columns, `@columns` (as [DTARuleColUnique()] stores them).
#'     Several columns are checked as a combination: it is the tuple that
#'     must be unique.
#' @param df A data.frame to validate. A lazy table is refused
#'   (condition class `dta_lazy_table_refused`).
#' @param numeric_cache A named list from [dta_build_numeric_cache()], or
#'   `NULL`. Ignored: uniqueness never compares columns numerically, but the
#'   parameter is accepted so `apply_rules()` can dispatch to every rule
#'   function uniformly.
#' @description Ensures that the values of the target column, or the
#' combination of values across several target columns, are unique. Repeated
#' `NA` values count as duplicates, as in base R `duplicated()`.
#' @return A list with elements `id`, `valid`, and `message`.
#' @examples
#' df <- data.frame(SUBJID = c("S1", "S2", "S2"), stringsAsFactors = FALSE)
#' rule <- DTARuleFactory("unique_subject", "col_unique", columns = "SUBJID")
#'
#' # "S2" appears twice.
#' rule_check_unique(rule, df)
#' @export
rule_check_unique <- function(rule, df, numeric_cache = NULL) {
  check_rule_class(rule)
  dta_refuse_lazy_rows(df)
  cols <- dta_unique_columns(rule)

  missing_cols <- setdiff(cols, names(df))
  if (length(missing_cols) > 0) {
    cli::cli_abort(
      "Column{?s} not found in table: {paste(missing_cols, collapse = ', ')}",
      class = "dta_rule_not_applicable"
    )
  }

  # The actual duplicate count is delegated to `dta_count_duplicates()`
  # (R/arrowCompute.R), which owns the R reference implementation (including
  # the double-key fallback documented there) and, only when opted in via
  # `options(DTAtools.use_arrow_compute = TRUE)`, an Arrow-accelerated path.
  n_duplicates <- dta_count_duplicates(df, cols)

  if (n_duplicates > 0) {
    list(
      id = rule@id,
      valid = FALSE,
      message = dta_unique_violation_message(rule@id, n_duplicates, cols)
    )
  } else {
    list(id = rule@id, valid = TRUE, message = NULL)
  }
}

#' @title Normalise a condition mapping
#' @description
#' Brings the `condition` / `then` clause of a conditional rule into the
#' canonical named-list form `list(<column> = list(<operator> = <value>))`.
#'
#' YAML authors legitimately write the clause as a sequence of single-column
#' mappings:
#'
#' ```yaml
#' condition:
#'   - VISIT:
#'       equals: V03
#' ```
#'
#' which `yaml::read_yaml()` parses into an **unnamed** list. That form is
#' unambiguous (a column may be constrained only once), so it is accepted and
#' folded into the named form rather than rejected. Anything that cannot be
#' interpreted -- a bare character string, an entry that does not name its
#' column, or the same column named twice -- aborts with an explicit message.
#' @param conditions The raw clause as supplied by the user or the YAML parser.
#' @param arg Name of the clause, used in error messages.
#' @return A named list of column conditions, possibly empty.
#' @keywords internal
dta_normalize_conditions <- function(conditions, arg = "condition") {
  if (is.null(conditions)) {
    return(list())
  }

  if (is.character(conditions)) {
    cli::cli_abort(c(
      "{.arg {arg}} must map column names to operators, not a character string.",
      x = "Got the string {.val {conditions}}.",
      i = "Write conditions as {.code list(VISIT = list(equals = \"V03\"))}."
    ))
  }

  if (!is.list(conditions)) {
    cli::cli_abort(c(
      "{.arg {arg}} must be a list mapping column names to operators.",
      x = "Got an object of type {.cls {class(conditions)}}."
    ))
  }

  if (length(conditions) == 0L) {
    return(list())
  }

  clause_names <- names(conditions)
  if (!is.null(clause_names) && all(nzchar(clause_names))) {
    return(dta_check_condition_arity(conditions, arg))
  }

  # YAML sequence form: fold the sequence of single-column mappings into one
  # named mapping.
  out <- list()
  for (i in seq_along(conditions)) {
    entry_name <- if (is.null(clause_names)) "" else clause_names[[i]]

    entry <- if (nzchar(entry_name)) {
      conditions[i]
    } else {
      conditions[[i]]
    }

    # A sequence entry must be `<column>: <operator mapping>`. Requiring the
    # value to be a mapping is what separates a real entry from an operator
    # mapping that forgot to name its column: `- equals: V03` would otherwise be
    # silently read as a column literally called "equals".
    entry_is_column_mapping <- is.list(entry) &&
      length(entry) > 0L &&
      !is.null(names(entry)) &&
      all(nzchar(names(entry))) &&
      all(vapply(entry, is.list, logical(1)))

    if (!entry_is_column_mapping) {
      cli::cli_abort(c(
        "{.arg {arg}} entry {i} must name the column it applies to.",
        i = "A sequence entry looks like {.code - VISIT:} followed by its operators."
      ))
    }

    for (column_name in names(entry)) {
      if (column_name %in% names(out)) {
        cli::cli_abort(c(
          "{.arg {arg}} constrains column {.field {column_name}} more than once.",
          i = "Merge the operators for {.field {column_name}} into a single entry."
        ), class = "dta_condition_duplicate_error")
      }
      out[column_name] <- entry[column_name]
    }
  }

  dta_check_condition_arity(out, arg)
}

#' @title Check How Many Values Each Condition Operator Was Given
#' @description
#' The comparison operators are applied element-wise by R, so a value of the
#' wrong length is never an error at evaluation time -- it is a silently wrong
#' verdict. `equals: [A, B]` compared `x == c("A", "B")` with recycling, so the
#' rows alternated between the two values and the outcome depended on row
#' order; `range: [0, 100, 5]` dropped the third bound; `range: 25` compared
#' against `NA` and flagged every row; a vector `pattern` used its first
#' element only. Every construction and evaluation path goes through
#' [dta_normalize_conditions()], so checking here rejects such a clause when the
#' rule is built, before any data is read.
#'
#' A nested sequence, such as a YAML alias inside a list, is its entries: the
#' operand is returned as the flat list, so that the evaluation, the linter, the
#' rule text and an export all read it alike. A list of one entry is that
#' entry, except one `NA`, and one factor, date or date-time: those stay lists,
#' so `pattern` and a numeric column see the number stored behind the entry. A
#' `~` in a list counts as a value.
#'
#' Unknown operators are left to [dta_condition_mask()], which already aborts
#' on them with the list of supported ones.
#' @param conditions A named list of column conditions, as returned by
#'   [dta_normalize_conditions()].
#' @param arg Name of the clause, used in error messages.
#' @return `conditions`, with every nested list operand flattened.
#' @keywords internal
dta_check_condition_arity <- function(conditions, arg = "condition") {
  single <- c(
    "equals", "equal", "not_equals", "not_equal",
    "greater", "less", "greater_equal", "less_equal",
    "min", "max", "pattern"
  )

  # Read by name, a second entry of the same name is never looked at.
  dta_refuse_twice <- function(given, what) {
    twice <- unique(given[duplicated(given)])
    if (length(twice) > 0L) {
      cli::cli_abort(
        "{.arg {arg}}: {what} {.field {twice}} more than once.",
        class = "dta_condition_duplicate_error"
      )
    }
  }
  dta_refuse_twice(names(conditions), "constrains column")

  for (column_name in names(conditions)) {
    clause <- conditions[[column_name]]
    if (!is.list(clause) || is.null(names(clause))) {
      next
    }
    dta_refuse_twice(names(clause), paste0("column ", column_name, " has operator"))
    for (operator in names(clause)) {
      value <- clause[[operator]]
      # A member that is not one value or a `~`: a sequence, or an empty vector.
      # A list of one entry is that entry: YAML reads [x] so, JSON does not. A
      # list of one NA, which neither file gives, stays: on text it is "NA".
      if (is.list(value) && ((length(value) == 1L && !isTRUE(is.na(value[[1]]))) ||
        any(vapply(value, function(m) is.list(m) || (length(m) != 1L && !is.null(m)), logical(1))))) {
        value <- dta_flat_members(value)
        # YAML gives a flat list written of one type as a vector: so here.
        if (all(lengths(value) == 1L) && !any(vapply(value, is.object, logical(1))) &&
          length(unique(vapply(value, typeof, ""))) == 1L) {
          value <- unlist(value)
        }
        conditions[[column_name]][operator] <- list(value)
      }
      # unlist() alone would drop a `~` and count one value less.
      flat <- if (is.list(value)) {
        unlist(lapply(value, function(m) if (is.null(m)) NA else m), use.names = FALSE)
      } else {
        value
      }
      n <- length(flat)
      missing <- n > 0L && anyNA(flat)

      problem <- if (operator %in% single) {
        if (n != 1L || missing) "exactly one non-missing value" else NULL
      } else if (identical(operator, "range")) {
        if (n != 2L || missing) "exactly two non-missing values, the lower and upper bound" else NULL
      } else if (operator %in% c("in", "not_in")) {
        # A missing member is allowed: `in: [A, ~]` deliberately selects the
        # rows that are A or missing. Count list members, not the flattened
        # vector: unlist() drops a YAML `~`, so `in: [~]` would count none.
        if (length(value) < 1L) "one or more values" else NULL
      } else if (identical(operator, "empty")) {
        if (!(isTRUE(flat) || isFALSE(flat))) "a single TRUE or FALSE" else NULL
      } else {
        NULL
      }

      if (!is.null(problem)) {
        got <- if (n == 0L) "no value" else paste0(n, if (n == 1L) " value" else " values")
        hint <- if (operator %in% c("equals", "equal") && n > 1L) {
          c(i = "To accept any of several values, use {.code in:} instead of {.code {operator}:}.")
        } else if (operator %in% c("not_equals", "not_equal") && n > 1L) {
          c(i = "To reject several values, use {.code not_in:} instead of {.code {operator}:}.")
        } else {
          NULL
        }
        cli::cli_abort(
          c(
            "{.arg {arg}}: operator {.field {operator}} on column {.field {column_name}} needs {problem}.",
            x = "It was given {got}.",
            hint
          ),
          class = "dta_condition_arity_error"
        )
      }

      # YAML reads an unquoted yes, no, on or off as a logical, which a numeric
      # comparison would take for 1 or 0.
      if (operator %in% dta_numeric_condition_operators() && dta_holds_logical(value)) {
        cli::cli_abort(
          "{.arg {arg}}: operator {.field {operator}} on column {.field {column_name}} needs a number, not {.code TRUE} or {.code FALSE}.",
          class = "dta_condition_bound_error"
        )
      }

      # A malformed `<<yyyyMMdd>>` date mask is refused when the rule is built,
      # not first when check() evaluates it. A factor is matched as its text.
      if (identical(operator, "pattern") && is.factor(flat)) {
        flat <- as.character(flat)
      }
      if (identical(operator, "pattern") && is.character(flat)) {
        mask_problem <- dta_date_pattern_problem(flat)
        if (!is.null(mask_problem)) {
          cli::cli_abort(
            c(
              "{.arg {arg}}: operator {.field pattern} on column {.field {column_name}} has an invalid date mask.",
              x = "{mask_problem}"
            ),
            class = "dta_date_pattern_invalid"
          )
        }
        if (length(flat) == 1L && !is.na(flat)) {
          expanded <- dta_expand_date_pattern_tokens(flat)
          # A pattern with a character beyond Latin-1 compiles in UTF-8 only,
          # which is how it is matched against values that are not ASCII.
          problem <- if (dta_pattern_sets_limit(expanded)) {
            "sets a matching limit of its own, which is not allowed."
          } else if (!dta_pattern_compiles(expanded) && !dta_pattern_compiles(paste0("(*UTF)", expanded))) {
            "is not a valid regular expression."
          }
          if (!is.null(problem)) {
            cli::cli_abort(
              "{.arg {arg}}: operator {.field pattern} on column {.field {column_name}} {problem}",
              class = "dta_spec_invalid_pattern"
            )
          }
        }
      }
    }
  }

  conditions
}

#' @title Evaluate one operator of a column condition
#' @description
#' Returns the row mask for a single `<operator>: <value>` pair. Unrecognised
#' operators abort, naming both the column and the offending key.
#' @param column_name Name of the column being tested.
#' @param operator The operator key supplied in the specification.
#' @param value The value supplied for that operator.
#' @param x The column vector taken from the table.
#' @param converted The result of `dta_as_numeric_strict(x)`, when already
#'   available, so a numeric operator does not convert `x` again.
#' @return A logical vector, one element per row of the table.
#' @keywords internal
dta_condition_mask <- function(column_name, operator, value, x, converted = NULL) {
  # Numeric comparisons must compare numbers. Applied to the raw column, `>` on
  # a character vector coerces the bound to character and compares by locale
  # collation, so AGE = c("9", "700") passed `greater: 65` because "9" sorts
  # after "65". Equality and set operators go through the same treatment, but
  # only conditionally (see below). `pattern` and `empty` never convert the
  # column to numbers: `pattern` matches the column's text (see
  # `dta_pattern_mask()`) and `empty` looks at the raw column.
  if (operator %in% dta_numeric_condition_operators()) {
    operands <- dta_numeric_operands(x, value, converted)
    x <- operands$x
    value <- operands$value
  }

  # The equality and set operators compare numbers as numbers when both sides
  # are numbers. Left to R's implicit coercion, `x == "1000000"` renders x via
  # as.character(), so a double 1e6 fails a bound its integer twin passes --
  # the verdict then depends on int-vs-double storage, which legitimately
  # differs between the streamed (per-batch) and eager (whole-table)
  # narrowing decisions. A bound that does not parse as a number keeps the
  # string comparison exactly as before, and non-numeric columns (Char ids
  # with leading zeros above all) are never touched.
  if (operator %in% c("in", "not_in") && is.list(value)) {
    # YAML `~` reads as NULL: unlist() would drop it and `%in%` would match the
    # text "NULL". Make it a missing member, so `in: [A, ~]` matches A or NA.
    # Same as a missing text entry (YAML .na.character), which already works.
    value[lengths(value) == 0L] <- list(NA_character_)
  }
  if (operator %in% c("equals", "equal", "not_equals", "not_equal", "in", "not_in")) {
    value <- dta_equality_bound(x, value)
  }

  switch(operator,
    equals = ,
    equal = dta_compare(x, "==", value),
    not_equals = ,
    not_equal = dta_compare(x, "!=", value),
    `in` = dta_in(x, value),
    not_in = !dta_in(x, value),
    greater = dta_compare(x, ">", value),
    less = dta_compare(x, "<", value),
    greater_equal = dta_compare(x, ">=", value),
    less_equal = dta_compare(x, "<=", value),
    range = dta_compare(x, ">=", value[[1]]) & dta_compare(x, "<=", value[[2]]),
    pattern = dta_pattern_mask(x, value),
    empty = {
      empty_mask <- is.na(x)

      if (is.character(x)) {
        empty_mask <- empty_mask | trimws(x) == ""
      } else if (is.factor(x)) {
        x_chr <- as.character(x)
        empty_mask <- is.na(x_chr) | trimws(x_chr) == ""
      }

      if (isTRUE(value)) empty_mask else !empty_mask
    },
    cli::cli_abort(c(
      "Unsupported condition operator {.val {operator}} for column {.field {column_name}}.",
      i = "Supported operators: {.val {dta_condition_operators()}}."
    ))
  )
}

#' @title Rows a Pattern Selects
#' @description
#' The row mask of the `pattern` operator: which values of `x` the regular
#' expression matches. It is the one definition of `pattern` for every rule
#' path (a whole table in memory, a table scanned in batches, the row preview
#' and the grouped conditions all reach it through [dta_condition_mask()]).
#'
#' - **A missing value never matches**, and neither does an empty string, whatever
#'   the expression: `^$` and `.*` select neither. Text of spaces only is text and
#'   is matched like any other; `empty` is the operator that treats blanks as
#'   empty. A `NaN` is a missing value of a numeric column.
#' - **A number is matched as its plain decimal text**, never in scientific
#'   notation: `100000` is `"100000"` and `0.00001` is `"0.00001"`, not `"1e+05"`
#'   and `"1e-05"`. A whole number is written out in full, a fraction to at most
#'   15 significant digits, so a fraction that needs more can read as a whole
#'   number. A whole number gets one verdict whether it is held as an integer or
#'   as a double (a column read as `SAS Int` holds integers, the same numbers
#'   read as `SAS Num` hold doubles). This is the text a column's `pattern` is
#'   matched against too (see `dta_numeric_text()`).
#' - Any other value (a factor, a logical, a date) is matched as `as.character()`
#'   writes it, so a logical is `"TRUE"` or `"FALSE"`.
#'
#' A column's own `pattern` (`dta_check_column_spec()`) is a different question
#' -- may this value stand in the column -- and keeps judging an empty string as
#' any other text.
#' @param x The column vector taken from the table.
#' @param pattern The regular expression, a single string, in which a `<<...>>`
#'   date mask is expanded first.
#' @return A logical vector, one element per element of `x`, never `NA`. A value
#'   the matcher cannot decide raises `dta_rule_not_applicable`: the rule
#'   then counts as not evaluated, never as passed.
#' @keywords internal
dta_pattern_mask <- function(x, pattern) {
  text <- if (is.numeric(x)) dta_numeric_text(x) else as.character(x)
  # is.na(x), not is.na(text): the text of a NaN is "NaN", which `.*` would match.
  asked <- which(!is.na(x) & nzchar(text))
  expanded <- dta_expand_date_pattern_tokens(pattern)
  hit <- logical(length(text))
  hit[asked] <- dta_spec_pattern_match(text[asked], expanded)
  # A missing pattern answers NA, as grepl() does; a rule cannot hold one.
  if (anyNA(hit) && !is.na(pattern)) {
    cli::cli_abort(
      "Pattern {.val {pattern}} could not be matched against every value: the match limit was reached, or a value is not valid UTF-8.",
      class = "dta_rule_not_applicable"
    )
  }
  hit
}

#' @title Supported condition operators
#' @description The operator keys accepted inside a conditional rule clause.
#' @return A character vector of operator names.
#' @keywords internal
dta_condition_operators <- function() {
  c(
    "equals", "equal", "not_equals", "not_equal", "in", "not_in",
    "greater", "less", "greater_equal", "less_equal",
    "min", "max", "range", "pattern", "empty"
  )
}

#' @title Condition Operators That Compare Numbers
#' @description
#' The subset of `dta_condition_operators()` that always go through
#' `dta_numeric_operands()`. Equality and set operators (`equals`,
#' `not_equals`, `in`, `not_in`) also compare numerically, but only
#' conditionally -- see `dta_equality_bound()`; the text (`pattern`) and
#' emptiness (`empty`) operators never convert the column to numbers.
#' @return A character vector of operator names.
#' @keywords internal
dta_numeric_condition_operators <- function() {
  c("greater", "less", "greater_equal", "less_equal", "min", "max", "range")
}

#' @title Rows Whose Condition Clause Cannot Be Decided
#' @description
#' Marks the rows for which a clause is `NA` because a value it compares
#' numerically is **unconvertible** -- `AGE = "ninety-five"` under
#' `greater: 18` -- as opposed to merely missing.
#'
#' The two look identical in the mask returned by `evaluate_conditions()` and
#' must not be resolved the same way; see [dta_condition_in_scope()].
#' @param conditions A clause, in either the named or the YAML sequence form.
#' @param df A data.frame.
#' @param numeric_cache A named list from [dta_build_numeric_cache()], or
#'   `NULL` to convert each column on demand.
#' @return A logical vector with one element per row of `df`, never `NA`.
#' @keywords internal
dta_condition_undecidable <- function(conditions, df, numeric_cache = NULL) {
  conditions <- dta_normalize_conditions(conditions)
  out <- rep(FALSE, nrow(df))
  numeric_operators <- dta_numeric_condition_operators()

  for (column_name in names(conditions)) {
    if (!column_name %in% names(df)) {
      next
    }
    if (!any(names(conditions[[column_name]]) %in% numeric_operators)) {
      next
    }

    x <- df[[column_name]]
    # Dates and date-times bypass dta_as_numeric_strict() in
    # dta_numeric_operands(), so they can never be unconvertible here either.
    if (inherits(x, "Date") || inherits(x, "POSIXt")) {
      next
    }

    out <- out | dta_numeric_cache_get(df, column_name, numeric_cache)$unconvertible
  }

  out
}

#' @title Rows a Conditional Rule's IF Clause Applies To
#' @description
#' Resolves the three-valued IF mask into the two-valued "is this row in scope"
#' answer the rule needs.
#' @details
#' `NA` in the IF clause has two causes that must be resolved differently:
#'
#' * the value is **missing** -- nothing is known about the row, so the
#'   condition genuinely does not apply and the row is out of scope.
#' * the value is **unconvertible** -- the row stays in scope. Dropping it
#'   would let a row whose THEN clause definitively fails escape the rule
#'   altogether, which is exactly what [dta_as_numeric_strict()] forbids: an
#'   unconvertible value must not be treated as passing.
#'
#' A row that fails some *other* predicate of the clause outright is out of
#' scope regardless, because the clause is a conjunction and one determinate
#' `FALSE` settles it.
#' @param conditions The rule's IF clause.
#' @param df A data.frame.
#' @param if_rows The mask returned by `evaluate_conditions()` for `conditions`.
#' @param numeric_cache A named list from [dta_build_numeric_cache()], or
#'   `NULL` to convert each column on demand.
#' @return A logical vector with one element per row of `df`, never `NA`.
#' @keywords internal
dta_condition_in_scope <- function(conditions, df, if_rows, numeric_cache = NULL) {
  undecided <- is.na(if_rows)
  if (!any(undecided)) {
    return(if_rows)
  }

  if_rows[undecided] <- dta_condition_undecidable(conditions, df, numeric_cache)[undecided]
  if_rows
}

#' @title Columns a Rule Compares Numerically
#' @description
#' Names the columns whose values this rule reads as numbers. These are the
#' columns scanned for values that are present but not representable as a
#' number, which is what the import axis reports.
#' @param rule A `DTARule` object.
#' @return A character vector of column names, possibly empty.
#' @keywords internal
dta_rule_numeric_columns <- function(rule) {
  type <- rule@type

  if (identical(type, "col_range")) {
    return(as.character(dta_rule_target_columns(rule)))
  }

  if (identical(type, "col_condition")) {
    clauses <- c(
      dta_normalize_conditions(rule_get_slot(rule, "condition"), arg = "condition"),
      dta_normalize_conditions(rule_get_slot(rule, "then"), arg = "then")
    )

    if (length(clauses) == 0) {
      return(character(0))
    }

    numeric_ops <- dta_numeric_condition_operators()
    is_numeric_clause <- vapply(
      clauses,
      function(condition) {
        is.list(condition) && any(names(condition) %in% numeric_ops)
      },
      logical(1)
    )

    return(unique(as.character(names(clauses)[is_numeric_clause])))
  }

  if (identical(type, "group_condition")) {
    groups <- rule_get_slot(rule, "conditions")
    if (is.null(groups) || length(groups) == 0) {
      return(character(0))
    }

    all_clauses <- list()
    for (cond_name in names(groups)) {
      normalized <- dta_normalize_conditions(groups[[cond_name]], arg = cond_name)
      all_clauses <- c(all_clauses, normalized)
    }

    if (length(all_clauses) == 0) {
      return(character(0))
    }

    numeric_ops <- dta_numeric_condition_operators()
    is_numeric_clause <- vapply(
      all_clauses,
      function(condition) {
        is.list(condition) && any(names(condition) %in% numeric_ops)
      },
      logical(1)
    )

    return(unique(as.character(names(all_clauses)[is_numeric_clause])))
  }

  character(0)
}

#' @title Import Errors Contributed by One Rule
#' @description
#' Scans the columns this rule compares numerically and reports every value that
#' is present in the source but not representable as a number.
#'
#' Such a value is reported on **both** axes: here as an import error, and by
#' the rule itself as a violated row. Moving it to the import axis alone would
#' make any consumer reading `n_rule_errors` see fewer errors than before.
#' @param rule A `DTARule` object.
#' @param df A data.frame to scan.
#' @param numeric_cache A named list from [dta_build_numeric_cache()], or
#'   `NULL` to convert each column on demand.
#' @param columns Character vector of columns to scan, when already known
#'   (e.g. precomputed once per rule by the streaming driver), or `NULL` to
#'   recompute via [dta_rule_numeric_columns()].
#' @return A data.frame in the shape of `dta_empty_import_errors()`.
#' @keywords internal
dta_rule_import_errors <- function(rule, df, numeric_cache = NULL, columns = NULL) {
  if (is.null(columns)) {
    columns <- tryCatch(
      dta_rule_numeric_columns(rule),
      error = function(e) character(0)
    )
  }
  columns <- unique(columns[columns %in% names(df)])

  if (length(columns) == 0) {
    return(dta_empty_import_errors())
  }

  parts <- lapply(columns, function(column) {
    x <- df[[column]]
    # A numeric, logical, Date or POSIXt column can never contain an
    # unconvertible value by construction -- dta_as_numeric_strict() only ever
    # marks a value unconvertible when converting *text* fails, and none of
    # these types are text. Skipping them avoids building the conversion (or a
    # frame) for a column that is provably clean.
    if (is.numeric(x) || is.logical(x) || inherits(x, "Date") || inherits(x, "POSIXt")) {
      return(dta_empty_import_errors())
    }

    converted <- dta_numeric_cache_get(df, column, numeric_cache)
    offending <- which(converted$unconvertible)

    if (length(offending) == 0) {
      return(dta_empty_import_errors())
    }

    data.frame(
      row = as.integer(offending),
      column = column,
      raw = dta_numeric_raw(converted, offending),
      # A placeholder the caller replaces with the declared type from the
      # column spec; it is the observed storage type when no spec is at hand.
      declared_type = class(df[[column]])[[1]],
      reason = "not_convertible",
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, parts)
  rownames(out) <- NULL
  out
}

#' @keywords internal
evaluate_condition <- function(column_name, condition, df, numeric_cache = NULL) {
  if (!column_name %in% names(df)) {
    cli::cli_abort(
      "Column not found in table: {column_name}",
      class = "dta_rule_not_applicable"
    )
  }

  # An empty or unnamed operator map is a specification error, not "no
  # restriction": silently passing every row would make the rule invisible.
  operators <- names(condition)
  if (length(condition) == 0L || is.null(operators) || !all(nzchar(operators))) {
    cli::cli_abort(c(
      "Condition for column {.field {column_name}} must map operators to values.",
      i = "Supported operators: {.val {dta_condition_operators()}}."
    ))
  }

  x <- df[[column_name]]
  masks <- list()

  # If any operator on this column compares numbers, convert the column ONCE
  # here and reuse it for every such operator below (the `min`/`max` band
  # needs it twice by itself). Dates/POSIXt are excluded because
  # dta_numeric_operands() never routes them through this conversion anyway.
  converted <- NULL
  if (any(operators %in% dta_numeric_condition_operators()) &&
    !inherits(x, "Date") && !inherits(x, "POSIXt")) {
    converted <- dta_numeric_cache_get(df, column_name, numeric_cache)
  }

  # `min` and `max` are the one documented pair: together they describe a single
  # inclusive band, so they are consumed as a unit rather than as two operators.
  if (any(c("min", "max") %in% operators)) {
    lower <- if ("min" %in% operators) condition[["min"]] else -Inf
    upper <- if ("max" %in% operators) condition[["max"]] else Inf
    # Same collation trap as the other comparisons: the band is numeric, so
    # both ends and the column are taken as numbers.
    lower_operands <- dta_numeric_operands(x, lower, converted)
    upper_operands <- dta_numeric_operands(x, upper, converted)
    masks[[length(masks) + 1L]] <-
      dta_compare(lower_operands$x, ">=", lower_operands$value) &
        dta_compare(upper_operands$x, "<=", upper_operands$value)
  }

  for (i in seq_along(condition)) {
    operator <- operators[[i]]
    if (operator %in% c("min", "max")) {
      next
    }
    masks[[length(masks) + 1L]] <- dta_condition_mask(
      column_name = column_name,
      operator = operator,
      value = condition[[i]],
      x = x,
      converted = converted
    )
  }

  # Every operator supplied for a column must hold: combine with AND.
  # NA propagates, and is treated as a THEN violation by the caller.
  Reduce(`&`, masks)
}

#' @keywords internal
evaluate_conditions <- function(conditions, df, numeric_cache = NULL) {
  conditions <- dta_normalize_conditions(conditions)

  if (length(conditions) == 0L) {
    # No conditions => no restriction (all TRUE)
    return(rep(TRUE, nrow(df)))
  }

  # Iterate over each condition (column name and its rule)
  results <- lapply(names(conditions), function(column_name) {
    condition <- conditions[[column_name]]
    evaluate_condition(column_name, condition, df, numeric_cache)
  })

  # Combine results using logical AND (NA propagates)
  Reduce(`&`, results)
}

#' @title Rule: col_condition
#' @param rule A DTARule object of type `"col_condition"`. Expected slots:
#'   - `@id` character
#'   - `@type` = "col_condition"
#'   - `@condition` list: named by column, each with one or more of:
#'       `equals` (or `equal`), `not_equals` (or `not_equal`), `in`, `not_in`,
#'       `greater`, `less`, `greater_equal`, `less_equal`, `min`, `max`,
#'       `range`, `pattern`, `empty`
#'   - `@then` list: same structure as `@condition`
#' @param df A data.frame to validate. A lazy table is refused
#'   (condition class `dta_lazy_table_refused`).
#' @description Evaluates an **IF/THEN** rule across rows:
#'   If all `@condition` predicates are TRUE for a row, then all `@then`
#'   predicates must also be TRUE. For rows where the IF holds, `NA` in THEN
#'   is considered a **violation**.
#' @details
#' A row whose IF clause cannot be decided is in scope when the undecidable
#' value is **unconvertible** (`AGE = "ninety-five"` under `greater: 18`) and
#' out of scope when it is merely **missing**. An unconvertible value is a data
#' error, and must not buy the row an exemption from the rule; a missing one
#' says nothing about the row either way. See [dta_condition_in_scope()].
#'
#' A column may carry **several operators**; all of them must hold for the row
#' to satisfy that column (they are combined with logical AND). `min` and `max`
#' are the one exception: together they describe a single inclusive band rather
#' than two independent tests. An operator key that is not recognised aborts,
#' naming the column and the offending key.
#'
#' Supported operators per column:
#' - Equality: `equals` (or `equal`), `not_equals` (or `not_equal`)
#' - Set: `in`, `not_in`
#' - Numeric comparisons: `greater`, `less`, `greater_equal`, `less_equal`,
#'   `min`, `max`, `range`
#' - Text: `pattern` (a Perl-compatible regular expression; row passes when the
#'   value matches). A missing value (`NA`, `NaN`) and an empty string never
#'   match, whatever the expression: `^$` and `.*` select neither, so a `then`
#'   `pattern` counts them as violations and an `if` `pattern` leaves their rows
#'   out of scope. Text of spaces only is not empty here, and is matched like
#'   any other text. Use `empty` to test for missing or empty values. A number
#'   is matched as its plain decimal text, never in scientific notation (`100000`
#'   is matched as `"100000"`, not `"1e+05"`), so a whole number below `1e15`
#'   gets the same verdict whether it is stored as an integer or as a double. A
#'   fraction below `1e15` is matched rounded to 15 significant digits (16 where
#'   15 would round it up to `1e15`), so `1/3` is `"0.333333333333333"`. A
#'   number of `1e15` or more is matched as a whole number; `dta_numeric_text()`
#'   says which. Any other value
#'   is matched as `as.character()` writes it, so a logical is `"TRUE"` or
#'   `"FALSE"`.
#' - Emptiness: `empty` (TRUE means empty: `NA`, `NaN`, `""`, or a text value
#'   that is only whitespace; FALSE means not empty)
#'
#' Against a numeric column, `equals`/`not_equals`/`in`/`not_in` compare
#' numerically when the supplied value parses as a number (so `equals: "18"`
#' and `equals: 18` agree); otherwise, and for non-numeric columns, the
#' comparison is textual.
#'
#' Both `@condition` and `@then` may also be written as a YAML sequence of
#' single-column mappings; they are normalised to the named form.
#'
#' @param numeric_cache A named list from [dta_build_numeric_cache()], or
#'   `NULL` to convert each column on demand.
#' @return A list with elements `id`, `valid`, and `message`.
#' @examples
#' df <- data.frame(
#'   STATUS = c("DONE", "DONE", "NOT DONE"),
#'   RESULT = c(4.2, NA, NA),
#'   stringsAsFactors = FALSE
#' )
#' rule <- DTARuleFactory(
#'   "result_required_when_done",
#'   "col_condition",
#'   condition = list(STATUS = list(equals = "DONE")),
#'   then = list(RESULT = list(empty = FALSE))
#' )
#'
#' # Row 2 satisfies the IF but not the THEN.
#' rule_check_col_condition(rule, df)
#' @export
rule_check_col_condition <- function(rule, df, numeric_cache = NULL) {
  dta_refuse_lazy_rows(df)
  check_rule_class(rule)

  violated_count <- sum(dta_condition_violated(rule, df, numeric_cache))

  if (violated_count > 0) {
    list(
      id = rule@id,
      valid = FALSE,
      message = dta_condition_violation_message(rule@id, violated_count)
    )
  } else {
    list(id = rule@id, valid = TRUE, message = NULL)
  }
}

#' @title Rows an IF/THEN Rule Counts as Violations
#' @description
#' The per-row violation mask for a conditional rule: the IF applies but the
#' THEN does not hold, where a missing or unconvertible THEN counts against the
#' row. Which rows the IF applies to is decided by [dta_condition_in_scope()].
#'
#' This is the single definition of a conditional violation. `rule_check_col_condition()`,
#' the streaming scan and `inspect()`'s row lookup all call it, so a batched
#' scan, a whole-table pass and the row preview cannot disagree.
#' @param rule A conditional rule.
#' @param df A data.frame.
#' @param numeric_cache A named list from [dta_build_numeric_cache()], or
#'   `NULL` to convert each column on demand.
#' @return A logical vector with one element per row, never `NA`.
#' @keywords internal
dta_condition_violated <- function(rule, df, numeric_cache = NULL) {
  if_rows <- evaluate_conditions(rule@condition, df, numeric_cache)
  then_rows <- evaluate_conditions(rule@then, df, numeric_cache)
  dta_condition_in_scope(rule@condition, df, if_rows, numeric_cache) &
    (is.na(then_rows) | !then_rows)
}

#' @title Message for a Conditional Rule Violation
#' @param id Character. The rule id.
#' @param n Integer. Number of violating rows.
#' @return A single string.
#' @keywords internal
dta_condition_violation_message <- function(id, n) {
  # dta_format_count(), not %d: see dta_range_violation_message().
  sprintf(
    "Rule '%s' violated: %s rows failed the THEN conditions after meeting the IF conditions.",
    id, dta_format_count(n)
  )
}

#' @title Message for a Uniqueness Rule Violation
#' @param id Character. The rule id.
#' @param n Integer. Number of duplicate rows.
#' @param cols Character. The columns forming the key.
#' @return A single string.
#' @keywords internal
dta_unique_violation_message <- function(id, n, cols) {
  # dta_format_count(), not %d: see dta_range_violation_message().
  sprintf(
    "Rule '%s' violated: %s duplicate row found when selecting column(s): %s",
    id, dta_format_count(n), paste(cols, collapse = ", ")
  )
}

#' @title Render Row Numbers for a Grouped Constraint Message
#' @description
#' Shows the first `max_show` rows and, beyond that, how many more there were.
#'
#' Takes the leading rows and the total separately rather than the whole vector,
#' because a streaming evaluation never holds the whole vector: it keeps the
#' first few row numbers it sees and counts the rest. Passing both makes the
#' streamed and materialised messages identical by construction.
#' @param head_rows Integer. The leading row numbers, already sorted and unique.
#' @param total Integer. How many rows there were in total.
#' @param max_show Integer. How many to name before summarising the remainder.
#' @return A single string.
#' @keywords internal
dta_format_group_rows <- function(head_rows, total, max_show = 10L) {
  if (total == 0) {
    return("none")
  }
  # No as.integer() here: the streaming path keeps row numbers as doubles past
  # .Machine$integer.max on purpose (see the row_offset comments in
  # R/streamingValidation.R), and narrowing turned exactly those rows into NAs
  # that sort() then silently dropped -- the message reported empty row
  # evidence while the verdict still read authoritative. dta_format_count()
  # renders integers and whole doubles identically, in plain digits.
  head_rows <- sort(unique(head_rows))
  if (total > max_show) {
    paste0(
      paste(dta_format_count(head_rows[seq_len(min(max_show, length(head_rows)))]), collapse = ","),
      " (+",
      dta_format_count(total - max_show),
      " more)"
    )
  } else {
    paste(dta_format_count(head_rows), collapse = ",")
  }
}

#' @title Group Key for a Set of Grouping Columns
#' @description
#' The key by which rows are grouped. Shared between the materialising and
#' streaming paths so a group is the same group in both, and built by
#' [dta_row_key()] so that it is shared with the uniqueness key as well: a
#' separator appearing in the data is escaped rather than allowed to merge two
#' distinct groups, and a missing value groups with other missing values rather
#' than forming its own.
#' @param df A data frame.
#' @param group_by Character. The grouping columns.
#' @return A character vector, one key per row.
#' @keywords internal
dta_group_key <- function(df, group_by) {
  dta_row_key(df, group_by)
}

#' @keywords internal
dta_group_scope_truth <- function(mask, scope) {
  hit <- mask %in% TRUE
  if (identical(scope, "all")) {
    length(hit) > 0 && all(hit)
  } else {
    any(hit)
  }
}

#' @title Rule: group_condition
#' @description
#' Evaluates named conditions per group and applies constraints between those
#' condition outcomes.
#' @details
#' Each condition is evaluated per row, then reduced per group with a scope:
#' `"any"` (the default; some row of the group matches) or `"all"` (every row
#' of the group matches). Constraints are lists with a `type`:
#' * `mutually_exclusive`: `left` and `right` name conditions, with optional
#'   `left_scope` and `right_scope`. A group violates it when both sides hold.
#' * `requires`: `if` and `then` name conditions, with optional `if_scope` and
#'   `then_scope`. A group violates it when `if` holds and `then` does not.
#'
#' Either type accepts an optional `message` (replaces the generated text) and
#' `id` (reported as `constraint_id`). Constraints of any other type are
#' ignored.
#' @param rule A `DTARuleGroupCondition` object.
#' @param df A data.frame to validate. A lazy table is refused
#'   (condition class `dta_lazy_table_refused`).
#' @param numeric_cache A named list from [dta_build_numeric_cache()], or
#'   `NULL` to convert each column on demand.
#' @return A list with elements `id`, `valid`, and `message`. When the rule
#'   fails on a constraint, it also has `details`: a list with one element per
#'   violating group and constraint, each holding `constraint_id`, `group`,
#'   `message`, `rows` and `rows_truncated`.
#' @examples
#' df <- data.frame(
#'   SUBJECT_ID = c("S1", "S1", "S2"),
#'   STATUS = c("FAILED", "FAILED", "DONE"),
#'   RESULT = c(NA, 12, NA),
#'   stringsAsFactors = FALSE
#' )
#' rule <- DTARuleGroupCondition(
#'   id = "group_example",
#'   group_by = "SUBJECT_ID",
#'   conditions = list(
#'     c_failed = list(STATUS = list(equals = "FAILED")),
#'     c_reported = list(RESULT = list(empty = FALSE))
#'   ),
#'   constraints = list(
#'     list(type = "mutually_exclusive", left = "c_failed", right = "c_reported")
#'   )
#' )
#' rule_check_group_condition(rule, df)
#' @export
rule_check_group_condition <- function(rule, df, numeric_cache = NULL) {
  dta_refuse_lazy_rows(df)
  check_rule_class(rule)

  format_rows <- function(rows, max_show = 10L) {
    # No as.integer(): dta_format_group_rows() renders doubles safely, and the
    # narrowing is what dropped row evidence past .Machine$integer.max.
    rows <- sort(unique(rows))
    dta_format_group_rows(rows, length(rows), max_show)
  }

  group_by <- rule_get_slot(rule, "group_by")
  conditions <- rule_get_slot(rule, "conditions")
  constraints <- rule_get_slot(rule, "constraints")

  missing_group_cols <- setdiff(group_by, names(df))
  if (length(missing_group_cols) > 0) {
    cli::cli_abort(
      c(
        "Rule {.val {rule@id}} cannot be evaluated as group_condition.",
        x = "Grouping column{?s} missing in input data: {.val {missing_group_cols}}.",
        i = "Available columns: {.val {names(df)}}."
      ),
      class = "dta_rule_not_applicable"
    )
  }

  if (nrow(df) == 0) {
    return(list(id = rule@id, valid = TRUE, message = NULL))
  }

  grouped <- df[, group_by, drop = FALSE]
  split_key <- dta_group_key(df, group_by)

  # Every condition operator -- equals, not_equals, in, not_in, the numeric
  # comparisons, pattern, empty -- is ELEMENTWISE: none of them consult
  # another row. That is what makes evaluate_conditions(spec, df[idx, ])
  # identical to evaluate_conditions(spec, df)[idx], and therefore valid to
  # evaluate each condition ONCE over the whole table and reduce per group
  # with tabulate(), rather than copying every column of `df` per group as
  # `df[row_idx, , drop = FALSE]` used to.
  #
  # Levels sorted with method = "radix", i.e. C-locale byte order, NOT the
  # session locale: group order decides the assembled violation message order,
  # and locale collation made the same file report groups in a different order
  # on a de_DE dev machine than under CI's C collation (and could even split
  # ties differently from the streaming finaliser). The streaming path sorts
  # its keys the same way -- change the two together or the documented
  # streamed/materialised message identity breaks.
  kf <- factor(split_key, levels = sort(unique(split_key), method = "radix"))
  gid <- as.integer(kf)
  n_groups <- nlevels(kf)
  n_seen <- tabulate(gid, nbins = n_groups)
  # `groups_idx` (the row indices belonging to each group) is only read in the
  # `requires` + `then_scope == "all"` branch below, and only for groups that
  # actually violate a constraint -- almost always a small minority. Building
  # it unconditionally for every grouped rule would be an O(nrow) list
  # allocation paid even when it is never consulted, so it is built lazily on
  # first use and memoised for the remainder of this call.
  groups_idx_cache <- NULL
  groups_idx <- function() {
    if (is.null(groups_idx_cache)) {
      # Every level present, so the list is positional: [[g]] is O(1), where a
      # lookup by as.character(g) name was a linear scan per violating group.
      groups_idx_cache <<- split(seq_len(nrow(df)), factor(gid, levels = seq_len(n_groups)))
    }
    groups_idx_cache
  }

  # First row (in original table order) of each group, for the label -- the
  # same row `df[row_idx[1], ]` picked out before. The label string itself is
  # only ever needed for groups that end up violating a constraint (almost
  # always a small minority), so it is built lazily below rather than for
  # every group up front.
  first_row <- match(levels(kf), split_key)
  group_label_for <- function(g) {
    row <- first_row[g]
    paste(
      vapply(group_by, function(col) {
        # dta_group_label_value(), not as.character(): must render identically
        # to the streaming site in dta_group_stream_update() (streamingValidation.R).
        paste0(col, "=", dta_group_label_value(grouped[[col]][row]))
      }, character(1)),
      collapse = ", "
    )
  }

  cond_hits <- lapply(names(conditions), function(cond_name) {
    spec <- conditions[[cond_name]]
    tryCatch(
      evaluate_conditions(spec, df, numeric_cache),
      dta_rule_not_applicable = function(cnd) {
        cli::cli_abort(c(
          "Rule {.val {rule@id}} cannot evaluate condition {.field {cond_name}}.",
          x = "{conditionMessage(cnd)}",
          i = "Condition {.field {cond_name}} is defined as: {.val {paste(utils::capture.output(utils::str(spec, give.attr = FALSE)), collapse = ' ')}}"
        ), class = "dta_rule_not_applicable")
      }
    )
  })
  names(cond_hits) <- names(conditions)

  # `hit` per condition, over the whole table -- the same truth value
  # `mask %in% TRUE` computed once per group before.
  #
  # A condition used ONLY as the IF side of a `requires` constraint keeps the
  # rows whose value is unconvertible in scope (as col_condition does), so bad
  # data cannot exempt its group. Other roles need a determinate TRUE.
  if_only <- dta_group_if_only_conditions(constraints)
  cond_hit <- lapply(names(cond_hits), function(cond_name) {
    mask <- cond_hits[[cond_name]]
    if (cond_name %in% if_only) {
      mask <- dta_condition_in_scope(conditions[[cond_name]], df, mask, numeric_cache)
    }
    mask %in% TRUE
  })
  names(cond_hit) <- names(cond_hits)
  # Rows where the condition holds, but only for groups that have at least one
  # such row: cheap, because it only touches the (usually few) matching rows,
  # not every group.
  cond_rows_by_group <- lapply(cond_hit, function(hit) {
    split(which(hit), factor(gid[hit], levels = seq_len(n_groups)))
  })
  cond_n_true <- lapply(cond_hit, function(hit) tabulate(gid[hit], nbins = n_groups))
  cond_any_true <- lapply(cond_n_true, function(n_true) n_true > 0)
  # Matches dta_group_scope_truth()'s "all": a group with no rows is not
  # vacuously TRUE, hence the `n_seen > 0` guard.
  cond_all_true <- lapply(cond_n_true, function(n_true) n_seen > 0 & n_true == n_seen)

  # `scope_truth_vec()` is the vectorised counterpart of the previous
  # `group_scope_truth(cond_name, scope, g)`: it returns the whole per-group
  # truth vector for a condition/scope pair in one lookup, rather than one
  # element at a time, since cond_any_true/cond_all_true are already vectors
  # over all groups.
  scope_truth_vec <- function(cond_name, scope) {
    if (!cond_name %in% names(conditions)) {
      cli::cli_abort(
        c(
          "Rule {.val {rule@id}} references an unknown condition.",
          x = "Constraint refers to condition {.field {cond_name}}, which is not defined.",
          i = "Defined conditions: {.val {names(conditions)}}."
        ),
        class = "dta_rule_not_applicable"
      )
    }
    if (identical(scope, "all")) {
      cond_all_true[[cond_name]]
    } else {
      cond_any_true[[cond_name]]
    }
  }

  group_rows <- function(cond_name, g) {
    cond_rows_by_group[[cond_name]][[g]]
  }

  # Evaluate each constraint's truth condition across ALL groups at once
  # (vectorised, O(n_groups) but with a tiny constant), so that the
  # subsequent per-group work -- building labels, row evidence, and messages
  # -- only ever touches groups that actually violate something. In real
  # data almost no group violates, so this makes the expensive part of the
  # loop proportional to the number of violations rather than the number of
  # groups.
  constraint_viol <- vector("list", length(constraints))
  for (ci in seq_along(constraints)) {
    constraint <- constraints[[ci]]
    ctype <- constraint$type

    if (identical(ctype, "mutually_exclusive")) {
      left_truth <- scope_truth_vec(constraint$left, constraint$left_scope %||% "any")
      right_truth <- scope_truth_vec(constraint$right, constraint$right_scope %||% "any")
      constraint_viol[[ci]] <- left_truth & right_truth
    } else if (identical(ctype, "requires")) {
      if_truth <- scope_truth_vec(constraint[["if"]], constraint$if_scope %||% "any")
      then_truth <- scope_truth_vec(constraint[["then"]], constraint$then_scope %||% "any")
      constraint_viol[[ci]] <- if_truth & !then_truth
    } else {
      constraint_viol[[ci]] <- logical(n_groups)
    }
  }

  violating_groups <- sort(unique(unlist(lapply(constraint_viol, which), use.names = FALSE)))

  violations <- list()

  for (g in violating_groups) {
    group_label <- NULL # computed lazily, once, on first use for this group

    for (ci in seq_along(constraints)) {
      if (!isTRUE(constraint_viol[[ci]][g])) {
        next
      }
      constraint <- constraints[[ci]]
      ctype <- constraint$type

      if (is.null(group_label)) {
        group_label <- group_label_for(g)
      }

      if (identical(ctype, "mutually_exclusive")) {
        left <- constraint$left
        right <- constraint$right

        left_rows <- group_rows(left, g)
        right_rows <- group_rows(right, g)
        message <- constraint$message %||%
          sprintf(
            "In group [%s]: \"%s\" and \"%s\" must not both occur, but both were found (rows matching \"%s\": %s; rows matching \"%s\": %s).",
            group_label,
            left,
            right,
            left,
            format_rows(left_rows),
            right,
            format_rows(right_rows)
          )
        violations[[length(violations) + 1L]] <- list(
          constraint_id = constraint$id,
          group = group_label,
          message = message,
          rows = sort(unique(c(left_rows, right_rows))),
          # The whole table is in hand here, so `rows` is never a head.
          rows_truncated = FALSE
        )
      } else if (identical(ctype, "requires")) {
        if_name <- constraint[["if"]]
        then_name <- constraint[["then"]]
        then_scope <- constraint$then_scope %||% "any"

        if_rows <- group_rows(if_name, g)
        row_idx <- groups_idx()[[g]]
        then_failed <- if (identical(then_scope, "all")) {
          row_idx[!cond_hit[[then_name]][row_idx]]
        } else {
          integer(0)
        }
        then_scope_reason <- if (identical(then_scope, "all")) {
          sprintf("rows %s do not satisfy \"%s\"", format_rows(then_failed), then_name)
        } else {
          sprintf("no row in the group satisfies \"%s\"", then_name)
        }
        message <- constraint$message %||%
          sprintf(
            "In group [%s]: when \"%s\" occurs (rows: %s), \"%s\" must also hold, but it does not (%s).",
            group_label,
            if_name,
            format_rows(if_rows),
            then_name,
            then_scope_reason
          )
        violations[[length(violations) + 1L]] <- list(
          constraint_id = constraint$id,
          group = group_label,
          message = message,
          rows = sort(unique(c(if_rows, then_failed))),
          rows_truncated = FALSE
        )
      }
    }
  }

  if (length(violations) == 0) {
    return(list(id = rule@id, valid = TRUE, message = NULL))
  }

  summary <- sprintf(
    "Rule '%s': %d group constraint violation%s found across %d group%s.",
    rule@id,
    length(violations),
    if (length(violations) == 1) "" else "s",
    length(unique(vapply(violations, function(v) v$group, character(1)))),
    if (length(unique(vapply(violations, function(v) v$group, character(1)))) == 1) "" else "s"
  )

  details <- vapply(violations, function(v) v$message, character(1))

  list(
    id = rule@id,
    valid = FALSE,
    message = paste(c(summary, details), collapse = " "),
    details = violations
  )
}

# A lazy table has no rows here, so every rule would pass over nothing.
dta_refuse_lazy_rows <- function(df) {
  if (dta_table_is_lazy(df)) {
    cli::cli_abort(
      c(
        "The table is held lazily, so a rule would pass without reading a row.",
        i = "Use {.fn check} on its dataset, or {.fn validate_file_stream} on its file."
      ),
      class = "dta_lazy_table_refused"
    )
  }
}

#' @title Apply Rules
#' @description Applies all rules to a data frame with CLI feedback.
#' @importFrom cli cli_alert_success cli_alert_danger cli_alert_info
#' @param rules A list of DTARule objects, or NULL.
#' @param df A data.frame to validate. A lazy table is refused
#'   (condition class `dta_lazy_table_refused`).
#' @param verbose Logical. If TRUE (default), prints progress messages.
#' @return (Invisibly) a list of rule validation results, each as a list with
#'   elements `id`, `valid`, `message` and `import_errors` (a data.frame of
#'   values the rule read that could not be represented as the declared type;
#'   zero rows when there are none). A failed group-condition rule also has
#'   `details`; see [rule_check_group_condition()].
#' @examples
#' df <- data.frame(
#'   SUBJID = c("S1", "S2", "S2"),
#'   AGE = c(34, 71, 12),
#'   stringsAsFactors = FALSE
#' )
#' rules <- list(
#'   DTARuleFactory("unique_subject", "col_unique", columns = "SUBJID"),
#'   DTARuleFactory("adult_age", "col_range", columns = "AGE", min = 18, max = 65)
#' )
#'
#' results <- apply_rules(rules, df, verbose = FALSE)
#' vapply(results, function(r) r$valid, logical(1))
#' @export
apply_rules <- function(rules, df, verbose = TRUE) {
  dta_refuse_lazy_rows(df)
  if (is.null(rules)) {
    rules <- list()
  }

  # Built once for every rule rather than once per rule: a column read
  # numerically by several rules would otherwise be strict-converted once per
  # rule that reads it.
  numeric_cache <- dta_build_numeric_cache(df, rules)

  rule_functions <- list(
    col_range = rule_check_range,
    col_unique = rule_check_unique,
    col_condition = rule_check_col_condition,
    group_condition = rule_check_group_condition
  )

  results <- lapply(rules, function(rule) {
    rule_type <- rule@type
    if (!rule_type %in% names(rule_functions)) {
      msg <- paste("Unknown rule type:", rule_type)
      if (isTRUE(verbose)) {
        # rule_type is YAML-derived: interpolate it, never pass msg itself as
        # the format string.
        cli::cli_alert_danger("Unknown rule type: {rule_type}")
      }
      return(list(
        id = rule@id,
        valid = FALSE,
        message = msg
      ))
    }

    # A rule that cannot be evaluated against this table -- typically a stale
    # rule naming a column the table does not have -- is a rule FAILURE, not a
    # reason to abort validation of everything else. Only the narrowly classed
    # `dta_rule_not_applicable` condition is caught here; genuine programming
    # errors and malformed rule specifications still propagate.
    result <- tryCatch(
      rule_functions[[rule_type]](rule, df, numeric_cache),
      dta_rule_not_applicable = function(cnd) {
        list(
          id = rule@id,
          valid = FALSE,
          message = sprintf(
            "Rule '%s' could not be evaluated: %s",
            rule@id,
            conditionMessage(cnd)
          )
        )
      }
    )

    # The import axis is sourced from the same columns the rule just read as
    # numbers, so an unrepresentable value is reported on both axes rather than
    # reclassified from one to the other.
    result$import_errors <- dta_rule_import_errors(rule, df, numeric_cache)

    if (isTRUE(verbose)) {
      if (isTRUE(result$valid)) {
        cli::cli_alert_success("Rule '{result$id}' passed")
      } else {
        cli::cli_alert_danger("{result$message}")
      }
    }

    result
  })

  failed <- Filter(function(x) isFALSE(x$valid), results)

  if (isTRUE(verbose)) {
    # print a separator
    cli::cli_text()

    n_failed <- length(failed)
    if (n_failed == 0) {
      cli::cli_alert_success("All rules validated successfully")
    } else {
      rule_word <- if (n_failed == 1) "rule" else "rules"
      cli::cli_alert_danger("{n_failed} {rule_word} failed validation")
    }
  }

  invisible(results)
}

#' @title Validate Rules defined in DTAColumnSpecCollection and a Table
#' @description Validates a table using rules defined in a `DTAColumnSpecCollection`.
#'   Aborts with a CLI error if any rule fails.
#' @param DTAColumnSpecCollection A `DTAColumnSpecCollection` with rules defined.
#' @param table A data.frame to validate. A lazy table is refused
#'   (condition class `dta_lazy_table_refused`).
#' @importFrom stats setNames
#' @return (Invisibly) the list of rule results from [apply_rules()], each a
#'   list with elements `id`, `valid`, `message` and `import_errors`, plus
#'   `details` for a group-condition rule that failed.
#' @examples
#' specs <- DTAColumnSpecCollection(
#'   columns = list(SUBJID = DTAColumnSpec(id = "SUBJID", type = "SAS Char")),
#'   rules = list(DTARuleFactory("unique_subject", "col_unique", columns = "SUBJID"))
#' )
#' df <- data.frame(SUBJID = c("S1", "S2", "S3"), stringsAsFactors = FALSE)
#'
#' # Every rule passes: the call reports each pass and does not abort.
#' validate_rules(specs, df)
#' @export
validate_rules <- function(DTAColumnSpecCollection, table) {
  rules <- rules(DTAColumnSpecCollection)
  results <- apply_rules(rules, table)

  failed <- Filter(function(x) isFALSE(x$valid), results)
  if (length(failed) > 0) {
    messages <- vapply(failed, function(x) x$message, character(1))
    # Bulleted abort for nice CLI output. Rule ids and messages can carry
    # YAML- or data-derived text, so escape before it reaches cli as a
    # format string -- these are bullet CONTENT, never the format itself.
    bullets <- c(
      "!" = "Rule violations:",
      setNames(.cli_escape(messages), rep("x", length(messages)))
    )
    cli::cli_abort(bullets)
  }

  invisible(results)
}

#' @keywords internal
#' @importFrom methods is
check_rule_class <- function(x) {
  if (methods::is(x, "DTAtools::DTARule")) {
    invisible(TRUE)
  } else {
    cli::cli_abort("Rule is not of class 'DTARule'")
  }
}

#' @title Conditions Used Only as the IF Side of a `requires` Constraint
#' @param constraints The `constraints` slot of a group_condition rule.
#' @return Character vector of condition names. Shared by the materialising
#'   and streaming group paths so both give those conditions the same
#'   unconvertible-value scope treatment (see [dta_condition_in_scope()]).
#' @keywords internal
#' @noRd
dta_group_if_only_conditions <- function(constraints) {
  role_names <- function(key) {
    unlist(lapply(constraints, function(k) k[[key]]), use.names = FALSE)
  }
  setdiff(
    unlist(lapply(constraints, function(k) if (identical(k$type, "requires")) k[["if"]]), use.names = FALSE),
    c(role_names("then"), role_names("left"), role_names("right"))
  )
}
