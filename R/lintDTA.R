# ---- Findings shape ----------------------------------------------------------

# One zero-row frame with the full column set, so "nothing to report" and "some
# findings" share exactly one shape all the way through rbind()/order().
dta_findings_empty <- function() {
  data.frame(
    object = character(0),
    id = character(0),
    severity = character(0),
    code = character(0),
    message = character(0),
    stringsAsFactors = FALSE
  )
}

# Accumulates findings row by row and turns them into a frame once. A closure
# rather than repeated rbind(): the collection validator runs on every
# construction and assignment, so the common case (nothing found) must cost no
# more than building five empty vectors.
dta_findings_builder <- function() {
  rows <- list()
  list(
    add = function(object, id, severity, code, message) {
      rows[[length(rows) + 1L]] <<- list(
        as.character(object), as.character(id)[1], severity, code,
        paste(as.character(message), collapse = " ")
      )
      invisible(NULL)
    },
    get = function() {
      if (length(rows) == 0L) {
        return(dta_findings_empty())
      }
      pull <- function(i) vapply(rows, `[[`, character(1), i)
      data.frame(
        object = pull(1L), id = pull(2L), severity = pull(3L),
        code = pull(4L), message = pull(5L),
        stringsAsFactors = FALSE
      )
    }
  )
}

dta_condition_text <- function(e) {
  gsub("\\s*\n\\s*", " ", conditionMessage(e))
}

# ---- Cross-object checks -----------------------------------------------------

# The bare declared type of a column (`Char`, `numeric`, ...), `NA` when it
# declares none. Say which backend it belongs to with dta_column_label(); judge
# what KIND of column it is with dta_column_family().
dta_column_type <- function(spec) {
  s <- spec@structure
  if (is.null(s) || !.structure_value_is_set(s@type)) {
    return(NA_character_)
  }
  as.character(s@type)
}

# The family of a column's declared type: "text", "number", "integer",
# "logical" or "temporal", the same for both backends. `NA` when it declares
# none. Every type test in the lint goes through this, never a type name.
dta_column_family <- function(spec) {
  dta_type_family(spec@structure)
}

# How a declared type reads in a message. A SAS type keeps its bare name
# (`Char`), as findings have always shown it; an R type is written `R character`
# because `Date` alone would not say which vocabulary it is.
dta_column_label <- function(spec) {
  type <- dta_column_type(spec)
  if (!is.na(type) && identical(spec@structure@backend, "R")) paste("R", type) else type
}

# Condition names a constraint list refers to that `conditions` does not define.
# Exact `[[` access: `$` would partial-match `left` onto `left_scope`.
dta_group_unknown_conditions <- function(constraints, condition_names) {
  refs <- character(0)
  if (is.list(constraints)) {
    for (cst in constraints) {
      if (!is.list(cst)) next
      for (key in c("left", "right", "if", "then")) {
        v <- cst[[key]]
        if (is.character(v) && length(v) == 1L && nzchar(v)) refs <- c(refs, v)
      }
    }
  }
  setdiff(unique(refs), as.character(condition_names))
}

dta_clauses_of <- function(rule) {
  switch(rule@type,
    col_condition = list(
      list(label = "condition", clause = rule_get_slot(rule, "condition")),
      list(label = "then", clause = rule_get_slot(rule, "then"))
    ),
    group_condition = {
      conds <- rule_get_slot(rule, "conditions")
      lapply(names(conds), function(nm) list(label = nm, clause = conds[[nm]]))
    },
    list()
  )
}

# Text form of an operand, for comparison against a codelist.
dta_operand_text <- function(v) {
  if (is.numeric(v)) {
    out <- dta_numeric_text(as.double(v))
    ifelse(is.na(out), as.character(v), out)
  } else {
    as.character(v)
  }
}

# What a rule operand means on a logical column: a logical stays as it is, text
# is read as the logical tokens are everywhere else (TRUE, T, true, True,
# FALSE, F, false, False), and anything else -- another text, a number -- is NA,
# a value the column can never hold.
dta_logical_operand <- function(vals) {
  dta_as_logical_token(unlist(vals, use.names = FALSE))
}

# The text operands on a SAS Date or DateTime column with no format that are no
# ISO date (on a DateTime also with a time), which is worth a warning: such a
# column is compared as text when read from a file. A column with a format,
# values or a pattern says itself what its text looks like.
dta_operands_not_iso <- function(spec, vals) {
  s <- spec@structure
  if (is.null(s) || !identical(s@backend, "SAS") || !isTRUE(s@type %in% c("Date", "DateTime")) ||
    .structure_value_is_set(s@format) || !is.null(spec@values) || !is.null(spec@pattern)) {
    return(character(0))
  }
  text <- unlist(vals, use.names = FALSE)
  if (!is.character(text)) {
    return(character(0))
  }
  text <- text[!is.na(text) & nzchar(text)]
  shape <- if (identical(s@type, "Date")) "^\\d{4}-\\d{2}-\\d{2}$" else dta_iso_bound_regex
  text[!grepl(shape, text) | is.na(as.Date(substr(text, 1L, 10L), format = "%Y-%m-%d"))]
}

# Does any of `vals` break the column's own type, length, format or pattern?
# Reuses the evaluator behind the DTAColumnSpec validator by probing a copy of
# the spec whose `values` are the operands. `not_checked` holds the values the
# pattern matcher could not decide, which is not the same as breaking it.
dta_operand_problems <- function(spec, vals) {
  # A logical column is not probed: what its operands may be (true, false or a
  # logical token) is judged where the rule is read, and a logical column takes
  # no pattern.
  if (identical(dta_column_family(spec), "logical")) {
    return(list(problems = character(0), not_checked = character(0)))
  }
  problems <- character(0)
  not_checked <- character(0)
  if (!is.null(spec@structure)) {
    probe <- spec
    S7::prop(probe, "values", check = FALSE) <- if (is.numeric(vals)) vals else as.character(vals)
    S7::prop(probe, "examples", check = FALSE) <- NULL
    S7::prop(probe, "pattern", check = FALSE) <- NULL
    # The probe's operands travel as the spec's `values`; name them for what
    # they are here.
    problems <- sub("^values ", "condition value ", dta_spec_value_problems(probe))
  }
  pattern <- dta_expand_date_pattern_tokens(spec@pattern)
  if (!is.null(pattern) && !is.na(pattern)) {
    txt <- dta_operand_text(vals)
    txt <- txt[!is.na(txt)]
    hit <- dta_spec_pattern_match(txt, pattern)
    bad <- txt[hit %in% FALSE]
    if (length(bad) > 0L) {
      problems <- c(problems, sprintf("'%s' does not match the pattern", bad))
    }
    not_checked <- iconv(enc2utf8(txt[is.na(hit)]), "UTF-8", "UTF-8", sub = "byte")
  }
  list(problems = problems, not_checked = not_checked)
}

#' @title Cross-Object Findings of a Column and Rule Set
#' @description
#' The single source of truth for "do these rules fit these columns": the
#' `DTAColumnSpecCollection` validator and [lint_dta()] both call it, so the two
#' cannot drift apart. Works on already-built objects, touches no data and
#' is cheap when there are no rules.
#' @param columns A list of `DTAColumnSpec`.
#' @param rules A list of `DTARule`, or `NULL`.
#' @param declared Character. Column ids to count as declared; defaults to the
#'   ids of `columns`. [lint_dta()] passes the ids of columns that failed to
#'   build, so a broken column does not also make its rules look dangling.
#' @return A data frame with columns `object` (`"column"`, `"rule"` or
#'   `"dataset"`), `id`, `severity` (`"error"` or `"warning"`), `code` and
#'   `message`; zero rows when clean.
#' @keywords internal
dta_specs_findings <- function(columns, rules, declared = NULL) {
  fb <- dta_findings_builder()
  columns <- columns %||% list()
  rules <- rules %||% list()

  col_ids <- vapply(columns, function(col) col@id[1], character(1), USE.NAMES = FALSE)
  declared <- unique(c(col_ids, declared))

  dup_cols <- unique(col_ids[duplicated(col_ids)])
  for (id in dup_cols) {
    fb$add(
      "column", id, "error", "column_id_duplicate",
      sprintf("Column id '%s' is declared more than once.", id)
    )
  }

  # A template path names a field of a column as `columns.<id>.<field>`. A path
  # that can be read both as the column `X.<field>` and as the field <field> of
  # a column `X` is read as the field, so a column `X.<field>` beside a column
  # `X` can never be reached by that path: `Specimen` with `Specimen.type`. Only
  # an id that spells a column field is ambiguous; `a.b` or `Wt. (kg)` beside
  # `a` are not, so those are not reported.
  # Only an id that holds a dot can be such a pair, and the parent is the text
  # before one of its dots, so each dotted id is cut at each dot and the parts
  # are looked up together: linear in the ids, not a scan of all ids per id.
  declared_ids <- unique(col_ids)
  dotted <- declared_ids[grepl(".", declared_ids, fixed = TRUE)]
  if (length(dotted) > 0L) {
    at <- unlist(gregexpr(".", dotted, fixed = TRUE), use.names = FALSE)
    ids_at <- rep(dotted, lengths(gregexpr(".", dotted, fixed = TRUE)))
    parent <- substr(ids_at, 1L, at - 1L)
    field <- substring(ids_at, at + 1L)
    for (i in which(parent %in% declared_ids & field %in% dta_column_field_names())) {
      fb$add(
        "column", ids_at[[i]], "warning", "column_id_shadows_field",
        sprintf(
          "Column id '%s' is also the field '%s' of column '%s' in a template path (columns.%s.%s), which is read as that field. Rename one of them.",
          ids_at[[i]], field[[i]], parent[[i]], parent[[i]], field[[i]]
        )
      )
    }
  }

  # Declared family and label per column, computed once: the rule loop below
  # would otherwise repeat them per operator.
  col_families <- vapply(columns, dta_column_family, character(1), USE.NAMES = FALSE)
  col_labels <- vapply(columns, dta_column_label, character(1), USE.NAMES = FALSE)

  # SAS Char `$w.` narrower than the declared length: values would be truncated
  # on display although they pass the length check. A SAS format only: an R
  # column holds no `$w.`.
  for (k in seq_along(columns)) {
    col <- columns[[k]]
    s <- col@structure
    if (is.null(s) || !identical(s@backend, "SAS") || !identical(col_families[[k]], "text") ||
      is.null(s@length) || !.structure_value_is_set(s@format)) {
      next
    }
    w <- suppressWarnings(as.numeric(sub("^\\$([0-9]+)\\.$", "\\1", trimws(s@format))))
    if (length(w) == 1L && !is.na(w) && is.numeric(s@length) && w < s@length[1]) {
      fb$add(
        "column", col@id, "warning", "format_narrower_than_length",
        sprintf("Column '%s': format '%s' is narrower than its length %s.", col@id, s@format, s@length[1])
      )
    }
  }

  if (length(rules) == 0L) {
    return(fb$get())
  }

  by_id <- columns
  names(by_id) <- col_ids
  family_by_id <- col_families
  names(family_by_id) <- col_ids
  label_by_id <- col_labels
  names(label_by_id) <- col_ids
  rule_ids <- vapply(rules, function(r) r@id[1], character(1), USE.NAMES = FALSE)
  for (id in unique(rule_ids[duplicated(rule_ids)])) {
    fb$add(
      "rule", id, "error", "rule_id_duplicate",
      sprintf("Rule id '%s' is used by more than one rule.", id)
    )
  }

  if (length(declared) == 0L) {
    fb$add(
      "dataset", NA_character_, "warning", "rules_without_columns",
      "Rules are defined but no column is declared, so they cannot be checked against columns."
    )
  }

  numeric_families <- c("number", "integer")
  # Family and label of a declared column, NA when untyped or not declared (or
  # broken).
  family_of <- function(col_name) {
    unname(family_by_id[col_name])
  }
  label_of <- function(col_name) {
    unname(label_by_id[col_name])
  }
  non_numeric <- function(col_name) {
    f <- family_of(col_name)
    !is.na(f) && !f %in% numeric_families
  }
  # The engine reads every temporal type as text (as_r_type() maps them to
  # "character") and runs a numeric operator through a strict number
  # conversion, so every comparison on such a column is a false failure. A
  # numeric operator is therefore wrong on a text column and on a temporal one.
  text_typed <- function(col_name) {
    family_of(col_name) %in% c("text", "temporal")
  }
  # Not an environment: its names stop at 10,000 bytes, which a long `in` list
  # passes.
  probe_cache <- fastmap::fastmap()

  for (rule in rules) {
    rid <- rule@id[1]
    cols <- tryCatch(dta_rule_all_columns(rule), error = function(e) NULL)
    if (is.null(cols)) {
      fb$add(
        "rule", rid, "warning", "rule_not_checkable",
        sprintf("Rule '%s' has type '%s', which cannot be checked against columns.", rid, rule@type)
      )
      next
    }

    if (length(declared) > 0L) {
      missing_cols <- setdiff(cols, declared)
      if (length(missing_cols) > 0L) {
        fb$add(
          "rule", rid, "error", "rule_column_undeclared",
          sprintf("Rule '%s' uses undeclared column(s): %s.", rid, paste(missing_cols, collapse = ", "))
        )
      }
    }

    if (identical(rule@type, "col_range")) {
      bad <- Filter(non_numeric, as.character(cols))
      if (length(bad) > 0L) {
        fb$add(
          "rule", rid, "error", "rule_range_non_numeric",
          sprintf("Range rule '%s' is on non-numeric column(s): %s.", rid, paste(bad, collapse = ", "))
        )
      }
    }

    if (identical(rule@type, "group_condition")) {
      unknown <- dta_group_unknown_conditions(
        rule_get_slot(rule, "constraints"), names(rule_get_slot(rule, "conditions"))
      )
      if (length(unknown) > 0L) {
        fb$add(
          "rule", rid, "error", "group_constraint_unknown_condition",
          sprintf("Rule '%s' has a constraint on undefined condition(s): %s.", rid, paste(unknown, collapse = ", "))
        )
      }
    }

    for (cl in dta_clauses_of(rule)) {
      norm <- tryCatch(
        dta_normalize_conditions(cl$clause, arg = cl$label),
        error = function(e) e
      )
      if (inherits(norm, "error")) {
        fb$add(
          "rule", rid, "error", "rule_condition_operator_invalid",
          sprintf("Rule '%s', %s: %s", rid, cl$label, dta_condition_text(norm))
        )
        next
      }
      for (col_name in names(norm)) {
        ops <- norm[[col_name]]
        if (!is.list(ops) || length(ops) == 0L || is.null(names(ops)) || !all(nzchar(names(ops)))) {
          fb$add(
            "rule", rid, "error", "rule_condition_operator_invalid",
            sprintf("Rule '%s', %s: column '%s' must map operators to values.", rid, cl$label, col_name)
          )
          next
        }
        for (op in names(ops)) {
          where <- sprintf("Rule '%s', %s: column '%s', operator '%s'", rid, cl$label, col_name, op)
          if (!op %in% dta_condition_operators()) {
            fb$add(
              "rule", rid, "error", "rule_condition_operator_invalid",
              sprintf("%s is not a known operator.", where)
            )
            next
          }
          vals <- unlist(ops[[op]], use.names = FALSE)
          vals <- vals[!is.na(vals)]

          # Before the branches below, which skip the negated operators: those
          # are the ones such a number would pass.
          inexact <- dta_inexact_numbers(ops[[op]])
          if (op != "pattern" && isTRUE(family_of(col_name) %in% numeric_families) && length(inexact) > 0L) {
            fb$add(
              "rule", rid, "error", "rule_condition_value_unfit",
              sprintf(
                "%s uses %s, a whole number that a numeric value does not hold exactly, so no value of the column (%s) read from a file can be compared with it. Declare the column as text to compare it as written.",
                where, paste(sprintf("'%s'", inexact), collapse = ", "), label_of(col_name)
              )
            )
            next
          }

          # YAML reads an unquoted Y/N/yes/no/on/off as a logical, which can
          # never equal the text a column that is not logical holds, one that
          # declares no type included. Asked member by member: in `[N, "U"]`
          # unlist() has already made the logical the text "FALSE". Reported
          # for the negated operators too: `not_equals: N` then excludes nothing.
          fam <- family_of(col_name)
          is_flag <- function(m) is.logical(m) && !all(is.na(m))
          if (op %in% c("equals", "equal", "in", "not_equals", "not_equal", "not_in", "pattern") &&
            !identical(fam, "logical") && !is.null(by_id[[col_name]]) &&
            any(vapply(as.list(ops[[op]]), is_flag, logical(1)))) {
            fb$add(
              "rule", rid, "error", "rule_condition_value_unfit",
              sprintf(
                "%s uses a logical value, but the column %s. YAML reads an unquoted Y or N as TRUE or FALSE; quote it, e.g. equals: 'Y'.",
                where,
                if (is.na(fam)) "declares no type (declare R logical if it holds TRUE and FALSE)" else paste("is", label_of(col_name))
              )
            )
            next
          }

          if (op %in% dta_numeric_condition_operators()) {
            # A date is no number, in a list neither, where unlist() makes one.
            judged <- unlist(dta_dates_written(ops[[op]], FALSE), use.names = FALSE)
            judged <- judged[!is.na(judged)]
            if (text_typed(col_name)) {
              is_char <- identical(family_of(col_name), "text")
              # A date column is text only in file reads; an in-memory Date-class
              # table compares correctly, so that case warns instead of
              # refusing a spec the engine can run.
              fb$add(
                "rule", rid, if (is_char) "error" else "warning", "rule_condition_numeric_on_text",
                sprintf(
                  "%s compares numbers, but the column is %s, which is read as text%s.",
                  where, label_of(col_name),
                  if (is_char) "" else ": file reads hold dates as text and a date is not a number, so compare with a quoted ISO value, and only on Date-class data"
                )
              )
            } else if (length(judged) > 0L &&
              any(is.na(suppressWarnings(as.numeric(as.character(judged)))))) {
              fb$add(
                "rule", rid, "error", "rule_condition_numeric_on_text",
                sprintf("%s needs a numeric bound.", where)
              )
            }
            next
          }

          # A pattern is matched against text. The engine coerces a logical
          # column to logical values first, which hold no text, so a `pattern`
          # on one never matches a single row.
          if (identical(op, "pattern") && identical(family_of(col_name), "logical")) {
            fb$add(
              "rule", rid, "error", "rule_condition_operator_invalid",
              sprintf(
                "%s cannot be used: the column is %s, whose values are not text, so a pattern never matches. Compare it with equals or in.",
                where, label_of(col_name)
              )
            )
            next
          }
          if (!op %in% c("equals", "equal", "in", "not_equals", "not_equal", "not_in") ||
            length(vals) == 0L) {
            next
          }
          # A logical column takes true/false and the text tokens of a logical;
          # the engine reads an operand the same way when the column's values are
          # logical, so any other operand can never match. Negated operators
          # are reported too: `not_equals: maybe` then excludes nothing.
          as_logical <- NULL
          if (identical(fam, "logical")) {
            as_logical <- dta_logical_operand(vals)
            if (anyNA(as_logical)) {
              fb$add(
                "rule", rid, "error", "rule_condition_value_unfit",
                sprintf(
                  "%s uses %s, which the column (%s) cannot hold. Use true or false, or one of TRUE, T, true, True, FALSE, F, false, False.",
                  where, paste(sprintf("'%s'", dta_operand_text(vals[is.na(as_logical)])), collapse = ", "),
                  label_of(col_name)
                )
              )
              next
            }
          }
          # Only a warning: nothing says how the cells of such a column are
          # written, and day-first data is matched by a day-first value. Against
          # ISO data the same value equals nothing, so `equals` never selects a
          # row and `not_equals` never fails one.
          not_iso <- if (is.null(by_id[[col_name]])) character(0) else dta_operands_not_iso(by_id[[col_name]], vals)
          if (length(not_iso) > 0L) {
            fb$add(
              "rule", rid, "warning", "rule_condition_value_unfit",
              sprintf(
                "%s uses %s, but the column is %s and declares no format, so a value read from a file is compared as text and matches only a cell written exactly like it. Check that the data writes its dates this way.",
                where, paste(sprintf("'%s'", not_iso), collapse = ", "), label_of(col_name)
              )
            )
          }
          spec <- by_id[[col_name]]
          if (is.null(spec)) next
          # A number against a text column: YAML has already dropped any
          # trailing zero (`1.10` is 1.1), so the value no longer matches the
          # text the data holds, and `not_equals` then passes it.
          # Member by member, since unlist() makes text of the number in
          # `[1.10, A]`. A list of values does not excuse a decimal: with
          # ["1.10", "1.2"] the operand 1.10 excludes neither.
          numbers <- Filter(function(m) is.numeric(m) && !all(is.na(m)), as.list(ops[[op]]))
          decimals <- any(vapply(numbers, is.double, logical(1)))
          if (identical(fam, "text") && length(numbers) > 0L && (is.null(spec@values) || decimals)) {
            fb$add(
              "rule", rid, "warning", "rule_condition_value_unfit",
              sprintf("%s: a number was written where the column holds text; YAML drops leading and trailing zeros, so quote the value.", where)
            )
          }
          # A negated comparison against a value outside the codelist is always
          # true: pointless but harmless, so it is not reported.
          positive <- op %in% c("equals", "equal", "in")
          if (!positive) next

          if (!is.null(spec@values)) {
            if (!is.null(as_logical)) {
              # `T` and `TRUE` are the same value: compare what they mean.
              outside <- !as_logical %in% dta_logical_operand(spec@values)
            } else if (!isTRUE(fam %in% numeric_families)) {
              outside <- !dta_operand_text(vals) %in% dta_operand_text(spec@values)
            } else {
              number <- function(v) if (is.double(v) && !is.object(v)) v else dta_cell_number(as.character(v))
              # A list member by member: unlist() cuts the numbers of one that
              # also holds text to 15 digits, and so does as.character(). Only a
              # list, since that is many times slower.
              read <- if (is.list(ops[[op]])) {
                vapply(Filter(function(m) !is.null(m) && !is.na(m), ops[[op]]), number, numeric(1))
              } else {
                number(vals)
              }
              outside <- !read %in% number(spec@values)
              # `values` of mixed types is stored as text of 15 digits.
              if (is.character(spec@values)) outside <- outside & !as.character(vals) %in% spec@values
            }
            if (any(outside)) {
              fb$add(
                "rule", rid, "error",
                "rule_condition_value_outside_values",
                sprintf(
                  "%s uses value(s) %s that the column's values list does not allow.", where,
                  paste(sprintf("'%s'", dta_operand_text(vals[outside])), collapse = ", ")
                )
              )
            }
          } else {
            # Many rules repeat the same operand on the same column; the probe
            # is the expensive part, so each distinct one runs once.
            key <- paste(c(col_name, class(vals)[1], vals), collapse = "\r")
            if (!probe_cache$has(key)) {
              probe_cache$set(key, dta_operand_problems(spec, vals))
            }
            problems <- probe_cache$get(key)$problems
            not_checked <- probe_cache$get(key)$not_checked
            if (length(not_checked) > 0L) {
              fb$add(
                "rule", rid, "error", "rule_condition_value_unfit",
                sprintf(
                  "%s uses %s, which could not be checked against the column's pattern: the match limit was reached, or the value is not valid UTF-8.",
                  where, paste(sprintf("'%s'", not_checked), collapse = ", ")
                )
              )
            }
            if (length(problems) > 0L) {
              fb$add(
                "rule", rid, "error", "rule_condition_value_unfit",
                sprintf("%s uses a value the column can never hold: %s.", where, paste(problems, collapse = "; "))
              )
            }
          }
        }
      }
    }
  }

  fb$get()
}

# ---- lint_dta ---------------------------------------------------------------

#' @title Lint a DTA Specification
#' @description
#' Reports every problem of a DTA document in one pass, instead of stopping at
#' the first constructor error. Columns and rules are built one by one so a
#' broken one becomes a finding, and the pieces that did build are then checked
#' against each other (rules naming undeclared columns, a range on a text
#' column, an `equals` value outside the column's `values`, ...). The same
#' cross-object checks are enforced by the `DTAColumnSpecCollection` class
#' itself, so an inconsistent specification can never exist as an object.
#'
#' @section Codes:
#' Errors: `yaml_unreadable`, `yaml_value_rewritten` (a YAML file writes,
#' without quotes, a whole number that is read as another value: with a leading
#' zero, as octal; with `0x`, as hexadecimal; with a leading `+`; or beyond the
#' 32-bit range, with a comma, or too large or too small for a double, as
#' missing), `document_field_unknown` (a top-level key other
#' than `metadata`, `containers` and `datasets`), `metadata_invalid`,
#' `dataset_invalid`, `dataset_field_unknown` (a dataset key no dataset type
#' has, a misspelt or abbreviated one included), `key_duplicate` (the document,
#' its metadata, a dataset, a file entry or a container writes a key twice,
#' which only a list built in R can do), `dataset_id_missing`,
#' `dataset_id_duplicate`, `column_spec_invalid`,
#' `column_id_duplicate`, `rule_invalid`, `rule_id_duplicate`,
#' `rule_column_undeclared`, `rule_range_non_numeric`,
#' `rule_condition_operator_invalid`, `rule_condition_numeric_on_text`,
#' `rule_condition_value_unfit`, `rule_condition_value_outside_values`,
#' `group_constraint_unknown_condition`, `matrix_row_label_id_invalid` (a matrix
#' row-label id contains whitespace: write the exact header text under
#' `header`), the other matrix errors `matrix_columns_key`,
#' `matrix_row_labels_missing`, `row_labels_key`, `matrix_key`,
#' `matrix_file_type`, `matrix_field_missing`,
#' `matrix_columns_count_unsatisfiable`, `matrix_row_key_invalid`,
#' `matrix_key_nullable`, `matrix_rule_id_reserved`,
#' `row_label_header_position` and `row_label_header_invalid`, `file_columns_key`
#' and `file_rules_key` (a `file` dataset has no `columns` or `rules`: it reads
#' no rows, so they would never be evaluated), a code named
#' after the matrix reader's own condition for a `matrix:` block it refuses
#' (`matrix_field_unknown`, `matrix_header_invalid`, ...; `matrix_invalid` when
#' it has none), `file_container_invalid`,
#' `file_field_unknown` (a key the entry's `type` does not take; without a
#' supported `type`, one no file type takes), `file_type_invalid` (a file entry
#' without a `type`, or with an unsupported one), `file_container_misplaced`,
#' `file_count_bound_invalid`,
#' `date_pattern_invalid` (a `filename`'s `<<date-mask>>` is malformed),
#' `file_pattern_invalid` (a `filename` with `pattern: true` is not a regular
#' expression, so no file name could ever be matched against it; the
#' file-name-conflict scan is skipped while one stands),
#' `container_invalid` (the `containers` section is malformed, an element lacks
#' an `id` or `filename`, has an unknown field or a value a container cannot
#' hold), `container_duplicate` (an id or file name used twice, or more than one
#' `default: true`) and `file_container_unknown` (a file entry's `container`
#' names an id the document's `containers` do not define).
#'
#' On an `R logical` column a rule operand must be `true` or `false`, or one of
#' the texts `TRUE`, `T`, `true`, `True`, `FALSE`, `F`, `false`, `False`; any
#' other operand is a `rule_condition_value_unfit` error, and a `pattern`
#' operator on such a column (its values are not text, so it never matches) is a
#' `rule_condition_operator_invalid` error.
#'
#' On a numeric column, a whole number written as text that a double does not
#' hold (past 9007199254740992) is a `rule_condition_value_unfit` error in a
#' rule and a `column_spec_invalid` error in `values`: no value read from a file
#' can be compared with it. From 9223372036854775808 (2^63) on, a number of up
#' to 17 significant digits is read as the nearest double.
#'
#' Warnings: `rules_without_columns`, `rule_not_checkable`,
#' `rule_condition_numeric_on_text` when the column is not text (`SAS Char`,
#' `R character`) but is read as text (a date), `rule_condition_value_unfit`
#' when a number is written where the column holds text, or when a value of
#' `equals`, `not_equals`, `in` or `not_in` on a `SAS Date` or `SAS DateTime`
#' column that declares no format, values or pattern is not an ISO date (a value
#' read from a file is compared as text and matches only a cell written exactly
#' like it),
#' `format_narrower_than_length`, `column_id_shadows_field` (a column `X.<field>`
#' beside a column `X`, where `<field>` is a column field such as `values`: a
#' template path `columns.X.<field>` is read as that field of `X`, so a seal or
#' `required:` on it can never guard the column `X.<field>`),
#' `metadata_import_issue`, `version_unquoted`
#' (an unquoted numeric `metadata.version` in a YAML file, which YAML reads
#' as a number: `1.10` becomes `1.1`), `container_unused` (an explicit,
#' non-default container no file entry refers to),
#' `container_reference_by_filename` (a file entry names a container by its
#' file name although the container has an id; refer to it by the id, which
#' survives renaming the file) and `file_name_conflict` (file entries of two
#' datasets could take the same file; see [file_name_conflicts()]).
#'
#' @param x One of: a path to a DTA YAML file; a parsed list (a DTA document,
#'   one dataset, or a list with `columns` and/or `rules`); a `DTA`,
#'   `DTADataSet` or `DTAColumnSpecCollection` object.
#' @param strict Logical. When `TRUE`, abort with class `dta_lint_error` if
#'   any finding has severity `error`; the findings are attached as
#'   `$findings` of the condition. Warnings never abort.
#' @return A data frame with columns `dataset`, `object`, `id`, `severity`,
#'   `code` and `message`, sorted; zero rows when the specification is clean.
#'   `dataset` is `""` for findings about the document or an anonymous
#'   specification.
#' @examples
#' file <- system.file("extdata", "clinical_dta.yaml", package = "DTAtools")
#' lint_dta(file)
#'
#' lint_dta(list(
#'   columns = list(list(id = "SEX", type = "SAS Char")),
#'   rules = list(list(id = "r1", type = "col_range", columns = "AGE", range = c(0, 1)))
#' ))
#' @export
lint_dta <- function(x, strict = FALSE) {
  findings <- if (is.character(x) && length(x) == 1L) {
    dta_lint_path(x)
  } else if (is.list(x) && !isS4(x) && !inherits(x, "S7_object")) {
    dta_lint_list(x)
  } else if (inherits(x, "S7_object")) {
    dta_lint_object(x)
  } else {
    cli::cli_abort(
      "{.arg x} must be a file path, a list, or a DTA, dataset or column spec collection."
    )
  }

  if (nrow(findings) > 0L) {
    o <- order(findings$dataset, findings$object, findings$id, findings$code,
      findings$message,
      method = "radix"
    )
    findings <- findings[o, , drop = FALSE]
    rownames(findings) <- NULL
  }

  if (isTRUE(strict)) {
    dta_lint_enforce(findings, warn = FALSE)
  }
  findings
}

dta_lint_with_dataset <- function(findings, dataset) {
  cbind(
    dataset = rep(as.character(dataset), nrow(findings)),
    findings,
    stringsAsFactors = FALSE
  )
}

dta_lint_empty <- function() {
  dta_lint_with_dataset(dta_findings_empty(), character(0))
}

dta_lint_row <- function(dataset, object, id, severity, code, message) {
  fb <- dta_findings_builder()
  fb$add(object, id, severity, code, message)
  dta_lint_with_dataset(fb$get(), dataset)
}

# The unquoted scalars of a YAML file that are read as another value than the
# one written: a leading zero makes a whole number octal (010 is 8, and 007
# loses its zeros), 0x hexadecimal, a leading + is dropped, a whole number
# beyond 32 bits, a number with a comma and one too large or too small for a
# double are read as missing, and a whole number written with .0 past 2^53 as
# its neighbour. An error for each, since
# nothing downstream can tell what was written.
dta_lint_yaml_rewritten <- function(path) {
  # jsonlite reads a JSON file, with none of these readings.
  if (grepl("[.]json$", path, ignore.case = TRUE)) {
    return(dta_lint_empty())
  }
  found <- character(0)
  note <- function(x) {
    found <<- c(found, x)
    x
  }
  whole <- function(x) {
    # -0 is read as 0, which is the same number.
    if (x != "-0" && !identical(as.character(suppressWarnings(as.integer(x))), x)) note(x)
    x
  }
  decimal <- function(x) {
    # yaml rounds correctly, as.numeric() does not.
    number <- dta_nearest_double(x)
    # A number too small for a double reads as 0 here and as missing in yaml.
    if (!is.finite(number) || (number == 0 && grepl("^[^eE]*[1-9]", x)) || dta_inexact_whole(x)) note(x)
    x
  }
  tryCatch(
    suppressWarnings(yaml::read_yaml(
      path,
      handlers = list(
        int = whole, "int#oct" = note, "int#hex" = note,
        "float#fix" = decimal, "float#exp" = decimal
      )
    )),
    error = function(e) NULL # lint_dta() reports an unreadable file as such
  )
  out <- dta_lint_empty()
  for (text in unique(found)) {
    read <- suppressWarnings(yaml::yaml.load(text))
    # A whole number past the 32-bit range that a double holds needs only .0.
    large <- grepl("^[+-]?[1-9][0-9]*$", text) && abs(as.numeric(text)) > .Machine$integer.max &&
      !dta_inexact_whole(text)
    advice <- if (large) {
      sprintf("Write %s.0 for the number, or quote it ('%s') where it is text.", text, text)
    } else {
      sprintf("Quote it ('%s') where it is text; write a number in plain digits without a comma, a whole one beyond 2147483647 with '.0' (exact up to 9007199254740992).", text)
    }
    out <- rbind(out, dta_lint_row(
      "", "document", NA_character_, "error", "yaml_value_rewritten",
      sprintf(
        "YAML reads the unquoted %s as %s. %s",
        text, if (is.na(read)) "a missing value" else format(read, digits = 16, scientific = FALSE), advice
      )
    ))
  }
  out
}

dta_lint_path <- function(path) {
  if (!file.exists(path)) {
    cli::cli_abort("YAML file does not exist: {.file {path}}", class = "dta_file_not_found")
  }
  raw <- tryCatch(yaml::read_yaml(path), error = function(e) e)
  if (inherits(raw, "error")) {
    text <- dta_condition_text(raw)
    return(dta_lint_row(
      "", "document", NA_character_, "error", "yaml_unreadable",
      paste0(
        "The file is not valid YAML: ", text,
        if (grepl("alias", text, fixed = TRUE)) {
          " A value that starts with * must be quoted, e.g. container: \"*_SDTM.zip\"."
        }
      )
    ))
  }
  if (!is.list(raw)) {
    return(dta_lint_row(
      "", "document", NA_character_, "error", "yaml_unreadable",
      "The file does not hold a YAML mapping."
    ))
  }
  out <- rbind(dta_lint_yaml_rewritten(path), dta_lint_list(raw))
  version <- raw[["metadata"]][["version"]]
  if (is.list(raw[["metadata"]]) && !is.null(version) && !is.character(version)) {
    out <- rbind(out, dta_lint_row(
      "", "metadata", "version", "warning", "version_unquoted",
      sprintf(
        "metadata.version is not quoted, so YAML read it as the number %s; quote it (e.g. \"1.10\").",
        format(version[[1]])
      )
    ))
  }
  history <- if (is.list(raw[["metadata"]])) raw[["metadata"]][["version_history"]]
  for (i in seq_along(history)) {
    entry <- if (is.list(history)) history[[i]]
    number <- if (is.list(entry)) entry[["version"]]
    if (length(unlist(number)) > 0L && !is.character(number)) {
      out <- rbind(out, dta_lint_row(
        "", "metadata", paste0("version_history[[", i, "]]$version"), "warning", "version_unquoted",
        sprintf(
          "The version of history entry %d is not quoted, so YAML read it as the number %s; quote it (e.g. \"1.10\").",
          i, format(unlist(number)[[1]])
        )
      ))
    }
  }
  out
}

dta_lint_entry_is_dataset <- function(e) {
  is.list(e) && any(c("id", "name", "type") %in% names(e))
}

dta_lint_list <- function(x) {
  nms <- names(x)
  if (any(c("datasets", "metadata") %in% nms)) {
    return(dta_lint_document(x))
  }
  if (dta_lint_entry_is_dataset(x)) {
    return(dta_lint_dataset_list(x, "#1"))
  }
  if (any(c("columns", "rules") %in% nms)) {
    return(dta_lint_specs_lists(x[["columns"]], x[["rules"]], dataset = ""))
  }
  # An unnamed list of datasets, as read_dataset_from_yaml() accepts.
  if (length(x) > 0L && is.null(nms) && dta_lint_entry_is_dataset(x[[1]])) {
    return(dta_lint_document(list(datasets = x)))
  }
  # Anything else is read as a document; its keys that are none of a document's
  # are errors there, and an empty list is a document without datasets.
  dta_lint_document(x)
}

dta_lint_document <- function(x) {
  out <- dta_lint_empty()

  # The containers pass runs first: its id set is needed by the file entries,
  # and its findings must not depend on the early returns below.
  cont <- dta_lint_containers_list(x[["containers"]], x[["datasets"]])
  out <- rbind(out, cont$rows, dta_lint_duplicate_rows(names(x), "", "document", NA_character_))
  for (key in setdiff(names(x), c("metadata", "containers", "datasets"))) {
    out <- rbind(out, dta_lint_row(
      "", "document", key, "error", "document_field_unknown",
      sprintf(
        "Unknown top-level key '%s'; a document has 'metadata', 'containers' and 'datasets'.",
        key
      )
    ))
  }

  md <- x[["metadata"]]
  if (!is.null(md)) {
    out <- rbind(out, dta_lint_metadata_list(md))
  }

  datasets <- x[["datasets"]]
  if (length(datasets) == 0L) {
    return(out)
  }
  if (dta_lint_entry_is_dataset(datasets)) {
    datasets <- list(datasets)
  } else if (!all(vapply(datasets, dta_lint_entry_is_dataset, logical(1)))) {
    return(rbind(out, dta_lint_row(
      "", "document", NA_character_, "error", "dataset_invalid",
      "The 'datasets' section must be a list of datasets."
    )))
  }

  ids <- vapply(datasets, function(d) {
    id <- d[["id"]]
    if (is.null(id) || length(id) != 1L || !nzchar(as.character(id))) NA_character_ else as.character(id)
  }, character(1))
  for (dup in unique(ids[!is.na(ids) & duplicated(ids)])) {
    out <- rbind(out, dta_lint_row(
      dup, "dataset", dup, "error", "dataset_id_duplicate",
      sprintf("Dataset id '%s' is used by more than one dataset.", dup)
    ))
  }
  for (i in seq_along(datasets)) {
    label <- if (is.na(ids[[i]])) paste0("#", i) else ids[[i]]
    out <- rbind(out, dta_lint_dataset_list(datasets[[i]], label, container_ids = cont$ids))
  }

  # File-name conflicts need a files-only skeleton, so they are looked for only
  # when nothing above is an error (a skeleton of a broken document is moot).
  if (!any(out$severity == "error")) {
    slots <- dta_lint_skeleton_slots(datasets, ids, x[["containers"]])
    if (!is.null(slots)) {
      out <- rbind(out, dta_lint_file_name_conflicts(slots))
    }
  }
  out
}

# The slot list of dta_file_name_conflicts_slots() for a raw document: handlers
# built per dataset (no columns, no rules) and the containers resolved the way a
# DTA would. NULL when anything fails to build.
dta_lint_skeleton_slots <- function(datasets, ids, containers) {
  tryCatch(
    {
      cs <- dta_containers_from_list(containers)
      names(cs) <- vapply(cs, function(cn) cn@id, character(1))
      slots <- list()
      for (i in seq_along(datasets)) {
        handlers <- dta_file_handlers_from_list(datasets[[i]][["files"]])
        for (k in seq_along(handlers)) {
          h <- handlers[[k]]
          info <- dta_effective_container(cs, h)
          slots[[length(slots) + 1L]] <- list(
            dataset = ids[[i]], handler = k, h = h, literal = !isTRUE(h@pattern),
            glob = if (is.null(info)) NULL else info$filename
          )
        }
      }
      slots
    },
    error = function(e) NULL
  )
}

# The file entries of a `files` value: a fully named list is one entry, as
# dta_file_handlers_from_list() reads it.
dta_lint_file_entries <- function(files) {
  if (is.null(files) || length(files) == 0L || !is.list(files)) {
    return(list())
  }
  nms <- names(files)
  if (!is.null(nms) && all(nzchar(nms))) {
    files <- list(files)
  }
  files
}

# The `key_duplicate` finding of a mapping that writes a key twice (zero rows
# otherwise): R would read the first of them and drop the rest.
dta_lint_duplicate_rows <- function(given, dataset, object, id) {
  twice <- dta_duplicated_keys(given)
  if (length(twice) == 0L) {
    return(dta_lint_empty())
  }
  dta_lint_row(dataset, object, id, "error", "key_duplicate", dta_lint_duplicate_text(twice))
}

dta_lint_duplicate_text <- function(twice) {
  sprintf("Key(s) written more than once: %s.", paste(sQuote(twice, FALSE), collapse = ", "))
}

# The label a file entry has in findings (its file name, else its position).
dta_lint_entry_label <- function(entry, i) {
  if (is.null(entry[["filename"]])) {
    paste0("#", i)
  } else {
    paste(unlist(entry[["filename"]]), collapse = ", ")
  }
}

# The containers pass over a raw document. Returns the findings and `ids`, the
# named character vector (names = container ids, values = file names) of the
# containers that are well formed, or NULL when the section is not a list at
# all (no reference can then be judged).
dta_lint_containers_list <- function(containers, datasets) {
  refs <- list()
  if (!is.null(datasets) && is.list(datasets)) {
    if (dta_lint_entry_is_dataset(datasets)) datasets <- list(datasets)
    for (d in datasets) {
      if (!is.list(d)) next
      label <- if (is.null(d[["id"]]) || length(d[["id"]]) != 1L) "" else as.character(d[["id"]])
      entries <- dta_lint_file_entries(d[["files"]])
      for (i in seq_along(entries)) {
        e <- entries[[i]]
        if (!is.list(e)) next
        refs[[length(refs) + 1L]] <- list(
          dataset = label, id = dta_lint_entry_label(e, i), ref = e[["container"]]
        )
      }
    }
  }
  dta_lint_containers_core(containers, refs)
}

# `containers`: the raw section (a list of mappings); `refs`: one
# list(dataset, id, ref) per file entry. Shared by the list and object forms.
dta_lint_containers_core <- function(containers, refs) {
  rows <- dta_lint_empty()
  bad <- function(id, msg) {
    dta_lint_row("", "container", id, "error", "container_invalid", msg)
  }
  if (is.null(containers) || length(containers) == 0L) {
    return(list(rows = rows, ids = character(0)))
  }
  if (!is.list(containers) || !is.null(names(containers))) {
    return(list(
      rows = bad(NA_character_, "The 'containers' section must be a list of mappings."),
      ids = NULL
    ))
  }
  allowed <- c("id", "filename", "description", "default")
  defined <- character(0)
  defaults <- character(0)
  seen <- character(0) # every id written in the section, even of a malformed element
  for (i in seq_along(containers)) {
    el <- containers[[i]]
    pos <- as.character(i)
    if (is.list(el) && is.character(el[["id"]]) && length(el[["id"]]) == 1L && !is.na(el[["id"]])) seen <- c(seen, el[["id"]])
    if (!is.list(el) || is.null(names(el))) {
      rows <- rbind(rows, bad(pos, sprintf("Container %d must be a mapping.", i)))
      next
    }
    id <- el[["id"]]
    shown <- if (is.character(id) && length(id) == 1L && !is.na(id) && nzchar(id)) id else pos
    twice <- dta_lint_duplicate_rows(names(el), "", "container", shown)
    if (nrow(twice) > 0L) {
      rows <- rbind(rows, twice)
      next
    }
    unknown <- setdiff(names(el), allowed)
    if (length(unknown) > 0L) {
      rows <- rbind(rows, bad(shown, sprintf(
        "Unknown field(s) in container %d: %s.", i, paste0("'", unknown, "'", collapse = ", ")
      )))
      next
    }
    if (is.null(id) || is.null(el[["filename"]])) {
      rows <- rbind(rows, bad(shown, sprintf("Container %d needs an 'id' and a 'filename'.", i)))
      next
    }
    problem <- dta_container_def_problem(
      id, el[["filename"]], el[["description"]],
      if (is.null(el[["default"]])) FALSE else el[["default"]]
    )
    if (!is.null(problem)) {
      rows <- rbind(rows, bad(shown, problem))
      next
    }
    defined <- c(defined, stats::setNames(el[["filename"]], id))
    if (isTRUE(el[["default"]])) defaults <- c(defaults, id)
  }

  dup_row <- function(id, msg) {
    dta_lint_row("", "container", id, "error", "container_duplicate", msg)
  }
  for (dup in unique(names(defined)[duplicated(names(defined))])) {
    rows <- rbind(rows, dup_row(dup, sprintf("Container id '%s' is used by more than one container.", dup)))
  }
  for (dup in unique(unname(defined)[duplicated(unname(defined))])) {
    rows <- rbind(rows, dup_row(
      names(defined)[match(dup, defined)],
      sprintf("Container file name '%s' is used by more than one container.", dup)
    ))
  }
  if (length(defaults) > 1L) {
    rows <- rbind(rows, dup_row(
      defaults[[1]],
      sprintf("At most one container may be the default; %s are.", paste0("'", defaults, "'", collapse = ", "))
    ))
  }

  # Unused: an explicit, non-default container no entry names by id or file name.
  used <- unlist(lapply(refs, function(r) if (is.character(r$ref)) r$ref))
  for (k in seq_along(defined)) {
    id <- names(defined)[[k]]
    if (!(id %in% defaults) && !(id %in% used) && !(defined[[k]] %in% used)) {
      rows <- rbind(rows, dta_lint_row(
        "", "container", id, "warning", "container_unused",
        sprintf("Container '%s' is not used: no file entry refers to it.", id)
      ))
    }
  }
  for (r in refs) {
    if (is.character(r$ref) && length(r$ref) == 1L && r$ref %in% defined) {
      rows <- rbind(rows, dta_lint_row(
        r$dataset, "file", r$id, "warning", "container_reference_by_filename",
        sprintf(
          "Entry refers to container '%2$s' by its file name '%1$s'; it works, but refer to it as '%2$s' so renaming the file keeps it.",
          r$ref, names(defined)[match(r$ref, defined)]
        )
      ))
    }
  }
  # An id written in the section is never "unknown" in a file entry; only a
  # malformed container itself is flagged.
  extra <- setdiff(seen, names(defined))
  list(rows = rows, ids = c(defined, stats::setNames(rep(NA_character_, length(extra)), extra)))
}

dta_lint_metadata_list <- function(md) {
  if (!is.list(md)) {
    return(dta_lint_row(
      "", "metadata", NA_character_, "error", "metadata_invalid",
      "The 'metadata' section must be a mapping."
    ))
  }
  # Same preconditions as dta_from_list(), in the same words.
  if (is.null(md[["title"]])) {
    return(dta_lint_row(
      "", "metadata", NA_character_, "error", "metadata_invalid",
      "Metadata section must contain 'title' field"
    ))
  }
  if (is.null(md[["version"]])) {
    return(dta_lint_row(
      "", "metadata", NA_character_, "error", "metadata_invalid",
      "Metadata section must contain 'version' field"
    ))
  }
  twice <- dta_lint_duplicate_rows(names(md), "", "metadata", NA_character_)
  if (nrow(twice) > 0L) {
    return(twice)
  }
  # An unknown key makes R print the whole offending argument into its
  # "unused argument" error, which is exponential for a YAML alias bomb, so
  # unknown keys are reported by name here, before anything is expanded.
  unknown <- setdiff(names(md), names(formals(DTAMetaData)))
  if (length(unknown) > 0L) {
    return(dta_lint_row(
      "", "metadata", NA_character_, "error", "metadata_invalid",
      sprintf("Unknown metadata field(s): %s.", paste(sQuote(unknown, FALSE), collapse = ", "))
    ))
  }
  built <- tryCatch(do.call(DTAMetaData, md), error = function(e) e)
  if (inherits(built, "error")) {
    return(dta_lint_row(
      "", "metadata", NA_character_, "error", "metadata_invalid",
      dta_condition_text(built)
    ))
  }
  dta_lint_metadata_object(built)
}

dta_lint_metadata_object <- function(md) {
  errs <- tryCatch(metadata_import_errors(md), error = function(e) NULL)
  if (is.null(errs) || nrow(errs) == 0L) {
    return(dta_lint_empty())
  }
  msgs <- dta_metadata_import_error_messages(errs)
  fields <- as.character(errs$column)
  out <- dta_lint_empty()
  for (i in seq_along(msgs)) {
    out <- rbind(out, dta_lint_row(
      "", "metadata", fields[[i]], "warning", "metadata_import_issue", msgs[[i]]
    ))
  }
  out
}

dta_lint_dataset_list <- function(d, label, container_ids = NULL) {
  out <- dta_lint_empty()
  id <- d[["id"]]
  if (is.null(id) || length(id) != 1L || !nzchar(as.character(id))) {
    out <- rbind(out, dta_lint_row(
      label, "dataset", NA_character_, "error", "dataset_id_missing",
      "A dataset needs an id, its identifier; name is only the human-readable label."
    ))
  }
  type <- d[["type"]]
  out <- rbind(out, dta_lint_dataset_names(d, label))
  if (is.null(type)) {
    out <- rbind(out, dta_lint_row(
      label, "dataset", label, "error", "dataset_invalid",
      sprintf("Dataset '%s' must contain a type.", label)
    ))
  } else if (!is.character(type) || length(type) != 1L || !type %in% `__DTAtools_supported_dataset_types__`) {
    out <- rbind(out, dta_lint_row(
      label, "dataset", label, "error", "dataset_invalid",
      sprintf("Dataset type '%s' is not supported.", paste(type, collapse = ","))
    ))
    return(out)
  }
  if (!is.null(type)) {
    out <- rbind(out, dta_lint_files_list(d[["files"]], label, container_ids))
    if (!(type %in% c("tabular", "matrix"))) {
      return(rbind(
        out,
        dta_lint_file_keys(d, label),
        dta_lint_matrix_keys(d, label, is_matrix = FALSE)
      ))
    }
  }
  is_matrix <- identical(type, "matrix")
  if (is_matrix) {
    out <- rbind(
      out,
      dta_lint_matrix_keys(d, label, is_matrix = TRUE),
      dta_lint_matrix_files(d[["files"]], label)
    )
  } else if (!is.null(type)) {
    out <- rbind(out, dta_lint_matrix_keys(d, label, is_matrix = FALSE))
  }
  # The key the specs are written under: `row_labels` for a matrix.
  key <- dta_dataset_spec_key(d)
  columns <- d[[key]]
  if (identical(key, "row_labels") && is.list(columns)) {
    # `header` is the row label's own key, judged in dta_lint_matrix_block().
    columns <- lapply(columns, function(cl) {
      if (is.list(cl)) cl[["header"]] <- NULL
      cl
    })
  }
  out <- rbind(out, dta_lint_specs_lists(columns, d[["rules"]], label, key = key))
  if (is_matrix) {
    out <- rbind(out, dta_lint_matrix_block(d[["matrix"]], label, d[[key]], d[["rules"]]))
  }
  out
}

# The findings about the names a dataset mapping holds: `container`, which
# belongs to a file entry, the session-state keys, and every name no dataset
# type has, which the builder refuses (dta_dataset_unknown_key).
dta_lint_dataset_names <- function(d, label) {
  out <- dta_lint_duplicate_rows(names(d), label, "dataset", label)
  unknown <- dta_dataset_unknown_keys(names(d))
  if (!is.null(d[["container"]])) {
    out <- rbind(out, dta_lint_row(
      label, "dataset", label, "error", "file_container_misplaced",
      "'container' belongs to a file entry: write it under 'files:'."
    ))
    unknown <- setdiff(unknown, "container")
  }
  for (k in dta_dataset_runtime_keys(d)) {
    out <- rbind(out, dta_lint_row(
      label, "dataset", label, "error", "dataset_invalid",
      sprintf("'%s' is session state, not specification, and cannot be set in a dataset: remove it.", k)
    ))
  }
  if (length(unknown) > 0L) {
    shown <- ifelse(nzchar(unknown), sQuote(unknown, FALSE), "(no name)")
    out <- rbind(out, dta_lint_row(
      label, "dataset", label, "error", "dataset_field_unknown",
      sprintf(
        "Unknown dataset key(s): %s. A dataset accepts %s.",
        paste(shown, collapse = ", "), paste(dta_dataset_keys(d[["type"]]), collapse = ", ")
      )
    ))
  }
  out
}

# `columns` and `rules` on a file dataset. It reads no rows, so the factory
# refuses both (dta_file_columns_key, dta_file_rules_key); the lint says so for
# every dataset of the document at once, before anything is built.
dta_lint_file_keys <- function(d, label) {
  out <- dta_lint_empty()
  # An empty list declares nothing and drops nothing, as in the factory.
  if (length(d[["columns"]]) > 0L) {
    out <- rbind(out, dta_lint_row(
      label, "dataset", label, "error", "file_columns_key",
      "A file dataset has no 'columns': it only checks that its files arrive and reads no rows. Use type: tabular to describe what a file holds."
    ))
  }
  if (length(d[["rules"]]) > 0L) {
    out <- rbind(out, dta_lint_row(
      label, "dataset", label, "error", "file_rules_key",
      "A file dataset has no 'rules': it only checks that its files arrive and reads no rows. Use type: tabular to describe what a file holds."
    ))
  }
  out
}

# The keys that belong to one dataset type and sit on another: `columns` on a
# matrix, `row_labels` or `matrix` anywhere else; and a matrix without row labels.
dta_lint_matrix_keys <- function(d, label, is_matrix) {
  out <- dta_lint_empty()
  if (is_matrix) {
    if (!is.null(d[["columns"]])) {
      out <- rbind(out, dta_lint_row(
        label, "dataset", label, "error", "matrix_columns_key",
        "A matrix dataset has no 'columns': list the row-label columns under 'row_labels'; the data columns are described by 'matrix.columns' and 'matrix.cells'."
      ))
    }
    rl <- d[["row_labels"]]
    if (is.null(rl) || length(rl) == 0L) {
      out <- rbind(out, dta_lint_row(
        label, "dataset", label, "error", "matrix_row_labels_missing",
        "A matrix dataset needs at least one row-label column under 'row_labels'."
      ))
    }
  } else {
    if (!is.null(d[["row_labels"]])) {
      out <- rbind(out, dta_lint_row(
        label, "dataset", label, "error", "row_labels_key",
        "'row_labels' belongs to a matrix dataset: write 'columns' for this type."
      ))
    }
    if (!is.null(d[["matrix"]])) {
      out <- rbind(out, dta_lint_row(
        label, "dataset", label, "error", "matrix_key",
        "'matrix' belongs to a matrix dataset (type: matrix)."
      ))
    }
  }
  out
}

# A matrix reads CSV or TSV files with a header line, nothing else.
dta_lint_matrix_files <- function(files, dataset) {
  out <- dta_lint_empty()
  if (is.null(files) || length(files) == 0L || !is.list(files)) {
    return(out)
  }
  nms <- names(files)
  if (!is.null(nms) && all(nzchar(nms))) {
    files <- list(files)
  }
  for (i in seq_along(files)) {
    entry <- files[[i]]
    if (!is.list(entry)) {
      next
    }
    id <- if (is.null(entry[["filename"]])) paste0("#", i) else paste(unlist(entry[["filename"]]), collapse = ", ")
    type <- entry[["type"]]
    bad_type <- is.character(type) && length(type) == 1L && !(type %in% c("csv", "tsv"))
    no_header <- identical(entry[["has_header"]], FALSE)
    if (bad_type || no_header) {
      out <- rbind(out, dta_lint_row(
        dataset, "file", id, "error", "matrix_file_type",
        "A matrix dataset reads CSV or TSV files with a header line (type: csv or tsv, has_header: true)."
      ))
    }
  }
  out
}

# The `matrix:` block, judged by building it: every abort class of
# dta_matrix_spec_from_list() becomes a finding coded after the class
# (dta_matrix_field_unknown -> matrix_field_unknown). The cross-checks against
# the row labels (row key, key nullable, header texts) and the reserved rule ids
# do not depend on the build succeeding: they read what the block says directly,
# where it says it plainly, so one run reports every independent problem.
dta_lint_matrix_block <- function(m, dataset, row_labels = NULL, rules = NULL) {
  out <- dta_lint_empty()
  add <- function(object, id, code, message) {
    out <<- rbind(out, dta_lint_row(dataset, object, id, "error", code, message))
  }
  if (is.null(m)) {
    add("dataset", dataset, "matrix_field_missing", "A matrix dataset needs its 'matrix' block.")
    return(out)
  }
  built <- tryCatch(dta_matrix_spec_from_list(m), error = function(e) e)
  if (inherits(built, "error")) {
    cls <- grep("^dta_", class(built), value = TRUE)
    code <- if (length(cls) > 0L) sub("^dta_", "", cls[[1L]]) else "matrix_invalid"
    add("dataset", dataset, code, dta_condition_text(built))
    built <- NULL
  }

  n_values <- if (!is.null(built)) length(built@header@values) else 0L
  if (n_values > 0L && built@n_columns[[1L]] > n_values) {
    add(
      "dataset", dataset, "matrix_columns_count_unsatisfiable",
      sprintf(
        "'matrix.columns.values' lists %d entries but 'matrix.columns.count' needs at least %d columns.",
        n_values, as.integer(built@n_columns[[1L]])
      )
    )
  }

  # What the cross-checks need: the key (NULL when the block does not say it
  # plainly).
  rk_raw <- if (is.list(m) && is.list(m[["rows"]])) m[["rows"]][["key"]] else NULL
  plain_key <- function(k) {
    k <- if (is.list(k)) unlist(k, use.names = FALSE) else k
    if (is.character(k) && length(k) > 0L && !anyNA(k)) k else NULL
  }

  # `header` of each row label: a text, or No (first row label only).
  labels <- Filter(is.list, as.list(row_labels))
  for (i in seq_along(labels)) {
    h <- labels[[i]][["header"]]
    # `id: []` is not NULL, and has no first element either.
    lid <- c(as.character(labels[[i]][["id"]]), paste0("#", i))[[1L]]
    # Judged on the raw entry: the column builder allows a space in a column id,
    # which a row-label id may not have (see the DTADataSetMatrix validator).
    rl_id <- labels[[i]][["id"]]
    if (is.character(rl_id) && length(rl_id) == 1L && !is.na(rl_id) && grepl("\\s", rl_id)) {
      add(
        "column", lid, "matrix_row_label_id_invalid",
        sprintf(
          "Row label '%s': a row-label id cannot contain whitespace. Write the exact header text under 'header', for example 'id: SAMPLE_ID' with 'header: \"Sample ID\"'.",
          lid
        )
      )
    }
    if (is.null(h)) {
      next
    }
    if (identical(h, FALSE)) {
      if (i > 1L) {
        add(
          "column", lid, "row_label_header_position",
          sprintf(
            "Row label '%s': 'header: No' (no field in the header line) is allowed on the first row label only; write 'header: \"\"' for an empty field.",
            lid
          )
        )
      }
    } else if (!(is.character(h) && length(h) == 1L && !is.na(h))) {
      add(
        "column", lid, "row_label_header_invalid",
        sprintf(
          "Row label '%s': 'header' must be the header text, quoted (YAML reads 1 as a number and Y as TRUE), or No when the header line has no field above this column.",
          lid
        )
      )
    }
  }

  ids <- vapply(
    Filter(is.list, as.list(row_labels)),
    function(cl) c(as.character(cl[["id"]]), NA_character_)[[1L]], character(1)
  )
  ids <- unname(ids[!is.na(ids)])
  if (length(ids) > 0L) {
    key <- if (!is.null(built)) {
      built@row_key %||% ids[[1L]]
    } else if (is.null(rk_raw)) {
      ids[[1L]]
    } else {
      plain_key(rk_raw)
    }
    if (!is.null(key)) {
      if (!all(key %in% ids)) {
        add(
          "dataset", dataset, "matrix_row_key_invalid",
          sprintf("'matrix.rows.key' names %s, which is not a row-label id.", paste(setdiff(key, ids), collapse = ", "))
        )
      }
      for (cl in Filter(is.list, as.list(row_labels))) {
        if (isTRUE(cl[["id"]] %in% key) && isTRUE(cl[["nullable"]])) {
          add(
            "column", cl[["id"]], "matrix_key_nullable",
            sprintf("The row key column '%s' cannot be nullable: a row needs an identity.", cl[["id"]])
          )
        }
      }
    }
  }
  for (r in Filter(is.list, as.list(rules))) {
    if (is.character(r[["id"]]) && length(r[["id"]]) == 1L && startsWith(r[["id"]], ".matrix:")) {
      add("rule", r[["id"]], "matrix_rule_id_reserved", "Rule ids starting with '.matrix:' are reserved.")
    }
  }
  out
}

# The file entries of a dataset, judged without building them: a key the
# entry's constructor does not take, and a `container` that is not a single
# .zip/.xpt file name. `files` is normalised as dta_file_handlers_from_list()
# does (fully named = one entry, otherwise a list of entries). `container_ids`:
# the containers the document defines (names = ids, values = file names; a plain
# character vector is read as ids); NULL = unknown, which skips
# file_container_unknown (a dataset linted on its own).
dta_lint_files_list <- function(files, dataset, container_ids = NULL) {
  out <- dta_lint_empty()
  if (is.null(files) || length(files) == 0L) {
    return(out)
  }
  if (!is.list(files)) {
    return(dta_lint_unbuildable_file(files, dataset, NA_character_))
  }
  nms <- names(files)
  if (!is.null(nms) && all(nzchar(nms))) {
    files <- list(files)
  }
  for (i in seq_along(files)) {
    entry <- files[[i]]
    if (!is.list(entry)) {
      out <- rbind(out, dta_lint_unbuildable_file(list(entry), dataset, paste0("#", i)))
      next
    }
    id <- if (is.null(entry[["filename"]])) {
      paste0("#", i)
    } else {
      paste(unlist(entry[["filename"]]), collapse = ", ")
    }
    found <- nrow(out)
    out <- rbind(out, dta_lint_duplicate_rows(names(entry), dataset, "file", id))
    # Every entry, whatever its type says: without a supported one, a key is
    # judged against the keys of all types.
    type <- entry[["type"]]
    if (!(is.character(type) && length(type) == 1L && type %in% `__DTAtools_supported_file_types__`)) {
      out <- rbind(out, dta_lint_row(
        dataset, "file", id, "error", "file_type_invalid",
        sprintf(
          "A file entry needs a 'type', one of %s%s.",
          paste(`__DTAtools_supported_file_types__`, collapse = ", "),
          if (identical(type, "zip")) "; to say a file arrives inside a .zip, add 'container: <name>.zip'" else ""
        )
      ))
    }
    unknown <- setdiff(names(entry), dta_file_entry_keys(type))
    if (length(unknown) > 0L) {
      shown <- ifelse(nzchar(unknown), sQuote(unknown, FALSE), "(no name)")
      out <- rbind(out, dta_lint_row(
        dataset, "file", id, "error", "file_field_unknown",
        paste0(
          sprintf("Unknown file field(s): %s.", paste(shown, collapse = ", ")),
          # A key this package read until 0.30: say what to do with it.
          if ("newlines_in_values" %in% unknown) {
            " 'newlines_in_values' is no longer needed: a quoted value may always hold a line break. Delete this line."
          }
        )
      ))
    }
    if (!is.null(entry[["container"]])) {
      ref <- entry[["container"]]
      problem <- dta_container_ref_problem(ref)
      if (!is.null(problem)) {
        out <- rbind(out, dta_lint_row(
          dataset, "file", id, "error", "file_container_invalid", problem
        ))
      } else if (!is.null(container_ids) && !identical(ref, "none") &&
        !grepl(".", ref, fixed = TRUE)) {
        known <- if (is.null(names(container_ids))) container_ids else names(container_ids)
        if (!(ref %in% known)) {
          out <- rbind(out, dta_lint_row(
            dataset, "file", id, "error", "file_container_unknown",
            sprintf(
              "The container '%s' is not defined: add it to the document's 'containers' section.",
              ref
            )
          ))
        }
      }
    }
    # The bounds the entry would be refused for when built (the DTAFile
    # validator runs the same test), reported here instead of as an abort.
    nf <- entry[["number_of_files"]]
    lo <- entry[["min_number_of_files"]]
    hi <- entry[["max_number_of_files"]]
    # The constructor defaults an entry that declares no count to exactly 1.
    if (is.null(nf) && is.null(lo) && is.null(hi)) nf <- 1
    problem <- dta_file_count_bounds_problem(lo, hi, number = nf, pattern = isTRUE(entry[["pattern"]]))
    if (!is.null(problem)) {
      out <- rbind(out, dta_lint_row(
        dataset, "file", id, "error", "file_count_bound_invalid", problem
      ))
    }
    # A malformed `<<yyyyMMdd>>` date mask the DTAFile validator would refuse.
    if (isTRUE(entry[["pattern"]]) && is.character(unlist(entry[["filename"]]))) {
      names_i <- unlist(entry[["filename"]], use.names = FALSE)
      problem <- dta_date_pattern_problem(names_i)
      if (!is.null(problem)) {
        out <- rbind(out, dta_lint_row(
          dataset, "file", id, "error", "date_pattern_invalid", problem
        ))
      }
      # A pattern the regular-expression engine refuses would abort the first
      # time a file name is matched against it -- and the conflict scan below.
      out <- rbind(out, dta_lint_pattern_rows(dataset, id, names_i))
    }
    # An error above already says what is wrong with the entry; a warning does not.
    if (!any(out$severity[seq_len(nrow(out)) > found] == "error")) {
      out <- rbind(out, dta_lint_unbuildable_file(entry, dataset, id))
    }
  }
  out
}

# The finding for a file entry the builder refuses and no check above has named
# (zero rows when it builds).
dta_lint_unbuildable_file <- function(files, dataset, id) {
  built <- tryCatch(dta_file_handlers_from_list(files), error = function(e) e)
  if (!inherits(built, "error")) {
    return(dta_lint_empty())
  }
  dta_lint_row(dataset, "file", id, "error", "file_entry_invalid", dta_condition_text(built))
}

# One `file_pattern_invalid` error per pattern of a file entry that the
# regular-expression engine refuses (zero rows when all compile).
dta_lint_pattern_rows <- function(dataset, id, patterns) {
  bad <- dta_regex_problems(patterns)
  out <- dta_lint_empty()
  for (p in names(bad)) {
    out <- rbind(out, dta_lint_row(
      dataset, "file", id, "error", "file_pattern_invalid",
      sprintf(
        "The file name pattern '%s' is not a regular expression: %s. Escape a literal bracket or dot (\\[, [.]), or set pattern to false for a plain file name.",
        p, bad[[p]]
      )
    ))
  }
  out
}

# The file-entry patterns of a dataset object (a DTA's datasets are linted one
# by one): the objects cannot hold a malformed date mask, but they do hold a
# pattern the engine refuses, because the constructor checks only the mask.
dta_lint_object_files <- function(ds) {
  out <- dta_lint_empty()
  for (h in ds@files) {
    if (isTRUE(h@pattern)) {
      out <- rbind(out, dta_lint_pattern_rows(
        as.character(ds@id)[1], paste(h@filename, collapse = ", "), h@filename
      ))
    }
  }
  out
}

# Builds every column and rule from its raw list, one by one, then runs the
# cross-object checks on whatever built.
dta_lint_specs_lists <- function(columns, rules, dataset, key = "columns") {
  fb <- dta_findings_builder()
  ok_cols <- list()
  ok_rules <- list()
  declared <- character(0)

  if (length(columns) > 0L && !is.list(columns)) {
    fb$add("dataset", dataset, "error", "column_spec_invalid", sprintf("'%s' must be a list.", key))
    columns <- list()
  }
  for (i in seq_along(columns)) {
    raw <- columns[[i]]
    cid <- if (is.list(raw) && !is.null(raw[["id"]])) as.character(raw[["id"]])[1] else paste0("#", i)
    if (is.list(raw) && !is.null(raw[["id"]])) declared <- c(declared, cid)
    twice <- dta_duplicated_keys(names(raw))
    if (length(twice) > 0L) {
      fb$add("column", cid, "error", "key_duplicate", dta_lint_duplicate_text(twice))
      next
    }
    built <- tryCatch(
      {
        if (!is.list(raw)) cli::cli_abort("A column must be a mapping.")
        # `header` is a key one dataset type over, and says so; every other key
        # a column does not take is refused by name in dta_column_spec_from_list().
        if ("header" %in% names(raw)) {
          cli::cli_abort(
            "{.field header} belongs to a row label of a matrix dataset ({.code type: matrix}); a column has none.",
            class = "dta_column_header_misplaced"
          )
        }
        dta_column_spec_from_list(raw)
      },
      error = function(e) e
    )
    if (inherits(built, "error")) {
      fb$add("column", cid, "error", "column_spec_invalid", dta_condition_text(built))
    } else {
      ok_cols[[length(ok_cols) + 1L]] <- built
    }
  }

  if (length(rules) > 0L && !is.list(rules)) {
    fb$add("dataset", dataset, "error", "rule_invalid", "'rules' must be a list.")
    rules <- list()
  }
  for (i in seq_along(rules)) {
    raw <- rules[[i]]
    rid <- if (is.list(raw) && !is.null(raw[["id"]])) as.character(raw[["id"]])[1] else paste0("#", i)
    twice <- dta_duplicated_keys(names(raw))
    if (length(twice) > 0L) {
      fb$add("rule", rid, "error", "key_duplicate", dta_lint_duplicate_text(twice))
      next
    }
    built <- tryCatch(
      {
        if (!is.list(raw)) cli::cli_abort("A rule must be a mapping.")
        dta_rule_from_list(raw)
      },
      error = function(e) e
    )
    if (inherits(built, "error")) {
      # A constraint key that is not its type's is the finding; the condition
      # names it carries (`if` on a mutually_exclusive one) are not judged then.
      unknown <- if (is.list(raw) && identical(raw[["type"]], "group_condition") &&
        !inherits(built, "dta_group_constraint_unknown_key")) {
        dta_group_unknown_conditions(raw[["constraints"]], names(raw[["conditions"]]))
      } else {
        character(0)
      }
      if (length(unknown) > 0L) {
        fb$add(
          "rule", rid, "error", "group_constraint_unknown_condition",
          sprintf("Rule '%s' has a constraint on undefined condition(s): %s.", rid, paste(unknown, collapse = ", "))
        )
      } else {
        fb$add("rule", rid, "error", "rule_invalid", dta_condition_text(built))
      }
    } else {
      ok_rules[[length(ok_rules) + 1L]] <- built
    }
  }

  own <- fb$get()
  cross <- dta_specs_findings(ok_cols, ok_rules, declared = declared)
  dta_lint_with_dataset(rbind(own, cross), dataset)
}

dta_lint_object <- function(x) {
  if (inherits(x, "DTAtools::DTA")) {
    out <- dta_lint_empty()
    if (!is.null(x@metadata)) {
      out <- rbind(out, dta_lint_metadata_object(x@metadata))
    }
    datasets <- x@datasets
    ids <- vapply(datasets, function(d) as.character(d@id)[1], character(1), USE.NAMES = FALSE)
    for (dup in unique(ids[duplicated(ids)])) {
      out <- rbind(out, dta_lint_row(
        dup, "dataset", dup, "error", "dataset_id_duplicate",
        sprintf("Dataset id '%s' is used by more than one dataset.", dup)
      ))
    }
    for (d in datasets) {
      out <- rbind(out, dta_lint_object(d))
    }
    containers <- lapply(unname(dta_containers(x)), function(cn) {
      list(id = cn@id, filename = cn@filename, description = cn@description, default = cn@default)
    })
    refs <- list()
    for (d in datasets) {
      for (i in seq_along(d@files)) {
        h <- d@files[[i]]
        refs[[length(refs) + 1L]] <- list(
          dataset = as.character(d@id)[1], id = paste(h@filename, collapse = ", "),
          ref = dta_handler_container(h)
        )
      }
    }
    out <- rbind(out, dta_lint_containers_core(containers, refs)$rows)
    # The conflict scan matches example names against every pattern, which
    # aborts on one the engine refuses; that pattern is already a finding.
    if (any(out$code == "file_pattern_invalid")) {
      return(out)
    }
    return(rbind(out, dta_lint_file_name_conflicts(dta_conflict_slots(x))))
  }
  if (inherits(x, "DTAtools::DTADataSetTabular")) {
    return(rbind(
      dta_lint_with_dataset(
        dta_specs_findings(x@specs@columns, x@specs@rules), x@id
      ),
      dta_lint_object_files(x)
    ))
  }
  if (inherits(x, "DTAtools::DTADataSet")) {
    return(dta_lint_object_files(x))
  }
  if (inherits(x, "DTAtools::DTAColumnSpecCollection")) {
    return(dta_lint_with_dataset(dta_specs_findings(x@columns, x@rules), ""))
  }
  cli::cli_abort(
    "{.arg x} must be a file path, a list, or a DTA, dataset or column spec collection."
  )
}

# Turns a findings frame into the entry-point behaviour: errors abort with
# every finding (class `dta_lint_error`, frame in `$findings`), warnings are
# passed through with cli_warn() when `warn` is TRUE.
dta_lint_enforce <- function(findings, warn = TRUE) {
  if (!is.data.frame(findings) || nrow(findings) == 0L) {
    return(invisible(findings))
  }
  describe <- function(rows) {
    where <- ifelse(nzchar(rows$dataset), paste0("[", rows$dataset, "] "), "")
    .cli_escape(paste0(where, "(", rows$code, ") ", rows$message))
  }
  errs <- findings[findings$severity == "error", , drop = FALSE]
  if (nrow(errs) > 0L) {
    msgs <- describe(errs)
    names(msgs) <- rep("x", length(msgs))
    cli::cli_abort(
      c(sprintf("The DTA specification has %d error(s).", nrow(errs)), msgs),
      class = "dta_lint_error",
      findings = findings
    )
  }
  if (isTRUE(warn)) {
    warns <- findings[findings$severity == "warning", , drop = FALSE]
    if (nrow(warns) > 0L) {
      msgs <- describe(warns)
      names(msgs) <- rep("!", length(msgs))
      cli::cli_warn(
        c(sprintf("The DTA specification has %d warning(s).", nrow(warns)), msgs),
        class = "dta_lint_warning"
      )
    }
  }
  invisible(findings)
}
