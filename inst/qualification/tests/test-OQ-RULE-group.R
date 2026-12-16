# Grouped rules. REQ-RULE-022 .. REQ-RULE-028, REQ-RULE-038 and REQ-RULE-040.
#
# A grouped rule says something about a subject rather than about a row: that
# a subject cannot both have failed and have reported a result, or that having
# failed obliges a subject to say why. The unit of judgement is the group, so
# the tests are built around groups whose intended verdict is stated before the
# rule ever runs.

rg_frame <- function(...) data.frame(..., stringsAsFactors = FALSE)

# One rule of each shape, over conditions named "failed" and "reported".
rg_conditions <- function() {
  list(
    failed = list(REASND = list(empty = FALSE)),
    reported = list(REASND = list(empty = TRUE), ORRES = list(empty = FALSE))
  )
}

rg_exclusive <- function(scope_left = NULL, scope_right = NULL) {
  constraint <- list(type = "mutually_exclusive", left = "failed", right = "reported")
  if (!is.null(scope_left)) constraint$left_scope <- scope_left
  if (!is.null(scope_right)) constraint$right_scope <- scope_right
  DTARuleGroupCondition(
    id = "grp_exclusive", group_by = "SUBJ",
    conditions = rg_conditions(), constraints = list(constraint)
  )
}

rg_violated_groups <- function(result) {
  if (isTRUE(result$valid)) {
    return(0L)
  }
  length(result$details %||% list())
}

test_that("OQ-RULE-040 | a grouped rule judges each group, not each row | REQ-RULE-022", {
  # Subject A has a failure on one row and a result on another, so the two
  # conditions hold in the same group even though no single row holds both.
  # Judging rows would find nothing wrong; judging groups is the point.
  frame <- rg_frame(
    SUBJ = c("A", "A", "B"),
    REASND = c("BROKEN", NA_character_, NA_character_),
    ORRES = c(NA_character_, "12", "13")
  )
  result <- rule_check_group_condition(rg_exclusive(), frame)

  qa_step("the rule is violated", FALSE, result$valid)
  qa_step("by exactly one group", 1L, rg_violated_groups(result))
  qa_step(
    "and no single row of that group holds both conditions",
    TRUE,
    all(is.na(frame$REASND) | is.na(frame$ORRES))
  )
})

test_that("OQ-RULE-041 | grouping by several columns partitions on the combination | REQ-RULE-022", {
  rule <- DTARuleGroupCondition(
    id = "grp_two_keys", group_by = c("SUBJ", "VISIT"),
    conditions = rg_conditions(),
    constraints = list(list(type = "mutually_exclusive", left = "failed", right = "reported"))
  )
  # The same subject at two different visits is two groups, so the failure at
  # one visit and the result at the other do not meet.
  separated <- rg_frame(
    SUBJ = c("A", "A"),
    VISIT = c("V1", "V2"),
    REASND = c("BROKEN", NA_character_),
    ORRES = c(NA_character_, "12")
  )
  qa_step(
    "a subject split across two visits is two groups and is not in violation",
    TRUE, rule_check_group_condition(rule, separated)$valid
  )

  together <- rg_frame(
    SUBJ = c("A", "A"),
    VISIT = c("V1", "V1"),
    REASND = c("BROKEN", NA_character_),
    ORRES = c(NA_character_, "12")
  )
  qa_step(
    "while the same rows at one visit are one group and are",
    FALSE, rule_check_group_condition(rule, together)$valid
  )
})

test_that("OQ-RULE-042 | mutually_exclusive reports a group where both conditions hold | REQ-RULE-023", {
  clean <- rg_frame(
    SUBJ = c("A", "B"),
    REASND = c("BROKEN", NA_character_),
    ORRES = c(NA_character_, "12")
  )
  qa_step(
    "a group holding only one of the two conditions is not in violation",
    TRUE, rule_check_group_condition(rg_exclusive(), clean)$valid
  )

  both <- rg_frame(
    SUBJ = c("A", "A"),
    REASND = c("BROKEN", NA_character_),
    ORRES = c(NA_character_, "12")
  )
  qa_step(
    "a group holding both is",
    FALSE, rule_check_group_condition(rg_exclusive(), both)$valid
  )
})

test_that("OQ-RULE-043 | requires reports a group whose antecedent holds without its consequent | REQ-RULE-024", {
  rule <- DTARuleGroupCondition(
    id = "grp_requires", group_by = "SUBJ",
    conditions = list(
      failed = list(REASND = list(empty = FALSE)),
      not_done = list(STAT = list(equals = "NOT DONE"))
    ),
    constraints = list(list(type = "requires", `if` = "failed", then = "not_done"))
  )

  # A failed subject whose status never says so.
  violating <- rg_frame(
    SUBJ = c("A", "B"),
    REASND = c("BROKEN", NA_character_),
    STAT = c("DONE", "DONE")
  )
  qa_step("the obligation is unmet", FALSE, rule_check_group_condition(rule, violating)$valid)

  satisfied <- rg_frame(
    SUBJ = c("A", "B"),
    REASND = c("BROKEN", NA_character_),
    STAT = c("NOT DONE", "DONE")
  )
  qa_step("and is met once the status says so", TRUE, rule_check_group_condition(rule, satisfied)$valid)

  # A subject that never failed carries no obligation at all.
  irrelevant <- rg_frame(
    SUBJ = c("B"),
    REASND = NA_character_,
    STAT = "DONE"
  )
  qa_step(
    "a group whose antecedent never holds is not obliged",
    TRUE, rule_check_group_condition(rule, irrelevant)$valid
  )
})

test_that("OQ-RULE-044 | the any and all scopes decide how much of a group must hold | REQ-RULE-023", {
  # Under "any" one failing row makes the condition hold for the group; under
  # "all" every row must. The difference decides whether a subject with one bad
  # row and one good one is in violation.
  frame <- rg_frame(
    SUBJ = c("A", "A"),
    REASND = c("BROKEN", NA_character_),
    ORRES = c("11", "12")
  )
  qa_step(
    "under the default scope one failing row is enough for the group to hold",
    FALSE, rule_check_group_condition(rg_exclusive(), frame)$valid
  )
  qa_step(
    "while requiring every row to fail lets the group through",
    TRUE, rule_check_group_condition(rg_exclusive(scope_left = "all"), frame)$valid
  )
})

test_that("OQ-RULE-045 | constraint types are accepted under their aliases | REQ-RULE-025", {
  frame <- rg_frame(
    SUBJ = c("A", "A"),
    REASND = c("BROKEN", NA_character_),
    ORRES = c(NA_character_, "12")
  )
  alias <- DTARuleGroupCondition(
    id = "grp_alias", group_by = "SUBJ",
    conditions = rg_conditions(),
    constraints = list(list(type = "not_both", left = "failed", right = "reported"))
  )
  qa_step(
    "not_both reaches the same verdict as mutually_exclusive",
    rule_check_group_condition(rg_exclusive(), frame)$valid,
    rule_check_group_condition(alias, frame)$valid
  )

  implies <- DTARuleGroupCondition(
    id = "grp_implies", group_by = "SUBJ",
    conditions = rg_conditions(),
    constraints = list(list(type = "implies", `if` = "failed", then = "reported"))
  )
  qa_check("implies is accepted as a constraint type", inherits(implies, "DTAtools::DTARuleGroupCondition"))
})

test_that("OQ-RULE-046 | a malformed constraint is rejected when the rule is built | REQ-RULE-026", {
  # This is the case that decides whether a mistyped specification checks
  # nothing or refuses to load. A rule that silently checks nothing is
  # indistinguishable, in the report, from a delivery with nothing wrong.
  unknown_type <- tryCatch(
    DTARuleGroupCondition(
      id = "g", group_by = "SUBJ", conditions = rg_conditions(),
      constraints = list(list(type = "no_such_type", left = "failed", right = "reported"))
    ),
    error = function(e) e
  )
  qa_check(
    "a constraint of an unrecognised type is rejected at construction",
    inherits(unknown_type, "condition")
  )
  qa_step(
    "and the condition names the types that are supported",
    TRUE,
    grepl("mutually_exclusive", paste(conditionMessage(unknown_type), collapse = " "), fixed = TRUE)
  )

  unknown_condition <- tryCatch(
    DTARuleGroupCondition(
      id = "g", group_by = "SUBJ", conditions = rg_conditions(),
      constraints = list(list(type = "requires", `if` = "failed", then = "nonexistent"))
    ),
    error = function(e) e
  )
  qa_check(
    "a constraint naming a condition the rule does not define is rejected too",
    inherits(unknown_condition, "condition")
  )
})

test_that("OQ-RULE-047 | a grouped rule whose grouping column is absent is not applicable | REQ-RULE-027", {
  err <- tryCatch(
    rule_check_group_condition(
      DTARuleGroupCondition(
        id = "g", group_by = "NOPE", conditions = rg_conditions(),
        constraints = list(list(type = "requires", `if` = "failed", then = "reported"))
      ),
      rg_frame(SUBJ = "A", REASND = "BROKEN", ORRES = NA_character_)
    ),
    error = function(e) e
  )
  qa_step(
    "the condition carries the not-applicable class",
    TRUE, inherits(err, "dta_rule_not_applicable")
  )
})

test_that("OQ-RULE-048 | a reported violation names its group and the rows behind it | REQ-RULE-028", {
  frame <- rg_frame(
    SUBJ = c("A", "A", "B"),
    REASND = c("BROKEN", NA_character_, NA_character_),
    ORRES = c(NA_character_, "12", "13")
  )
  result <- rule_check_group_condition(rg_exclusive(), frame)
  detail <- result$details[[1]]

  # Without the group and the rows, a report says only "some subject somewhere
  # is inconsistent", which costs a supplier a search through the whole
  # delivery.
  qa_step(
    "the violation names the group it belongs to",
    TRUE, grepl("A", paste(unlist(detail), collapse = " "), fixed = TRUE)
  )
  qa_check(
    "and carries the rows that produced it",
    length(detail$rows %||% detail[["rows"]] %||% NULL) > 0
  )
  qa_step(
    "the message explains which two conditions collided",
    TRUE,
    all(vapply(
      c("failed", "reported"),
      function(name) grepl(name, paste(unlist(detail), collapse = " "), fixed = TRUE),
      logical(1)
    ))
  )
})

test_that("OQ-RULE-049 | groups are ordered independently of the session locale | REQ-RULE-022", {
  # Group labels are sorted so a report reads in a stable order. Sorting in the
  # session locale would reorder them on a German machine relative to a C one,
  # and two runs of the same delivery would produce reports that diff.
  # Two rows per subject, because one row cannot hold both conditions: the
  # first has failed, the second has reported, and the pair is what puts the
  # group in violation.
  subjects <- c("b", "A", "a", "B")
  frame <- rg_frame(
    SUBJ = rep(subjects, each = 2),
    REASND = rep(c("BROKEN", NA_character_), times = length(subjects)),
    ORRES = rep(c(NA_character_, "12"), times = length(subjects))
  )
  result <- rule_check_group_condition(rg_exclusive(), frame)
  qa_step("every group is in violation", 4L, rg_violated_groups(result))

  labels <- vapply(
    result$details,
    function(d) sub("^.*?([AaBb]).*$", "\\1", paste(unlist(d), collapse = " ")),
    character(1)
  )
  qa_step(
    "and the groups come back in C-collation order, upper case first",
    sort(labels, method = "radix"), labels
  )
})

# ---- the keys of a constraint -------------------------------------------------
#
# REQ-RULE-038. A scope that is misspelt is not "any" by default: it is a
# constraint the author wrote one way and the rule enforces another.

test_that("OQ-RULE-061 | a constraint key that is not one of its type's keys is refused, naming it | REQ-RULE-038", {
  build <- function(constraint) {
    tryCatch(
      DTARuleGroupCondition(
        id = "grp_keys", group_by = "SUBJ",
        conditions = rg_conditions(), constraints = list(constraint)
      ),
      error = function(e) e
    )
  }

  err <- build(list(type = "requires", `if` = "failed", then = "reported", then_scop = "all"))
  qa_check(
    "a misspelt scope on a requires constraint is refused with the class dta_group_constraint_unknown_key",
    inherits(err, "dta_group_constraint_unknown_key")
  )
  qa_step("and the condition names the misspelt key", "then_scop", err$keys)

  err <- build(list(type = "mutually_exclusive", left = "failed", right = "reported", left_scop = "all"))
  qa_step("a misspelt scope on a mutually_exclusive constraint is named too", "left_scop", err$keys)

  err <- build(list(type = "mutually_exclusive", left = "failed", rigth = "reported"))
  qa_step("a misspelt condition key is an unknown key, not a missing one", "rigth", err$keys)

  err <- build(list(
    type = "mutually_exclusive", left = "failed", right = "reported",
    if_scope = "all", then_scope = "all"
  ))
  qa_step(
    "the scope keys of the other type are refused, not dropped",
    c("if_scope", "then_scope"), sort(err$keys, method = "radix")
  )

  err <- build(list(type = "mutually_exclusive", right = "reported", left_scope = "all"))
  qa_check(
    "left_scope with no left is a missing condition name, not a left condition called all",
    inherits(err, "dta_group_constraint_missing_condition") &&
      !grepl("unknown condition", conditionMessage(err), fixed = TRUE)
  )

  rule <- build(list(
    type = "not_both", id = "k", message = "m", left = "failed", right = "reported",
    left_scope = "all", right_scope = "any"
  ))
  qa_step(
    "a constraint with every key of its type is built and keeps the scopes written",
    list(left = "failed", right = "reported", left_scope = "all", right_scope = "any"),
    rule@constraints[[1]][c("left", "right", "left_scope", "right_scope")]
  )
})


test_that("OQ-RULE-063 | a constraint list assigned after construction is held to the keys of the constructor | REQ-RULE-040", {
  build <- function(constraint) {
    tryCatch(
      DTARuleGroupCondition(
        id = "grp_assign", group_by = "SUBJ",
        conditions = rg_conditions(), constraints = list(constraint)
      ),
      error = function(e) e
    )
  }
  exclusive <- function(...) list(id = "k", type = "mutually_exclusive", left = "failed", right = "reported", ...)
  requires <- function(...) list(id = "k", type = "requires", `if` = "failed", then = "reported", ...)
  rule <- build(exclusive())
  before <- rule@constraints
  retyped <- exclusive()
  retyped$type <- factor("mutually_exclusive")
  refused <- list(
    list(what = "a misspelt scope", class = "dta_group_constraint_unknown_key", constraint = exclusive(left_scop = "all")),
    list(
      what = "a missing right", class = "dta_group_constraint_missing_condition",
      constraint = list(id = "k", type = "mutually_exclusive", left = "failed")
    ),
    list(
      what = "a scope that is neither any nor all", class = "dta_group_constraint_invalid_scope",
      constraint = requires(then_scope = "some")
    ),
    list(
      what = "a mapping that holds the scope all", class = "dta_group_constraint_invalid_scope",
      constraint = requires(then_scope = list(k = "all"))
    ),
    list(
      what = "the alias not_both", class = "dta_group_constraint_unsupported_type",
      constraint = list(id = "k", type = "not_both", left = "failed", right = "reported")
    ),
    list(
      what = "the alias implies", class = "dta_group_constraint_unsupported_type",
      constraint = list(id = "k", type = "implies", `if` = "failed", then = "reported")
    ),
    list(what = "the type as a factor", class = "dta_group_constraint_unsupported_type", constraint = retyped),
    list(
      what = "a constraint without an id", class = "dta_group_constraint_missing_id",
      constraint = list(type = "mutually_exclusive", left = "failed", right = "reported")
    )
  )
  for (case in refused) {
    # Assigned in this frame, so that a constraint that got through would stay.
    err <- tryCatch(
      {
        rule@constraints <- list(case$constraint)
        NULL
      },
      error = function(e) e
    )
    qa_check(paste0("assigning ", case$what, " is refused with the class ", case$class), inherits(err, case$class))
  }
  qa_step("and the rule keeps the constraints it had", before, rule@constraints)

  rule@constraints <- list(requires(then_scope = "all"))
  qa_step("a constraint with an id and exactly the keys of its type is accepted", "requires", rule@constraints[[1]]$type)

  qa_check(
    "construction refuses a scope that is neither any nor all with the same class",
    inherits(build(requires(then_scope = "some")), "dta_group_constraint_invalid_scope")
  )
  qa_check(
    "and a mapping that holds the scope all, which would be read as any",
    inherits(build(requires(then_scope = list(k = "all"))), "dta_group_constraint_invalid_scope")
  )
  qa_check(
    "and a type that is neither a type nor an alias",
    inherits(build(list(type = "forbids", left = "failed", right = "reported")), "dta_group_constraint_unsupported_type")
  )
})

test_that("OQ-RULE-066 | an empty condition and a constraint id or message that is no text are refused | REQ-RULE-043", {
  build <- function(conditions = list(c1 = list(A = list(equals = "x"))), ...) {
    DTARuleGroupCondition(
      id = "g", group_by = "G", conditions = conditions,
      constraints = list(list(type = "requires", `if` = "c1", then = "c1", ...))
    )
  }
  refusal <- function(expr) {
    tryCatch(
      {
        expr
        "accepted"
      },
      error = function(e) class(e)[[1L]]
    )
  }
  qa_step("a condition that tests nothing", "dta_group_condition_empty", refusal(build(list(c1 = list()))))
  rule <- build()
  qa_step(
    "the same condition assigned afterwards", "dta_group_condition_empty",
    refusal(rule@conditions <- list(c1 = list()))
  )
  qa_step("a numeric constraint id", "dta_group_constraint_missing_id", refusal(build(id = 7)))
  qa_step(
    "a message of two strings", "dta_group_constraint_invalid_message",
    refusal(build(message = c("a", "b")))
  )
  qa_step("one string is a message", "accepted", refusal(build(message = "both or neither")))
})
