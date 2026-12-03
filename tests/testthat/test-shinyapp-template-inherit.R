# Coverage for inst/shiny/dta_app/R/template_inherit.R, reached via the
# app_env()/app_fn() harness in helper-shinyapp.R (see that file for why this
# is necessary: the app's helper files are auto-sourced by Shiny at launch and
# are not part of the package namespace).
#
# This file deliberately never touches YAML on disk (other than the one
# throwaway probe of yaml::yaml.load()'s null representation, which is the
# empirical fact the removal semantics below rest on): every fixture is a
# plain R list, and `resolve_ref` is a stub closing over a small named list of
# definitions -- exactly the injection seam template_inherit.R is built
# around, so the not-yet-written template index never has to exist for this
# suite to run.

# cli wraps a long condition message across lines at the console width, which
# breaks a naive substring/regexp match the moment the wrap lands inside the
# very text being asserted on (verified empirically while writing this file --
# a 9-hop chain message wrapped mid-chain). Collapsing whitespace before
# matching keeps the assertion about the MESSAGE CONTENT rather than about
# where cli happened to wrap it.
expect_error_message_contains <- function(expr, fixed_text) {
  err <- tryCatch(
    {
      expr
      NULL
    },
    error = function(e) e
  )
  testthat::expect_false(is.null(err), info = "expected an error, got none")
  flat <- gsub("\\s+", " ", conditionMessage(err))
  testthat::expect_match(flat, fixed_text, fixed = TRUE)
}

# A resolve_ref() stub backed by a small named list of definitions, as
# specified: `defs` is named by the same string a def's `extends:` field
# would contain, and each element already carries its own id/version, exactly
# as a real template file must.
make_resolver <- function(defs) {
  function(ref) {
    hit <- defs[[ref]]
    if (is.null(hit)) {
      return(NULL)
    }
    list(def = hit, id = hit$id, version = hit$version)
  }
}

# ---- dta_template_merge_value ----------------------------------------------

test_that("dta_template_merge_value() deep-merges nested mappings, child leaf wins", {
  fn <- app_fn("dta_template_merge_value")
  parent <- list(a = 1, nested = list(x = 1, y = 2), untouched = "keep")
  child <- list(nested = list(y = 20, z = 3))

  result <- fn(parent, child)

  expect_equal(result$nested, list(x = 1, y = 20, z = 3))
  expect_equal(result$untouched, "keep")
  expect_equal(result$a, 1)
})

test_that("dta_template_merge_value() leaves a parent value untouched when the child omits its key", {
  fn <- app_fn("dta_template_merge_value")
  parent <- list(keep = "yes", other = 1)
  child <- list(other = 2)

  result <- fn(parent, child)

  expect_equal(result$keep, "yes")
  expect_equal(result$other, 2)
})

test_that("dta_template_merge_value() removes a key the child sets to an explicit NULL", {
  fn <- app_fn("dta_template_merge_value")
  # Built via yaml::yaml.load() rather than list(a = NULL, ...) by hand, so
  # this test exercises the SAME representation the merge logic is designed
  # around: a name present in names(child) mapped to a real NULL element,
  # which is what yaml::yaml.load("a: ~") and "a: null" both produce.
  parent <- list(a = "inherited", b = "kept")
  child <- yaml::yaml.load("a: ~\nb: kept\n")

  expect_true("a" %in% names(child))
  expect_null(child[["a"]])

  result <- fn(parent, child)

  expect_false("a" %in% names(result))
  expect_equal(result$b, "kept")
})

test_that("dta_template_merge_value() replaces an unnamed (sequence) list wholesale, never element-wise", {
  fn <- app_fn("dta_template_merge_value")
  parent <- list(columns = list("A", "B", "C", "D"))
  child <- list(columns = list("X", "Y"))

  result <- fn(parent, child)

  # Exact equality, not merely "same length": an element-wise merge would
  # produce list("X", "Y", "C", "D") for these inputs, which is real data
  # corruption for a column spec list, not a plausible alternate reading.
  expect_identical(result$columns, child$columns)
})

test_that("dta_template_merge_value() lets a scalar replace an inherited list", {
  fn <- app_fn("dta_template_merge_value")
  parent <- list(v = list(1, 2, 3))
  child <- list(v = "now a scalar")

  result <- fn(parent, child)

  expect_identical(result$v, "now a scalar")
})

# ---- dta_template_merge_options ---------------------------------------------

test_that("dta_template_merge_options() deep-merges options sharing an id, child wins", {
  fn <- app_fn("dta_template_merge_options")
  parent_opts <- list(list(id = "title", label = "Old label", target = "metadata.title"))
  child_opts <- list(list(id = "title", label = "New label"))

  result <- fn(parent_opts, child_opts)

  expect_length(result, 1)
  expect_equal(result[[1]]$label, "New label")
  # `target` was never mentioned by the child -- it survives from the parent.
  expect_equal(result[[1]]$target, "metadata.title")
})

test_that("dta_template_merge_options() drops an inherited option when the child sets remove: true", {
  fn <- app_fn("dta_template_merge_options")
  parent_opts <- list(list(id = "a", label = "A"), list(id = "b", label = "B"))
  child_opts <- list(list(id = "a", remove = TRUE))

  result <- fn(parent_opts, child_opts)

  expect_length(result, 1)
  expect_equal(result[[1]]$id, "b")
})

test_that("dta_template_merge_options() appends a new child option after every inherited one", {
  fn <- app_fn("dta_template_merge_options")
  parent_opts <- list(list(id = "a", label = "A"), list(id = "b", label = "B"))
  child_opts <- list(list(id = "b", label = "B-updated"), list(id = "c", label = "C-new"))

  result <- fn(parent_opts, child_opts)

  ids <- vapply(result, function(o) o$id, character(1))
  expect_equal(ids, c("a", "b", "c"))
  expect_equal(result[[2]]$label, "B-updated")
  expect_equal(result[[3]]$label, "C-new")
})

test_that("dta_template_merge_options() honours `order`, and warns on an unknown id in it", {
  fn <- app_fn("dta_template_merge_options")
  parent_opts <- list(list(id = "a"), list(id = "b"), list(id = "c"))

  # expect_warning() returns the captured CONDITION, not the expression's
  # value -- assigning `result` inside the expression (rather than to
  # expect_warning()'s own return) is what actually captures the merge
  # result while still asserting the warning fired.
  expect_warning(
    result <- fn(parent_opts, list(), order = c("c", "a", "no-such-id")),
    regexp = "[Uu]nknown id"
  )

  # Named-in-order ids come first in the requested order; anything left over
  # ("b") keeps its original relative position and follows.
  expect_equal(vapply(result, function(o) o$id, character(1)), c("c", "a", "b"))
})

test_that("dta_template_merge_options() drops an option with no id or an empty id, with a warning", {
  fn <- app_fn("dta_template_merge_options")
  parent_opts <- list(list(id = "a"), list(label = "no id at all"), list(id = "", label = "empty id"))

  expect_warning(result <- fn(parent_opts, list()), regexp = "missing or empty")

  expect_length(result, 1)
  expect_equal(result[[1]]$id, "a")
})

# ---- dta_template_merge_datasets --------------------------------------------

test_that("dta_template_merge_datasets() keys on `as`, ahead of a conflicting `template`", {
  fn <- app_fn("dta_template_merge_datasets")
  parent_ds <- list(list(as = "slot1", template = "unrelated@1.0", val = "p"))
  child_ds <- list(list(as = "slot1", template = "totally-different@9.0", val = "c"))

  result <- fn(parent_ds, child_ds)

  # If `template` (not `as`) had driven the key, these would never match --
  # "unrelated" != "totally-different" -- and the merge would have produced
  # two entries instead of one merged entry with the child's value.
  expect_length(result, 1)
  expect_equal(result[[1]]$val, "c")
})

test_that("dta_template_merge_datasets() keys on `template`, ahead of a conflicting `source`", {
  fn <- app_fn("dta_template_merge_datasets")
  parent_ds <- list(list(template = "gf@1.0", source = "parent.yaml", val = "p"))
  child_ds <- list(list(template = "gf@2.0", source = "child.yaml", val = "c"))

  result <- fn(parent_ds, child_ds)

  expect_length(result, 1)
  expect_equal(result[[1]]$val, "c")
  expect_equal(result[[1]]$template, "gf@2.0")
})

test_that("dta_template_merge_datasets() keys on `source`, ahead of a conflicting `id`", {
  fn <- app_fn("dta_template_merge_datasets")

  for (field in "id") {
    parent_ds <- list(list(source = "shared.yaml", val = "p"))
    child_ds <- list(list(source = "shared.yaml", val = "c"))
    parent_ds[[1]][[field]] <- "parent_ident"
    child_ds[[1]][[field]] <- "child_ident"

    result <- fn(parent_ds, child_ds)

    # Had the identifier driven the key, "parent_ident" != "child_ident" would
    # have appended a second entry.
    expect_length(result, 1)
    expect_equal(result[[1]]$val, "c")
  }
})

test_that("dta_template_merge_datasets() keys a plain character entry by the string itself", {
  fn <- app_fn("dta_template_merge_datasets")

  same <- fn(list("gf_dataset.yaml"), list("gf_dataset.yaml"))
  expect_length(same, 1)
  expect_identical(same[[1]], "gf_dataset.yaml")

  different <- fn(list("gf_dataset.yaml"), list("other_dataset.yaml"))
  expect_length(different, 2)
})

test_that("`template: gf@3.0` and `template: gf@4.0` resolve to the SAME key and merge", {
  fn <- app_fn("dta_template_merge_datasets")
  parent_ds <- list(list(template = "gf@3.0", a = 1))
  child_ds <- list(list(template = "gf@4.0", b = 2))

  result <- fn(parent_ds, child_ds)

  expect_length(result, 1)
  expect_equal(result[[1]]$template, "gf@4.0")
  expect_equal(result[[1]]$a, 1)
  expect_equal(result[[1]]$b, 2)
})

test_that("dta_template_merge_datasets() drops an inherited entry when the child sets remove: true", {
  fn <- app_fn("dta_template_merge_datasets")
  parent_ds <- list(list(id = "n1"), list(id = "n2"))
  child_ds <- list(list(id = "n1", remove = TRUE))

  result <- fn(parent_ds, child_ds)

  expect_length(result, 1)
  expect_equal(result[[1]]$id, "n2")
})

test_that("dta_template_dataset_key() keys on as, template, source, then id", {
  key_of <- app_fn("dta_template_dataset_key")

  expect_equal(key_of(list(as = "z", template = "t@1.0", source = "s", id = "i", name = "n")), "z")
  expect_equal(key_of(list(template = "t@1.0", source = "s", id = "i", name = "n")), "t")
  expect_equal(key_of(list(source = "s", id = "i", name = "n")), "s")
  expect_equal(key_of(list(id = "i", name = "n")), "i")
  # `name` is a label, not an identifier, so it never keys an entry.
  expect_true(is.na(key_of(list(type = "tabular"))))
})

test_that("dta_template_merge_datasets() appends an unkeyable entry as-is, never merging it", {
  fn <- app_fn("dta_template_merge_datasets")
  # Neither entry has as/template/source/id, and neither is a bare
  # character -- dta_template_dataset_key() has nothing to key either one on.
  parent_ds <- list(list(inline = "parent-only-field"))
  child_ds <- list(list(inline = "child-only-field"))

  result <- fn(parent_ds, child_ds)

  expect_length(result, 2)
  values <- vapply(result, function(x) x$inline, character(1))
  expect_setequal(values, c("parent-only-field", "child-only-field"))
})

# ---- resolve_template_inheritance -------------------------------------------

test_that("resolve_template_inheritance() is a no-op with empty lineage when there is no extends", {
  fn <- app_fn("resolve_template_inheritance")
  def <- list(id = "solo", version = "1.0", base = list(x = 1))

  result <- fn(def, resolve_ref = function(ref) NULL)

  expect_identical(result$def, def)
  expect_identical(result$lineage, character(0))
})

test_that("resolve_template_inheritance() merges a one-level chain and reports lineage 'parent@1.0'", {
  fn <- app_fn("resolve_template_inheritance")
  parent_def <- list(
    id = "parent", version = "1.0",
    base = list(metadata = list(title = "Parent title", header = "Parent header")),
    options = list(list(id = "o1", label = "Inherited option"))
  )
  child_def <- list(
    id = "child", version = "2.0", extends = "parent",
    base = list(metadata = list(title = "Child title"))
  )
  resolver <- make_resolver(list(parent = parent_def))

  result <- fn(child_def, resolver)

  expect_equal(result$lineage, "parent@1.0")
  expect_equal(result$def$base$metadata$title, "Child title") # child override
  expect_equal(result$def$base$metadata$header, "Parent header") # inherited, untouched
  expect_equal(result$def$options[[1]]$label, "Inherited option")
})

test_that("resolve_template_inheritance() applies the grandparent before the parent, on a two-level chain", {
  fn <- app_fn("resolve_template_inheritance")
  grandparent_def <- list(
    id = "gp", version = "1.0",
    base = list(field = "gp_value", untouched_by_anyone = "from_gp")
  )
  parent_def <- list(
    id = "p", version = "1.0", extends = "gp",
    base = list(field = "p_value")
  )
  child_def <- list(id = "c", version = "1.0", extends = "p")
  resolver <- make_resolver(list(gp = grandparent_def, p = parent_def))

  result <- fn(child_def, resolver)

  # Nearest ancestor first.
  expect_equal(result$lineage, c("p@1.0", "gp@1.0"))
  # The parent's override of the grandparent's field survives untouched
  # through the child, which never mentions `field` at all.
  expect_equal(result$def$base$field, "p_value")
  # A field only the grandparent ever set, and neither descendant touches,
  # survives the whole chain.
  expect_equal(result$def$base$untouched_by_anyone, "from_gp")
})

test_that("resolve_template_inheritance() keeps the CHILD's id and version, never the parent's", {
  fn <- app_fn("resolve_template_inheritance")
  parent_def <- list(id = "parent_id", version = "9.9", base = list())
  child_def <- list(id = "child_id", version = "0.1", extends = "parent_id", base = list())
  resolver <- make_resolver(list(parent_id = parent_def))

  result <- fn(child_def, resolver)

  expect_equal(result$def$id, "child_id")
  expect_equal(result$def$version, "0.1")
})

test_that("resolve_template_inheritance() strips `extends` from the merged result", {
  fn <- app_fn("resolve_template_inheritance")
  parent_def <- list(id = "parent", version = "1.0", base = list())
  child_def <- list(id = "child", version = "1.0", extends = "parent", base = list())
  resolver <- make_resolver(list(parent = parent_def))

  result <- fn(child_def, resolver)

  expect_false("extends" %in% names(result$def))
})

test_that("resolve_template_inheritance() aborts a self-referencing cycle, naming the chain", {
  fn <- app_fn("resolve_template_inheritance")
  self_def <- list(id = "loopy", version = "1.0", extends = "loopy")
  resolver <- make_resolver(list(loopy = self_def))

  expect_error_message_contains(fn(self_def, resolver), "loopy@1.0 -> loopy@1.0")
})

test_that("resolve_template_inheritance() aborts an A -> B -> A cycle, naming the full chain", {
  fn <- app_fn("resolve_template_inheritance")
  a_def <- list(id = "A", version = "1.0", extends = "B")
  b_def <- list(id = "B", version = "1.0", extends = "A")
  resolver <- make_resolver(list(A = a_def, B = b_def))

  expect_error_message_contains(fn(a_def, resolver), "A@1.0 -> B@1.0 -> A@1.0")
})

test_that("resolve_template_inheritance() aborts a chain of depth 9, naming the chain", {
  fn <- app_fn("resolve_template_inheritance")
  # T1 extends T2 extends ... extends T10: nine `extends:` hops, one more
  # than the documented limit of 8.
  n <- 10
  defs <- stats::setNames(
    lapply(seq_len(n), function(i) {
      list(
        id = paste0("T", i), version = "1.0",
        extends = if (i < n) paste0("T", i + 1) else NULL
      )
    }),
    paste0("T", seq_len(n))
  )
  resolver <- make_resolver(defs)

  expect_error_message_contains(fn(defs[["T1"]], resolver), "depth limit of 8")
  expect_error_message_contains(fn(defs[["T1"]], resolver), "T1@1.0 -> T2@1.0")
})

test_that("resolve_template_inheritance() succeeds at exactly 8 hops, the documented limit", {
  fn <- app_fn("resolve_template_inheritance")
  n <- 9 # 9 templates == 8 `extends:` hops from U1 down to U9
  defs <- stats::setNames(
    lapply(seq_len(n), function(i) {
      list(
        id = paste0("U", i), version = "1.0",
        extends = if (i < n) paste0("U", i + 1) else NULL
      )
    }),
    paste0("U", seq_len(n))
  )
  resolver <- make_resolver(defs)

  result <- fn(defs[["U1"]], resolver)

  expect_length(result$lineage, 8)
})

test_that("resolve_template_inheritance() aborts on an unresolvable extends reference, naming it and the child's id", {
  fn <- app_fn("resolve_template_inheritance")
  child_def <- list(id = "orphan", version = "1.0", extends = "ghost-parent")

  expect_error_message_contains(fn(child_def, function(ref) NULL), "orphan")
  expect_error_message_contains(fn(child_def, function(ref) NULL), "ghost-parent")
})

# ---- the four states, in every section --------------------------------------

# absent -> inherit, a value -> override, `{}`/`[]` -> empty, `null` -> drop.
# These are walked for EVERY section rather than tested once and assumed for
# the rest: the defect this replaces was exactly one section (`base:`) behaving
# unlike the others, and only a per-section table can catch that class of bug.
#
# Note the fixtures use the `list(key = NULL)` CONSTRUCTOR form for the drop
# state. That is not incidental: `l$key <- NULL` deletes the element, whereas
# `list(key = NULL)` keeps the name with a NULL value -- the same shape
# yaml::read_yaml() produces for `key: ~`, and the only shape that can express
# "written, as null" rather than "never written".

four_state_parent <- function() {
  list(
    id = "parent", version = "1.0",
    base = list(metadata = list(title = "P title", header = "P header")),
    options = list(list(id = "o1", label = "P option")),
    datasets = list(list(as = "d1", template = "dt@1.0")),
    party_slots = list(list(id = "ps1", target = "metadata.supplier")),
    vocabulary_slots = list(list(id = "vs1", target = "x"))
  )
}

four_state_child <- function(...) {
  c(list(id = "child", version = "1.0", extends = "parent"), list(...))
}

four_state_resolve <- function(child) {
  app_fn("resolve_template_inheritance")(child, make_resolver(list(parent = four_state_parent())))
}

test_that("an absent base: inherits the parent's section untouched", {
  result <- four_state_resolve(four_state_child())

  expect_equal(result$def$base$metadata$title, "P title")
  expect_equal(result$def$base$metadata$header, "P header")
})

test_that("a base: value deep-merges, leaving keys the child did not mention", {
  result <- four_state_resolve(
    four_state_child(base = list(metadata = list(title = "C title")))
  )

  expect_equal(result$def$base$metadata$title, "C title")
  expect_equal(result$def$base$metadata$header, "P header")
})

test_that("an explicitly empty base: replaces the parent's section with nothing", {
  result <- four_state_resolve(four_state_child(base = list()))

  expect_true("base" %in% names(result$def))
  expect_length(result$def$base, 0)
})

test_that("a null base: drops the section entirely rather than emptying it", {
  result <- four_state_resolve(four_state_child(base = NULL))

  expect_false("base" %in% names(result$def))
})

# The collections take the same four states. One block, four assertions per
# section, so a section that drifts out of line fails here rather than being
# discovered years later in a template that quietly lost its parent's set.
for (.section in list(
  list(key = "options", added = list(id = "o2", label = "C option"), inherited = "o1"),
  list(key = "party_slots", added = list(id = "ps2", target = "metadata.receiver"), inherited = "ps1"),
  list(key = "vocabulary_slots", added = list(id = "vs2", target = "y"), inherited = "vs1"),
  list(key = "datasets", added = list(as = "d2", template = "dt2@1.0"), inherited = "d1")
)) {
  local({
    sec <- .section

    test_that(paste0("an absent ", sec$key, ": inherits the parent's entries"), {
      result <- four_state_resolve(four_state_child())

      expect_length(result$def[[sec$key]], 1)
    })

    test_that(paste0("a ", sec$key, ": value merges with the inherited entries"), {
      child <- four_state_child()
      child[[sec$key]] <- list(sec$added)

      result <- four_state_resolve(child)

      expect_length(result$def[[sec$key]], 2)
    })

    test_that(paste0("an explicitly empty ", sec$key, ": empties the section"), {
      child <- four_state_child()
      child[[sec$key]] <- list()

      result <- four_state_resolve(child)

      expect_length(result$def[[sec$key]], 0)
      # Still PRESENT, though: empty and dropped are different states, and the
      # section below asserts the drop.
      expect_true(sec$key %in% names(result$def))
    })

    test_that(paste0("a null ", sec$key, ": drops the section entirely"), {
      child <- four_state_child()
      child[sec$key] <- list(NULL)

      result <- four_state_resolve(child)

      expect_false(sec$key %in% names(result$def))
    })
  })
}

test_that("a blank scalar is kept blank and a null scalar is dropped", {
  blank <- four_state_resolve(four_state_child(label = ""))
  dropped <- four_state_resolve(four_state_child(label = NULL))
  inherited <- four_state_resolve(four_state_child())

  # "" is an override that happens to be empty: present, and blank.
  expect_identical(blank$def$label, "")
  # null is not an override at all -- the field is gone.
  expect_false("label" %in% names(dropped$def))
  # and an absent key still inherits, which is what makes the other two mean
  # something distinct.
  expect_false("label" %in% names(inherited$def))
})

# ---- collection verbs -------------------------------------------------------

verb_resolve <- function(section, spec) {
  child <- four_state_child()
  child[[section]] <- spec
  four_state_resolve(child)$def[[section]]
}

test_that("inherit: none replaces the parent's set wholesale", {
  result <- verb_resolve("options", list(
    inherit = "none",
    add = list(list(id = "o2", label = "Only mine"))
  ))

  expect_length(result, 1)
  expect_equal(result[[1]]$id, "o2")
})

test_that("inherit: [ids] keeps only the named subset of the parent's entries", {
  parent <- four_state_parent()
  parent$options <- list(
    list(id = "a"), list(id = "b"), list(id = "c")
  )
  child <- four_state_child(options = list(inherit = c("a", "c")))

  result <- app_fn("resolve_template_inheritance")(
    child, make_resolver(list(parent = parent))
  )

  expect_equal(vapply(result$def$options, function(o) o$id, character(1)), c("a", "c"))
})

test_that("inherit: all is the default, so bare verbs still start from the parent", {
  result <- verb_resolve("options", list(add = list(list(id = "o2"))))

  expect_equal(vapply(result, function(o) o$id, character(1)), c("o1", "o2"))
})

test_that("remove: drops an inherited entry by id", {
  result <- verb_resolve("options", list(remove = "o1"))

  expect_length(result, 0)
})

test_that("remove: aborts on an id that is not inherited rather than no-oping", {
  expect_error_message_contains(
    verb_resolve("options", list(remove = "nope")),
    "unknown id"
  )
})

test_that("modify: merges into an inherited entry, keeping its other fields", {
  result <- verb_resolve("options", list(
    modify = list(list(id = "o1", description = "added"))
  ))

  expect_length(result, 1)
  expect_equal(result[[1]]$label, "P option")
  expect_equal(result[[1]]$description, "added")
})

test_that("modify: aborts on an id that is not inherited, naming add as the remedy", {
  expect_error_message_contains(
    verb_resolve("options", list(modify = list(list(id = "typo")))),
    "no such entry is inherited"
  )
})

test_that("add: aborts when the id is already inherited, naming modify as the remedy", {
  # This is the whole reason the verb form exists: in the bare form the same
  # mistyped id silently becomes an extra entry instead of the modification
  # that was meant.
  expect_error_message_contains(
    verb_resolve("options", list(add = list(list(id = "o1", label = "oops")))),
    "already inherited"
  )
})

test_that("order: sorts the merged set, including entries add: introduced", {
  result <- verb_resolve("options", list(
    add = list(list(id = "o2")),
    order = c("o2", "o1")
  ))

  expect_equal(vapply(result, function(o) o$id, character(1)), c("o2", "o1"))
})

test_that("an unknown key in the verb form is an error, not a silently ignored entry", {
  expect_error_message_contains(
    verb_resolve("options", list(inhrit = "none")),
    "unknown key"
  )
})

test_that("the verb form and the bare form agree wherever both can say the thing", {
  # The compatibility claim is only worth as much as this assertion: adding a
  # new entry is expressible either way, and the two spellings must not drift.
  bare <- verb_resolve("options", list(list(id = "o2", label = "C option")))
  verbs <- verb_resolve("options", list(add = list(list(id = "o2", label = "C option"))))

  expect_identical(bare, verbs)
})

test_that("datasets: verbs key on the dataset identity, not on a generic id field", {
  # A `datasets:` entry is keyed by `as:`/`template:`/`source:` or, for an
  # inline dataset, by its own `id:` -- never by
  # a bare `id` field the way `options:` entries are -- so the verbs have to run
  # off the same identity function the bare form uses, or they would silently
  # match nothing.
  result <- verb_resolve("datasets", list(remove = "d1"))

  expect_length(result, 0)
})

test_that("datasets: verbs address an inline dataset by its id", {
  parent <- four_state_parent()
  parent$datasets <- list(
    list(as = "d1", template = "dt@1.0"),
    list(id = "inline_ds", type = "tabular")
  )
  child <- four_state_child(datasets = list(remove = "inline_ds"))

  result <- app_fn("resolve_template_inheritance")(
    child, make_resolver(list(parent = parent))
  )$def$datasets

  expect_length(result, 1)
  expect_equal(result[[1]]$as, "d1")
})

test_that("an empty inherit: list means none, not everything", {
  # `%||%` in this engine treats a zero-length left operand as absent, so a
  # naive `spec$inherit %||% "all"` turned `inherit: []` into "inherit
  # everything" -- the exact opposite of what an empty id list says, and
  # silently, because inheriting the whole parent set looks like success.
  result <- verb_resolve("options", list(
    inherit = list(),
    add = list(list(id = "o2"))
  ))

  expect_equal(vapply(result, function(o) o$id, character(1)), "o2")
})

test_that("a null inherit: is the same instruction as an empty one", {
  result <- verb_resolve("options", list(inherit = NULL))

  expect_length(result, 0)
})

# ---- sealed ------------------------------------------------------------------

# A seal is enforced by comparing the value at the sealed path before and after
# the merge, so ONE check covers every route a child could take to the field.
# These tests exercise the routes separately for exactly that reason: if the
# implementation ever grows a per-rule guard instead, the route it forgets is
# the one that fails here.

sealed_resolve <- function(sealed, ...) {
  parent <- four_state_parent()
  parent$sealed <- sealed
  app_fn("resolve_template_inheritance")(
    four_state_child(...), make_resolver(list(parent = parent))
  )
}

test_that("dta_template_path_get() addresses a collection entry by its key", {
  # The path vocabulary has to reach inside an unnamed sequence, which
  # list_get_path() cannot do -- that is the whole reason this function exists.
  fn <- app_fn("dta_template_path_get")
  def <- four_state_parent()

  expect_equal(fn(def, "options.o1.label"), "P option")
  expect_equal(fn(def, "base.metadata.title"), "P title")
  # `datasets:` keys on `as:`, not on an id field.
  expect_equal(fn(def, "datasets.d1.template"), "dt@1.0")
  expect_null(fn(def, "options.nope.label"))
  expect_null(fn(def, "base.metadata.title.deeper"))
})

test_that("a sealed path cannot be changed by a base: override", {
  expect_error_message_contains(
    sealed_resolve("base.metadata.title", base = list(metadata = list(title = "C title"))),
    "which an ancestor sealed"
  )
})

test_that("a sealed path cannot be changed by a modify: verb", {
  expect_error_message_contains(
    sealed_resolve(
      "options.o1.label",
      options = list(modify = list(list(id = "o1", label = "Changed")))
    ),
    "which an ancestor sealed"
  )
})

test_that("a sealed entry cannot be dropped by a remove: verb", {
  expect_error_message_contains(
    sealed_resolve("options.o1", options = list(remove = "o1")),
    "which an ancestor sealed"
  )
})

test_that("a sealed field cannot be cancelled by an explicit null", {
  expect_error_message_contains(
    sealed_resolve("base.metadata.header", base = list(metadata = list(header = NULL))),
    "which an ancestor sealed"
  )
})

test_that("sealing a whole section forbids adding to it, not just editing it", {
  expect_error_message_contains(
    sealed_resolve("options", options = list(add = list(list(id = "o2")))),
    "which an ancestor sealed"
  )
})

test_that("a seal constrains its own path only, leaving siblings free", {
  result <- sealed_resolve(
    "base.metadata.title",
    base = list(metadata = list(header = "C header"))
  )

  expect_equal(result$def$base$metadata$title, "P title")
  expect_equal(result$def$base$metadata$header, "C header")
})

test_that("a template's own sealed: binds its descendants, not itself", {
  # A seal that bound its declarer would forbid the template from writing the
  # very field it is sealing, which would make the feature unusable.
  parent <- four_state_parent()
  child <- four_state_child(
    sealed = "base.metadata.title",
    base = list(metadata = list(title = "C title"))
  )

  result <- app_fn("resolve_template_inheritance")(
    child, make_resolver(list(parent = parent))
  )

  expect_equal(result$def$base$metadata$title, "C title")
  expect_equal(result$def$sealed, "base.metadata.title")
})

test_that("a seal survives two hops and binds a grandchild", {
  # The union is what carries it: the middle template neither declares nor
  # violates the seal, and must still pass it down intact.
  grandparent <- list(
    id = "gp", version = "1.0",
    base = list(metadata = list(title = "GP title")),
    sealed = "base.metadata.title"
  )
  parent <- list(
    id = "p", version = "1.0", extends = "gp",
    base = list(metadata = list(header = "P header"))
  )
  child <- list(
    id = "c", version = "1.0", extends = "p",
    base = list(metadata = list(title = "C title"))
  )
  resolver <- make_resolver(list(gp = grandparent, p = parent))

  expect_error_message_contains(
    app_fn("resolve_template_inheritance")(child, resolver),
    "which an ancestor sealed"
  )

  # The middle template itself resolves fine, and carries the seal onward.
  middle <- app_fn("resolve_template_inheritance")(parent, resolver)
  expect_equal(middle$def$sealed, "base.metadata.title")
})

test_that("sealed and required accumulate as a union rather than child-wins", {
  parent <- four_state_parent()
  parent$sealed <- "base.metadata.title"
  parent$required <- "base.metadata.header"
  child <- four_state_child(sealed = "options.o1", required = "options.o1.label")

  result <- app_fn("resolve_template_inheritance")(
    child, make_resolver(list(parent = parent))
  )

  expect_setequal(result$def$sealed, c("base.metadata.title", "options.o1"))
  expect_setequal(result$def$required, c("base.metadata.header", "options.o1.label"))
})

test_that("a template that seals nothing carries no sealed key at all", {
  result <- four_state_resolve(four_state_child())

  expect_false("sealed" %in% names(result$def))
  expect_false("required" %in% names(result$def))
})

# ---- sealed vs. option/party-slot effects -----------------------------------
#
# The checks above compare the DEFINITION at a sealed path before and after
# the merge (dta_template_path_get()) -- but an option's `target:`/`effects:`,
# or a party slot's `target:`, does not write its metadata field until
# create_dta_from_template() applies it, long after the merge. A child can
# ADD a brand-new option/party-slot targeting a sealed field, or MODIFY an
# inherited one that already does, and `base:` itself never moves -- so the
# plain before/after comparison sees no change and the seal would silently
# fail to protect the very field it names.

sealed_option_parent <- function(sealed = "base.metadata.title", options = list(),
                                 party_slots = list()) {
  list(
    id = "parent", version = "1.0",
    base = list(metadata = list(title = "P title", header = "P header")),
    options = options,
    party_slots = party_slots,
    sealed = sealed
  )
}

sealed_option_resolve <- function(parent, ...) {
  app_fn("resolve_template_inheritance")(
    c(list(id = "child", version = "1.0", extends = "parent"), list(...)),
    make_resolver(list(parent = parent))
  )
}

test_that("an option a child ADDS cannot target a field an ancestor sealed", {
  parent <- sealed_option_parent()

  expect_error_message_contains(
    sealed_option_resolve(parent, options = list(
      list(id = "sneaky", label = "Sneaky", target = "metadata.title")
    )),
    "which an ancestor sealed"
  )
})

test_that("the same field is fine when the PARENT declares the option and the child leaves it alone", {
  # A template's own seal does not bind itself: the parent may write straight
  # to the field it seals, and a descendant that never touches that option is
  # not violating anything.
  parent <- sealed_option_parent(options = list(
    list(id = "o1", label = "Title", target = "metadata.title")
  ))

  result <- sealed_option_resolve(parent)

  expect_equal(result$def$options[[1]]$target, "metadata.title")
})

test_that("a child MODIFYING an inherited option that targets a sealed field is a violation", {
  parent <- sealed_option_parent(options = list(
    list(id = "o1", label = "Title", target = "metadata.title", default = "Standard")
  ))

  expect_error_message_contains(
    sealed_option_resolve(parent, options = list(
      modify = list(list(id = "o1", default = "Overridden"))
    )),
    "which an ancestor sealed"
  )
})

test_that("an option targeting an UNsealed field is unaffected by an unrelated seal", {
  parent <- sealed_option_parent()

  result <- sealed_option_resolve(parent, options = list(
    list(id = "o2", label = "Header", target = "metadata.header")
  ))

  expect_equal(result$def$options[[1]]$target, "metadata.header")
})

test_that("an option reaching a sealed field through `effects:` (not `target:`) is caught too", {
  parent <- sealed_option_parent()

  expect_error_message_contains(
    sealed_option_resolve(parent, options = list(list(
      id = "sneaky", label = "Sneaky", type = "boolean",
      effects = list("yes" = list(list(path = "metadata.title", value = "Sneaky")))
    ))),
    "which an ancestor sealed"
  )
})

test_that("an option reaching a sealed field through `effects_all:` is caught too", {
  parent <- sealed_option_parent()

  expect_error_message_contains(
    sealed_option_resolve(parent, options = list(list(
      id = "sneaky", label = "Sneaky",
      effects_all = list(list(path = "metadata.title", value = "Sneaky"))
    ))),
    "which an ancestor sealed"
  )
})

test_that("a `target:` next to an unrelated `effects_all:` block is still checked", {
  # `$effects` partially matches `effects_all`; read by partial match, the
  # effects_all block would stand in for `effects:` and hide the target.
  parent <- sealed_option_parent()

  expect_error_message_contains(
    sealed_option_resolve(parent, options = list(list(
      id = "sneaky", label = "Sneaky", target = "metadata.title",
      effects_all = list(list(path = "metadata.header", value = "H"))
    ))),
    "which an ancestor sealed"
  )
})

test_that("an option reaching a sealed field through a `set:` map inside `effects_all:` is caught too", {
  parent <- sealed_option_parent()

  expect_error_message_contains(
    sealed_option_resolve(parent, options = list(list(
      id = "sneaky", label = "Sneaky",
      effects_all = list(list(set = list("metadata.title" = "Sneaky")))
    ))),
    "which an ancestor sealed"
  )
})

test_that("a party slot a child ADDS cannot target a field an ancestor sealed", {
  parent <- sealed_option_parent(sealed = "base.metadata.supplier")

  expect_error_message_contains(
    sealed_option_resolve(parent, party_slots = list(
      list(id = "ps1", target = "metadata.supplier")
    )),
    "which an ancestor sealed"
  )
})

test_that("a party slot targeting the OTHER metadata field is unaffected by an unrelated seal", {
  parent <- sealed_option_parent(sealed = "base.metadata.supplier")

  result <- sealed_option_resolve(parent, party_slots = list(
    list(id = "ps1", target = "metadata.receiver")
  ))

  expect_equal(result$def$party_slots[[1]]$target, "metadata.receiver")
})

test_that("validate_template() reports sealed_violation, and fails instantiation, for an option effect that reaches a sealed field", {
  # End-to-end through the package's own validate_template(), which sys.
  # sources this same engine file (see the file banner at the top of this
  # test file) -- so this is the one test in the suite that also proves the
  # abort message still classifies as "sealed_violation"
  # (R/validateTemplate.R), not just that resolve_template_inheritance()
  # aborts.
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: parent_tpl",
      "version: \"1.0\"",
      "sealed: [\"base.metadata.title\"]",
      "base:",
      "  metadata:",
      "    title: Standard Title",
      "datasets:",
      "  - id: placeholder"
    ),
    lib_path(dir, "parent.dta-template.yaml")
  )
  writeLines(
    c(
      "kind: dta_creation_template",
      "id: child_tpl",
      "version: \"1.0\"",
      "extends: parent_tpl@1.0",
      "options:",
      "  - id: sneaky_title",
      "    label: Title override",
      "    target: metadata.title",
      "    default: Sneaky"
    ),
    lib_path(dir, "child.dta-template.yaml")
  )

  result <- validate_template(dir)
  child_rows <- result[result$id == "child_tpl", , drop = FALSE]

  expect_true(any(child_rows$code == "sealed_violation"))

  # At this width cli wraps the abort between "which" and "an ancestor
  # sealed", so a classifier matching the rendered text would call it
  # extends_unresolved. The condition class does not depend on wrapping.
  withr::local_options(cli.width = 65)
  wrapped <- validate_template(dir)
  expect_true(any(wrapped$code[wrapped$id == "child_tpl"] == "sealed_violation"))
  expect_false(any(wrapped$code[wrapped$id == "child_tpl"] == "extends_unresolved"))
  expect_true(any(child_rows$code == "instantiate_failed"))
})

# ---- a vocabulary slot reaches a sealed column ---------------------------------
#
# A vocabulary slot rewrites `datasets.<ds>.columns.<id>.values` (and drops the
# column's `values_from:` binding) when a document is created, which is long
# after the merge, so the definition tree a seal compares never moves. Like an
# option's effect, the slot's target has to be checked against the seals.

sealed_vocab_parent <- function(sealed = "datasets.gf_data.columns.VISIT.values", vocabulary_slots = list()) {
  list(
    id = "parent", version = "1.0",
    base = list(metadata = list(title = "P title")),
    datasets = list(list(
      id = "gf_data", type = "tabular",
      columns = list(
        list(id = "VISIT", type = "SAS Char", values = c("SCR", "EOT"), label = "Visit"),
        list(id = "SEX", type = "SAS Char", values = c("F", "M"))
      )
    )),
    vocabulary_slots = vocabulary_slots,
    sealed = sealed
  )
}

vocab_slot <- function(id = "v", column = "VISIT", ...) {
  list(
    id = id, target = sprintf("datasets.gf_data.columns.%s.values", column),
    vocabulary = "anything@1.0", mode = "open", ...
  )
}

test_that("a vocabulary slot a child ADDS cannot rewrite the permitted values an ancestor sealed", {
  parent <- sealed_vocab_parent()

  expect_error(
    sealed_option_resolve(parent, vocabulary_slots = list(vocab_slot())),
    class = "dta_template_sealed_violation"
  )
  expect_error_message_contains(
    sealed_option_resolve(parent, vocabulary_slots = list(vocab_slot())),
    "which an ancestor sealed"
  )
})

test_that("a vocabulary slot on ANOTHER column is unaffected by a seal on this one", {
  parent <- sealed_vocab_parent()

  result <- sealed_option_resolve(parent, vocabulary_slots = list(vocab_slot(column = "SEX")))

  expect_equal(result$def$vocabulary_slots[[1]]$target, "datasets.gf_data.columns.SEX.values")
})

test_that("the PARENT may declare a slot on the column it seals, and a child that leaves it alone is not in violation", {
  # A template's own seals do not bind itself.
  parent <- sealed_vocab_parent(vocabulary_slots = list(vocab_slot()))

  result <- sealed_option_resolve(parent)

  expect_equal(result$def$vocabulary_slots[[1]]$id, "v")
})

test_that("a child MODIFYING an inherited vocabulary slot on a sealed column is a violation", {
  parent <- sealed_vocab_parent(vocabulary_slots = list(vocab_slot()))

  expect_error(
    sealed_option_resolve(parent, vocabulary_slots = list(
      modify = list(list(id = "v", mode = "closed"))
    )),
    class = "dta_template_sealed_violation"
  )
})

test_that("a seal on the whole column, or on the binding the slot drops, holds against a slot too", {
  # The slot removes `values_from:` as well as writing `values:`, and a seal on
  # the column as a whole covers both.
  with_values_from <- function(sealed) {
    parent <- sealed_vocab_parent(sealed = sealed)
    parent$datasets[[1]]$columns[[1]]$values_from <- list(vocabulary = "visit@1.0")
    parent
  }

  expect_error(
    sealed_option_resolve(with_values_from("datasets.gf_data.columns.VISIT"), vocabulary_slots = list(vocab_slot())),
    class = "dta_template_sealed_violation"
  )
  expect_error(
    sealed_option_resolve(
      with_values_from("datasets.gf_data.columns.VISIT.values_from"),
      vocabulary_slots = list(vocab_slot())
    ),
    class = "dta_template_sealed_violation"
  )
})

test_that("a seal on a field of the column the slot does not touch lets the slot through", {
  parent <- sealed_vocab_parent(sealed = "datasets.gf_data.columns.VISIT.label")

  result <- sealed_option_resolve(parent, vocabulary_slots = list(vocab_slot()))

  expect_equal(result$def$vocabulary_slots[[1]]$id, "v")
})

test_that("a seal on a column whose id contains dots and spaces holds against a slot on it", {
  parent <- sealed_vocab_parent(sealed = "datasets.gf_data.columns.Wt. (kg).values")
  parent$datasets[[1]]$columns[[1]]$id <- "Wt. (kg)"

  expect_error(
    sealed_option_resolve(parent, vocabulary_slots = list(vocab_slot(column = "Wt. (kg)"))),
    class = "dta_template_sealed_violation"
  )
})

test_that("a seal on one column does not catch a slot on a sibling whose id merely starts with it", {
  # `Wt` and `Wt. (kg)`: a prefix comparison of the two path strings would read
  # the second as lying below the first.
  parent <- sealed_vocab_parent(sealed = "datasets.gf_data.columns.Wt")
  parent$datasets[[1]]$columns <- list(
    list(id = "Wt", type = "SAS Num"),
    list(id = "Wt. (kg)", type = "SAS Num")
  )

  result <- sealed_option_resolve(parent, vocabulary_slots = list(vocab_slot(column = "Wt. (kg)")))
  expect_equal(result$def$vocabulary_slots[[1]]$target, "datasets.gf_data.columns.Wt. (kg).values")

  expect_error(
    sealed_option_resolve(parent, vocabulary_slots = list(vocab_slot(column = "Wt"))),
    class = "dta_template_sealed_violation"
  )
})

test_that("a seal on the dataset, or on its column list, holds against a slot on one of its columns", {
  for (sealed in c("datasets.gf_data", "datasets.gf_data.columns")) {
    expect_error(
      sealed_option_resolve(sealed_vocab_parent(sealed = sealed), vocabulary_slots = list(vocab_slot())),
      class = "dta_template_sealed_violation",
      info = sealed
    )
  }
})

test_that("validate_template() reports a vocabulary slot over a sealed column as sealed_violation, and fails the build", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "kind: dta_vocabulary", "id: anything", 'version: "1.0"', "label: Anything",
      "terms:", "  - code: ANY"
    ),
    lib_path(dir, "anything.dta-vocabulary.yaml")
  )
  writeLines(
    c(
      "kind: dta_creation_template", "id: std_tpl", 'version: "1.0"',
      'sealed: ["datasets.gf_data.columns.VISIT.values"]',
      "base:", "  metadata:", "    title: Standard",
      "datasets:",
      "  - id: gf_data", "    name: GF data", "    type: tabular",
      "    files: {filename: gf.csv, type: csv}",
      "    columns:",
      "      - {id: VISIT, type: SAS Char, values: [SCR, EOT]}"
    ),
    lib_path(dir, "std.dta-template.yaml")
  )
  writeLines(
    c(
      "kind: dta_creation_template", "id: dev_tpl", 'version: "1.0"', "extends: std_tpl@1.0",
      "vocabulary_slots:",
      "  - id: v", "    target: datasets.gf_data.columns.VISIT.values",
      "    vocabulary: anything@1.0", "    mode: open"
    ),
    lib_path(dir, "dev.dta-template.yaml")
  )

  result <- validate_template(dir)
  rows <- result[result$id == "dev_tpl", , drop = FALSE]

  expect_true("sealed_violation" %in% rows$code)
  expect_true("instantiate_failed" %in% rows$code)
  # The standard itself, whose own slot-free definition is fine, is not blamed.
  expect_equal(nrow(result[result$id == "std_tpl", , drop = FALSE]), 0)
})

test_that("a duplicate dataset key is rejected rather than silently appended", {
  # SEAL BYPASS, pinned. `datasets:` matched each child entry to at most one
  # parent entry and appended the rest unconditionally, so a child could write
  # the SAME key twice: the first entry left the sealed value untouched and the
  # second smuggled the value it actually wanted. dta_template_path_get() takes
  # the first match, so the seal compared equal and passed while the merged
  # definition carried both entries.
  parent <- four_state_parent()
  parent$datasets <- list(list(template = "gf@1.0", options = list(retention = 30)))
  parent$sealed <- "datasets.gf.options.retention"
  child <- four_state_child(datasets = list(
    list(template = "gf@1.0"),
    list(template = "gf@1.0", options = list(retention = 999))
  ))

  expect_error_message_contains(
    app_fn("resolve_template_inheritance")(child, make_resolver(list(parent = parent))),
    "duplicated"
  )
})

test_that("a duplicate option id is rejected too", {
  parent <- four_state_parent()
  child <- four_state_child(options = list(
    list(id = "o2", label = "first"),
    list(id = "o2", label = "second")
  ))

  expect_error_message_contains(
    app_fn("resolve_template_inheritance")(child, make_resolver(list(parent = parent))),
    "duplicated"
  )
})

test_that("entries with no identity key are left alone by the duplicate check", {
  # A `datasets:` entry may legitimately be unkeyable, and several of them are
  # not duplicates of one another -- they are simply unaddressable, which the
  # merge already tolerates.
  fn <- app_fn("dta_template_assert_unique_keys")
  key_of <- app_fn("dta_template_dataset_key")
  items <- list(list(note = "one"), list(note = "two"))

  expect_length(fn(items, "datasets", key_of), 2)
})

test_that("a required list field is unfilled when everything inside it is blank", {
  # `supplier`/`receiver`/`transmission` are lists, so a bare length check
  # accepted `supplier: {affiliation: ""}` as a real answer: present,
  # structurally non-empty, carrying no information. The vignette's headline
  # example is `required: [base.metadata.supplier]`, so this was the case the
  # feature was advertised with.
  fn <- app_fn("dta_template_path_is_filled")

  expect_false(fn(list(affiliation = "")))
  expect_false(fn(list(affiliation = list(name = ""), contacts = list())))
  expect_true(fn(list(affiliation = list(name = "ACME"))))
  expect_false(fn(list()))
  expect_false(fn(""))
  expect_true(fn("ACME"))
  # A logical or numeric value is a real answer, including the falsy ones.
  expect_true(fn(FALSE))
  expect_true(fn(0))
})

# ---- paths through column ids that contain spaces or dots ----------------------
#
# A column id is the header text, so `Subject ID`, `Subject.ID`, `Wt. (kg)` and
# `Dose No.` are legal. dta_template_path_get() reads a sealed/required path, and
# at a sequence it takes the LONGEST run of segments that spells an entry key
# (the same rule as dataset_item_split_path()); a path may end at the entry.

dotted_column_def <- function() {
  list(
    id = "t", version = "1.0",
    base = list(metadata = list(title = "T")),
    datasets = list(
      list(id = "inl", type = "tabular", columns = list(
        list(id = "Subject ID", description = "space", values = c("s1", "s2")),
        list(id = "Subject.ID", description = "dot", values = c("v1", "v2")),
        list(id = "Wt. (kg)", description = "weight", values = "w"),
        list(id = "a", b = "field b of a", values = "a-values"),
        list(id = "a.b", values = "ab-values"),
        list(id = "Dose No.", description = "dose", values = "dn")
      )),
      list(id = "vit.v2", columns = list(list(id = "X", values = "x")))
    )
  )
}

test_that("dta_template_path_get() resolves column ids with spaces and dots", {
  fn <- app_fn("dta_template_path_get")
  def <- dotted_column_def()

  expect_identical(fn(def, "datasets.inl.columns.Subject ID.values"), c("s1", "s2"))
  expect_identical(fn(def, "datasets.inl.columns.Subject.ID.values"), c("v1", "v2"))
  expect_identical(fn(def, "datasets.inl.columns.Wt. (kg).description"), "weight")
  # an id that ends in a dot survives the split, with and without a field behind it
  expect_identical(fn(def, "datasets.inl.columns.Dose No..description"), "dose")
  expect_identical(fn(def, "datasets.inl.columns.Dose No.")$id, "Dose No.")
  # a dotted DATASET key too
  expect_identical(fn(def, "datasets.vit.v2.columns.X.values"), "x")
})

test_that("dta_template_path_get() takes the longest declared id, and may end at the entry", {
  fn <- app_fn("dta_template_path_get")
  def <- dotted_column_def()

  # `a` and `a.b` are both declared: `columns.a.b` is the column `a.b`, not the
  # field `b` of the column `a` ...
  expect_identical(fn(def, "datasets.inl.columns.a.b")$id, "a.b")
  expect_identical(fn(def, "datasets.inl.columns.a.b.values"), "ab-values")
  # ... and the shorter id still answers for itself.
  expect_identical(fn(def, "datasets.inl.columns.a")$id, "a")
  expect_identical(fn(def, "datasets.inl.columns.a.values"), "a-values")
  # a field that is not there is a miss, with no fallback to another reading
  expect_null(fn(def, "datasets.inl.columns.a.nope"))
  expect_null(fn(def, "datasets.inl.columns.Wt.nope"))
  expect_null(fn(def, "datasets.inl.columns.Wt. (kg).nope"))
  expect_null(fn(def, "datasets.inl.columns.Wt. (kg).values.deeper"))
})

test_that("a seal on a dotted column id is enforced, and is not reported dead", {
  # Before the longest-id rule a seal on `Wt. (kg)` resolved to NULL on both
  # sides of the merge, so every descendant compared equal and passed.
  check <- app_fn("dta_template_check_sealed")
  parent <- dotted_column_def()
  parent$sealed <- list("datasets.inl.columns.Wt. (kg).values", "datasets.inl.columns.Dose No.")

  untouched <- parent
  untouched$datasets[[1]]$columns[[1]]$description <- "changed elsewhere"
  expect_no_error(check(parent, untouched, "child"))

  values_changed <- parent
  values_changed$datasets[[1]]$columns[[3]]$values <- "other"
  expect_error(check(parent, values_changed, "child"), class = "dta_template_sealed_violation")

  # a whole-column seal on an id that ends in a dot guards every field of it
  dose_changed <- parent
  dose_changed$datasets[[1]]$columns[[6]]$description <- "new text"
  expect_error(check(parent, dose_changed, "child"), class = "dta_template_sealed_violation")

  # and so does one on a dotted id that no shorter declared id shadows
  whole <- parent
  whole$sealed <- list("datasets.inl.columns.Wt. (kg)")
  weight_changed <- whole
  weight_changed$datasets[[1]]$columns[[3]]$description <- "new text"
  expect_error(check(whole, weight_changed, "child"), class = "dta_template_sealed_violation")
  expect_no_error(check(whole, untouched, "child"))

  expect_no_warning(app_fn("dta_template_warn_dead_seals")(parent))
  parent$sealed <- list("datasets.inl.columns.Wt.nope.values")
  expect_warning(
    app_fn("dta_template_warn_dead_seals")(parent),
    regexp = "nothing", fixed = TRUE
  )
})

test_that("a required path through a dotted column id is satisfiable and enforced", {
  check <- app_fn("dta_template_check_required")
  def <- dotted_column_def()
  def$required <- list("datasets.inl.columns.Wt. (kg).description", "datasets.inl.columns.Subject.ID.values")
  expect_no_error(check(NULL, def))

  def$datasets[[1]]$columns[[3]]$description <- ""
  err <- tryCatch(check(NULL, def), error = function(e) e)
  expect_s3_class(err, "rlang_error")
  # cli wraps the message at the console width, so compare with the line breaks folded
  expect_match(
    gsub("\\s+", " ", conditionMessage(err)),
    "datasets.inl.columns.Wt. (kg).description",
    fixed = TRUE
  )
})

test_that("a column `X.<field>` beside `X` never takes over a path to the field <field> of `X`", {
  # `columns.Specimen.type` has two readings once a column `Specimen.type`
  # exists: the field `type` of the column `Specimen`, or the whole column
  # `Specimen.type`. It is the FIELD -- as in every earlier release, and as the
  # writers read it (dataset_item_split_path(), the vocabulary target) -- so
  # that adding the column neither changes what the seal guards nor lets a
  # change to the sealed field through. (lint_dta() warns about the pair:
  # column_id_shadows_field.)
  parent <- list(
    id = "parent", version = "1.0", sealed = list("datasets.inl.columns.Specimen.type"),
    datasets = list(list(id = "inl", type = "tabular", columns = list(
      list(id = "Specimen", label = "S", type = "SAS Char")
    )))
  )
  resolve <- function(columns) {
    child <- list(
      id = "child", version = "1.0", extends = "parent",
      datasets = list(list(id = "inl", columns = columns))
    )
    app_fn("resolve_template_inheritance")(child, make_resolver(list(parent = parent)))
  }
  specimen <- list(id = "Specimen", label = "S", type = "SAS Char")

  # adding the column does not touch the sealed field: the child resolves ...
  expect_no_error(resolve(list(specimen, list(id = "Specimen.type", label = "T", type = "SAS Num"))))
  # ... and changing the sealed field itself is still the sealed violation.
  err <- tryCatch(
    resolve(list(utils::modifyList(specimen, list(type = "SAS Num")))),
    error = function(e) e
  )
  expect_s3_class(err, "dta_template_sealed_violation")
})

test_that("with columns `X`, `X.values` and `X.description`, the path names the field of `X`", {
  # The reproducer of the regression this rule closes: the seal and the
  # required path are meant for column X, and the longest-id reading handed
  # them to the columns `X.values` / `X.description` instead -- so a child
  # changed X's values, or blanked X's description, without a word.
  fn <- app_fn("dta_template_path_get")
  inl <- function(x_values = c("v1", "v2"), x_description = "x-desc", dotted_values = "w1") {
    list(list(id = "inl", type = "tabular", columns = list(
      list(id = "X", values = x_values, description = x_description),
      list(id = "X.values", values = dotted_values, description = "of X.values"),
      list(id = "X.description", description = "of X.description")
    )))
  }
  parent <- list(
    id = "par", version = "1.0",
    sealed = list("datasets.inl.columns.X.values"),
    required = list("datasets.inl.columns.X.description"),
    datasets = inl()
  )

  expect_identical(fn(parent, "datasets.inl.columns.X.values"), c("v1", "v2"))
  expect_identical(fn(parent, "datasets.inl.columns.X.description"), "x-desc")
  # a field OF the longer id is still reachable, through that id
  expect_identical(fn(parent, "datasets.inl.columns.X.values.values"), "w1")
  expect_identical(fn(parent, "datasets.inl.columns.X.values.description"), "of X.values")
  expect_identical(fn(parent, "datasets.inl.columns.X.description.description"), "of X.description")

  # the seal: changing X's values is the violation; changing the values of the
  # column that merely shares X's name as a prefix is not
  check_sealed <- app_fn("dta_template_check_sealed")
  merged <- function(...) {
    out <- parent
    out$datasets <- inl(...)
    out
  }
  err <- tryCatch(check_sealed(parent, merged(x_values = c("v1", "CHANGED")), "child"), error = function(e) e)
  expect_s3_class(err, "dta_template_sealed_violation")
  expect_no_error(check_sealed(parent, merged(dotted_values = "CHANGED"), "child"))
  # and through a whole inheritance chain, not just the check
  child <- function(...) {
    list(id = "child", version = "1.0", extends = "par", datasets = inl(...))
  }
  resolve <- function(child) {
    app_fn("resolve_template_inheritance")(child, make_resolver(list(par = parent)))
  }
  err <- tryCatch(resolve(child(x_values = "CHANGED")), error = function(e) e)
  expect_s3_class(err, "dta_template_sealed_violation")
  expect_no_error(resolve(child(dotted_values = "CHANGED")))

  # the requirement: blanking X's description is the failure; blanking the
  # description of the column `X.description` is not
  check_required <- app_fn("dta_template_check_required")
  expect_no_error(check_required(NULL, parent))
  x_blank <- parent
  x_blank$datasets[[1]]$columns[[1]]$description <- ""
  expect_error(check_required(NULL, x_blank), class = "rlang_error")
  dotted_blank <- parent
  dotted_blank$datasets[[1]]$columns[[3]]$description <- ""
  expect_no_error(check_required(NULL, dotted_blank))
})

test_that("an id that is a field name, with no shorter id behind it, is the whole column", {
  # Without a column `Y` there is no field `values` of `Y` for `Y.values` to be
  # confused with, so the entry itself can be sealed.
  fn <- app_fn("dta_template_path_get")
  def <- list(datasets = list(list(id = "inl", columns = list(
    list(id = "Y.values", values = "yv"), list(id = "Wt. (kg)", values = "w")
  ))))

  expect_identical(fn(def, "datasets.inl.columns.Y.values")$id, "Y.values")
  expect_identical(fn(def, "datasets.inl.columns.Y.values.values"), "yv")
  expect_identical(fn(def, "datasets.inl.columns.Wt. (kg)")$id, "Wt. (kg)")
})

# Outside a dataset's columns / row labels there is no list of field names, so
# the first segment is the key whenever it is declared and something follows it
# -- what every earlier release read -- and a dotted key is reached only when
# its first segment is NOT a declared key of the same list (`age.range`,
# `vit.v2`). Rules and options are keyed by ids that may contain dots, and a seal
# on `rules.chk.description` must keep guarding the description of the rule
# `chk` when a rule called `chk.description` is added: also when `chk` has NO
# description, when a `required:` on it must fail and a seal on it is dead
# instead of either one silently reading the sibling.

test_that("a rule `chk.<field>` beside `chk` never takes over a path to the field of `chk`", {
  fn <- app_fn("dta_template_path_get")
  rules <- function(chk = "chk text", dotted = "dotted text") {
    list(
      list(id = "chk", description = chk, severity = "error"),
      list(id = "chk.description", description = dotted, severity = "warning")
    )
  }
  parent <- list(
    id = "par", version = "1.0",
    sealed = list("datasets.inl.rules.chk.description"),
    datasets = list(list(id = "inl", type = "tabular", rules = rules()))
  )

  expect_identical(fn(parent, "datasets.inl.rules.chk.description"), "chk text")
  expect_identical(fn(parent, "datasets.inl.rules.chk.severity"), "error")
  # The accepted limitation: with `chk` declared, a field of the rule
  # `chk.description` cannot be named (this reads chk's description, then a
  # key below a string).
  expect_null(fn(parent, "datasets.inl.rules.chk.description.severity"))

  check <- app_fn("dta_template_check_sealed")
  child <- function(...) {
    out <- parent
    out$datasets[[1]]$rules <- rules(...)
    out
  }
  err <- tryCatch(check(parent, child(chk = "changed"), "child"), error = function(e) e)
  expect_s3_class(err, "dta_template_sealed_violation")
  expect_no_error(check(parent, child(dotted = "changed"), "child"))

  # through a whole inheritance chain, as a template author meets it
  resolve <- function(rules) {
    ch <- list(
      id = "child", version = "1.0", extends = "par",
      datasets = list(list(id = "inl", rules = rules))
    )
    app_fn("resolve_template_inheritance")(ch, make_resolver(list(par = parent)))
  }
  err <- tryCatch(resolve(rules(chk = "changed")), error = function(e) e)
  expect_s3_class(err, "dta_template_sealed_violation")
  expect_no_error(resolve(rules(dotted = "changed")))
})

test_that("an option `hdr.<field>` beside `hdr` never takes over a path to the field of `hdr`", {
  fn <- app_fn("dta_template_path_get")
  parent <- list(
    id = "par", version = "1.0", sealed = list("options.hdr.default"),
    options = list(
      list(id = "hdr", label = "Header", default = "H1"),
      list(id = "hdr.default", label = "Header default", default = "H2")
    )
  )
  expect_identical(fn(parent, "options.hdr.default"), "H1")
  expect_identical(fn(parent, "options.hdr.label"), "Header")
  # the accepted limitation: no field of the option `hdr.default` can be named
  expect_null(fn(parent, "options.hdr.default.default"))

  resolve <- function(id) {
    ch <- list(
      id = "child", version = "1.0", extends = "par",
      options = list(modify = list(list(id = id, default = "CHANGED")))
    )
    app_fn("resolve_template_inheritance")(ch, make_resolver(list(par = parent)))
  }
  err <- tryCatch(resolve("hdr"), error = function(e) e)
  expect_s3_class(err, "dta_template_sealed_violation")
  # the option that merely shares the prefix is not what is sealed
  expect_no_error(resolve("hdr.default"))
})

test_that("a dataset `d.columns` beside `d` does not take the columns of `d` away", {
  fn <- app_fn("dta_template_path_get")
  def <- list(datasets = list(
    list(id = "d", columns = list(list(id = "X", values = "dx"))),
    list(id = "d.columns", columns = list(list(id = "X", values = "dcx")))
  ))

  expect_identical(fn(def, "datasets.d.columns.X.values"), "dx")
})

lacking_field_cases <- function() {
  # an entry `k` that LACKS the field `f`, beside a sibling entry `k.f` that has it
  list(
    rule = list(
      path = "datasets.inl.rules.chk.description",
      def = function() {
        list(datasets = list(list(id = "inl", rules = list(
          list(id = "chk", severity = "error"),
          list(id = "chk.description", description = "the sibling", severity = "warning")
        ))))
      }
    ),
    option = list(
      path = "options.hdr.default",
      def = function() {
        list(options = list(
          list(id = "hdr", label = "Header"),
          list(id = "hdr.default", label = "Header default", default = "the sibling")
        ))
      }
    ),
    dataset = list(
      path = "datasets.inl.description",
      def = function() {
        list(datasets = list(
          list(id = "inl", type = "tabular"),
          list(id = "inl.description", type = "tabular", description = "the sibling")
        ))
      }
    )
  )
}

test_that("an entry that lacks a field is not replaced by a longer sibling `<id>.<field>`", {
  # A sibling is a whole entry and never empty, so reading the path as that
  # entry made a `required:` on the field pass and a seal on it guard the
  # wrong thing, silently. The path is the field of the entry named by its
  # first segment, present or not.
  fn <- app_fn("dta_template_path_get")
  check_required <- app_fn("dta_template_check_required")
  warn_dead <- app_fn("dta_template_warn_dead_seals")

  for (case in lacking_field_cases()) {
    def <- case$def()
    expect_null(fn(def, case$path))

    needs <- def
    needs$required <- list(case$path)
    expect_error(check_required(NULL, needs), class = "rlang_error")

    sealed <- def
    sealed$sealed <- list(case$path)
    expect_warning(warn_dead(sealed), regexp = "nothing", fixed = TRUE)
  }
})

test_that("a seal on a field its entry lacks watches that entry, not the sibling", {
  check <- app_fn("dta_template_check_sealed")
  rules <- function(chk_description = NULL, sibling = "the sibling") {
    list(
      c(list(id = "chk", severity = "error"), if (!is.null(chk_description)) list(description = chk_description)),
      list(id = "chk.description", description = sibling, severity = "warning")
    )
  }
  parent <- list(
    id = "par", version = "1.0", sealed = list("datasets.inl.rules.chk.description"),
    datasets = list(list(id = "inl", type = "tabular", rules = rules()))
  )
  resolve <- function(rules) {
    ch <- list(
      id = "child", version = "1.0", extends = "par",
      datasets = list(list(id = "inl", rules = rules))
    )
    app_fn("resolve_template_inheritance")(ch, make_resolver(list(par = parent)))
  }

  # changing only the sibling rule does not touch the sealed field of `chk` ...
  expect_no_error(resolve(rules(sibling = "changed")))
  # ... and giving `chk` the description is a change of the sealed field.
  err <- tryCatch(resolve(rules(chk_description = "now set")), error = function(e) e)
  expect_s3_class(err, "dta_template_sealed_violation")
})

test_that("validate_template reports an unfilled requirement and a dead seal behind a dotted sibling", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "templates"))
  write_yaml <- function(name, x) {
    writeLines(yaml::as.yaml(x, indent = 2, line.sep = "\n"), file.path(dir, "templates", name))
  }
  rule <- function(id, description = NULL) {
    c(list(id = id, type = "col_unique", columns = list("X")), if (!is.null(description)) list(description = description))
  }
  option <- function(id, default = NULL) {
    c(list(id = id, label = id, type = "text", target = "metadata.header"), if (!is.null(default)) list(default = default))
  }
  write_yaml("par.dta-template.yaml", list(
    kind = "dta_creation_template", id = "par", version = "1.0", label = "par", abstract = TRUE,
    base = list(metadata = list(title = "T", version = "1.0", date = "${today}", header = "H")),
    sealed = list("datasets.inl.rules.chk.description"),
    required = list("datasets.inl.rules.chk.description", "options.hdr.default"),
    options = list(option("hdr"), option("hdr.default", "the sibling")),
    datasets = list(list(
      id = "inl", name = "inl", type = "tabular", files = list(filename = "inl.csv", type = "csv"),
      columns = list(list(id = "X", label = "X", type = "SAS Char")),
      rules = list(rule("chk"), rule("chk.description", "the sibling"))
    ))
  ))
  write_yaml("kid.dta-template.yaml", list(
    kind = "dta_creation_template", id = "kid", version = "1.0", label = "kid", extends = "par@1.0"
  ))

  res <- validate_template(dir)
  # the child cannot be created: nothing fills the two required fields
  expect_true("instantiate_failed" %in% res$code[res$id == "kid"])
  # and the seal on the field `chk` lacks is reported as dead
  expect_true("sealed_path_unknown" %in% res$code[res$id == "par"])
})

test_that("a dotted key with no declared shorter prefix is reached before a longer key that ends the path", {
  # Rule 2 of the reader for sequences outside a dataset's columns: when the
  # one-segment key is not declared, the LONGEST declared run that still leaves
  # a segment wins over a longer run that ends the path at the entry. With
  # options `a.b` and `a.b.c` and no `a`, `options.a.b.c` is the field `c` of
  # `a.b`, and only a field behind `a.b.c` reaches that option.
  fn <- app_fn("dta_template_path_get")
  def <- list(options = list(
    list(id = "a.b", c = "c of a.b", default = "AB"),
    list(id = "a.b.c", default = "ABC")
  ))

  expect_identical(fn(def, "options.a.b.c"), "c of a.b")
  expect_identical(fn(def, "options.a.b.c.default"), "ABC")
  expect_identical(fn(def, "options.a.b.default"), "AB")
  # a path that ends at a key reads the whole entry
  expect_identical(fn(def, "options.a.b")$id, "a.b")
  expect_null(fn(def, "options.a"))
})

test_that("a sealed entry that is NA is a dead seal, never a plain R error", {
  # `sealed: [.na]` reaches the engine as NA_character_. endsWith() of it is NA,
  # and `if (NA)` aborted the reader with "missing value where TRUE/FALSE needed"
  # -- from the dead-seal warning, from the sealed check, from validate_template().
  fn <- app_fn("dta_template_path_get")
  expect_null(fn(list(a = 1), NA_character_))

  warn_dead <- app_fn("dta_template_warn_dead_seals")
  base <- list(
    id = "par", version = "1.0",
    datasets = list(list(id = "inl", type = "tabular", columns = list(list(id = "X", values = "v"))))
  )
  for (sealed in list(
    list(NA_character_),
    list("datasets.inl.columns.X.values", NA_character_)
  )) {
    parent <- c(base, list(sealed = sealed))
    expect_warning(warn_dead(parent), regexp = "nothing", fixed = TRUE)

    child <- list(id = "child", version = "1.0", extends = "par")
    expect_no_error(
      app_fn("resolve_template_inheritance")(child, make_resolver(list(par = parent)))
    )
  }
})

test_that("validate_template reports a `sealed: [.na]` as an unknown sealed path", {
  for (sealed in c("sealed: [.na]", "sealed: [base.metadata.title, .na]")) {
    dir <- withr::local_tempdir()
    dir.create(file.path(dir, "templates"))
    writeLines(
      c(
        "kind: dta_creation_template", "id: par", "version: \"1.0\"", "label: par", "abstract: true",
        "base: {metadata: {title: T, version: '1.0', date: '${today}', header: H}}",
        sealed
      ),
      file.path(dir, "templates", "par.dta-template.yaml")
    )
    writeLines(
      c("kind: dta_creation_template", "id: kid", "version: \"1.0\"", "label: kid", "extends: par@1.0"),
      file.path(dir, "templates", "kid.dta-template.yaml")
    )

    res <- expect_no_error(validate_template(dir))
    expect_true("sealed_path_unknown" %in% res$code[res$id == "par"], info = sealed)
  }
})

test_that("a seal and a requirement through row_labels follow the same rule", {
  # `G` and `G.header` are both row labels; `row_labels.G.header` is the field
  # `header` of `G`, as the writer and the vocabulary target read it.
  fn <- app_fn("dta_template_path_get")
  matrix_ds <- function(g_header = "gene", dotted_header = "gh") {
    list(list(id = "m", type = "matrix", row_labels = list(
      list(id = "G", header = g_header, values = c("a", "b")),
      list(id = "G.header", header = dotted_header, values = "x"),
      list(id = "GENE.ID", header = "gene_id")
    )))
  }
  parent <- list(
    id = "par", version = "1.0",
    sealed = list("datasets.m.row_labels.G.header", "datasets.m.row_labels.GENE.ID"),
    required = list("datasets.m.row_labels.G.header"),
    datasets = matrix_ds()
  )

  expect_identical(fn(parent, "datasets.m.row_labels.G.header"), "gene")
  expect_identical(fn(parent, "datasets.m.row_labels.G.values"), c("a", "b"))
  expect_identical(fn(parent, "datasets.m.row_labels.G.header.header"), "gh")
  expect_identical(fn(parent, "datasets.m.row_labels.GENE.ID")$header, "gene_id")

  check_sealed <- app_fn("dta_template_check_sealed")
  merged <- function(...) {
    out <- parent
    out$datasets <- matrix_ds(...)
    out
  }
  err <- tryCatch(check_sealed(parent, merged(g_header = "other"), "child"), error = function(e) e)
  expect_s3_class(err, "dta_template_sealed_violation")
  expect_no_error(check_sealed(parent, merged(dotted_header = "other"), "child"))
  whole <- merged()
  whole$datasets[[1]]$row_labels[[3]]$header <- "renamed"
  err <- tryCatch(check_sealed(parent, whole, "child"), error = function(e) e)
  expect_s3_class(err, "dta_template_sealed_violation")

  check_required <- app_fn("dta_template_check_required")
  expect_no_error(check_required(NULL, parent))
  blank <- merged(g_header = "")
  blank$required <- parent$required
  expect_error(check_required(NULL, blank), class = "rlang_error")
  blank_dotted <- merged(dotted_header = "")
  blank_dotted$required <- parent$required
  expect_no_error(check_required(NULL, blank_dotted))
})

# ---- mixins ------------------------------------------------------------------
#
# Spec rules M1-M11. Mixins are abstract, flat and add-only: folded into the
# effective parent, any overlap an error. Conditions are asserted by CLASS; the
# only message text matched is package-authored ids, with fixed = TRUE.

mx_def <- function(id, version = "1.0", ...) {
  c(list(id = id, version = version, abstract = TRUE), list(...))
}

mx_child <- function(mixins, ...) {
  c(list(id = "child", version = "1.0", mixins = mixins), list(...))
}

mx_resolve <- function(child, defs) {
  app_fn("resolve_template_inheritance")(child, make_resolver(defs))
}

mx_ids <- function(items) vapply(items, function(x) x$id, character(1))

mx_flat <- function(err) gsub("\\s+", " ", conditionMessage(err))

test_that("dta_template_mixin_refs() reads absent, string, list and character forms", {
  fn <- app_fn("dta_template_mixin_refs")
  expect_identical(fn(list()), character(0))
  expect_identical(fn(list(mixins = NULL)), character(0))
  expect_identical(fn(list(mixins = "a@1.0")), "a@1.0")
  expect_identical(fn(list(mixins = list("a", "b@latest"))), c("a", "b@latest"))
  expect_identical(fn(list(mixins = c("a", "b"))), c("a", "b"))
})

test_that("dta_template_mixin_refs() rejects non-strings, blanks, NA and duplicates", {
  fn <- app_fn("dta_template_mixin_refs")
  expect_error(fn(list(mixins = 7)), class = "dta_template_mixin_invalid")
  expect_error(fn(list(mixins = list("a", 1))), class = "dta_template_mixin_invalid")
  expect_error(fn(list(mixins = list("a", ""))), class = "dta_template_mixin_invalid")
  expect_error(fn(list(mixins = c("a", NA))), class = "dta_template_mixin_invalid")
  expect_error(fn(list(mixins = list(a = "x"))), class = "dta_template_mixin_invalid")
  expect_error(fn(list(mixins = list("a", "a"))), class = "dta_template_mixin_invalid")
})

test_that("mixins fold into an empty parent when there is no extends, in listed order", {
  defs <- list(
    "m1" = mx_def("m1",
      options = list(list(id = "o1"), list(id = "o2")),
      datasets = list(list(as = "d1")), base = list(metadata = list(a = 1))
    ),
    "m2" = mx_def("m2",
      options = list(list(id = "o3")),
      party_slots = list(list(id = "p1")), vocabulary_slots = list(list(id = "v1")),
      base = list(metadata = list(b = 2))
    )
  )
  res <- mx_resolve(mx_child(list("m1", "m2")), defs)

  expect_identical(mx_ids(res$def$options), c("o1", "o2", "o3"))
  expect_identical(mx_ids(res$def$party_slots), "p1")
  expect_identical(mx_ids(res$def$vocabulary_slots), "v1")
  expect_identical(res$def$datasets[[1]]$as, "d1")
  expect_equal(res$def$base, list(metadata = list(a = 1, b = 2)))
  expect_identical(res$lineage, character(0))
  expect_identical(res$mixins, c("m1@1.0", "m2@1.0"))
})

test_that("permuting the mixins changes only the order of appended entries", {
  defs <- list(
    "m1" = mx_def("m1", options = list(list(id = "o1")), base = list(x = list(a = 1))),
    "m2" = mx_def("m2", options = list(list(id = "o2")), base = list(x = list(b = 2)))
  )
  ab <- mx_resolve(mx_child(list("m1", "m2")), defs)
  ba <- mx_resolve(mx_child(list("m2", "m1")), defs)

  expect_identical(mx_ids(ab$def$options), c("o1", "o2"))
  expect_identical(mx_ids(ba$def$options), c("o2", "o1"))
  expect_setequal(names(ab$def$base$x), names(ba$def$base$x))
  expect_identical(ba$mixins, c("m2@1.0", "m1@1.0"))
})

test_that("mixins fold on top of an extends chain", {
  defs <- list(
    "p" = list(
      id = "p", version = "1.0", base = list(metadata = list(title = "P")),
      options = list(list(id = "po")), datasets = list(list(as = "pd"))
    ),
    "m" = mx_def("m", options = list(list(id = "mo")), base = list(metadata = list(extra = "E")))
  )
  res <- mx_resolve(mx_child(list("m"), extends = "p"), defs)

  expect_identical(mx_ids(res$def$options), c("po", "mo"))
  expect_identical(res$def$base$metadata$title, "P")
  expect_identical(res$def$base$metadata$extra, "E")
  expect_identical(res$lineage, "p@1.0")
  expect_identical(res$mixins, "m@1.0")
})

test_that("a def with neither extends nor mixins returns itself with empty lineage and mixins", {
  res <- mx_resolve(list(id = "x", version = "1.0", base = list(a = 1)), list())
  expect_identical(res$lineage, character(0))
  expect_identical(res$mixins, character(0))
  expect_equal(res$def$base, list(a = 1))
})

test_that("the merged result carries no mixins key, and a descendant inherits the content only", {
  defs <- list(
    "m" = mx_def("m", options = list(list(id = "mo"))),
    "p" = list(id = "p", version = "1.0", mixins = list("m"))
  )
  res <- mx_resolve(list(id = "c", version = "1.0", extends = "p"), defs)

  expect_false("mixins" %in% names(res$def))
  expect_identical(mx_ids(res$def$options), "mo")
  expect_identical(res$mixins, "m@1.0")
  expect_identical(res$lineage, "p@1.0")
})

test_that("own mixins come first, then the parent's", {
  defs <- list(
    "m1" = mx_def("m1", options = list(list(id = "o1"))),
    "m2" = mx_def("m2", options = list(list(id = "o2"))),
    "p" = list(id = "p", version = "1.0", mixins = list("m1"))
  )
  res <- mx_resolve(mx_child(list("m2"), extends = "p"), defs)
  expect_identical(res$mixins, c("m2@1.0", "m1@1.0"))
  expect_identical(mx_ids(res$def$options), c("o1", "o2"))
})

test_that("re-listing a mixin the extends chain already mixed in is a conflict", {
  defs <- list(
    "m1" = mx_def("m1", options = list(list(id = "o1"))),
    "p" = list(id = "p", version = "1.0", mixins = list("m1"))
  )
  err <- tryCatch(mx_resolve(mx_child(list("m1"), extends = "p"), defs), error = identity)
  expect_s3_class(err, "dta_template_mixin_conflict")
  expect_match(mx_flat(err), "m1@1.0", fixed = TRUE)
  expect_match(mx_flat(err), "already mixed in by an ancestor", fixed = TRUE)
})

test_that("a different version of an ancestor's mixin follows the ordinary overlap rule", {
  defs <- list(
    "m1" = mx_def("m1", version = "1.0", options = list(list(id = "o1"))),
    "m1@2.0" = mx_def("m1", version = "2.0", options = list(list(id = "o1"))),
    "p" = list(id = "p", version = "1.0", mixins = list("m1"))
  )
  expect_error(
    mx_resolve(mx_child(list("m1@2.0"), extends = "p"), defs),
    class = "dta_template_mixin_conflict"
  )
})

test_that("an overlap is a conflict in each section kind, naming both contributors", {
  cases <- list(
    options = list(options = list(list(id = "same"))),
    party_slots = list(party_slots = list(list(id = "same"))),
    vocabulary_slots = list(vocabulary_slots = list(list(id = "same"))),
    datasets = list(datasets = list(list(as = "same")))
  )
  for (section in names(cases)) {
    defs <- list(
      "ma" = do.call(mx_def, c(list("ma"), cases[[section]])),
      "mb" = do.call(mx_def, c(list("mb"), cases[[section]]))
    )
    err <- tryCatch(mx_resolve(mx_child(list("ma", "mb")), defs), error = identity)
    expect_s3_class(err, "dta_template_mixin_conflict")
    msg <- mx_flat(err)
    expect_match(msg, "mb@1.0", fixed = TRUE)
    expect_match(msg, "mixin ma@1.0", fixed = TRUE)
    expect_match(msg, section, fixed = TRUE)
    expect_match(msg, "same", fixed = TRUE)
  }
})

test_that("a mixin overlapping the extends chain names the chain as the earlier contributor", {
  defs <- list(
    "p" = list(id = "p", version = "1.0", options = list(list(id = "o1"))),
    "m" = mx_def("m", options = list(list(id = "o1")))
  )
  err <- tryCatch(mx_resolve(mx_child(list("m"), extends = "p"), defs), error = identity)
  expect_s3_class(err, "dta_template_mixin_conflict")
  expect_match(mx_flat(err), "the extends chain", fixed = TRUE)
})

test_that("a dataset template: pin collides with the same dataset at another version", {
  defs <- list(
    "ma" = mx_def("ma", datasets = list(list(template = "gf@1.0"))),
    "mb" = mx_def("mb", datasets = list(list(template = "gf@2.0")))
  )
  expect_error(
    mx_resolve(mx_child(list("ma", "mb")), defs),
    class = "dta_template_mixin_conflict"
  )
})

test_that("base overlaps conflict at the dotted path; disjoint branches merge deeply", {
  defs <- list(
    "ma" = mx_def("ma", base = list(metadata = list(supplier = list(name = "A", city = "X")))),
    "mb" = mx_def("mb", base = list(metadata = list(supplier = list(name = "B")))),
    "mc" = mx_def("mc", base = list(metadata = list(supplier = list(country = "DE"))))
  )
  err <- tryCatch(mx_resolve(mx_child(list("ma", "mb")), defs), error = identity)
  expect_s3_class(err, "dta_template_mixin_conflict")
  expect_match(mx_flat(err), "metadata.supplier.name", fixed = TRUE)
  expect_match(mx_flat(err), "mixin ma@1.0", fixed = TRUE)

  ok <- mx_resolve(mx_child(list("ma", "mc")), defs)
  expect_equal(
    ok$def$base$metadata$supplier,
    list(name = "A", city = "X", country = "DE")
  )
})

test_that("a base collision of mapping with scalar, or with an empty value, is a conflict", {
  defs <- list(
    "ma" = mx_def("ma", base = list(k = list(a = 1))),
    "mb" = mx_def("mb", base = list(k = "scalar")),
    "mc" = mx_def("mc", base = list(k = list()))
  )
  expect_error(mx_resolve(mx_child(list("ma", "mb")), defs), class = "dta_template_mixin_conflict")
  expect_error(mx_resolve(mx_child(list("ma", "mc")), defs), class = "dta_template_mixin_conflict")
})

test_that("a base overlap with the extends chain is a conflict", {
  defs <- list(
    "p" = list(id = "p", version = "1.0", base = list(metadata = list(title = "P"))),
    "m" = mx_def("m", base = list(metadata = list(title = "M")))
  )
  expect_error(
    mx_resolve(mx_child(list("m"), extends = "p"), defs),
    class = "dta_template_mixin_conflict"
  )
})

test_that("entries without a key are appended and cannot conflict", {
  defs <- list(
    "ma" = mx_def("ma", datasets = list(list(note = "x"))),
    "mb" = mx_def("mb", datasets = list(list(note = "x")))
  )
  res <- mx_resolve(mx_child(list("ma", "mb")), defs)
  expect_length(res$def$datasets, 2)
})

test_that("duplicate keys inside one mixin are rejected", {
  defs <- list("m" = mx_def("m", options = list(list(id = "o"), list(id = "o"))))
  expect_error(mx_resolve(mx_child(list("m")), defs), class = "rlang_error")
})

test_that("the child may modify and remove mixin-provided entries like inherited ones", {
  defs <- list("m" = mx_def("m",
    options = list(list(id = "o1", label = "Orig"), list(id = "o2")),
    datasets = list(list(as = "d1"), list(as = "d2")),
    base = list(metadata = list(a = 1, b = 2))
  ))
  child <- mx_child(list("m"),
    options = list(list(id = "o1", label = "Changed"), list(id = "o2", remove = TRUE)),
    datasets = list(list(as = "d1", remove = TRUE)),
    base = list(metadata = list(a = 10))
  )
  res <- mx_resolve(child, defs)

  expect_identical(mx_ids(res$def$options), "o1")
  expect_identical(res$def$options[[1]]$label, "Changed")
  expect_identical(vapply(res$def$datasets, function(d) d$as, character(1)), "d2")
  expect_equal(res$def$base$metadata, list(a = 10, b = 2))
})

test_that("an unresolvable mixin raises dta_template_mixin_unresolved naming the template and ref", {
  err <- tryCatch(mx_resolve(mx_child(list("ghost@9.9")), list()), error = identity)
  expect_s3_class(err, "dta_template_mixin_unresolved")
  expect_match(mx_flat(err), "child", fixed = TRUE)
  expect_match(mx_flat(err), "ghost@9.9", fixed = TRUE)
  expect_false(grepl("cycle detected", mx_flat(err), fixed = TRUE))
  expect_false(grepl("exceeds the depth limit", mx_flat(err), fixed = TRUE))
})

test_that("every M2 violation makes the mixin invalid", {
  bad <- list(
    not_abstract = list(id = "m", version = "1.0", options = list(list(id = "o"))),
    extends = mx_def("m", extends = "p"),
    mixins = mx_def("m", mixins = list("q")),
    sealed = mx_def("m", sealed = "base.x"),
    required = mx_def("m", required = "base.x"),
    variants = mx_def("m", variants = list(id = "v")),
    order = mx_def("m", order = "o"),
    verb_form = mx_def("m", options = list(add = list(list(id = "o")))),
    remove_entry = mx_def("m", options = list(list(id = "o", remove = TRUE))),
    legacy_base_datasets = mx_def("m", base = list(datasets = list(list(as = "d")))),
    base_scalar = mx_def("m", base = list("x"))
  )
  for (nm in names(bad)) {
    expect_error(
      mx_resolve(mx_child(list("m")), list(m = bad[[nm]], p = list(id = "p", version = "1"))),
      class = "dta_template_mixin_invalid",
      info = nm
    )
  }
})

test_that("a null content section or a null inside base makes the mixin invalid", {
  # Parsed from YAML so the null is the real names()-present-but-NULL shape.
  for (yaml_text in c(
    "id: m\nversion: '1.0'\nabstract: true\noptions: ~\n",
    "id: m\nversion: '1.0'\nabstract: true\ndatasets: ~\n",
    "id: m\nversion: '1.0'\nabstract: true\nbase: ~\n",
    "id: m\nversion: '1.0'\nabstract: true\nbase:\n  metadata:\n    a: ~\n"
  )) {
    m <- yaml::yaml.load(yaml_text)
    expect_error(
      mx_resolve(mx_child(list("m")), list(m = m)),
      class = "dta_template_mixin_invalid",
      info = yaml_text
    )
  }
})

test_that("a brace expression in a mixin id is shown, never evaluated", {
  defs <- list(m = list(id = "{stop('boom')}", version = "1.0", options = list(list(id = "o"))))
  err <- tryCatch(mx_resolve(mx_child(list("m")), defs), error = identity)
  expect_s3_class(err, "dta_template_mixin_invalid")
  expect_match(conditionMessage(err), "stop('boom')", fixed = TRUE)
})

test_that("a seal on the extends chain applies to mixin content that writes a sealed path", {
  defs <- list(
    "p" = list(
      id = "p", version = "1.0", sealed = "base.metadata.title",
      base = list(metadata = list(title = "Fixed"))
    ),
    "m_opt" = mx_def("m_opt", options = list(
      list(id = "o", target = "metadata.title")
    ))
  )
  expect_error(
    mx_resolve(mx_child(list("m_opt"), extends = "p"), defs),
    class = "dta_template_sealed_violation"
  )

  defs$m_ok <- mx_def("m_ok", options = list(list(id = "o", target = "metadata.other")))
  res <- mx_resolve(mx_child(list("m_ok"), extends = "p"), defs)
  expect_identical(mx_ids(res$def$options), "o")
})

test_that("a vocabulary slot a MIXIN brings is held to the seals of the extends chain too", {
  defs <- list(
    p = sealed_vocab_parent(),
    m_slot = mx_def("m_slot", vocabulary_slots = list(vocab_slot())),
    m_other = mx_def("m_other", vocabulary_slots = list(vocab_slot(column = "SEX")))
  )
  expect_error(
    mx_resolve(mx_child(list("m_slot"), extends = "p"), defs),
    class = "dta_template_sealed_violation"
  )

  res <- mx_resolve(mx_child(list("m_other"), extends = "p"), defs)
  expect_identical(mx_ids(res$def$vocabulary_slots), "v")
})
