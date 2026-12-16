#' @title DTAFileAny Class Constructor
#'
#' @description
#' Defines the S7 class \code{DTAFileAny}, which extends \code{DTAFile} to
#' describe a deliverable that is **never parsed** -- a PDF, an archive, a
#' report, an audit log, raw instrument output.
#'
#' Its siblings (\code{\link{DTAFileCSV}}, \code{\link{DTAFileTSV}}) all descend
#' from \code{\link{DTAFileTabular}} and exist to *read* a file. This one
#' deliberately does not: it carries no separator, no header flag and no
#' \code{read_file_execution()} method, because a \code{\link{DTADataSetFile}}
#' only ever asks whether the file arrived, is non-empty and can be opened.
#'
#' @section Restricting the file ending:
#' \code{extensions} is an optional allow-list of endings. It is an **open**
#' list rather than a fixed set of known formats, so a delivery of `.sas7bcat`
#' or `.e2b` files needs no change to this package. To validate the contents of
#' a `.sas7bdat` file, use \code{\link{DTAFileSAS7BDAT}} in a tabular dataset
#' instead. To validate a SAS transport file, use \code{\link{DTAFileXPT}}.
#'
#' \describe{
#'   \item{\code{NULL} (the default)}{Any ending is accepted. This is what
#'     `type: any` on its own means, and it is what makes a file dataset able
#'     to take whatever it is given.}
#'   \item{e.g. \code{c("pdf", "zip")}}{Only those endings are accepted;
#'     \code{\link{matches_filename}()} rejects anything else, so the file is
#'     turned away as it is offered rather than at validation time.}
#' }
#'
#' Entries are normalised on construction -- lower-cased, with any leading dot
#' removed -- so \code{".PDF"} and \code{"pdf"} declare the same restriction and
#' a document cannot depend on how its author happened to write it. A
#' compressed delivery satisfies the ending it carries underneath, so
#' \code{report.pdf.gz} passes \code{extensions = "pdf"}, exactly as
#' \code{data.csv.gz} already matches a handler declared as \code{data.csv}.
#'
#' \code{\link{matches_filename}()} keeps its usual shape here: with
#' \code{pattern = TRUE} one logical per declared pattern, so a handler carrying
#' several is not collapsed to a single verdict by the extension test; with
#' \code{pattern = FALSE} one logical, because several names are alternatives
#' for one file (see \code{filename}).
#'
#' @param filename Character vector of file names or regular expression patterns
#'   to match files. With \code{pattern = FALSE}, several names are
#'   \emph{alternatives} for one file: a file under any one of them satisfies
#'   the entry, and nothing delivered under any of them is one missing entry.
#'   The number of files is governed by the count arguments, which a literal
#'   entry fixes at 1, so delivering two of the names fails the count; to expect
#'   two files, declare two entries. With \code{pattern = TRUE} every element is
#'   a regular expression of its own, and each one with no delivered file is
#'   reported.
#' @param pattern Logical; if \code{TRUE}, \code{filename} is treated as a regex
#'   pattern. Default is \code{FALSE}.
#' @param pattern_description Character or \code{NULL}; human-readable
#'   description of the \code{filename} pattern.
#' @param number_of_files Numeric or \code{NULL}; number of files expected.
#'   Default is \code{1}.
#' @param min_number_of_files Numeric or \code{NULL}; minimum number of files
#'   expected.
#' @param max_number_of_files Numeric or \code{NULL}; maximum number of files
#'   expected.
#' @param info Character, list or \code{NULL}; free-text description of the
#'   file.
#' @param extensions Character vector or \code{NULL}; allowed file endings. See
#'   the section above.
#' @param container Character or \code{NULL}; where this file must arrive: a
#'   container id defined in the document's \code{containers} (\code{"sdtm"}),
#'   the name of a \code{.zip} archive or \code{.xpt} SAS transport file
#'   (\code{"sdtm_*.zip"}; \code{*} matches any text and \code{?} one
#'   character, the name is matched as a whole, independently of
#'   \code{pattern}), or \code{"none"} (no container needed, even when the
#'   document has a default container). \code{NULL} (the default) means the
#'   document's default container if it has one, otherwise the file may
#'   arrive loose or inside any container. An id resolves only inside a
#'   \code{\link{DTA}}.
#'
#' @name DTAFileAny-class
#' @return An object of class \code{DTAFileAny}.
#'
#' @seealso \code{\link{DTAFile}}, \code{\link{DTADataSetFile}}
#' @include DTAFile-class.R
#' @examples
#' # Any ending at all.
#' DTAFileAny(filename = "study_report.pdf")
#'
#' # A pattern restricted to two endings.
#' handler <- DTAFileAny(
#'   filename = "^report_.*",
#'   pattern = TRUE,
#'   number_of_files = 3,
#'   extensions = c("pdf", "zip")
#' )
#' matches_filename(handler, "report_2024.pdf")
#' matches_filename(handler, "report_2024.csv")
#'
#' # A compressed delivery satisfies the ending underneath it.
#' matches_filename(handler, "report_2024.pdf.gz")
#' @export
DTAFileAny <- S7::new_class(
  "DTAFileAny",
  parent = DTAFile,
  constructor = function(
    filename,
    pattern = FALSE,
    pattern_description = NULL,
    number_of_files = NULL,
    min_number_of_files = NULL,
    max_number_of_files = NULL,
    info = NULL,
    extensions = NULL,
    container = NULL
  ) {
    new_object(
      DTAFile(
        filename = filename,
        number_of_files = number_of_files,
        min_number_of_files = min_number_of_files,
        max_number_of_files = max_number_of_files,
        info = info,
        pattern = pattern,
        pattern_description = pattern_description,
        container = container
      ),
      extensions = dta_normalise_extensions(extensions)
    )
  },
  properties = list(
    extensions = class_character_or_null
  ),
  validator = function(self) {
    if (!is.null(self@extensions) && !is.character(self@extensions)) {
      cli::cli_abort("'extensions' must be a character vector or NULL.")
    }

    # dta_normalise_extensions() only runs in the constructor, so a direct
    # property assignment (`h@extensions <- ".PDF"`) would otherwise sail past
    # the validator with a value matches_filename() can never match: the
    # comparison in dta_file_extension_allowed() is always against a bare,
    # lower-cased ending. Every entry has to already be in that normalised
    # shape -- non-empty, lower-case, no leading dot.
    if (!is.null(self@extensions)) {
      entries <- self@extensions
      offending <- vapply(
        entries,
        function(entry) {
          is.na(entry) ||
            !nzchar(entry) ||
            entry != tolower(entry) ||
            startsWith(entry, ".")
        },
        logical(1)
      )

      if (any(offending)) {
        bad <- entries[offending]
        # dta_normalise_extensions() can itself collapse to NULL (e.g. every
        # offending entry was blank), so the suggestion needs a fallback --
        # `{.val {NULL}}` in the message below would otherwise render nothing.
        suggestion <- dta_normalise_extensions(bad)
        if (is.null(suggestion)) {
          suggestion <- "a non-empty, lower-case ending with no leading dot"
        }
        # cli::qty() names the count explicitly: `bad` and `suggestion` can
        # differ in length (normalisation may drop an entry), and leaving
        # `{?y/ies}` to infer the count itself errors with "Multiple
        # quantities for pluralization" whenever they do.
        cli::cli_abort(c(
          "!" = "{cli::qty(length(bad))}'extensions' entr{?y/ies} {.val {bad}} must already be normalised (non-empty, lower-case, no leading dot).",
          "i" = "Use {.val {suggestion}} instead."
        ))
      }
    }
  }
)

# Normalise an `extensions` declaration to the one shape matches_filename() can
# compare against.
#
# A YAML sequence parses to a LIST of strings, which the character property
# would reject outright -- the same trap `filename` falls into in DTAFile's
# constructor, and it is flattened here for the same reason.
#
# The comparison is on a bare, lower-cased ending, so ".PDF", "PDF" and "pdf"
# all have to arrive as "pdf". Doing it here rather than at match time means a
# document cannot depend on how its author happened to write the ending, and
# the stored object shows the reader exactly what will be compared.
#
# Everything empty collapses to NULL -- the "no restriction" value -- so a
# blank field from the app's editor unsets the restriction instead of storing
# an empty vector that would match nothing at all.
#
# `no`, `off`, `y`, `n`, `yes`, `on` are ordinary YAML booleans, and a bare
# number is numeric -- neither arrives as a string, so `as.character()` used
# to coerce them silently into the unmatchable "false"/"true"/"2". No real
# extension is legitimately numeric-looking (a genuine one like `e2b` is
# already text), so there is nothing worth coercing: anything that did not
# already arrive as character aborts instead, naming the value and telling
# the author to quote it.
#' @keywords internal
dta_normalise_extensions <- function(extensions) {
  if (is.null(extensions) || length(extensions) == 0) {
    return(NULL)
  }

  if (is.list(extensions)) {
    # Member by member, before unlist() writes every one of them as text:
    # `[pdf, no]` in YAML was stored as the endings "pdf" and "false". A missing
    # member is dropped below, as it always was.
    other <- Filter(
      function(e) !(is.null(e) || is.character(e) || (length(e) == 1L && is.na(e))),
      extensions
    )
    extensions <- if (length(other) > 0L) other[[1L]] else unlist(extensions, use.names = FALSE)
  }

  if (!is.character(extensions)) {
    cli::cli_abort(c(
      "'extensions' must be given as text, not {.cls {class(extensions)[[1]]}} ({.val {extensions}}).",
      i = "YAML parses an unquoted {.val no}/{.val off}/{.val yes} or a bare number as a boolean or numeric value -- quote it instead, e.g. {.code - \"no\"}."
    ))
  }

  extensions <- trimws(extensions[!is.na(extensions)])
  extensions <- tolower(sub("^\\.+", "", extensions))
  extensions <- unique(extensions[nzchar(extensions)])

  if (length(extensions) == 0) {
    return(NULL)
  }

  extensions
}

# Adds the optional file-ending restriction to the name/pattern test every
# DTAFile performs.
#
# Deliberately carries no roxygen block, exactly like method(matches_filename,
# DTAFile): the generic's own block documents `x` and `file` and produces no
# \usage section, and a documented method here would generate one that
# contradicts the generic's (x, ...) signature. What this method does that the
# base does not is described in the DTAFileAny class documentation, where the
# `extensions` property is introduced.
method(matches_filename, DTAFileAny) <- function(x, file) {
  matched <- dta_matches_filename_base(x, file)

  if (is.null(x@extensions)) {
    return(matched)
  }

  # `&` rather than a guard clause that returns a scalar: with `pattern = TRUE`
  # `matched` is one logical PER declared pattern, and recycling a length-1 FALSE
  # across it preserves that shape. Returning a bare FALSE would collapse a
  # multi-pattern handler to a single verdict. (With `pattern = FALSE` it is one
  # logical for the whole entry: several names are alternatives.)
  matched & dta_file_extension_allowed(file, x@extensions)
}

# Does this file's ending appear in the allow-list?
#
# Tested against the same candidate set the name match uses -- the basename, and
# the basename with a compression suffix removed -- so `report.pdf.gz` satisfies
# `extensions = "pdf"`, consistent with `data.csv.gz` matching a handler
# declared as `data.csv`. Without that, restricting the endings would quietly
# forbid the compressed deliveries the rest of the package goes out of its way
# to accept.
#
# The test is a case-insensitive SUFFIX match (candidate ends with "." + ext),
# not `tools::file_ext() %in% extensions`. `file_ext()` returns only the last
# dot-separated segment, so a multi-part ending like `extensions = "tar.gz"`
# could never match `arch.tar.gz` -- `file_ext()` sees only `"gz"`. A suffix
# test has no such limit.
#' @keywords internal
dta_file_extension_allowed <- function(file, extensions) {
  if (is.null(extensions) || length(extensions) == 0) {
    return(TRUE)
  }

  file_name <- basename(file)
  candidates <- unique(c(file_name, dta_strip_compression_extension(file_name)))
  suffixes <- paste0(".", tolower(extensions))

  any(vapply(
    candidates,
    function(candidate) any(endsWith(tolower(candidate), suffixes)),
    logical(1)
  ))
}

#' @importFrom cli cli_div cli_text
#' @name print
#' @export
method(print, DTAFileAny) <- function(x, ...) {
  cli::cli_div(theme = list(span.emph = list(color = "orange")))
  cli::cli_text("<{.emph DTAFileAny}>")

  print_info(x)

  invisible(x)
}

#' @importFrom cli cli_alert_info cli_alert
#' @name print_info
#' @usage print_info(x, ...)
#' @export
method(print_info, DTAFileAny) <- function(x) {
  # Duplicated from method(print_info, DTAFile) rather than calling super():
  # this codebase does not use super() (see dta_matches_filename_base()).
  # Duplicating is what lets this method add the "Allowed endings" line no
  # other DTAFile sibling has -- without it, a handler that refuses every
  # `.csv` prints identically to one that accepts anything.
  cli::cli_alert_info("Filename: {x@filename}")
  cli::cli_alert("Pattern: {x@pattern}")
  dta_print_file_count(x)
  endings <- if (is.null(x@extensions)) "any" else paste(x@extensions, collapse = ", ")
  cli::cli_alert("Allowed endings: {endings}")
  invisible(x)
}
